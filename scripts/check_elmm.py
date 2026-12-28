"""
Compare what two revisions of the compiler prepare of an application.

Run it from the repository, with a base revision such as `main` and the
paths of the inputs that the description names:

python scripts/check_elmm.py --base main \\
    --input elmm=PATH --input PoisFFT=PATH \\
    --input VkFFT=PATH --input solver=PATH

It compares the base with the commit that --head names (HEAD by default).
To pin it before waiting for a lock, pass --head "$(git rev-parse HEAD)".
Each revision runs from a Git export. Local compiler edits have no effect.

The description is `benchmarks/elmm/master.toml` and the variant `dp` unless
`--description` and `--variant` name others.
The description's path is relative to the repository, and each revision
prepares its own file at that path.
The head's compiler checks the inputs before either preparation and compares
the results. The base checks the inputs it needs against its own description.
The gate prepares the base first, then the head. It builds nothing.
It reuses completed preparations in $XDG_CACHE_HOME/ftc/check-elmm
(default ~/.cache/ftc/check-elmm) when the commit, description, variant,
input revisions and files, and preprocessor match. It prepares afresh
when it cannot identify the inputs.

It prints the two commits and the report's folder. Then it says how many
generated .f90, .cu and .hpp files it compared, how many changed and how many
only one side has, and lists those. It ignores the folder of the export and the
preparation, and the hashes and graph IDs that the compiler writes. These
files do not affect the exit status.

Then it prints the totals of **Entries** and of the **Nests** they cover on
each revision, and:
- what the head yields better and worse than the base, as `--compare` of
  `python -m compiler.resident` says it;
- how many host statements end the stay on the device or bring every value
  back on each side, and how many of them do so unconditionally; then, by
  routine, those that changed, each with its file, lines and condition;
- added, removed and moved **Entries** by **Routine key** and the lines of
  their **Nests**, with both sets of lines for moves;
- the **Nests** on the host of each routine where they differ, on both sides,
  with their reasons. A head **Nest** that lies inside one base **Nest**, and
  overlaps no other, says so.

A host statement of the head pairs with one of the base in its routine by its
text, and by order where the text repeats; one without a partner shows as added
or removed. A routine with more host statements that end the stay or bring
every value back, or with more **Nests** on the host, yields worse, whatever
their conditions or wherever the **Nests** lie. So does a paired statement that
ended the stay only under a condition and now does always. A condition that
changes otherwise grades nothing.
A base prepared before its yield said where its host code is takes that from
the records of its preparation.

Each side of the report has an export, preparation and log. Links point
into the cache. Treat those files as shared across reports.

It exits with:
- 0 when the head has the same **Entries** and yields nothing worse, even if
  their generated code changed;
- 1 when the head yields less, even if its **Entries** changed;
- 2 when **Entries** were added or removed, but nothing yields worse;
- 3 when the comparison could not run: a revision that cannot be resolved or
  exported, an input that is missing or not what the description pins, or a
  preparation that failed or is incomplete, saying which.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import shutil
import stat
import subprocess
import sys
import tempfile
from collections.abc import Callable, Mapping, Sequence
from pathlib import Path
from typing import TYPE_CHECKING, NamedTuple

from git_tools import SetupError, export_commit, find_root, resolve_commit

# Import the head's compiler only after use_compiler_of selects its export.
if TYPE_CHECKING:
    from compiler.resident.comparison import Preparation

DESCRIPTION = Path("benchmarks/elmm/master.toml")
VARIANT = "dp"

# The exit statuses.
SAME = 0
WORSE = 1
OTHER_ENTRIES = 2
CANNOT_COMPARE = 3

# The lines of a failed preparation's log that the message repeats.
LOG_TAIL = 20

# The suffixes of the generated files that are compared.
GENERATED = {".f90", ".cu", ".hpp"}

# Hashes in the paths of generated files:
# - resident/entries/0123456789abcdef/shared_entry.cu, for an **Entry**
# - resident/extracted/fort_inline_0123456789ab.f90, for its **Entry nests**,
#   with the same first digits
# - resident/configured/0123456789ab_flow.f90, for a copy of a source
ENTRY_PATH = re.compile(r"(resident/entries/)([0-9a-f]{16})(?=/)")
NESTS_PATH = re.compile(
    r"(resident/extracted/fort_inline_)([0-9a-f]{12})(?=\.f90$)"
)
COPY_PATH = re.compile(r"(resident/(?:.+/)?)([0-9a-f]{12})(?=_[^/]+$)")

# The path of any module of **Entry nests**, with its hash masked.
NESTS_MODULE = "resident/extracted/fort_inline_*.f90"

# What stands for the folder of the export and the preparation in a text.
ROOT = "<root>/"

# Names with a hash in generated text. Each stands for what it names:
# - fort_shared_0123456789ab and cpp_fort_shared_0123456789ab, an **Entry**
# - fort_inline_0123456789ab, the module of its **Entry nests**
# - fort_0123456789abcdef, a variable whose full name would be too long
# - the paths above
#
# Patterns for texts start with fixed characters, which `re` finds several
# times faster than a choice or a word boundary.
HASHED_NAMES = (
    re.compile(r"(fort_(?:shared|inline)_)([0-9a-f]{12})(?![0-9a-f])"),
    re.compile(r"(fort_)([0-9a-f]{16})\b"),
    re.compile(rf"({ROOT}preparation/resident/entries/)([0-9a-f]{{16}})(?=/)"),
    re.compile(rf"({ROOT}preparation/resident/(?:\w+/)+)([0-9a-f]{{12}})(?=_)"),
)

# IDs in generated text, which only have to differ from each other:
# - the graph ID, a hash in decimal digits, of a queued launch
# - the digest of the numerical build contract, whose options the next line
#   lists
# - the hashes of trace records, in the statements that set them
GRAPH_ID = re.compile(
    r"(fort_scope_graph_enqueue(?:_members)?_v1\(\s*\w+\s*,\s*)"
    r"[0-9]+(?=ULL\b)"
)
CONTRACT_DIGEST = re.compile(
    r"(// Compiler numerical build contract: \S+ )[0-9a-f]{64}\b"
)
TRACE_STATEMENT = re.compile(
    r"fort_(?:entry|worker)_trace(?:\.implementation)?\([^;]*\);"
)
TRACE_ID = re.compile(r'"[0-9a-f]{64}"')


class Side(NamedTuple):
    """One of the two revisions, with its folder in the report."""

    # Such as `base main` or `HEAD`.
    label: str

    commit: str
    folder: Path

    @property
    def export(self) -> Path:
        """The folder of the files of the side's commit."""
        return self.folder / "export"

    @property
    def preparation(self) -> Path:
        """The folder of the revision's preparation."""
        return self.folder / "preparation"

    @property
    def log(self) -> Path:
        """What the preparation printed."""
        return self.folder / "preparation.log"

    def describe(self) -> str:
        """Write the side as `base main (53413054...)`."""
        return f"{self.label} ({self.commit})"


def make_report_folder(report: Path | None) -> Path:
    """Make the report's folder: `report`, or a new temporary one."""
    if report is None:
        return Path(tempfile.mkdtemp(prefix="check-elmm."))

    try:
        report.mkdir(parents=True)
    except FileExistsError:
        raise SetupError(f"the report's folder exists: {report}") from None
    except OSError as error:
        raise SetupError(
            f"could not make the report's folder: {error}"
        ) from None
    return report.resolve()


def read_inputs(items: Sequence[str]) -> dict[str, Path]:
    """Read the `NAME=PATH` of each `--input`."""
    given: dict[str, Path] = {}
    for item in items:
        name, separator, path = item.partition("=")
        if not separator or not name or not path:
            raise SetupError(f"an input is NAME=PATH: {item}")

        given[name] = Path(path)
    return given


def use_compiler_of(root: Path, side: Side) -> None:
    """
    Make the compiler of the side's export the one that this process imports.

    Only committed files count, as in the pre-push hook.
    """
    sys.path.insert(0, str(side.export))

    # For older heads, supply only the missing comparison module.
    # The requested head still provides its own yield calculations.
    reporting = Path("compiler/resident/comparison.py")
    if not (side.export / reporting).is_file():
        import compiler.resident

        folder = side.folder / "reporting"
        export_commit(root, "HEAD", folder, path=str(reporting))
        compiler.resident.__path__.append(str(folder / reporting.parent))


def check_description(
    side: Side, description: Path, variant: str, given: Mapping[str, Path]
) -> dict[str, Path]:
    """
    Check the variant and the inputs against the side's description.

    Returns the resolved path of each input.
    """
    from compiler.resident.application import check_inputs, load

    try:
        application = load(side.export / description)
    except (OSError, ValueError) as error:
        raise SetupError(
            f"{side.describe()} has no description {description} "
            f"that reads: {error}"
        ) from None

    if variant not in application.variants:
        raise SetupError(
            f"{description} has no variant {variant}; it has "
            + ", ".join(application.variants)
        )

    try:
        return check_inputs(application, given, application.inputs)
    except ValueError as error:
        raise SetupError(str(error)) from None


class PreparationOptions(NamedTuple):
    """Settings shared by both revisions of the compiler."""

    description: Path
    variant: str
    inputs: Mapping[str, Path]
    fortran: str
    jobs: int


def prepare(side: Side, options: PreparationOptions) -> None:
    """Prepare the description with the side's compiler, into its folder."""
    command = [
        sys.executable,
        "-m",
        "compiler.resident",
        str(side.export.resolve() / options.description),
        "--output",
        str(side.preparation.resolve()),
        "--variant",
        options.variant,
        "--jobs",
        str(options.jobs),
        "--prepare-only",
        "--fortran",
        options.fortran,
    ]
    for name, path in options.inputs.items():
        command += ["--input", f"{name}={path}"]

    print(f"Preparing {side.describe()}; it logs to {side.log}", flush=True)
    with side.log.open("w") as log:
        # The export's folder comes first on the module path, so the side's
        # own compiler runs.
        status = subprocess.run(
            command,
            cwd=side.export,
            stdout=log,
            stderr=subprocess.STDOUT,
            check=False,
        ).returncode

    if status != 0:
        tail = side.log.read_text(errors="replace").splitlines()[-LOG_TAIL:]
        raise SetupError(
            f"the preparation of {side.describe()} failed with exit status "
            f"{status}; its report is in {side.folder}:\n"
            + "\n".join(f"  {line}" for line in tail)
        )


def read_preparation(side: Side) -> Preparation:
    """Name the revision and report if a preparation is incomplete."""
    from compiler.resident.comparison import read_preparation as read_folder

    try:
        return read_folder(side.preparation)
    except ValueError as error:
        raise SetupError(
            f"the preparation of {side.describe()} is incomplete: {error}; "
            f"its report is in {side.folder}"
        ) from None


def hash_file(path: Path) -> str:
    """Hash a regular file without reading it all into memory."""
    with path.open("rb") as file:
        return hashlib.file_digest(file, "sha256").hexdigest()


def hash_tree(root: Path) -> str:
    """Include local, untracked and ignored files. Skip Git's own metadata."""
    files = []
    for path in sorted(root.iterdir()):
        if path.name == ".git":
            continue

        mode = path.lstat().st_mode
        if stat.S_ISDIR(mode):
            digest = hash_tree(path)
        elif stat.S_ISREG(mode):
            digest = hash_file(path)
        else:
            raise OSError(f"Cannot identify {path}")

        files.append((path.name, stat.S_ISDIR(mode), digest))

    return hashlib.sha256(json.dumps(files).encode()).hexdigest()


def find_cache_folder(side: Side, options: PreparationOptions) -> Path | None:
    """Locate matching preparations if the inputs can be identified."""
    # Those search paths can supply headers or tools outside the inputs.
    if any(
        os.getenv(name)
        for name in ("CPATH", "GCC_EXEC_PREFIX", "COMPILER_PATH")
    ):
        return None

    try:
        executable = shutil.which(options.fortran)
        if not executable or not Path(executable).is_absolute():
            return None

        preprocessor = (
            options.fortran,
            executable,
            hash_file(Path(executable)),
        )
        sources = [
            (name, str(path), resolve_commit(path, "HEAD"), hash_tree(path))
            for name, path in sorted(options.inputs.items())
        ]
    except (OSError, SetupError):
        # A description can accept inputs without an identifiable checkout.
        return None

    home = Path(os.environ.get("XDG_CACHE_HOME") or Path.home() / ".cache")
    key = json.dumps(
        [
            side.commit,
            str(options.description),
            options.variant,
            preprocessor,
            sources,
        ]
    )
    return (
        home.resolve()
        / "ftc/check-elmm"
        / hashlib.sha256(key.encode()).hexdigest()
    )


def make_completion_record(side: Side) -> str:
    """Detect moved or damaged output, even outside the comparison records."""
    output = side.preparation.resolve()
    return json.dumps(
        [
            str(output),
            hash_tree(output),
            hash_file(side.log),
            hash_tree(side.export),
        ]
    )


def link_preparation(side: Side, folder: Path) -> None:
    """Keep the original output path, including in expansions of __FILE__."""
    for path in (side.preparation, side.log):
        path.symlink_to(folder / path.name)


def accepts_inputs(
    side: Side, options: PreparationOptions, cached: Side
) -> bool:
    """Recheck the inputs used by this preparation with its own compiler."""
    if not options.inputs:
        return True

    # A base may require a clean Git index even when the head permits edits.
    # Run in the fresh export.
    # If validation fails, prepare normally to log the compiler's diagnostic.
    validate = """
import json
import sys
from pathlib import Path
from compiler.resident.application import check_inputs, load

application = load(Path(sys.argv[1]))
paths = {name: Path(path) for name, path in json.load(sys.stdin).items()}
needed = json.loads(Path(sys.argv[2]).read_text())["inputs"]
check_inputs(application, paths, needed)
"""
    result = subprocess.run(
        [
            sys.executable,
            "-c",
            validate,
            str(options.description),
            str(cached.preparation / "prepared.json"),
        ],
        input=json.dumps(options.inputs, default=str),
        cwd=side.export,
        capture_output=True,
        text=True,
        check=False,
    )
    return result.returncode == 0


def prepare_side(side: Side, options: PreparationOptions) -> Preparation:
    """Reuse a completed preparation or prepare in a new, permanent folder."""
    cache = find_cache_folder(side, options)
    if cache is not None:
        for marker in cache.glob("*/complete"):
            cached = side._replace(folder=marker.parent)
            try:
                if marker.read_text() != make_completion_record(cached):
                    continue
                result = read_preparation(cached)
            except (OSError, SetupError, UnicodeError):
                continue

            if not accepts_inputs(side, options, cached):
                break

            link_preparation(side, cached.folder)
            print(
                f"Reusing {side.describe()} from {cached.preparation}",
                flush=True,
            )
            return result

        try:
            cache.mkdir(parents=True, exist_ok=True)
            folder = Path(tempfile.mkdtemp(dir=cache))
        except OSError as error:
            print(f"Cache unavailable: {error}", file=sys.stderr)
            cache = None
        else:
            # Source paths in prepared.json can point into the export.
            shutil.move(side.export, folder / "export")
            side.export.symlink_to(folder / "export")
            link_preparation(side, folder)

    prepare(side, options)
    result = read_preparation(side)

    # Do not publish under an old key if an input changed while preparing.
    if cache is not None and cache == find_cache_folder(side, options):
        # A partial marker cannot match the complete record.
        marker = side.preparation.resolve().parent / "complete"
        try:
            marker.write_text(make_completion_record(side))
        except OSError as error:
            print(
                f"Could not cache {side.describe()}: {error}", file=sys.stderr
            )

    return result


def compare_preparations(
    base: str, before: Preparation, head: str, found: Preparation
) -> int:
    """
    Print how the preparation `found` of `head` differs from `before`, that of
    `base`; return the exit status.
    """
    from compiler.resident.comparison import print_comparison

    comparison = print_comparison(base, before, head, found)
    if comparison.worse:
        print(f"{head} yields less than {base}.")
        return WORSE

    # Older heads compare by span and return only the yield differences.
    changed = getattr(comparison, "entries_changed", None)
    if changed is None:
        changed = before.entries != found.entries

    if changed:
        print(f"{head} yields no less than {base}, with other entries.")
        return OTHER_ENTRIES

    print(f"{head} yields what {base} does, with the same entries.")
    return SAME


class EntryName(NamedTuple):
    """
    The **Routine key** of an **Entry** and the lines of its **Nests**.

    The compiler of an older head has no such type to import.
    """

    routine: str
    spans: tuple[tuple[int, ...], ...]

    def format(self) -> str:
        """Write the name as `flow::step, lines 10-20, 22-30`."""
        spans = ", ".join(f"{first}-{last}" for first, last in self.spans)
        return f"{self.routine}, lines {spans}"


class GeneratedFile(NamedTuple):
    """A generated file without what differs between any two preparations."""

    # Relative to the preparation.
    path: str

    # The digest of the text with its root, hashes and IDs masked.
    digest: str

    # The hashes of the names in the text, in order.
    names: tuple[str, ...]


class FileGroup(NamedTuple):
    """
    Generated files that share the hash in their paths, or one file whose path
    holds none.

    An **Entry**'s files and the module of its **Entry nests** form a group,
    and so do the copies of one source.
    """

    # The hash. For copies, the path of their source, which the hash is of.
    identity: str

    # None for files of no **Entry**.
    entry: EntryName | None

    # By path, with the hash masked.
    files: dict[str, GeneratedFile]

    def get_texts(self) -> tuple[tuple[str, str], ...]:
        """Get the digest of each file."""
        return tuple(
            (masked, file.digest) for masked, file in self.files.items()
        )

    def get_nests(self) -> tuple[tuple[str, str], ...]:
        """Get the digest of the **Entry nests**, or else of each file."""
        texts = self.get_texts()
        return tuple(text for text in texts if text[0] == NESTS_MODULE) or texts

    def get_code(self) -> tuple[tuple[str, str], ...]:
        """Get the digests without the **Entry nests**, or else of each file."""
        texts = self.get_texts()
        return tuple(text for text in texts if text[0] != NESTS_MODULE) or texts

    def describe(self, masked: str) -> str:
        """Write the path of a file, with its **Entry**."""
        path = self.files[masked].path
        return f"{path} ({self.entry.format()})" if self.entry else path


# What shows that groups of two preparations belong together, strongest first.
# The hash of an **Entry** covers the whole source of its **Routine**, so it
# can change while the code of the **Entry** stays.
# Where the same code repeats, the lines tell the copies apart.
# None is no evidence.
EVIDENCE: tuple[Callable[[FileGroup], object], ...] = (
    lambda group: group.identity,
    lambda group: (group.entry, group.get_texts()),
    lambda group: group.get_texts(),
    lambda group: (group.entry, group.get_nests()),
    lambda group: group.get_nests(),
    lambda group: (group.entry, group.get_code()),
    lambda group: group.get_code(),
    lambda group: group.entry,
)


def read_entry_names(preparation: Path) -> dict[str, EntryName]:
    """
    Read which **Entry** each folder in `resident/entries` holds.

    Leaves out records of earlier compilers, which use other keys.
    """
    names = {}
    for package in json.loads((preparation / "packages.json").read_text()):
        for item in package["entries"]:
            nests = item.get("entry_nests", {})
            if "routine" in nests and "source_loop_spans" in nests:
                names[Path(item["directory"]).name] = EntryName(
                    nests["routine"],
                    tuple(map(tuple, nests["source_loop_spans"])),
                )

    return names


def read_copied_sources(preparation: Path, root: str) -> dict[str, str]:
    """
    Read which source the copies with each hash are of.

    The hash is of the source's path, so it depends on the `root`.
    """
    record = json.loads((preparation / "prepared.json").read_text())
    paths = [source["original"] for source in record.get("sources", ())]
    return {
        hashlib.sha256(path.encode()).hexdigest()[:12]: path.replace(
            root, ROOT, 1
        )
        for path in paths
    }


def read_generated_file(
    file: Path, path: str, root: str, sources: Mapping[str, str]
) -> GeneratedFile:
    """Read a file, masking only where the compiler writes a hash or an ID."""
    text = os.fsdecode(file.read_bytes()).replace(root, ROOT)
    text = GRAPH_ID.sub(r"\1*", text)
    text = CONTRACT_DIGEST.sub(r"\1*", text)
    text = TRACE_STATEMENT.sub(
        lambda statement: TRACE_ID.sub('"*"', statement[0]), text
    )

    names: list[str] = []

    def mask_name(name: re.Match[str]) -> str:
        """Keep the hash apart from the text."""
        names.append(sources.get(name[2], name[2]))
        return f"{name[1]}*"

    for pattern in HASHED_NAMES:
        text = pattern.sub(mask_name, text)

    return GeneratedFile(
        path, hashlib.sha256(os.fsencode(text)).hexdigest(), tuple(names)
    )


def read_file_groups(side: Side) -> dict[str, list[FileGroup]]:
    """
    Read the generated files of a side.

    Groups whose paths differ only in the hash have the same key, which is
    empty for **Entries**. They follow the order of the **Entries**' lines.
    """
    preparation = side.preparation.resolve()

    # The export lies beside the preparation, in the report or in the cache.
    root = f"{preparation.parent}/"
    entries = read_entry_names(preparation)
    sources = read_copied_sources(preparation, root)

    # The hash of an **Entry** by the digits that the module of its **Entry
    # nests** has.
    folders = {
        folder.name[:12]: folder.name
        for folder in sorted(preparation.glob("resident/entries/*/"))
    }

    groups: dict[tuple[str, str], FileGroup] = {}
    for file in sorted(preparation.rglob("*")):
        if file.suffix not in GENERATED or not file.is_file():
            continue

        path = file.relative_to(preparation).as_posix()
        kind = masked = path
        identity = ""
        if match := ENTRY_PATH.match(path):
            kind, identity = "", match[2]
            masked = ENTRY_PATH.sub(r"\1*", path)
        elif match := NESTS_PATH.match(path):
            kind, identity = "", folders.get(match[2], match[2])
            masked = NESTS_PATH.sub(r"\1*", path)
        elif match := COPY_PATH.match(path):
            kind = f"*{path[match.end() :]}"
            identity = sources.get(match[2], match[2])
            masked = COPY_PATH.sub(r"\1*", path)

        group = groups.setdefault(
            (kind, identity), FileGroup(identity, entries.get(identity), {})
        )
        group.files[masked] = read_generated_file(file, path, root, sources)

    kinds: dict[str, list[FileGroup]] = {}
    for (kind, _identity), group in groups.items():
        kinds.setdefault(kind, []).append(group)

    for alike in kinds.values():
        alike.sort(key=lambda group: group.entry or EntryName("", ()))

    return kinds


def pair_groups(
    before: Sequence[FileGroup], now: Sequence[FileGroup]
) -> list[tuple[FileGroup | None, FileGroup | None]]:
    """
    Pair the groups of one kind by the strongest evidence that they share.

    A group without a partner stands beside None.
    """
    pairs: list[tuple[FileGroup | None, FileGroup | None]] = []
    for read_evidence in EVIDENCE:
        waiting: dict[object, list[FileGroup]] = {}
        for group in now:
            waiting.setdefault(read_evidence(group), []).append(group)

        unpaired = []
        paired = set()
        for group in before:
            evidence = read_evidence(group)
            if evidence is not None and (partners := waiting.get(evidence)):
                partner = partners.pop(0)
                pairs.append((group, partner))
                paired.add(partner.identity)
            else:
                unpaired.append(group)

        before = unpaired
        now = [group for group in now if group.identity not in paired]

    return [
        *pairs,
        *((group, None) for group in before),
        *((None, group) for group in now),
    ]


class NamePairs:
    """Which hash in the names of one preparation is which in the other."""

    def __init__(self) -> None:
        self.forward: dict[str, str] = {}
        self.backward: dict[str, str] = {}

    def match(self, old: Sequence[str], new: Sequence[str]) -> bool:
        """
        Tell whether names agree with all that matched before.

        They do not where a source calls another **Entry** than before.
        """
        return len(old) == len(new) and all(
            self.forward.setdefault(one, other) == other
            and self.backward.setdefault(other, one) == one
            for one, other in zip(old, new, strict=True)
        )


def compare_files(base: Side, head: Side) -> None:
    """Print how many generated files differ between the sides, and which."""
    before = read_file_groups(base)
    now = read_file_groups(head)

    names = NamePairs()
    compared = 0
    changed: list[str] = []
    removed: list[str] = []
    added: list[str] = []

    # The files of **Entries**, which define their names, come first.
    for kind in sorted(before.keys() | now.keys()):
        for old, new in pair_groups(before.get(kind, []), now.get(kind, [])):
            old_files = old.files if old else {}
            new_files = new.files if new else {}
            for masked in sorted(old_files.keys() | new_files.keys()):
                if new is None or masked not in new_files:
                    assert old is not None
                    removed.append(old.describe(masked))
                    continue

                if old is None or masked not in old_files:
                    added.append(new.describe(masked))
                    continue

                compared += 1
                one, other = old_files[masked], new_files[masked]
                if one.digest != other.digest or not names.match(
                    one.names, other.names
                ):
                    paths = old.describe(masked), new.describe(masked)
                    changed.append(" -> ".join(dict.fromkeys(paths)))

    print(
        f"Generated files: {compared} compared, {len(changed)} changed, "
        f"{len(removed)} only in {base.label}, "
        f"{len(added)} only in {head.label}"
    )
    for heading, files in (
        ("changed", changed),
        (f"only in {base.label}", removed),
        (f"only in {head.label}", added),
    ):
        if files:
            print(f"Generated files {heading} ({len(files)}):")
            for file in sorted(files):
                print(f"  {file}")


def check(arguments: argparse.Namespace) -> int:
    """Compare the base with the chosen head; return the exit status."""
    root = find_root()
    given = read_inputs(arguments.input)
    description: Path = arguments.description
    if description.is_absolute():
        try:
            description = description.relative_to(root)
        except ValueError:
            raise SetupError(
                f"the description {description} lies outside the repository"
            ) from None

    base_commit = resolve_commit(root, arguments.base)
    head_commit = resolve_commit(root, arguments.head)
    label = "HEAD" if arguments.head == "HEAD" else f"Head {arguments.head}"
    print(f"Base {arguments.base}: {base_commit}")
    print(f"{label}: {head_commit}")

    report = make_report_folder(arguments.report)
    print(f"Report: {report}", flush=True)
    base = Side(f"base {arguments.base}", base_commit, report / "base")
    head = Side(label, head_commit, report / "head")
    export_commit(root, head.commit, head.export)

    try:
        use_compiler_of(root, head)
        inputs = check_description(head, description, arguments.variant, given)
        export_commit(root, base.commit, base.export)

        options = PreparationOptions(
            description,
            arguments.variant,
            inputs,
            arguments.fortran,
            arguments.jobs,
        )

        # One after the other: the machine may be shared.
        before = prepare_side(base, options)
        found = prepare_side(head, options)
        compare_files(base, head)
        return compare_preparations(base.label, before, head.label, found)
    except ImportError as error:
        raise SetupError(
            f"cannot compare with the compiler of {head.describe()}: {error}"
        ) from None


def count_jobs(text: str) -> int:
    """Read `--jobs`: a count of one or more."""
    jobs = int(text)
    if jobs < 1:
        raise ValueError(text)
    return jobs


def main() -> int:
    """Run the comparison that the command line asks for."""
    parser = argparse.ArgumentParser(
        description=__doc__,
        formatter_class=argparse.RawDescriptionHelpFormatter,
    )
    parser.add_argument(
        "--base",
        required=True,
        metavar="REV",
        help="such as main or a commit id",
    )
    parser.add_argument(
        "--head",
        default="HEAD",
        metavar="REV",
        help="commit to compare with the base (default HEAD)",
    )
    parser.add_argument(
        "--description",
        type=Path,
        default=DESCRIPTION,
        help=f"relative to the repository; {DESCRIPTION} by default",
    )
    parser.add_argument(
        "--variant", default=VARIANT, help=f"{VARIANT} by default"
    )
    parser.add_argument(
        "--input",
        action="append",
        default=[],
        metavar="NAME=PATH",
        help="an input of the description; repeat for each",
    )
    parser.add_argument(
        "--jobs",
        type=count_jobs,
        default=2,
        help="entries compiled at a time in each preparation; 2 by default",
    )
    parser.add_argument(
        "--fortran",
        default="gfortran",
        help="the compiler that preprocesses the sources; gfortran by default",
    )
    parser.add_argument(
        "--report",
        type=Path,
        help="a new folder for the report; a new temporary one by default",
    )
    try:
        arguments = parser.parse_args()
    except SystemExit as stop:
        # A wrong command line, or --help.
        return CANNOT_COMPARE if stop.code else SAME

    try:
        return check(arguments)
    except (SetupError, OSError) as error:
        print(f"check_elmm: {error}", file=sys.stderr)
        return CANNOT_COMPARE


if __name__ == "__main__":
    sys.exit(main())
