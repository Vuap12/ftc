"""Read and report preparations using the compiler's yield calculations."""

from __future__ import annotations

import json
from collections.abc import Mapping, Sequence
from pathlib import Path
from typing import Any, NamedTuple

from compiler.resident.application import HOST_ACCESSES, RESIDENT
from compiler.resident.project import PACKAGES, PREPARED
from compiler.resident.yields import (
    Comparison,
    EntryKey,
    EntryRecords,
    EntryText,
    Yield,
    collect_entry_sequential,
    collect_gather_statements,
    collect_reasons,
    collect_statements,
    compare,
    compare_entries,
    locate_host_code,
    read_entry_key,
)


class Preparation(NamedTuple):
    """What a preparation contributes to a yield comparison."""

    yields: Yield

    # None if an earlier preparation lacks packages.json.
    entries: EntryRecords | None

    reasons: dict[str, list[str]]
    statements: dict[str, list[str]]
    gather_statements: dict[str, list[str]]


def _read_entry_text(
    packages: Sequence[Mapping[str, Any]],
) -> dict[EntryKey, EntryText]:
    """Capture **Entry nests** before a preparation directory can be reused."""
    sources: dict[str, list[str]] = {}

    def read_nests(source: str | None, key: EntryKey) -> EntryText | None:
        """Read each source once, keeping only complete line ranges."""
        if not source or not key.spans:
            return None

        if source not in sources:
            try:
                sources[source] = (
                    Path(source).read_text().splitlines(keepends=True)
                )
            except (OSError, ValueError):
                sources[source] = []

        lines = sources[source]
        if not all(
            1 <= first <= last <= len(lines) for first, last in key.spans
        ):
            return None

        return EntryText(
            key.routine,
            tuple(
                "".join(lines[first - 1 : last]) for first, last in key.spans
            ),
        )

    text: dict[EntryKey, EntryText | None] = {}
    for package in packages:
        for item in package["entries"]:
            key = read_entry_key(item)
            nests = read_nests(item["entry_nests"].get("source"), key)

            # Copies at identical spans must all supply the same evidence.
            if text.setdefault(key, nests) != nests:
                text[key] = None

    return {key: value for key, value in text.items() if value is not None}


def collect_preparation(
    yielded: Yield,
    entries: dict[EntryKey, list[int]] | None,
    packages: Sequence[Mapping[str, Any]] = (),
    selection: Mapping[str, Any] | None = None,
    audit: Sequence[Mapping[str, Any]] = (),
) -> Preparation:
    """Collect comparison data from the available preparation records."""
    return Preparation(
        yielded,
        EntryRecords(entries, _read_entry_text(packages))
        if entries is not None
        else None,
        collect_reasons(selection) if selection is not None else {},
        collect_statements(audit),
        collect_gather_statements(audit),
    )


def _read_record(path: Path) -> Any:
    """Read one JSON record, naming missing or unreadable files."""
    if not path.is_file():
        raise ValueError(f"{path} is missing")

    try:
        record = json.loads(path.read_text())
        if record is None:
            raise ValueError("expected a record, got null")
        return record
    except (OSError, ValueError) as error:
        raise ValueError(f"{path} does not read: {error}") from None


def _locates_host_code(yielded: Mapping[str, Any]) -> bool:
    """Tell whether a yield says where its host code is."""
    return "rejected" in yielded and all(
        isinstance(item, Mapping)
        for key in ("leaves", "publishes")
        for item in yielded[key]
    )


def read_preparation(folder: Path, *, earlier: bool = False) -> Preparation:
    """
    Read a preparation for comparison.

    Only --compare accepts an earlier yield without packages.json and
    without the host statements and reasons of the records that explain why
    the yield changed. A yield of a preparation made before yields said where
    host code is takes that from the selection and audit in ``resident/``,
    which every preparation writes.
    """
    record = folder / PREPARED
    packages = folder / PACKAGES
    try:
        yielded = _read_record(record).get("yields")
        if yielded is None:
            raise ValueError(
                f"{record} does not say what its preparation yields: prepare it again"
            )

        if "gather_accesses" not in yielded:
            raise ValueError(
                f"{record} lacks gather_accesses: prepare it again with the current compiler"
            )

        resident = folder / RESIDENT / PREPARED
        if not _locates_host_code(yielded):
            raw = _read_record(resident)
            yielded.update(locate_host_code(raw["selection"], raw["audit"]))

        if earlier and not packages.is_file():
            return collect_preparation(yielded, None)

        records = _read_record(packages)
        if any(
            "entry_nests" not in entry
            for package in records
            for entry in package["entries"]
        ):
            raise ValueError(
                f"{packages} lacks entry_nests: prepare it again with the current compiler"
            )

        entries = collect_entry_sequential(records)
        if earlier:
            return collect_preparation(yielded, entries, records)

        selection = _read_record(resident)["selection"]
        if not isinstance(selection, Mapping):
            raise ValueError(f"{resident} has no selection record")

        return collect_preparation(
            yielded,
            entries,
            records,
            selection,
            _read_record(folder / HOST_ACCESSES),
        )
    except KeyError as error:
        raise ValueError(f"a record lacks {error}") from None
    except (AttributeError, TypeError) as error:
        raise ValueError(f"a record is malformed: {error}") from None


def _print_totals(label: str, entries: EntryRecords) -> None:
    """Print the total **Entries** and **Nests** covered."""
    total = sum(len(counts) for counts in entries.sequential.values())
    nests = sum(
        len(key.spans) * len(counts)
        for key, counts in entries.sequential.items()
    )
    print(f"{label}: {total} entries covering {nests} nests")


def _print_lines(title: str, lines: Sequence[str]) -> None:
    """Print a title and its lines, indented, or nothing without lines."""
    if lines:
        print(f"{title}:")
        for line in lines:
            print(f"  {line}")


def print_comparison(
    base: str,
    before: Preparation,
    head: str,
    found: Preparation,
    *,
    raise_on_worse: bool = False,
) -> Comparison:
    """Print yield changes and differences in known **Entries**."""
    if before.entries is not None:
        _print_totals(base, before.entries)
    if found.entries is not None:
        _print_totals(head, found.entries)

    changes = None
    if before.entries is not None and found.entries is not None:
        changes = compare_entries(before.entries, found.entries)

    comparison = compare(
        before.yields,
        found.yields,
        found.reasons,
        found.statements,
        gather_statements=found.gather_statements,
        entries=changes,
    )
    _print_lines(f"Better than {base}", comparison.better)
    if not raise_on_worse:
        _print_lines(f"Worse than {base}", comparison.worse)
    _print_lines("Gather cost", comparison.gather_costs)
    _print_lines(
        "Host code that ends the stay or brings every value back",
        comparison.host_code,
    )

    if changes is not None:
        for label, entries in (
            ("added", changes.added),
            ("removed", changes.removed),
            ("moved", changes.moved),
        ):
            _print_lines(
                f"Entries {label} ({len(entries)})",
                [entry.format() for entry in entries],
            )

    _print_lines(
        f"Nests on the host that differ from {base}", comparison.host_nests
    )

    if raise_on_worse and comparison.worse:
        raise ValueError(
            f"{head} yields less than {base}:\n"
            + "\n".join(f"  {line}" for line in comparison.worse)
        )
    return comparison
