"""TARGET on dummy arrays, across the sources of a resident project."""

import subprocess
from pathlib import Path
from textwrap import dedent

import pytest

from compiler.tests.resident_application_support import (
    prepare_sources,
    require_fortran,
)


def check_syntax(directory, texts, entries=()):
    """Compile the prepared sources with their runtime and Entry interfaces."""
    units = []
    if any("fort_resident_application" in text for text in texts.values()):
        runtime = Path(__file__).resolve().parents[1] / "runtime"
        units.extend(
            runtime / name
            for name in (
                "scoped_memory.f90",
                "resident_domain.f90",
                "resident_application.f90",
            )
        )
        units.extend(Path(entry) / "shared_interface.f90" for entry in entries)

    build = directory / "build"
    build.mkdir()
    for name, text in texts.items():
        path = build / name
        path.write_text(text)
        units.append(path)
    result = subprocess.run(
        [require_fortran(), "-ffree-line-length-none", "-fsyntax-only", *units],
        cwd=build,
        capture_output=True,
        text=True,
        check=False,
    )
    assert result.returncode == 0, result.stderr


@pytest.mark.parametrize("prefix", ["", "abstract "])
def test_unbound_interface_accepts_external_routine(tmp_path, prefix):
    text = dedent(f"""\
        module m
        implicit none
        {prefix}interface
        subroutine work_i(a)
        integer, intent(in) :: a(3)
        end subroutine
        end interface
        contains
        subroutine choose()
        procedure(work_i), pointer :: p
        external :: z
        p => z
        end subroutine
        end module
        """)
    _, texts = prepare_sources(tmp_path, {"m.f90": text}, ("m::choose",))
    check_syntax(tmp_path, texts)
    assert "target" not in texts["m.f90"].lower()


def prepare_work(directory, assignment):
    text = dedent(f"""\
        module m
        implicit none
        integer :: out(3)
        interface
        subroutine work_i(a)
        integer, intent(in) :: a(3)
        end subroutine
        end interface
        contains
        subroutine choose()
        procedure(work_i), pointer :: p
        external :: z
        {assignment}
        end subroutine
        subroutine work(x)
        integer, intent(in) :: x(3)
        integer :: i
        do i=1,3
          out(i)=x(i)+1
        end do
        end subroutine
        end module
        """)
    return prepare_sources(directory, {"m.f90": text}, ("m::work",))


@pytest.mark.parametrize("target", ["z", "work"])
def test_entry_requires_target_only_on_matching_interface(tmp_path, target):
    project, texts = prepare_work(tmp_path, f"p => {target}")
    text = texts["m.f90"]
    assert "TARGET :: x(3)" in text
    assert "TARGET :: out(3)" in text
    assert ("TARGET :: a(3)" in text) == (target == "work")
    assert "resident%bind_integer32(x," in text
    assert "resident%bind_integer32(out," in text
    check_syntax(tmp_path, texts, project["entries"])


def test_shared_interface_reports_binding_and_implicit_external(tmp_path):
    with pytest.raises(ValueError, match="TARGET") as error:
        prepare_work(tmp_path, "p => work; p => z")
    message = str(error.value).lower()
    for detail in (
        "work(x)",
        "work_i(a)",
        "target",
        "p => z",
        "explicit interface",
        "of ",
        "m.f90",
    ):
        assert detail in message


@pytest.mark.parametrize(
    "declaration",
    [
        "integer, intent(in) :: x(3), y(3)",
        "integer :: x, y\ndimension :: x(3), y(3)\nintent(in) :: x, y",
    ],
)
def test_registration_follows_only_forwarded_dummy(tmp_path, declaration):
    source = dedent("""\
        module m
        implicit none
        contains
        subroutine work(x, y)
        {declaration}
        !$fort observe(x)
        end subroutine
        subroutine middle(u,v)
        integer, intent(in) :: u(3), v(3)
        call work(y=u, x=v)
        end subroutine
        end module
        """).format(declaration=declaration)
    caller = dedent("""\
        module client
        use m, only: run => middle
        contains
        subroutine outer(first, second)
        integer, intent(in) :: first(3), second(3)
        call run(first, second(:))
        end subroutine
        end module
        """)
    _, texts = prepare_sources(
        tmp_path, {"m.f90": source, "client.f90": caller}, ("m::work",)
    )
    work = texts["m.f90"]
    assert "resident%bind(x," in work
    assert "TARGET :: x" in work
    assert "TARGET :: v(3)" in work
    assert work.count("TARGET") == 2
    assert "TARGET :: second(3)" in texts["client.f90"]
    assert texts["client.f90"].count("TARGET") == 1
    check_syntax(tmp_path, texts)


API = dedent("""\
    module api
    implicit none
    abstract interface
    subroutine work_i(a)
    integer, intent(in) :: a(3)
    end subroutine
    end interface
    contains
    subroutine apply(cb)
    procedure(work_i) :: cb
    end subroutine
    end module
    """)


@pytest.mark.parametrize("external", [False, True])
def test_unprepared_callback_interface_accepts_unbound_routine(
    tmp_path, external
):
    routine = dedent("""\
        subroutine z(x)
        integer, intent(in) :: x(3)
        end subroutine
        """)
    module = dedent("""\
        module m
        use api, only: run => apply
        implicit none
        {body}
        subroutine choose()
        call run(z)
        end subroutine
        end module
        """).format(
        body=f"interface\n{routine}end interface\ncontains"
        if external
        else f"contains\n{routine}"
    )
    _, texts = prepare_sources(tmp_path, {"m.f90": module}, ("m::choose",))
    assert "TARGET" not in texts["m.f90"]
    check_syntax(tmp_path, {"api.f90": API, **texts})


def test_callback_argument_requires_target_through_renamed_import(tmp_path):
    module = dedent("""\
        module client
        use api, only: run => apply
        contains
        subroutine choose()
        call run(cb=work)
        end subroutine
        subroutine work(x)
        integer, intent(in) :: x(3)
        !$fort observe(x)
        end subroutine
        end module
        """)
    _, texts = prepare_sources(
        tmp_path, {"client.f90": module, "api.f90": API}, ("client::work",)
    )
    assert "TARGET :: a(3)" in texts["api.f90"]
    check_syntax(
        tmp_path, {name: texts[name] for name in ("api.f90", "client.f90")}
    )


@pytest.mark.parametrize("inherit", [False, True])
def test_separate_module_procedure_requires_target_in_ancestor(
    tmp_path, inherit
):
    module = dedent("""\
        module api
        interface
        module subroutine work(x)
        integer, intent(in) :: x(3)
        end subroutine
        end interface
        contains
        subroutine choose()
        end subroutine
        end module
        """)
    body = dedent("""\
        submodule(api) impl
        contains
        {header}
        !$fort observe(x)
        end {ending}
        end submodule
        """).format(
        header="module procedure work"
        if inherit
        else "module subroutine work(x)\ninteger, intent(in) :: x(3)",
        ending="procedure" if inherit else "subroutine",
    )
    _, texts = prepare_sources(
        tmp_path, {"api.f90": module, "impl.f90": body}, ("api::choose",)
    )
    assert "TARGET :: x(3)" in texts["api.f90"]
    assert ("TARGET :: x(3)" in texts["impl.f90"]) != inherit
    check_syntax(tmp_path, texts)


def test_deferred_binding_agrees_with_overrides_only_in_its_type_family(
    tmp_path,
):
    module = dedent("""\
        module api
        type, abstract :: parent
        contains
        procedure(work_i), deferred, nopass :: run
        end type
        abstract interface
        subroutine work_i(a)
        integer, intent(in) :: a(3)
        end subroutine
        end interface
        end module
        """)
    client = dedent("""\
        module client
        use api, only: base => parent
        type, extends(base) :: child
        contains
        procedure, nopass :: run => work
        end type
        type, extends(child) :: leaf
        contains
        procedure, nopass :: run => other
        end type
        type :: unrelated
        contains
        procedure, nopass :: run => quiet
        end type
        contains
        subroutine work(a)
        integer, intent(in) :: a(3)
        !$fort observe(a)
        end subroutine
        subroutine other(a)
        integer, intent(in) :: a(3)
        end subroutine
        subroutine quiet(a)
        integer, intent(in) :: a(3)
        end subroutine
        end module
        """)
    _, texts = prepare_sources(
        tmp_path, {"api.f90": module, "client.f90": client}, ("client::work",)
    )
    assert "TARGET :: a(3)" in texts["api.f90"]
    check_syntax(
        tmp_path, {name: texts[name] for name in ("api.f90", "client.f90")}
    )
    assert texts["client.f90"].count("TARGET :: a(3)") == 2


def test_unknown_call_keeps_possible_binding_but_c_interface_stays_unchanged(
    tmp_path,
):
    module = dedent("""\
        module m
        interface
        subroutine library(values) bind(c)
        integer, intent(in) :: values(3)
        end subroutine
        end interface
        contains
        subroutine run(x, y, z)
        integer, intent(in) :: x(3), y(3)
        integer, target, intent(in) :: z(3)
        external :: unknown
        call unknown(x)
        call library(y)
        end subroutine
        end module
        """)
    _, texts = prepare_sources(tmp_path, {"m.f90": module}, ("m::run",))
    text = texts["m.f90"]
    assert "TARGET :: x(3)" in text
    assert "integer, intent(in) :: values(3)" in text
    assert "INTENT(IN) :: y(3)" in text
    assert "integer, target, intent(in) :: z(3)" in text
    check_syntax(tmp_path, texts)


def test_pointer_initializer_transmits_binding_through_callback_and_call(
    tmp_path,
):
    module = dedent("""\
        module client
        use api, only: contract => work_i
        procedure(contract), pointer :: selected => work
        contains
        subroutine work(x)
        integer, intent(in) :: x(3)
        !$fort observe(x)
        end subroutine
        subroutine run(y)
        integer, intent(in) :: y(3)
        call selected(a=y)
        end subroutine
        end module
        """)
    _, texts = prepare_sources(
        tmp_path, {"api.f90": API, "client.f90": module}, ("client::work",)
    )
    assert "TARGET :: a(3)" in texts["api.f90"]
    assert "TARGET :: y(3)" in texts["client.f90"]
    check_syntax(tmp_path, texts)


def test_external_definition_matches_explicit_interface_by_position(tmp_path):
    module = dedent("""\
        module api
        interface
        subroutine work(a)
        integer, intent(in) :: a(3)
        end subroutine
        end interface
        contains
        subroutine run(y)
        integer, intent(in) :: y(3)
        call work(a=y)
        end subroutine
        end module
        """)
    body = dedent("""\
        subroutine work(x)
        integer, intent(in) :: x(3)
        !$fort observe(x)
        end subroutine
        """)
    _, texts = prepare_sources(
        tmp_path, {"api.f90": module, "work.f90": body}, ("api::run",)
    )
    assert "TARGET :: x(3)" in texts["work.f90"]
    assert "TARGET :: a(3)" in texts["api.f90"]
    assert "TARGET :: y(3)" in texts["api.f90"]
    check_syntax(tmp_path, texts)


def test_external_c_interface_cannot_take_required_target(tmp_path):
    module = dedent("""\
        module m
        interface
        subroutine outside(a) bind(c)
        integer, intent(in) :: a(3)
        end subroutine
        end interface
        contains
        subroutine work(x) bind(c)
        integer, intent(in) :: x(3)
        !$fort observe(x)
        end subroutine
        subroutine choose()
        procedure(outside), pointer :: p
        p => work
        end subroutine
        end module
        """)
    with pytest.raises(
        ValueError, match=r"(?i)work\(x\).*TARGET.*outside\(a\).*BIND\(C\)"
    ):
        prepare_sources(tmp_path, {"m.f90": module}, ("m::choose",))


def test_pointer_component_in_block_uses_declared_interface(tmp_path):
    module = dedent("""\
        module client
        use api
        type :: callbacks
        procedure(work_i), nopass, pointer :: run
        end type
        contains
        subroutine work(x)
        integer, intent(in) :: x(3)
        !$fort observe(x)
        end subroutine
        subroutine choose()
        block
          type(callbacks) :: p
          p%run => work
        end block
        end subroutine
        end module
        """)
    _, texts = prepare_sources(
        tmp_path, {"api.f90": API, "client.f90": module}, ("client::work",)
    )
    assert "TARGET :: a(3)" in texts["api.f90"]
    check_syntax(tmp_path, texts)


def test_implicit_call_cannot_follow_bound_external_definition(tmp_path):
    module = dedent("""\
        module m
        contains
        subroutine choose()
        call work([1, 2, 3])
        end subroutine
        end module
        subroutine work(x)
        integer, intent(in) :: x(3)
        !$fort observe(x)
        end subroutine
        """)
    with pytest.raises(
        ValueError, match=r"(?i)work\(x\).*TARGET.*explicit interface"
    ):
        prepare_sources(tmp_path, {"m.f90": module}, ("m::choose",))


def test_block_pointer_matches_unseen_routine_with_explicit_interface(tmp_path):
    module = dedent("""\
        module client
        use api
        contains
        subroutine work(x)
        integer, intent(in) :: x(3)
        !$fort observe(x)
        end subroutine
        subroutine choose()
        block
          procedure(work_i), pointer :: p
          interface
            subroutine unseen(b)
            integer, intent(in) :: b(3)
            end subroutine
          end interface
          p => work
          p => unseen
        end block
        end subroutine
        end module
        """)
    _, texts = prepare_sources(
        tmp_path, {"api.f90": API, "client.f90": module}, ("client::work",)
    )
    assert "TARGET :: a(3)" in texts["api.f90"]
    assert "TARGET :: b(3)" in texts["client.f90"]
    check_syntax(tmp_path, texts)
