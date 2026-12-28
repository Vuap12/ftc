"""Host access before an allocation is discarded or replaced."""

from textwrap import dedent
from typing import NamedTuple

import pytest

from compiler.tests.resident_application_support import prepare_sources


def prepare_step(
    tmp_path,
    statement,
    *,
    array="a",
    extra="",
    routines="",
    before_loop="",
    entry=None,
    update_b=False,
    bindings="",
    component="real(8), allocatable :: c(:)",
):
    """Prepare an Entry that changes the array before the host statement."""
    if entry is None:
        entry = dedent(f"""\
            do i = 1, n
              {array}(i) = {array}(i) + 1
              {"b(i) = b(i) + 1" if update_b else ""}
            end do""")
    source = dedent(f"""\
        module m
        implicit none
        real(8), allocatable :: a(:), b(:)
        type holder
          {component}
          {bindings}
        end type
        type outer_t
          type(holder) :: in
        end type
        type(outer_t) :: out
        type(holder), target :: obj, other
        {extra}
        contains
        subroutine step(n)
          integer, intent(in) :: n
          integer :: i, ierr
          {before_loop}
          {entry}
          {statement}
        end subroutine
        {routines}
        end module
        """)
    _, texts = prepare_sources(tmp_path, {"m.f90": source}, ("m::step",))
    return texts["m.f90"].lower()


def extract_host_code(text):
    """Skip the Entry's native fallback and join continued calls."""
    entry, _, host = text.partition("end do")
    assert "fort_device_run(" in entry
    assert host
    return "".join(host.replace("&", "").split())


def take(array):
    return f"callresident%host_takes([resident%held({array})])"


def release(array):
    return f"callresident%release({array})"


def observe(array):
    return f"callresident%observe([resident%held({array})])"


REPLACEMENTS = [
    ("a", "deallocate(a)"),
    ("a", "call move_alloc(b, a)"),
    ("obj%c", "obj = other"),
]


@pytest.mark.parametrize(("array", "action"), REPLACEMENTS)
@pytest.mark.parametrize(
    ("label", "guard"),
    [
        ("", "{x}(1) > 3"),
        ("", "size({x}) > 3"),
        ("", "allocated({x}) .and. n > 3"),
        ("20 ", "n > 3"),
    ],
)
def test_conditional_replacement_takes_before_test(
    tmp_path, array, action, label, guard
):
    statement = f"{label}if ({guard.format(x=array)}) {action}"
    host = extract_host_code(prepare_step(tmp_path, statement, array=array))
    assert host.index(take(array)) < host.index(statement.replace(" ", ""))
    assert release(array) not in host


@pytest.mark.parametrize(("array", "action"), REPLACEMENTS)
@pytest.mark.parametrize(
    "guard",
    ["", "allocated({x})", "(allocated({x}))", "allocated(array={x})"],
)
def test_replacement_when_allocated_releases(tmp_path, array, action, guard):
    statement = f"if ({guard.format(x=array)}) {action}" if guard else action
    host = extract_host_code(prepare_step(tmp_path, statement, array=array))
    assert host.index(release(array)) < host.index(statement.replace(" ", ""))
    assert take(array) not in host


@pytest.mark.parametrize(("array", "action"), REPLACEMENTS)
@pytest.mark.parametrize("suffix", ["", "; print *, n"])
def test_replacement_releases_inside_if(tmp_path, array, action, suffix):
    statement = f"if (n > 3) {action}{suffix}"
    host = extract_host_code(prepare_step(tmp_path, statement, array=array))
    assert (
        host.index("if(n>3)then")
        < host.index(release(array))
        < host.index(action.replace(" ", ""))
        < host.rindex("endif")
    )
    assert host.count(release(array)) == 1
    if suffix:
        assert host.rindex("endif") < host.index("print*,n")


@pytest.mark.parametrize(("array", "action"), REPLACEMENTS)
def test_block_if_observes_before_test_and_releases_inside(
    tmp_path, array, action
):
    statement = dedent(f"""\
        if ({array}(1) > 3) then
          {action}
        end if""")
    host = extract_host_code(prepare_step(tmp_path, statement, array=array))
    assert (
        host.index(observe(array))
        < host.index(f"if({array}(1)>3)then")
        < host.index(release(array))
        < host.index(action.replace(" ", ""))
    )
    assert host.count(release(array)) == 1


@pytest.mark.parametrize(
    ("array", "action"), REPLACEMENTS + [("out%in%c", "out%in = other")]
)
@pytest.mark.parametrize("conditional", [True, False])
def test_replacement_in_host_loop_takes_if_loop_runs(
    tmp_path, array, action, conditional
):
    statement = dedent(f"""\
        do i = 1, n
          print *, {array}(i)
          {"if (i == n) " if conditional else ""}{action}
          {"continue" if conditional else "exit"}
        end do""")
    host = extract_host_code(prepare_step(tmp_path, statement, array=array))
    assert (
        host.index("resident%active.and.((n)>=(1))")
        < host.index(take(array))
        < host.index("doi=1,n")
    )
    assert release(array) not in host


def test_deallocate_with_status_releases(tmp_path):
    host = extract_host_code(prepare_step(tmp_path, "deallocate(a, stat=ierr)"))
    assert host.index(release("a")) < host.index("deallocate(a,stat=ierr)")


@pytest.mark.parametrize("objects", ["a, b", "b, a"])
def test_allocation_test_covers_only_one_object(tmp_path, objects):
    entry = dedent("""\
        if (allocated(a)) then
          do i = 1, n
            a(i) = a(i) + 1
          end do
        end if
        do i = 1, n
          b(i) = b(i) + 1
        end do""")
    statement = f"if (allocated(a)) deallocate({objects})"
    text = prepare_step(tmp_path, statement, entry=entry)
    assert text.count("fort_device_run(") == 2
    host = extract_host_code(text[text.index("end do") + len("end do") :])
    test = host.index("if(allocated(a))deallocate")
    assert host.index(release("a")) < test
    assert host.index(take("b")) < test
    assert release("b") not in host


@pytest.mark.parametrize("conditional", [True, False])
def test_deallocate_two_arrays(tmp_path, conditional):
    guard = "if (a(1) > 3) " if conditional else ""
    statement = guard + "deallocate(a, b)"
    host = extract_host_code(prepare_step(tmp_path, statement, update_b=True))
    for array in ("a", "b"):
        access = take if conditional else release
        assert host.index(access(array)) < host.index(
            statement.replace(" ", "")
        )
        if conditional:
            assert release(array) not in host


@pytest.mark.parametrize("array", ["a", "obj%c"])
@pytest.mark.parametrize("arguments", ["b, {x}", "b, to={x}", "to={x}, from=b"])
@pytest.mark.parametrize("conditional", [True, False])
def test_move_preserves_source(tmp_path, array, arguments, conditional):
    guard = f"if ({array}(1) > 3) " if conditional else ""
    statement = f"{guard}call move_alloc({arguments.format(x=array)})"
    host = extract_host_code(
        prepare_step(tmp_path, statement, array=array, update_b=True)
    )
    access = take if conditional else release
    assert host.index(access(array)) < host.index(statement.replace(" ", ""))
    assert "resident%held(b)" not in host
    assert release("b") not in host
    if conditional:
        assert release(array) not in host


@pytest.mark.parametrize(("array", "action"), REPLACEMENTS)
def test_called_replacement_takes_before_test(tmp_path, array, action):
    drop = write_drop(f"if ({array}(1) > 3) {action}")
    host = extract_host_code(
        prepare_step(tmp_path, "call drop()", array=array, routines=drop)
    )
    body = host.split("subroutinedrop()")[1]
    assert body.index(take(array)) < body.index(f"if({array}(1)>3)")
    assert release(array) not in host


def write_drop(action):
    return dedent(f"""\
        subroutine drop()
          {action}
        end subroutine""")


def write_scale(dtype):
    return dedent(f"""\
        function scaled(from) result(to)
          {dtype}, intent(in) :: from
          type(holder) :: to
          to%c = from%c * 2
        end function""")


SCALE = write_scale("type(holder)")

GET_SIZE = dedent("""\
    pure integer function getsize()
      getsize = int(obj%c(1))
    end function""")

POINTER = dedent("""\
    subroutine link()
      ptr => obj
    end subroutine""")

MADE = dedent("""\
    function made() result(to)
      type(holder) :: to
      to%c = obj%c * 2
    end function""")


@pytest.mark.parametrize(
    ("rhs", "routines"),
    [
        ("holder(obj%c * 2)", ""),
        ("holder(c=obj%c * 2)", ""),
        ("scaled(obj)", SCALE),
        ("scaled(from=obj)", SCALE),
        ("obj", ""),
        ("made()", MADE),
        ("ptr", POINTER),
        ("scaled(ptr)", POINTER + "\n" + SCALE),
    ],
)
@pytest.mark.parametrize("conditional", [False, True])
def test_assignment_reads_old_values(tmp_path, rhs, routines, conditional):
    guard = "if (n > 3) " if conditional else ""
    text = prepare_step(
        tmp_path,
        f"{guard}obj = {rhs}",
        array="obj%c",
        extra="type(holder), pointer :: ptr",
        routines=routines,
    )
    host = extract_host_code(text)
    assert release("obj%c") not in host
    assert host.index(take("obj%c")) < host.index("obj=")
    if conditional:
        assert host.index("if(n>3)then") < host.index(take("obj%c"))


@pytest.mark.parametrize(
    ("rhs", "routines"),
    [
        ("holder(b)", ""),
        ("holder(b * size(obj%c))", ""),
        ("holder(b * size(dim=1, array=obj%c))", ""),
        ("holder(b * sum(shape(source=obj%c)))", ""),
        ("made()", MADE.replace("obj%c * 2", "[1.0d0]")),
    ],
)
def test_assignment_without_value_read_releases(tmp_path, rhs, routines):
    host = extract_host_code(
        prepare_step(tmp_path, f"obj = {rhs}", array="obj%c", routines=routines)
    )
    assert host.index(release("obj%c")) < host.index("obj=")


@pytest.mark.parametrize(
    ("statement", "access"),
    [
        ("if (obj%c(1) > 3) obj = other", take),
        ("obj = scaled(obj)", take),
        ("obj = other", release),
    ],
)
def test_constant_size_component(tmp_path, statement, access):
    host = extract_host_code(
        prepare_step(
            tmp_path,
            statement,
            array="obj%c",
            component="real(8) :: c(10)",
            routines=SCALE,
        )
    )
    assert host.index(access("obj%c")) < host.index(statement.replace(" ", ""))
    if access == take:
        assert release("obj%c") not in host


@pytest.mark.parametrize(
    ("statement", "access"),
    [
        ("out%in = other", release),
        ("if (out%in%c(1) > 3) out%in = other", take),
        ("out%in = scaled(out%in)", take),
        ("other = out%in", observe),
        ("out = outer_t(other)", release),
        ("out = outer_t(out%in)", take),
    ],
)
def test_nested_object_access(tmp_path, statement, access):
    host = extract_host_code(
        prepare_step(tmp_path, statement, array="out%in%c", routines=SCALE)
    )
    assert host.index(access("out%in%c")) < host.index(
        statement.replace(" ", "")
    )
    if access != release:
        assert release("out%in%c") not in host


def test_nested_object_releases_inside_if(tmp_path):
    host = extract_host_code(
        prepare_step(tmp_path, "if (n > 3) out%in = other", array="out%in%c")
    )
    assert (
        host.index("if(n>3)then")
        < host.index(release("out%in%c"))
        < host.index("out%in=other")
    )


def test_read_into_nested_object_takes_constant_size_array(tmp_path):
    host = extract_host_code(
        prepare_step(
            tmp_path,
            "read(10, *) out%in",
            array="out%in%c",
            component="real(8) :: c(10)",
        )
    )
    assert host.index(take("out%in%c")) < host.index("read(10,*)out%in")
    assert release("out%in%c") not in host


def test_nested_object_replaced_between_entries(tmp_path):
    statement = dedent("""\
        out%in = other
        do i = 1, n
          out%in%c(i) = out%in%c(i) + 2
        end do""")
    host = extract_host_code(
        prepare_step(tmp_path, statement, array="out%in%c")
    )
    assert (
        host.index(release("out%in%c"))
        < host.index("out%in=other")
        < host.index("fort_device_run(")
    )


@pytest.mark.parametrize(
    ("array", "action"),
    [
        *(
            (array, f"if ({array}(1) > 3) {action}")
            for array, action in REPLACEMENTS
        ),
        ("out%in%c", "out%in = other"),
    ],
)
def test_called_replacement_ends_stay_before_loop(tmp_path, array, action):
    statement = dedent("""\
        do i = 1, n
          print *, i
          if (i == n) call drop()
        end do""")
    drop = write_drop(action)
    host = extract_host_code(
        prepare_step(tmp_path, statement, array=array, routines=drop)
    )
    assert host.index("resident%end_epoch") < host.index("doi=1,n")


EXTENSION = dedent("""\
    type, extends(holder) :: extended
    end type
    type(extended) :: ext""")


def write_assignment_interface(name):
    """Expose one module routine as defined assignment."""
    return dedent(f"""\
        interface assignment(=)
          module procedure {name}
        end interface""")


def write_assignment_bindings(arrow=" => ", passed=None):
    """Expose add_to through a type-bound generic assignment."""
    attribute = f", pass({passed})" if passed else ""
    return dedent(f"""\
        contains
        procedure{attribute} :: add_to
        generic :: assignment(=){arrow}add_to""")


class Assignment(NamedTuple):
    """The right operand, its dummy, the term added and the callee access."""

    rhs: str
    dtype: str
    value: str
    access: str


@pytest.mark.parametrize(
    "case",
    [
        Assignment("other", "type(holder)", "r%c", take("l%c")),
        Assignment("other", "class(holder)", "r%c", take("l%c")),
        Assignment("other", "class(*)", "1", take("l%c")),
        Assignment(
            "merge(other, other, n > 0)", "type(holder)", "r%c", take("l%c")
        ),
        Assignment("ext", "class(holder)", "r%c", take("l%c")),
        Assignment(
            "[other]",
            "type(holder), dimension(:)",
            "r(1)%c",
            "resident%publish()",
        ),
        Assignment(
            "make([1, 2])",
            "type(holder), dimension(:)",
            "r(1)%c",
            "resident%publish()",
        ),
        Assignment("3", "integer", "r", take("l%c")),
        Assignment("int(b(1))", "integer", "r", take("l%c")),
        Assignment("size(b)", "integer", "r", take("l%c")),
        Assignment("shape(b)", "integer, dimension(:)", "r(1)", take("l%c")),
        Assignment("sum([1, 2])", "integer", "r", take("l%c")),
        Assignment("merge(1, 2, n > 0)", "integer", "r", take("l%c")),
    ],
)
@pytest.mark.parametrize("explicit_call", [False, True])
@pytest.mark.parametrize(
    ("target", "arrow"),
    [
        ("obj", None),
        ("obj", " => "),
        ("out%in", "=>"),
    ],
)
def test_defined_assignment_leaves_access_to_callee(
    tmp_path, case, explicit_call, target, arrow
):
    statement = (
        f"call add_to({target}, {case.rhs})"
        if explicit_call
        else f"{target} = {case.rhs}"
    )
    interface = "" if arrow else write_assignment_interface("add_to")
    bindings = write_assignment_bindings(arrow) if arrow else ""
    add_to = dedent(f"""\
        subroutine add_to(l, r)
          {"class" if arrow else "type"}(holder), intent(inout) :: l
          {case.dtype}, intent(in) :: r
          l%c = l%c + {case.value}
        end subroutine
        elemental function make(k) result(res)
          integer, intent(in) :: k
          type(holder) :: res
          res%c = [real(k, 8)]
        end function""")
    host = extract_host_code(
        prepare_step(
            tmp_path,
            statement,
            array=f"{target}%c",
            extra=EXTENSION + "\n" + interface,
            bindings=bindings,
            routines=add_to,
        )
    )
    caller, callee = host.split("subroutineadd_to(l,r)")
    assert "resident%" not in caller
    assert callee.index(case.access) < callee.index(f"l%c=l%c+{case.value}")


@pytest.mark.parametrize(
    ("rhs", "access"),
    [
        ("other", release),
        ("(other)", release),
        ("holder(b)", release),
        ("scaled(obj)", take),
    ],
)
def test_unrelated_defined_assignment_keeps_intrinsic_replacement(
    tmp_path, rhs, access
):
    interface = write_assignment_interface("assign_number")
    assign = dedent("""\
        subroutine assign_number(l, r)
          type(holder), intent(out) :: l
          integer, intent(in) :: r
          l%c = [real(r, 8)]
        end subroutine""")
    host = extract_host_code(
        prepare_step(
            tmp_path,
            f"obj = {rhs}",
            array="obj%c",
            extra=interface,
            routines=assign + "\n" + SCALE,
        )
    )
    assert host.index(access("obj%c")) < host.index("obj=")
    if access == take:
        assert release("obj%c") not in host


@pytest.mark.parametrize("rhs", ["link%ptr", "made()"])
@pytest.mark.parametrize("connect", ["link%ptr => obj", "link = link_t(obj)"])
def test_read_through_pointer_component_takes_old_values(
    tmp_path, rhs, connect
):
    extra = dedent("""\
        type link_t
          type(holder), pointer :: ptr
        end type
        type(link_t) :: link""")
    routines = dedent(f"""\
        subroutine connect()
          {connect}
        end subroutine
        function made() result(to)
          type(holder) :: to
          to = link%ptr
        end function""")
    host = extract_host_code(
        prepare_step(
            tmp_path,
            f"obj = {rhs}",
            array="obj%c",
            extra=extra,
            before_loop="call connect()",
            routines=routines,
        )
    )
    assert release("obj%c") not in host
    assert host.index(take("obj%c")) < host.index("obj=")


@pytest.mark.parametrize(
    "statement",
    [
        "deallocate(a, stat=errors(int(a(1))))",
        "if (allocated(a)) deallocate(a, stat=errors(int(a(1))))",
        "call move_alloc(b, a, stat=errors(int(a(1))))",
    ],
)
def test_status_subscript_reads_old_values(tmp_path, statement):
    host = extract_host_code(
        prepare_step(tmp_path, statement, extra="integer :: errors(20)")
    )
    assert release("a") not in host
    assert host.index(take("a")) < host.index(statement.replace(" ", ""))


@pytest.mark.parametrize(
    "shape",
    [
        "r(:)",
        dedent("""\
            r
            dimension :: r(:)"""),
    ],
)
def test_assignment_from_array_overload_leaves_scalar_replacement(
    tmp_path, shape
):
    interface = write_assignment_interface("assign_list")
    assign = dedent(f"""\
        subroutine assign_list(l, r)
          type(holder), intent(inout) :: l
          type(holder), intent(in) :: {shape}
          l%c = r(1)%c
        end subroutine""")
    host = extract_host_code(
        prepare_step(
            tmp_path,
            "obj = other",
            array="obj%c",
            extra=interface,
            routines=assign,
        )
    )
    assert host.index(release("obj%c")) < host.index("obj=other")


@pytest.mark.parametrize(
    ("declaration", "inquiry", "argument"),
    [
        ("real(8) :: work(int(obj%c(1)))", "size(work)", ""),
        ("real(8) :: work(getsize())", "size(work)", ""),
        ("character(len=int(obj%c(1)),kind=1) :: work", "len(work)", ""),
        ("real(8) :: x(int(obj%c(1)):*)", "lbound(x,1)", "x"),
    ],
)
def test_function_reads_module_component_in_bound(
    tmp_path, declaration, inquiry, argument
):
    made = dedent(f"""\
        {GET_SIZE}
        function made({argument}) result(to)
          type(holder) :: to
          {declaration}
          to%c = [real({inquiry}, 8)]
        end function""")
    statement = "obj = made(b)" if argument else "obj = made()"
    host = extract_host_code(
        prepare_step(tmp_path, statement, array="obj%c", routines=made)
    )
    assert release("obj%c") not in host
    assert host.index(take("obj%c")) < host.index("obj=made(")


@pytest.mark.parametrize("extent", ["other + 1", "getcount(other, 1)"])
def test_bound_calls_operator_reading_old_values(tmp_path, extent):
    interface = dedent("""\
        interface operator(+)
          module procedure getcount
        end interface""")
    routines = dedent(f"""\
        pure integer function getcount(x, i)
          type(holder), intent(in) :: x
          integer, intent(in) :: i
          getcount = int(obj%c(1)) + i
        end function
        function made() result(to)
          type(holder) :: to
          real(8) :: work({extent})
          to%c = [real(size(work), 8)]
        end function""")
    host = extract_host_code(
        prepare_step(
            tmp_path,
            "obj = made()",
            array="obj%c",
            extra=interface,
            routines=routines,
        )
    )
    assert release("obj%c") not in host
    assert host.index(take("obj%c")) < host.index("obj=made(")


@pytest.mark.parametrize("separate", [False, True])
@pytest.mark.parametrize(
    ("rhs", "defined"),
    [
        ("values", True),
        ("+values", True),
        ("values + 1", True),
        ("make()", True),
        ("other", False),
    ],
)
def test_array_operand_of_defined_assignment(tmp_path, rhs, defined, separate):
    declaration = "integer :: values(2)"
    if separate:
        declaration = dedent("""\
            integer :: values
            dimension :: values(2)""")
    routines = dedent(f"""\
        subroutine add_to(l, r)
          type(holder), intent(inout) :: l
          integer, intent(in) :: r(:)
          l%c = l%c + r(1)
        end subroutine
        function make() result(values)
          {declaration}
          values = [3, 4]
        end function""")
    assign = dedent(f"""\
        subroutine assign()
          {declaration}
          obj = {rhs}
        end subroutine""")
    host = extract_host_code(
        prepare_step(
            tmp_path,
            "call assign()",
            array="obj%c",
            extra=write_assignment_interface("add_to"),
            routines=assign + "\n" + routines,
        )
    )
    _, body = host.split("subroutineassign()")
    caller, callee = body.split("subroutineadd_to(l,r)")
    if not defined:
        assert caller.index(release("obj%c")) < caller.index(f"obj={rhs}")
    else:
        assert "resident%" not in caller
        assert callee.index(take("l%c")) < callee.index("l%c=l%c+r(1)")


def test_shadowed_allocation_test_does_not_guarantee_release(tmp_path):
    routine = dedent("""\
        logical function allocated(x)
          real(8), intent(in) :: x(:)
          allocated = .false.
        end function""")
    host = extract_host_code(
        prepare_step(
            tmp_path, "if (allocated(a)) deallocate(a)", routines=routine
        )
    )
    assert release("a") not in host
    assert host.index(take("a")) < host.index("if(allocated(a))deallocate(a)")


@pytest.mark.parametrize(
    ("statement", "access", "name"),
    [
        ("ext = extended(ext%holder)", take, "ext%c"),
        ("ext = extended(ext%holder%c * 2)", take, "ext%holder%c"),
        ("ext = extended(ext%c * 2)", take, "ext%c"),
        ("ext = extended(other)", release, "ext%c"),
        ("ext%holder = other", release, "ext%holder%c"),
        ("other = ext%holder", observe, "ext%holder%c"),
    ],
)
def test_parent_component_access(tmp_path, statement, access, name):
    host = extract_host_code(
        prepare_step(tmp_path, statement, array="ext%c", extra=EXTENSION)
    )
    assert host.index(access(name)) < host.index(statement.replace(" ", ""))
    if access != release:
        assert release("ext%c") not in host
        assert release("ext%holder%c") not in host


@pytest.mark.parametrize("objects", ["a, b", "b, a"])
def test_failed_deallocation_can_leave_another_array_allocated(
    tmp_path, objects
):
    statement = f"deallocate({objects}, stat=ierr)"
    host = extract_host_code(prepare_step(tmp_path, statement))
    assert host.index(take("a")) < host.index(statement.replace(" ", ""))
    assert release("a") not in host


@pytest.mark.parametrize(
    ("statement", "array"),
    [
        ("x = made()", "x%c"),
        ("x = obj", "x%c"),
        ("obj = x", "obj%c"),
    ],
)
@pytest.mark.parametrize("separate", [False, True])
def test_dummy_target_can_alias_module_object(
    tmp_path, statement, array, separate
):
    routine = dedent(f"""\
        subroutine repl(x)
          type(holder), intent(inout){"" if separate else ", target"} :: x
          {"target :: x" if separate else ""}
          {statement}
        end subroutine""")
    host = extract_host_code(
        prepare_step(
            tmp_path,
            "call repl(obj)",
            array="obj%c",
            routines=MADE + "\n" + routine,
        )
    )
    _, body = host.split("subroutinerepl(x)")
    assert release(array) not in body
    assert body.index(take(array)) < body.index(statement.replace(" ", ""))


@pytest.mark.parametrize("passed", ["l", "r"])
def test_outer_assignment_calls_component_assignment(tmp_path, passed):
    routine = dedent(f"""\
        subroutine add_to(l, r)
          {"class" if passed == "l" else "type"}(holder), intent(inout) :: l
          {"class" if passed == "r" else "type"}(holder), intent(in) :: r
          l%c = l%c + r%c
        end subroutine""")
    host = extract_host_code(
        prepare_step(
            tmp_path,
            "out = other_out",
            array="out%in%c",
            extra="type(outer_t) :: other_out",
            bindings=write_assignment_bindings(passed=passed),
            routines=routine,
        )
    )
    assert release("out%in%c") not in host
    assert host.index(take("out%in%c")) < host.index("out=other_out")
    assert host.index(take("l%c")) < host.index("l%c=l%c+r%c")


@pytest.mark.parametrize("length", ["int(obj%c(1))", "getsize()"])
@pytest.mark.parametrize("prefix", [True, False])
def test_result_length_reads_old_values(tmp_path, length, prefix):
    dtype = f"character(len={length})"
    routines = dedent(f"""\
        {GET_SIZE}
        {dtype if prefix else ""} function chars()
          {"" if prefix else f"{dtype} :: chars"}
          chars = repeat('a', len(chars))
        end function""")
    host = extract_host_code(
        prepare_step(
            tmp_path,
            "obj = holder([real(len_trim(chars()), 8)])",
            array="obj%c",
            routines=routines,
        )
    )
    assert release("obj%c") not in host
    assert host.index(take("obj%c")) < host.index("obj=holder(")


@pytest.mark.parametrize("target", ["obj", "out%in"])
@pytest.mark.parametrize(
    "component", ["real(8), allocatable :: c(:)", "real(8) :: c(10)"]
)
def test_assignment_reads_passed_object(tmp_path, target, component):
    statement = f"{target} = {target}%scaled()"
    bindings = dedent("""\
        contains
        procedure :: scaled""")
    host = extract_host_code(
        prepare_step(
            tmp_path,
            statement,
            array=f"{target}%c",
            component=component,
            bindings=bindings,
            routines=write_scale("class(holder)"),
        )
    )
    assert release(f"{target}%c") not in host
    assert host.index(take(f"{target}%c")) < host.index(
        statement.replace(" ", "")
    )


@pytest.mark.parametrize("rhs", ["other", "ext_other"])
@pytest.mark.parametrize("explicit_call", [False, True])
def test_assignment_of_extended_type(tmp_path, rhs, explicit_call):
    statement = f"call add_to(ext, {rhs})" if explicit_call else f"ext = {rhs}"
    routine = dedent("""\
        subroutine add_to(l, r)
          class(holder), intent(inout) :: l
          class(holder), intent(in) :: r
          l%c = l%c + r%c
        end subroutine""")
    extra = "\n".join(
        (
            EXTENSION,
            "type(extended) :: ext_other",
            write_assignment_interface("add_to"),
        )
    )
    host = extract_host_code(
        prepare_step(
            tmp_path, statement, array="ext%c", extra=extra, routines=routine
        )
    )
    caller, callee = host.split("subroutineadd_to(l,r)")
    assert "resident%" not in caller
    assert callee.index(take("l%c")) < callee.index("l%c=l%c+r%c")


def test_shadowed_inquiry_reads_component(tmp_path):
    routine = dedent("""\
        integer function size(array)
          real(8), intent(in) :: array(:)
          size = int(array(1))
        end function""")
    statement = "obj = holder([real(size(array=obj%c), 8)])"
    host = extract_host_code(
        prepare_step(tmp_path, statement, array="obj%c", routines=routine)
    )
    assert release("obj%c") not in host
    assert host.index(take("obj%c")) < host.index("obj=holder(")


@pytest.mark.parametrize(
    "action", ["deallocate(alias)", "call move_alloc(b, alias)"]
)
@pytest.mark.parametrize(
    ("guard", "access"), [("a(1) > 3", take), ("allocated(a)", release)]
)
def test_guard_uses_array_alias(tmp_path, action, guard, access):
    statement = f"if ({guard}) {action}"
    source = dedent(f"""\
        module data
          real(8), allocatable :: a(:), b(:)
        end module
        module m
          use data, only: a, alias => a, b
          implicit none
        contains
          subroutine step(n)
            integer, intent(in) :: n
            integer :: i
            do i = 1, n
              a(i) = a(i) + 1
            end do
            {statement}
          end subroutine
        end module""")
    _, texts = prepare_sources(tmp_path, {"m.f90": source}, ("m::step",))
    host = extract_host_code(texts["m.f90"].lower())
    assert host.index(access("alias")) < host.index(statement.replace(" ", ""))
    if access == take:
        assert release("alias") not in host
