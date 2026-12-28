"""
What nests do with an array is asked of the names that are the array, and not
of a component or an argument keyword of the same name.
"""

from textwrap import dedent

import pytest
from fparser.two.utils import walk

from compiler.frontend.source_effects import SourceEffects
from compiler.scopes.resident_parts import find_fixed_sections
from compiler.scopes.resident_syntax import DO_CONSTRUCT
from compiler.scopes.resident_values import find_arrays_under_conditions

# Statements that name something else like the array `t`.
OTHERS = [
    pytest.param("u(i) = u(i) + b%t(i)", id="component"),
    pytest.param("u(i) = u(i) + twice(t=u(i))", id="keyword"),
]


def read_nest(tmp_path, statements):
    """Read a routine whose one nest holds `statements`."""
    source = tmp_path / "work.f90"
    source.write_text(
        dedent("""\
            module work
            type box
              real(8) :: t(4)
            end type
            real(8), allocatable :: t(:,:)
            contains
            pure real(8) function twice(t)
            real(8), intent(in) :: t
            twice = 2 * t
            end function
            subroutine step(u, b, s, warm)
            real(8), intent(inout) :: u(:)
            type(box), intent(in) :: b
            integer, intent(in) :: s
            logical, intent(in) :: warm
            integer :: i
            do i = 1, 4
            """)
        + "\n".join(statements)
        + dedent("""\

            end do
            end subroutine
            end module
            """)
    )
    analysis = SourceEffects([source])
    routine = analysis.routines["work::step"]
    (nest,) = (
        node
        for node in walk(routine.execution)
        if type(node).__name__ == DO_CONSTRUCT
    )
    return analysis, routine, [nest]


@pytest.mark.parametrize("other", OTHERS)
def test_array_stays_under_condition_beside_other_use_of_its_name(
    tmp_path, other
):
    guarded = "if (warm) u(i) = t(i, s)"
    nest = read_nest(tmp_path, [guarded, other])
    assert find_arrays_under_conditions(*nest) == {"work::t"}

    # The array itself outside the condition is another matter.
    nest = read_nest(tmp_path, [guarded, "u(i) = u(i) + t(i, s)"])
    assert find_arrays_under_conditions(*nest) == set()


@pytest.mark.parametrize("other", OTHERS)
def test_part_of_array_stays_fixed_beside_other_use_of_its_name(
    tmp_path, other
):
    element = "u(i) = t(i, s)"
    sections = find_fixed_sections(
        *read_nest(tmp_path, [element, other]), {"work::t"}
    )
    assert {
        array: [str(reference) for reference in references]
        for array, references in sections.items()
    } == {"work::t": ["t(i, s)"]}

    # An element of another part of the array leaves no one part.
    nest = read_nest(tmp_path, [element, "u(i) = u(i) + t(i, 1)"])
    assert find_fixed_sections(*nest, {"work::t"}) == {}
