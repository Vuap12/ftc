"""
Generated loops keep the one-line IF of the assignment they replace.
"""

from textwrap import dedent

import pytest

from compiler.resident.array_statements import (
    lower_array_statements,
    lower_section_operations,
)
from compiler.resident.private_arrays import expand_private_arrays

SELECTED = ["work::step"]


def write_source(body):
    """Write a routine with `body` as its statements."""
    return (
        dedent("""\
            module work
            contains
            subroutine step(a, n)
            integer, intent(in) :: n
            real, intent(inout) :: a(n, n)
            real :: line(n)
            integer :: j, k
            """)
        + body
        + dedent("""\
            end subroutine
            end module
            """)
    )


def lower_in_no_loop(statement):
    """Lower `statement` outside loops, as an array statement."""
    text, _records = lower_array_statements(
        write_source(f"  {statement}\n"), SELECTED
    )
    return text


def lower_in_loop(statement):
    """Lower `statement` in a loop, as a section operation."""
    text, _records = lower_section_operations(
        write_source(f"do j = 1, n\n  {statement}\nend do\n"), SELECTED
    )
    return text


def lower_private(statement):
    """Lower `statement` in a loop that makes `line` private."""
    text, _records = expand_private_arrays(
        write_source(
            f"do j = 1, n  !$fort private(j, line)\n  {statement}\nend do\n"
        ),
        SELECTED,
    )
    return text


PATHS = [
    pytest.param(
        lower_in_no_loop,
        "a(:, 1) = 0",
        """\
  do fort_arr1_1 = lbound(a,1), ubound(a,1)
    a(fort_arr1_1, 1) = 0
  end do
""",
        id="array-statement",
    ),
    pytest.param(
        lower_in_loop,
        "a(1:n, j) = 0",
        """\
  do fort_aop1_1 = 1, n
    a(fort_aop1_1, j) = 0
  end do
""",
        id="section-operation",
    ),
    pytest.param(
        lower_private,
        "line = 0",
        """\
  do fort_prv1_1 = lbound(line,1), ubound(line,1)
    line(fort_prv1_1, j) = 0
  end do
""",
        id="private-array",
    ),
]


@pytest.mark.parametrize(("lower", "assignment", "loops"), PATHS)
def test_generated_loops_stand_under_condition_of_one_line_if(
    lower, assignment, loops
):
    text = lower(assignment)
    assert loops in text
    assert "then" not in text

    # The condition names j, so the private array pass cannot move it outside
    # the loop.
    deeper = "".join(f"  {line}\n" for line in loops.splitlines())
    guarded = f"  if (j > 1) then\n{deeper}  end if\n"
    assert guarded in lower(f"if (j>1) {assignment}")


@pytest.mark.parametrize(("lower", "assignment", "loops"), PATHS)
@pytest.mark.parametrize(
    "statement",
    [
        "10 {}",
        "10 if (j > 1) {}",
        "{}; k = 1",
        "if (j > 1) {}; k = 1",
    ],
)
def test_labelled_statement_and_one_sharing_line_become_no_loops(
    lower, assignment, loops, statement
):
    kept = statement.format(assignment)
    if lower is lower_private:
        kept = kept.replace("line", "line(:, j)")
    assert f"  {kept}\n" in lower(statement.format(assignment))
