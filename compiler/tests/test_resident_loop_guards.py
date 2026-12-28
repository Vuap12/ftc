"""
Generated loops keep the one-line IF of the assignment they replace.
"""

from collections.abc import Callable
from textwrap import dedent, indent
from typing import NamedTuple

import pytest

from compiler.resident.array_statements import (
    lower_array_statements,
    lower_section_operations,
)
from compiler.resident.private_arrays import expand_private_arrays

SELECTED = ["work::step"]

# The statement of a test stands outside loops, or in the body of LOOP.
SOURCE = dedent("""\
    module work
    contains
    subroutine step(a, n)
    integer, intent(in) :: n
    real, intent(inout) :: a(n, n)
    real :: line(n)
    integer :: j, k
    {body}
    end subroutine
    end module
    """)
LOOP = """\
do j = 1, n  !$fort private(j, line)
  {statement}
end do"""


def lower_in_no_loop(statement):
    text, _ = lower_array_statements(
        SOURCE.format(body=f"  {statement}"), SELECTED
    )
    return text


def lower_in_loop(statement):
    body = LOOP.format(statement=statement)
    text, _ = lower_section_operations(SOURCE.format(body=body), SELECTED)
    return text


def lower_private(statement):
    body = LOOP.format(statement=statement)
    text, _ = expand_private_arrays(SOURCE.format(body=body), SELECTED)
    return text


class LoweringCase(NamedTuple):
    """A pass that writes loops, and what becomes of an assignment."""

    lower: Callable[[str], str]
    assignment: str
    loops: str

    # The assignment where the pass writes no loops for it.
    kept: str


CASES = [
    pytest.param(
        LoweringCase(
            lower_in_no_loop,
            assignment="a(:, 1) = 0",
            loops="""\
  do fort_arr1_1 = lbound(a,1), ubound(a,1)
    a(fort_arr1_1, 1) = 0
  end do
""",
            kept="a(:, 1) = 0",
        ),
        id="array-statement",
    ),
    pytest.param(
        LoweringCase(
            lower_in_loop,
            assignment="a(1:n, j) = 0",
            loops="""\
  do fort_aop1_1 = 1, n
    a(fort_aop1_1, j) = 0
  end do
""",
            kept="a(1:n, j) = 0",
        ),
        id="section-operation",
    ),
    pytest.param(
        LoweringCase(
            lower_in_loop,
            assignment="a(1:n, j) = sum(a(:, j))",
            loops="""\
  fort_aop1 = 0
  do fort_aop1_1 = lbound(a,1), ubound(a,1)
    fort_aop1 = fort_aop1 + (a(fort_aop1_1, j))
  end do
  do fort_aop2_1 = 1, n
    a(fort_aop2_1, j) = fort_aop1
  end do
""",
            kept="a(1:n, j) = sum(a(:, j))",
        ),
        id="section-with-reduction",
    ),
    pytest.param(
        LoweringCase(
            lower_private,
            assignment="line = 0",
            loops="""\
  do fort_prv1_1 = lbound(line,1), ubound(line,1)
    line(fort_prv1_1, j) = 0
  end do
""",
            kept="line(:, j) = 0",
        ),
        id="private-array",
    ),
]


@pytest.mark.parametrize("case", CASES)
def test_generated_loops_stand_under_condition_of_one_line_if(
    case: LoweringCase,
):
    text = case.lower(case.assignment)
    assert case.loops in text
    assert "then" not in text

    # The condition names j, so the private array pass cannot move it outside
    # the loop.
    text = case.lower(f"if (j>1) {case.assignment}")
    deeper = indent(case.loops, "  ")
    assert f"  if (j > 1) then\n{deeper}  end if\n" in text


@pytest.mark.parametrize("case", CASES)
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
    case: LoweringCase, statement
):
    text = case.lower(statement.format(case.assignment))
    assert f"  {statement.format(case.kept)}\n" in text
