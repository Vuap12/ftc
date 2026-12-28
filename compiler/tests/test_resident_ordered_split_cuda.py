"""
Nests that accumulate elements they also write, split in two: the device's
values are the native program's.
"""

import pytest

from compiler.tests.resident_application_support import (
    build_programs,
    check_queue_modes,
)
from compiler.tests.source_paths import RESIDENT

pytestmark = pytest.mark.cuda

SWEEPS = RESIDENT / "ordered_split/sweeps.f90"
MAIN = RESIDENT / "ordered_split/main.f90"


def test_split_sweeps_give_native_values(tmp_path, resident_builder):
    prepared, binaries = build_programs(
        tmp_path, resident_builder, (SWEEPS,), {"main": MAIN}, ("sweeps::*",)
    )
    assert not prepared["selection"]["rejected"]
    assert [
        record["routine"]
        for record in prepared["reductions"]
        if record.get("split") == ["s"]
    ] == [
        "sweeps::read_first",
        "sweeps::write_first",
        "sweeps::mask_with_if",
        "sweeps::mask_with_merge",
        "sweeps::sweep_twice",
        "sweeps::sweep_twice",
    ]

    # Each of the six calls on three elements launches one kernel to accumulate
    # and one to update, and the two sweeps launch twice as many.
    # An empty array launches none.
    # Each of the two calls on the long array accumulates in two kernels.
    output = check_queue_modes(
        binaries, "main", tmp_path, launches=6 * 2 + 4 + 2 * 3
    )
    first = output.splitlines()[0].split()
    assert [float(value) for value in first[2:]] == [4, -3, 2, 3]
