#!/usr/bin/env python3
"""Unit tests for boundary_utils."""

import pytest

from tactus.boundary_utils import Boundary

START = "2025-02-09T00:00:00Z"


def boundary(default_config, basetime, args, mode="start", control=None, **kwargs):
    control = dict(control or {})
    upd_sst_sic = control.pop("upd_sst_sic", False)
    config = default_config.copy(
        update={
            "general": {
                "times": {"start": START, "basetime": basetime},
                "upd_sst_sic": upd_sst_sic,
            },
            "boundaries": {"bdmodel": "lam", "bdint": "PT6H"},
            "suite_control": {"mode": mode, "do_assimilation": False, **control},
            "task": {"args": args},
        }
    )
    return Boundary(config, **kwargs)


@pytest.mark.parametrize(
    ("args", "expected"),
    [
        # one boundary at the basetime by default
        ({}, {0: "2025-02-09T12:00:00+00:00"}),
        # offsets to the basetime, also past midnight
        (
            {"bd_index_offset_dict": "{1: 'PT6H', 2: 'PT12H', 5: 'P1DT6H'}"},
            {
                1: "2025-02-09T18:00:00+00:00",
                2: "2025-02-10T00:00:00+00:00",
                5: "2025-02-10T18:00:00+00:00",
            },
        ),
    ],
)
def test_boundary_times_from_offsets(default_config, args, expected):
    bd = boundary(default_config, "2025-02-09T12:00:00Z", args, start_only_bd0=False)
    assert bd.bd_index_time_dict == expected
    assert bd.min_index == min(expected)
    assert bd.max_index == max(expected)


LATER = "2025-02-10T00:00:00Z"
SST_DA = {"upd_sst_sic": True, "do_assimilation": True}


@pytest.mark.parametrize(
    ("basetime", "mode", "control", "kwargs", "indices"),
    [
        # the start cycle keeps index 0
        (START, "start", None, {}, [0, 1, 2]),
        # a later cycle (e.g. the next date of a YMD repeat) skips it
        (LATER, "start", None, {}, [1, 2]),
        # ... but not with mode cold_start
        (LATER, "cold_start", None, {}, [0, 1, 2]),
        # ... nor when the assimilation uses it with the SST/SIC interpolation
        (LATER, "start", SST_DA, {}, [0, 1, 2]),
        (LATER, "start", {"upd_sst_sic": True}, {}, [1, 2]),
        # ... nor for the SST/SIC interpolation itself
        (LATER, "start", None, {"start_only_bd0": False}, [0, 1, 2]),
    ],
)
def test_start_only_bd0(default_config, basetime, mode, control, kwargs, indices):
    args = {"bd_index_offset_dict": "{0: 'P0D', 1: 'PT6H', 2: 'PT12H'}"}
    bd = boundary(default_config, basetime, args, mode=mode, control=control, **kwargs)
    assert list(bd.bd_index_time_dict) == indices


def test_no_boundary_left(default_config):
    args = {"bd_index_offset_dict": "{0: 'P0D'}"}
    bd = boundary(default_config, LATER, args)
    assert bd.bd_index_time_dict == {}
    assert bd.min_index is None
    assert bd.max_index is None
