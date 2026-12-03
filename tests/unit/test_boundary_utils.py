#!/usr/bin/env python3
"""Unit tests for boundary_utils."""

import pytest

from tactus.boundary_utils import Boundary


@pytest.mark.parametrize(
    ("args", "expected"),
    [
        # one boundary at the basetime by default
        ({}, {0: "2025-02-09T12:00:00+00:00"}),
        # offsets to the basetime, also past midnight
        (
            {"bd_index_offset_dict": "{1: 'PT6H', 2: 'PT12H', 3: 'P1DT6H'}"},
            {
                1: "2025-02-09T18:00:00+00:00",
                2: "2025-02-10T00:00:00+00:00",
                3: "2025-02-10T18:00:00+00:00",
            },
        ),
    ],
)
def test_boundary_times_from_offsets(default_config, args, expected):
    config = default_config.copy(
        update={
            "general": {"times": {"basetime": "2025-02-09T12:00:00Z"}},
            "boundaries": {"bdmodel": "lam"},
            "task": {"args": args},
        }
    )
    boundary = Boundary(config)
    assert boundary.bd_index_time_dict == expected
    assert boundary.min_index == min(expected)
    assert boundary.max_index == max(expected)
