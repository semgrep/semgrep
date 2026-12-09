#
# Copyright (c) 2026 Semgrep Inc.
#
# This library is free software; you can redistribute it and/or
# modify it under the terms of the GNU Lesser General Public License
# version 2.1 as published by the Free Software Foundation.
#
# This library is distributed in the hope that it will be useful, but
# WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the file
# LICENSE for more details.
#
"""
How the diff-scan reachability check batches unchanged files
(``_batch_by_size`` in ``run_scan``).
"""
from pathlib import Path
from typing import List

import pytest

from semgrep.run_scan import _batch_by_size
from semgrep.types import fake_target_of_path
from semgrep.types import Target


def _file(tmp_path: Path, name: str, size: int) -> Target:
    path = tmp_path / name
    path.write_text("x" * size)
    return fake_target_of_path(path)


def _names(batches: List[List[Target]]) -> List[List[str]]:
    return [[target.fpath.name for target in batch] for batch in batches]


@pytest.mark.quick
def test_smallest_files_come_first_in_batches_of_bounded_size(tmp_path: Path):
    targets = [
        _file(tmp_path, "c.py", 30),
        _file(tmp_path, "a.py", 10),
        _file(tmp_path, "b.py", 20),
        _file(tmp_path, "d.py", 40),
    ]

    assert _names(_batch_by_size(targets, 30)) == [
        ["a.py", "b.py"],
        ["c.py"],
        ["d.py"],
    ]


@pytest.mark.quick
def test_a_file_larger_than_a_batch_gets_one_of_its_own(tmp_path: Path):
    targets = [_file(tmp_path, "small.py", 1), _file(tmp_path, "big.py", 100)]

    assert _names(_batch_by_size(targets, 10)) == [["small.py"], ["big.py"]]


@pytest.mark.quick
def test_files_of_equal_size_are_ordered_by_path(tmp_path: Path):
    targets = [_file(tmp_path, name, 10) for name in ["b.py", "c.py", "a.py"]]

    assert _names(_batch_by_size(targets, 10)) == [["a.py"], ["b.py"], ["c.py"]]


@pytest.mark.quick
def test_a_file_selected_by_several_rules_is_scanned_once(tmp_path: Path):
    target = _file(tmp_path, "a.py", 10)

    assert _names(_batch_by_size([target, target], 100)) == [["a.py"]]


@pytest.mark.quick
def test_no_files_means_no_batches():
    assert _batch_by_size([], 100) == []


@pytest.mark.quick
def test_a_file_that_cannot_be_read_counts_as_empty(tmp_path: Path):
    targets = [
        _file(tmp_path, "a.py", 10),
        fake_target_of_path(tmp_path / "missing.py"),
    ]

    assert _names(_batch_by_size(targets, 100)) == [["missing.py", "a.py"]]
