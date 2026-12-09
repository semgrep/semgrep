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
Which errors from the diff-scan reachability check of unchanged code mean a
file was not fully checked (``_files_not_fully_checked`` in ``run_scan``).
"""
from typing import Optional

import pytest

import semgrep.semgrep_interfaces.semgrep_output_v1 as out
from semgrep.error import SemgrepCoreError
from semgrep.error import SemgrepError
from semgrep.run_scan import _files_not_fully_checked


def _core_error(
    error_type: out.ErrorType, path: Optional[str] = "caller.py"
) -> SemgrepCoreError:
    location = (
        None
        if path is None
        else out.Location(
            path=out.Fpath(path),
            start=out.Position(line=1, col=1, offset=0),
            end=out.Position(line=1, col=1, offset=0),
        )
    )
    return SemgrepCoreError(
        code=2,
        level=out.ErrorSeverity(out.Error_()),
        spans=None,
        core=out.CoreError(
            error_type=error_type,
            severity=out.ErrorSeverity(out.Error_()),
            location=location,
            message="test",
            details=None,
            rule_id=out.RuleId("vulnerable-requests-get"),
        ),
    )


@pytest.mark.quick
def test_files_the_scan_gave_up_on_are_not_fully_checked():
    errors = [
        _core_error(out.ErrorType(out.Timeout()), "a.py"),
        # Two rules timing out on one file count once.
        _core_error(out.ErrorType(out.Timeout()), "a.py"),
        _core_error(out.ErrorType(out.OutOfMemory()), "b.py"),
        _core_error(out.ErrorType(out.FixpointTimeout()), "c.py"),
    ]

    assert _files_not_fully_checked(errors) == {"a.py", "b.py", "c.py"}


@pytest.mark.quick
def test_parse_and_other_errors_do_not_count():
    # Parse errors in unchanged files are for full scans to report.
    errors = [
        _core_error(out.ErrorType(out.ParseError()), "a.py"),
        _core_error(out.ErrorType(out.Timeout()), None),
        SemgrepError("not from semgrep-core"),
    ]

    assert _files_not_fully_checked(errors) == set()
