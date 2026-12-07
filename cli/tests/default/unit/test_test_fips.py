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
"""semgrep --test must run when OpenSSL rejects BLAKE2 (FIPS)."""
import hashlib
import json
import multiprocessing
import textwrap
from pathlib import Path

import pytest
from tests.conftest import skip_on_windows

from semgrep.engine import EngineType
from semgrep.test import generate_test_results


def _reject_blake2b(*_args, **_kwargs):
    # FIPS OpenSSL raises _hashlib.UnsupportedDigestmodError, a ValueError.
    raise ValueError("[digital envelope routines] unsupported")


def _write_rule_and_test(root: Path) -> tuple[Path, Path, Path]:
    rules = root / "rules"
    tests = root / "tests"
    rules.mkdir()
    tests.mkdir()
    rule = rules / "eq.yaml"
    target = tests / "eq.py"
    fixed = tests / "eq.fixed.py"
    rule.write_text(
        textwrap.dedent(
            """\
            rules:
              - id: eq-true
                languages: [python]
                severity: WARNING
                message: identical comparison
                pattern: $X == $X
                fix: $X != $X
            """
        )
    )
    target.write_text(
        textwrap.dedent(
            """\
            # ruleid: eq-true
            x == x
            """
        )
    )
    fixed.write_text(
        textwrap.dedent(
            """\
            # ruleid: eq-true
            (x != x)
            """
        )
    )
    return rule, target, fixed


@pytest.mark.slow
@skip_on_windows  # the blake2b patch is inherited by Pool workers only with fork
def test_semgrep_test_passes_when_blake2_unavailable(tmp_path, monkeypatch, capsys):
    start_method = multiprocessing.get_start_method(allow_none=True)
    if start_method not in (None, "fork"):
        pytest.skip(f"blake2b patch is inherited only with fork, not {start_method}")

    rule, target, _fixed = _write_rule_and_test(tmp_path)
    monkeypatch.setattr(hashlib, "blake2b", _reject_blake2b)

    with pytest.raises(SystemExit) as exc:
        generate_test_results(
            target=target.parent,
            config=rule.parent,
            strict=True,
            json_output=True,
            engine_type=EngineType.OSS,
        )

    captured = capsys.readouterr()
    assert exc.value.code == 0, captured.out
    payload = json.loads(captured.out)
    assert payload["config_with_errors"] == []
    check = payload["results"][str(rule)]["checks"]["eq-true"]
    assert check["passed"] is True
    assert payload["fixtest_results"][str(target)]["passed"] is True
