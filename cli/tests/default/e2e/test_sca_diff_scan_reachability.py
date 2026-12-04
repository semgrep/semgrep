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
A diff scan must judge the reachability of a dependency introduced by the diff
against all the code of its subproject, not just the changed files: a call in
an unchanged file still makes it reachable.
"""
import json
import os
import subprocess
import tempfile
from pathlib import Path
from typing import List
from typing import Optional
from typing import Set
from typing import Tuple

import pytest
from pytest_mock import MockerFixture
from tests.conftest import skip_on_windows
from tests.semgrep_runner import SEMGREP_BASE_SCAN_COMMAND
from tests.semgrep_runner import SemgrepRunner

from semgrep.cli import cli
from semgrep.core_runner import CoreRunner

# The OCaml CLI (osemgrep) does not support supply chain rules yet.
pytestmark = [pytest.mark.kinda_slow, pytest.mark.osemfail]

RULE = """\
rules:
- id: vulnerable-requests-get
  message: requests.get is vulnerable
  languages: [python]
  severity: ERROR
  metadata:
    sca-kind: reachable
  r2c-internal-project-depends-on:
    namespace: pypi
    package: requests
    version: "< 2.32.0"
  pattern: requests.get(...)
"""

CALLER = "import requests\n\nrequests.get('https://example.com')\n"

# A second rule, on a dependency that the diffs below leave unchanged.
IDNA_RULE = """\
- id: vulnerable-idna-decode
  message: idna.decode is vulnerable
  languages: [python]
  severity: ERROR
  metadata:
    sca-kind: reachable
  r2c-internal-project-depends-on:
    namespace: pypi
    package: idna
    version: "< 4.0"
  pattern: idna.decode(...)
"""

IDNA_CALLER = CALLER + "\nimport idna\n\nidna.decode('example')\n"


def _commit(message: str) -> str:
    subprocess.run(["git", "add", "."], check=True, capture_output=True)
    subprocess.run(
        ["git", "commit", "--allow-empty", "-m", message],
        check=True,
        capture_output=True,
    )
    return subprocess.check_output(
        ["git", "rev-parse", "HEAD"], encoding="utf-8"
    ).strip()


def _scan(
    rule_path: Path, base_commit: Optional[str] = None
) -> Tuple[List[Tuple[str, bool]], Set[str]]:
    """The (path, reachable) of each finding, and the code files scanned."""
    output = _scan_json(rule_path, base_commit)
    findings = sorted(
        (result["path"], result["extra"]["sca_info"]["reachable"])
        for result in output["results"]
    )
    scanned = set(output["paths"]["scanned"])
    return findings, scanned


def _scan_json(rule_path: Path, base_commit: Optional[str] = None) -> dict:
    settings_file = tempfile.NamedTemporaryFile().name
    Path(settings_file).write_text("has_shown_metrics_notification: true\n")
    env = {
        "LANG": "en_US.UTF-8",
        "PATH": os.environ.get("PATH", ""),
        "SEMGREP_SETTINGS_FILE": settings_file,
    }
    cmd = SEMGREP_BASE_SCAN_COMMAND + [
        "--disable-version-check",
        "--metrics",
        "off",
        "--config",
        str(rule_path),
        "--json",
    ]
    if base_commit:
        cmd += ["--baseline-commit", base_commit]
    output: dict = json.loads(
        subprocess.run(
            cmd, env=env, check=True, capture_output=True, encoding="utf-8"
        ).stdout
    )
    return output


def _diff_scan(
    git_tmp_path: Path,
    tmp_path_factory: pytest.TempPathFactory,
    base_requirements: Optional[str],
    head_requirements: str,
    rules: str = RULE,
    caller: str = CALLER,
) -> Tuple[List[Tuple[str, bool]], Set[str]]:
    """
    Commit caller.py and BASE_REQUIREMENTS (no requirements.txt when None),
    then a change to requirements.txt only, and diff scan it.
    """
    rule = tmp_path_factory.mktemp("rules") / "rule.yaml"
    rule.write_text(rules)
    (git_tmp_path / "caller.py").write_text(caller)
    if base_requirements is not None:
        (git_tmp_path / "requirements.txt").write_text(base_requirements)
    base_commit = _commit("base")
    (git_tmp_path / "requirements.txt").write_text(head_requirements)
    _commit("change requirements.txt")
    return _scan(rule, base_commit)


@skip_on_windows
@pytest.mark.parametrize(
    "base_requirements",
    ["", None],
    ids=["dependency-added", "lockfile-added"],
)
def test_dependency_added_in_diff_is_reachable_from_unchanged_code(
    git_tmp_path: Path,
    tmp_path_factory: pytest.TempPathFactory,
    base_requirements: Optional[str],
):
    # The diff changes only the lockfile; the call is in an unchanged file.
    diff, _ = _diff_scan(
        git_tmp_path, tmp_path_factory, base_requirements, "requests==2.31.0\n"
    )

    assert diff == [("caller.py", True)]


@skip_on_windows
def test_bump_between_vulnerable_versions_reports_nothing_new(
    git_tmp_path: Path, tmp_path_factory: pytest.TempPathFactory
):
    # The reachable finding already exists at base. Without scanning the
    # unchanged caller, the lockfile line change would surface it as a new,
    # unreachable finding.
    diff, scanned = _diff_scan(
        git_tmp_path, tmp_path_factory, "requests==2.30.0\n", "requests==2.31.0\n"
    )

    assert diff == []
    assert "caller.py" in scanned


@skip_on_windows
def test_rule_with_unchanged_dependency_is_judged_alike_at_head_and_base(
    git_tmp_path: Path, tmp_path_factory: pytest.TempPathFactory
):
    # Only the requests rule rescans caller.py at head. The baseline scan
    # rescans it too, and must not let the idna rule see it there, or the
    # idna lockfile finding at head would have no counterpart at base and be
    # reported as new and unreachable.
    diff, scanned = _diff_scan(
        git_tmp_path,
        tmp_path_factory,
        "requests==2.30.0\nidna==3.6\n",
        "requests==2.31.0\nidna==3.6\n",
        rules=RULE + IDNA_RULE,
        caller=IDNA_CALLER,
    )

    assert diff == []
    assert "caller.py" in scanned


@skip_on_windows
@pytest.mark.parametrize(
    "base_requirements,head_requirements",
    [
        ("requests==2.31.0\n", "requests==2.32.0\n"),
        ("requests==2.31.0\nidna==3.6\n", "requests==2.31.0\nidna==3.7\n"),
    ],
    ids=["upgrade-to-fixed", "unrelated-bump"],
)
def test_unchanged_vulnerable_dependency_skips_unchanged_code(
    git_tmp_path: Path,
    tmp_path_factory: pytest.TempPathFactory,
    base_requirements: str,
    head_requirements: str,
):
    diff, scanned = _diff_scan(
        git_tmp_path, tmp_path_factory, base_requirements, head_requirements
    )

    assert diff == []
    assert "caller.py" not in scanned


@skip_on_windows
def test_errors_in_unchanged_code_are_not_reported(
    git_tmp_path: Path, tmp_path_factory: pytest.TempPathFactory
):
    # A parse error in a file the diff did not change is for full scans to
    # report; the diff scan still checks the file it can parse.
    rule = tmp_path_factory.mktemp("rules") / "rule.yaml"
    rule.write_text(RULE)
    (git_tmp_path / "broken.py").write_text(CALLER + "def (:\n")
    (git_tmp_path / "requirements.txt").write_text("")
    base_commit = _commit("base")
    (git_tmp_path / "requirements.txt").write_text("requests==2.31.0\n")
    _commit("add requests")

    diff = _scan_json(rule, base_commit)
    full = _scan_json(rule)

    assert [
        (r["path"], r["extra"]["sca_info"]["reachable"]) for r in diff["results"]
    ] == [("broken.py", True)]
    assert diff["errors"] == []
    assert [e["path"] for e in full["errors"]] == ["broken.py"]


@skip_on_windows
@pytest.mark.parametrize("failing_step", ["select", "scan"])
def test_failure_in_unchanged_code_check_falls_back_to_changed_files(
    git_tmp_path: Path,
    tmp_path_factory: pytest.TempPathFactory,
    mocker: MockerFixture,
    failing_step: str,
):
    # The scan must not fail, and must judge reachability as diff scans did
    # before the check of unchanged code, at head and at base alike.
    if failing_step == "select":
        mocker.patch(
            "semgrep.run_scan.compute_sca_reachability_targets",
            side_effect=RuntimeError("injected"),
        )
    else:
        invoke_semgrep_core = CoreRunner.invoke_semgrep_core

        def fail_on_unchanged_code(self, target_manager, *args, **kwargs):
            if target_manager.sca_reachability_only:
                raise RuntimeError("injected")
            return invoke_semgrep_core(self, target_manager, *args, **kwargs)

        mocker.patch.object(CoreRunner, "invoke_semgrep_core", fail_on_unchanged_code)
    rule = tmp_path_factory.mktemp("rules") / "rule.yaml"
    rule.write_text(RULE + IDNA_RULE)
    (git_tmp_path / "caller.py").write_text(IDNA_CALLER)
    (git_tmp_path / "requirements.txt").write_text("requests==2.30.0\nidna==3.6\n")
    base_commit = _commit("base")
    (git_tmp_path / "requirements.txt").write_text("requests==2.31.0\nidna==3.6\n")
    _commit("bump requests")
    settings_file = tmp_path_factory.mktemp("settings") / "settings.yml"
    settings_file.write_text("has_shown_metrics_notification: true\n")

    # Forking would lose the mocks.
    result = SemgrepRunner(
        env={"SEMGREP_SETTINGS_FILE": str(settings_file)}, use_click_runner=True
    ).invoke(
        cli,
        subcommand="scan",
        args=[
            "--disable-version-check",
            "--metrics=off",
            f"--config={rule}",
            "--json",
            f"--baseline-commit={base_commit}",
        ],
    )

    # The Click runner may mix the logs into stdout.
    logs, _, json_output = result.stdout.rpartition("\n{")
    assert result.exit_code == 0, result.stdout + result.stderr
    assert "Could not check supply chain reachability" in logs + result.stderr
    findings = sorted(
        (
            r["path"],
            r["check_id"].rsplit(".", 1)[-1],
            r["extra"]["sca_info"]["reachable"],
        )
        for r in json.loads("{" + json_output)["results"]
    )
    # The lockfile line of requests changed, so its finding is new.
    assert findings == [("requirements.txt", "vulnerable-requests-get", False)]


@skip_on_windows
def test_full_scan_reports_the_call(
    git_tmp_path: Path, tmp_path_factory: pytest.TempPathFactory
):
    rule = tmp_path_factory.mktemp("rules") / "rule.yaml"
    rule.write_text(RULE)
    (git_tmp_path / "requirements.txt").write_text("requests==2.31.0\n")
    (git_tmp_path / "caller.py").write_text(CALLER)
    _commit("base")

    full, _ = _scan(rule)

    assert full == [("caller.py", True)]


@skip_on_windows
def test_unchanged_nested_subproject_code_is_not_attributed_to_changed_one(
    git_tmp_path: Path, tmp_path_factory: pytest.TempPathFactory
):
    rule = tmp_path_factory.mktemp("rules") / "rule.yaml"
    rule.write_text(RULE)
    (git_tmp_path / "requirements.txt").write_text("")
    # A nested subproject, unchanged by the diff, with a safe requests.
    nested = git_tmp_path / "nested"
    nested.mkdir()
    (nested / "requirements.txt").write_text("requests==2.32.0\n")
    (nested / "caller.py").write_text(CALLER)
    base_commit = _commit("base")

    (git_tmp_path / "requirements.txt").write_text("requests==2.31.0\n")
    _commit("add a vulnerable requests at the root")

    full, _ = _scan(rule)
    diff, _ = _scan(rule, base_commit)

    # Nothing at the root calls requests.get, so it is genuinely unreachable.
    assert full == [("requirements.txt", False)]
    assert diff == full
