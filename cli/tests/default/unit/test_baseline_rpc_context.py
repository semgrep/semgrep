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
"""Baseline RPC requests must read the baseline checkout and release it safely."""
import subprocess
from pathlib import Path

import pytest

import semgrep.run_scan as run_scan
import semgrep.semgrep_interfaces.semgrep_output_v1 as out
from semgrep.engine import EngineType
from semgrep.error import SemgrepError
from semgrep.git import BaselineHandler
from semgrep.rpc import RpcSession
from semgrep.rule import Rule
from semgrep.subproject import DependencyResolutionConfig
from semgrep.target_mode import TargetModeConfig


@pytest.mark.slow
@pytest.mark.parametrize(
    "dirty,subdirectory", [(False, False), (True, False), (False, True)]
)
@pytest.mark.parametrize("fail_scan", [False, True])
def test_baseline_rpc_reads_baseline_and_cleans_up(
    monkeypatch, mocker, tmp_path, dirty, subdirectory, fail_scan
):
    def git(*args):
        return subprocess.check_output(["git", *args], cwd=tmp_path, text=True).strip()

    git("init", "-q")
    git("config", "user.email", "baseline@example.com")
    git("config", "user.name", "Baseline test")
    directory = tmp_path / "project" if subdirectory else tmp_path
    directory.mkdir(exist_ok=True)
    rule_path = directory / "rule.yaml"
    rule_path.write_text(
        "rules:\n- id: baseline\n  pattern: bad()\n  languages: [python]\n"
        "  message: Test.\n  severity: WARNING\n"
    )
    git("add", ".")
    git("commit", "-qm", "Baseline")
    base = git("rev-parse", "HEAD")
    rule_path.write_text("rules: invalid\n")
    git("add", ".")
    git("commit", "-qm", "Head")
    head = git("rev-parse", "HEAD")
    if dirty:
        (tmp_path / "untracked.log").write_text("Keep this file.\n")
    monkeypatch.chdir(directory)
    handler = BaselineHandler(base, is_mergebase=True)
    rule = Rule.from_json(
        {
            "id": "baseline",
            "pattern": "bad()",
            "languages": ["python"],
            "message": "Test.",
            "severity": "WARNING",
        }
    )
    matches = {rule: [mocker.Mock(path=Path("rule.yaml"), from_transient_scan=False)]}
    sessions = []

    def validate(session):
        response = session.call(
            out.FunctionCall(out.CallValidate(out.Fpath("rule.yaml"))),
            out.RetValidate,
        )
        assert response is not None
        return response.value is None

    def scan_baseline(*args, rpc_session, **kwargs):
        sessions.append(rpc_session)
        assert validate(
            rpc_session
        ), "RPC read the invalid HEAD file instead of baseline"
        if fail_scan:
            raise RuntimeError("Injected baseline failure")
        return ({}, [], None, {}, [], 0, [], None)

    mocker.patch.object(run_scan, "run_rules", side_effect=scan_baseline)
    with RpcSession.start() as head_session:
        assert not validate(head_session)

        def run():
            return run_scan.baseline_run(
                baseline_handler=handler,
                baseline_commit=base,
                rule_matches_by_rule=matches,
                all_subprojects=[],
                scanning_root_strings=frozenset([Path(".")]),
                target_mode_config=TargetModeConfig.diff_scan(),
                output_extra=mocker.Mock(),
                include=[],
                exclude={},
                exclude_binary_files=False,
                max_target_bytes=1000000,
                respect_git_ignore=True,
                skip_unknown_extensions=False,
                too_many_entries=0,
                respect_semgrepignore=True,
                semgrepignore_filename=None,
                core_runner=mocker.Mock(),
                output_handler=mocker.Mock(),
                dump_command_for_core=False,
                time_flag=False,
                matching_explanations=False,
                engine_type=EngineType.OSS,
                strict=False,
                run_secrets=False,
                disable_secrets_validation=False,
                write_to_tr_cache=False,
                fips_mode=False,
                x_parmap=False,
                dependency_resolution_config=DependencyResolutionConfig(
                    allow_local_builds=False,
                    ptt_enabled=False,
                    resolve_untargeted_subprojects=False,
                    download_dependency_source_code=False,
                ),
            )

        if fail_scan:
            with pytest.raises(SemgrepError, match="Injected baseline failure"):
                run()
        else:
            run()
        assert len(sessions) == 1
        assert sessions[0] is not head_session
        assert sessions[0].process.poll() is not None
        assert head_session.process.poll() is None
        assert not validate(head_session)
    assert Path.cwd() == directory
    assert rule_path.read_text() == "rules: invalid\n"
    assert git("rev-parse", "HEAD") == head
    assert len(git("worktree", "list", "--porcelain").split("worktree ")) == 2
    if dirty:
        assert (tmp_path / "untracked.log").read_text() == "Keep this file.\n"
