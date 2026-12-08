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
import json
import re
from collections import defaultdict
from contextlib import nullcontext
from dataclasses import dataclass
from pathlib import Path
from typing import Any

import pytest
from click.testing import CliRunner

import semgrep.semgrep_interfaces.semgrep_output_v1 as out
from semgrep.app.project_config import ProjectConfig
from semgrep.cli import cli
from semgrep.core_runner import CoreRunner
from semgrep.engine import EngineType
from semgrep.output_extra import OutputExtra
from semgrep.parsing_data import ParsingData
from semgrep.rule import Rule
from semgrep.rule_match import RuleMatch
from semgrep.rule_match import RuleMatches
from semgrep.state import get_state
from semgrep.subproject import DependencyResolutionConfig
from semgrep.subproject import from_resolved_dependencies
from semgrep.target_manager import TargetManager
from semgrep.target_mode import TargetModeConfig
from semgrep.types import TargetInfoAccumulator


@dataclass
class _HistoricalCiRun:
    results_payload: dict[str, Any]
    complete_payload: dict[str, Any]
    core_calls: list[tuple[bool, list[str]]]
    resolve_subprojects_configs: list[DependencyResolutionConfig]
    metrics_num_rules: int | None
    metrics_rules_hash: str | None


def _default_rules_payload() -> list[dict[str, Any]]:
    monitor = {"dev.semgrep.actions": ["monitor"]}
    return [
        {
            "id": "sast-rule",
            "message": "sast finding",
            "languages": ["python"],
            "severity": "ERROR",
            "pattern": "nonexistent_sast_call()",
            "metadata": monitor,
        },
        {
            "id": "ssc-reachable",
            "message": "reachable vuln",
            "languages": ["python"],
            "severity": "ERROR",
            "pattern": "requests.get(...)",
            "r2c-internal-project-depends-on": {
                "namespace": "pypi",
                "package": "requests",
                "version": "== 2.28.1",
            },
            "metadata": monitor,
        },
        {
            "id": "ssc-unreachable",
            "message": "upgrade-only vuln",
            "languages": ["python"],
            "severity": "WARNING",
            "r2c-internal-project-depends-on": {
                "namespace": "pypi",
                "package": "urllib3",
                "version": "== 1.26.0",
            },
            "metadata": {"sca-kind": "upgrade-only", **monitor},
        },
        {
            "id": "ssc-secrets-tagged",
            "message": "sca rule tagged as secrets",
            "languages": ["python"],
            "severity": "WARNING",
            "r2c-internal-project-depends-on": {
                "namespace": "pypi",
                "package": "flask",
                "version": "== 1.0.0",
            },
            "metadata": {"product": "secrets", "sca-kind": "upgrade-only", **monitor},
        },
        {
            "id": "secrets-rule",
            "message": "hardcoded key",
            "languages": ["generic"],
            "severity": "ERROR",
            "pattern": "sk_test_123",
            "metadata": {"product": "secrets", **monitor},
        },
    ]


def _make_sca_dependency(
    package: str, version: str, line: int
) -> out.ResolvedDependency:
    return out.ResolvedDependency(
        (
            out.FoundDependency(
                package=package,
                version=version,
                ecosystem=out.Ecosystem(out.Pypi()),
                allowed_hashes=defaultdict(list),
                transitivity=out.DependencyKind(out.Direct()),
                resolved_url=None,
                git_ref=None,
                lockfile_path=out.Fpath("Pipfile.lock"),
                line_number=line,
            ),
            None,
        )
    )


def _add_match(
    matches_by_rule: dict[Rule, list[RuleMatch]],
    rules_by_id: dict[str, Rule],
    rule_id: str,
    line: int,
    end_col: int,
) -> None:
    rule = rules_by_id.get(rule_id)
    if rule is None:
        return
    core_match = out.CoreMatch(
        check_id=out.RuleId(rule.id),
        path=out.Fpath("app.py"),
        start=out.Position(line=line, col=1, offset=0),
        end=out.Position(line=line, col=end_col, offset=end_col - 1),
        extra=out.CoreMatchExtra(
            metavars=out.Metavars({}),
            engine_kind=out.EngineOfFinding(out.OSS()),
            is_ignored=False,
        ),
    )
    rm_set = RuleMatches(rule)
    rm_set.add(
        RuleMatch(
            match=core_match,
            message=rule.message,
            severity=rule.severity,
            metadata=rule.metadata,
        )
    )
    matches_by_rule[rule] = list(rm_set)


def _setup_common_scan_mocks(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    mocker: Any,
) -> tuple[list[tuple[bool, list[str]]], list[DependencyResolutionConfig]]:
    monkeypatch.chdir(tmp_path)
    (tmp_path / "app.py").write_text(
        'import requests\nrequests.get("https://example.com")\n'
        'API_KEY = "sk_test_123"\n'
    )
    (tmp_path / "Pipfile").write_text('[packages]\nrequests = "*"\nurllib3 = "*"\n')
    (tmp_path / "Pipfile.lock").write_text("{}\n")

    mocker.patch.object(EngineType, "decide_engine_type", return_value=EngineType.OSS)
    mocker.patch("semgrep.run_scan.get_project_url", return_value=None)
    mocker.patch("semgrep.rpc.RpcSession.start", return_value=nullcontext())
    mocker.patch("semgrep.rpc_call.contributions", return_value=out.Contributions([]))
    mocker.patch(
        "semgrep.rpc_call.get_targets",
        return_value=out.TargetDiscoveryResult(
            target_paths=[
                out.Fppath(fpath=out.Fpath(p), ppath=out.Ppath(f"/{p}"))
                for p in ("app.py", "Pipfile", "Pipfile.lock")
            ],
            errors=[],
            skipped=[],
        ),
    )

    subproject = out.ResolvedSubproject(
        info=out.Subproject(
            root_dir=out.Fpath("."),
            dependency_source=out.DependencySource(
                out.ManifestLockfile(
                    (
                        out.Manifest(
                            out.ManifestKind(out.Pipfile()), out.Fpath("Pipfile")
                        ),
                        out.Lockfile(
                            out.LockfileKind(out.PipfileLock()),
                            out.Fpath("Pipfile.lock"),
                        ),
                    )
                )
            ),
            ecosystem=out.Ecosystem(out.Pypi()),
        ),
        errors=[],
        resolution_method=out.ResolutionMethod(out.LockfileParsing()),
        resolved_dependencies=from_resolved_dependencies(
            [
                _make_sca_dependency("requests", "2.28.1", 10),
                _make_sca_dependency("urllib3", "1.26.0", 20),
            ]
        ),
        ecosystem=out.Ecosystem(out.Pypi()),
    )
    resolve_subprojects_configs: list[DependencyResolutionConfig] = []

    def fake_resolve_subprojects(
        _target_manager: TargetManager,
        _dependency_aware_rules: list[Rule],
        dependency_resolution_config: DependencyResolutionConfig,
        **_kwargs: object,
    ) -> tuple[
        list[out.UnresolvedSubproject],
        dict[out.Ecosystem, list[out.ResolvedSubproject]],
        list[Path],
    ]:
        resolve_subprojects_configs.append(dependency_resolution_config)
        return [], {out.Ecosystem(out.Pypi()): [subproject]}, [Path("Pipfile.lock")]

    mocker.patch(
        "semgrep.run_scan.resolve_subprojects", side_effect=fake_resolve_subprojects
    )

    core_calls: list[tuple[bool, list[str]]] = []

    def fake_invoke_semgrep_core(
        _self: CoreRunner,
        _target_manager: TargetManager,
        rules: list[Rule],
        _dump_command_for_core: bool,
        _time_flag: bool,
        _matching_explanations: bool,
        _engine: EngineType,
        _strict: bool,
        _run_secrets: bool,
        _disable_secrets_validation: bool,
        target_mode_config: TargetModeConfig,
        _all_subprojects: list[out.ResolvedSubproject | out.UnresolvedSubproject],
        _x_parmap: bool,
        **_kwargs: object,
    ) -> tuple[dict[Rule, list[RuleMatch]], list[Any], OutputExtra]:
        core_calls.append(
            (target_mode_config.is_historical_scan, [r.id for r in rules])
        )
        matches_by_rule: dict[Rule, list[RuleMatch]] = {}
        rules_by_id = {r.id: r for r in rules}
        if not target_mode_config.is_historical_scan:
            _add_match(matches_by_rule, rules_by_id, "ssc-reachable", 2, 29)
        _add_match(matches_by_rule, rules_by_id, "secrets-rule", 3, 22)

        output_extra = OutputExtra(
            core=out.CoreOutput(
                version=out.Version("1.0.0"),
                results=[],
                errors=[],
                paths=out.ScannedAndSkipped(scanned=[], skipped=[]),
                engine_requested=out.EngineKind(out.OSS_()),
            ),
            all_targets=TargetInfoAccumulator(),
            parsing_data=ParsingData(),
        )
        return matches_by_rule, [], output_extra

    mocker.patch.object(
        CoreRunner,
        "invoke_semgrep_core",
        autospec=True,
        side_effect=fake_invoke_semgrep_core,
    )
    return core_calls, resolve_subprojects_configs


def _run_historical_ci(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    mocker: Any,
    requests_mock: Any,
    *,
    rules_payload: list[dict[str, Any]] | None = None,
    extra_cli_args: list[str] | None = None,
) -> _HistoricalCiRun:
    core_calls, resolve_subprojects_configs = _setup_common_scan_mocks(
        tmp_path, monkeypatch, mocker
    )
    rules = _default_rules_payload() if rules_payload is None else rules_payload

    semgrep_url = "https://semgrep.dev"
    scan_id = 42
    requests_mock.post(
        f"{semgrep_url}/api/cli/v2/scans",
        json={
            "info": {
                "id": scan_id,
                "enabled_products": ["sca", "secrets"],
                "deployment_id": 1,
                "deployment_name": "test-org",
            }
        },
    )
    requests_mock.get(
        re.compile(r"/api/cli/v2/scans/[^/]+/config"),
        json={
            "status": "success",
            "config": {"rules": {"rules": rules}},
            "engine_params": {"historical_config": {"enabled": True}},
        },
    )
    upload_results_mock = requests_mock.post(
        f"{semgrep_url}/api/agent/scans/{scan_id}/results",
        json={"errors": [], "task_id": "task-1"},
    )
    complete_scan_mock = requests_mock.post(
        f"{semgrep_url}/api/agent/scans/{scan_id}/complete",
        json={"success": True},
    )

    captured_metrics: dict[str, Any] = {"num_rules": None, "rules_hash": None}

    def capture_post_metrics(
        _self: Any, *, user_agent: str, local_scan_id: str
    ) -> None:
        del user_agent, local_scan_id
        payload = get_state().metrics.payload
        captured_metrics["num_rules"] = payload.performance.numRules
        captured_metrics["rules_hash"] = (
            payload.environment.rulesHash.value
            if payload.environment.rulesHash
            else None
        )

    mocker.patch(
        "semgrep.metrics.Metrics._post_metrics",
        autospec=True,
        side_effect=capture_post_metrics,
    )
    mocker.patch("semgrep.commands.ci.is_git_repo_empty", return_value=False)
    mocker.patch("semgrep.commands.ci.is_git_repo_root_approx", return_value=True)
    mocker.patch("semgrep.commands.ci.fix_head_if_github_action")
    mocker.patch(
        "semgrep.commands.ci.ProjectConfig.load_all", return_value=ProjectConfig()
    )

    metadata = mocker.MagicMock(
        merge_base_ref=None,
        commit_datetime="1700000000",
        branch="main",
        repo_display_name="org/repo",
        event_name="push",
        environment="git",
    )
    metadata.to_otel_attrs.return_value = {}
    nullable_fields = (
        "repo_url",
        "branch",
        "commit",
        "commit_title",
        "commit_author_email",
        "commit_author_name",
        "commit_author_username",
        "commit_author_image_url",
        "ci_job_url",
        "pull_request_author_username",
        "pull_request_author_image_url",
        "pull_request_id",
        "pull_request_title",
    )
    metadata.to_project_metadata.return_value = out.ProjectMetadata.from_json(
        {
            **dict.fromkeys(nullable_fields),
            "scan_environment": "git",
            "repository": "org/repo",
            "on": "push",
            "is_full_scan": True,
        }
    )
    mocker.patch(
        "semgrep.commands.ci.generate_meta_from_environment", return_value=metadata
    )

    result = CliRunner().invoke(
        cli,
        [
            "ci",
            "--no-git-ignore",
            "--no-suppress-errors",
            "--metrics",
            "on",
            "--disable-version-check",
            *(extra_cli_args or []),
        ],
        env={"SEMGREP_APP_TOKEN": "fake-token", "SEMGREP_URL": semgrep_url},
    )
    if result.exit_code != 0:
        cause = (
            result.exception
            if result.exception and not isinstance(result.exception, SystemExit)
            else None
        )
        raise RuntimeError(
            f"ci exited with {result.exit_code}: {result.output}"
        ) from cause

    return _HistoricalCiRun(
        results_payload=upload_results_mock.last_request.json(),
        complete_payload=complete_scan_mock.last_request.json(),
        core_calls=core_calls,
        resolve_subprojects_configs=resolve_subprojects_configs,
        metrics_num_rules=captured_metrics["num_rules"],
        metrics_rules_hash=captured_metrics["rules_hash"],
    )


@pytest.fixture
def historical_ci_run(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    mocker: Any,
    requests_mock: Any,
) -> _HistoricalCiRun:
    return _run_historical_ci(tmp_path, monkeypatch, mocker, requests_mock)


@pytest.mark.kinda_slow
@pytest.mark.no_semgrep_cli
def test_ci_historical_secrets_preserves_sca_results_and_metrics(
    historical_ci_run: _HistoricalCiRun,
) -> None:
    assert historical_ci_run.complete_payload["stats"]["findings_by_product"] == {
        "supply-chain": 2,
        "secrets": 2,
    }
    assert historical_ci_run.complete_payload["stats"]["findings"] == 4

    findings = historical_ci_run.results_payload["findings"]
    sca_reachable = [f for f in findings if f["check_id"] == "ssc-reachable"]
    sca_unreachable = [f for f in findings if f["check_id"] == "ssc-unreachable"]
    assert len(sca_reachable) == 1
    assert sca_reachable[0]["sca_info"]["reachable"] is True
    assert len(sca_unreachable) == 1
    assert sca_unreachable[0]["sca_info"]["reachable"] is False

    assert len([c for is_hist, c in historical_ci_run.core_calls if not is_hist]) == 1
    assert [c for is_hist, c in historical_ci_run.core_calls if is_hist] == [
        ["secrets-rule"]
    ]
    assert len(historical_ci_run.resolve_subprojects_configs) == 1
    assert historical_ci_run.results_payload["rule_ids"] == [
        "sast-rule",
        "ssc-reachable",
        "ssc-unreachable",
        "ssc-secrets-tagged",
        "secrets-rule",
    ]
    assert historical_ci_run.metrics_num_rules == 5
    assert historical_ci_run.metrics_rules_hash is not None


@pytest.mark.kinda_slow
@pytest.mark.no_semgrep_cli
def test_ci_historical_secrets_partial_scan_skips_subproject_resolution(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    mocker: Any,
    requests_mock: Any,
) -> None:
    run = _run_historical_ci(
        tmp_path,
        monkeypatch,
        mocker,
        requests_mock,
        extra_cli_args=["--x-partial-scan-rule-id", "ssc-reachable"],
    )
    assert [c for is_hist, c in run.core_calls if is_hist] == [["secrets-rule"]]
    assert len(run.resolve_subprojects_configs) == 1
    assert (
        run.resolve_subprojects_configs[0].restrict_resolution_to_rule_ecosystems
        is True
    )


@pytest.mark.kinda_slow
@pytest.mark.no_semgrep_cli
def test_ci_historical_secrets_skips_historical_pass_when_no_secrets_rules(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    mocker: Any,
    requests_mock: Any,
) -> None:
    non_secrets_rules = [
        rule for rule in _default_rules_payload() if rule["id"] != "secrets-rule"
    ]
    run = _run_historical_ci(
        tmp_path,
        monkeypatch,
        mocker,
        requests_mock,
        rules_payload=non_secrets_rules,
        extra_cli_args=["--x-partial-scan-rule-id", "ssc-reachable"],
    )
    assert [c for is_hist, c in run.core_calls if is_hist] == []
    assert len(run.resolve_subprojects_configs) == 1


@pytest.mark.kinda_slow
@pytest.mark.no_semgrep_cli
@pytest.mark.parametrize(
    ("include_secrets", "expected_core_calls", "expected_result_ids"),
    [
        (True, [(True, ["secrets-rule"])], ["secrets-rule"]),
        (False, [], []),
    ],
)
def test_scan_historical_secrets_filters_rules_and_skips_subprojects(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    mocker: Any,
    include_secrets: bool,
    expected_core_calls: list[tuple[bool, list[str]]],
    expected_result_ids: list[str],
) -> None:
    core_calls, resolve_subprojects_configs = _setup_common_scan_mocks(
        tmp_path, monkeypatch, mocker
    )
    rules = [
        rule
        for rule in _default_rules_payload()
        if include_secrets or rule["id"] != "secrets-rule"
    ]
    config_file = tmp_path / "rules.json"
    config_file.write_text(json.dumps({"rules": rules}))
    output_file = tmp_path / "results.json"

    result = CliRunner().invoke(
        cli,
        [
            "scan",
            "--config",
            str(config_file),
            "--historical-secrets",
            "--no-git-ignore",
            "--metrics",
            "off",
            "--disable-version-check",
            "--json-output",
            str(output_file),
        ],
    )
    assert result.exit_code == 0, result.output
    output = json.loads(output_file.read_text())
    assert core_calls == expected_core_calls
    assert resolve_subprojects_configs == []
    assert [r["check_id"] for r in output["results"]] == expected_result_ids
