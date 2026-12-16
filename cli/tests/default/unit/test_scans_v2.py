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
import base64
import json
import uuid
from http.client import HTTPConnection

import pytest
import requests

import semgrep.semgrep_interfaces.semgrep_output_v1 as out
from semgrep import __VERSION__
from semgrep.app.scan_config import _ConfigPollTimeout
from semgrep.app.scan_config import _poll_for_config_v2
from semgrep.app.scan_config import fetch_scan_config
from semgrep.app.scan_config import ScanConfigResponse
from semgrep.app.scans import ScanHandler
from semgrep.env import Env


SEMGREP_URL = "https://semgrep.dev"
SCAN_REQUEST_ID = "12345678-1234-5678-1234-567812345678"

CREATE_SCAN_RESPONSE = {
    "info": {
        "id": 42,
        "enabled_products": [],
        "deployment_id": 1,
        "deployment_name": "test-org",
    }
}

SUCCESS_CONFIG_RESPONSE = {
    "status": "success",
    "config": {"rules": []},
    "engine_params": {},
}

PENDING_CONFIG_RESPONSE = {"status": "pending"}

FAILURE_CONFIG_RESPONSE = {"status": "failure"}


def _make_response(mocker, json_data, status_code=200):
    response = mocker.MagicMock()
    response.status_code = status_code
    response.json.return_value = json_data
    return response


@pytest.fixture
def mock_state(mocker):
    state = mocker.MagicMock()
    state.local_scan_id = uuid.UUID(SCAN_REQUEST_ID)
    state.env.semgrep_url = SEMGREP_URL
    state.env.sms_scan_id = None
    state.env.job_context = None
    state.env.upload_findings_timeout = 30
    state.env.v2_poll_timeout_seconds = 45
    state.env.v2_post_max_attempts = 3
    state.env.v2_overall_timeout_minutes = 3
    mocker.patch("semgrep.app.scans.get_state", return_value=state)
    mocker.patch("semgrep.app.scan_config.get_state", return_value=state)
    return state


@pytest.fixture
def mock_sleep(mocker):
    return mocker.patch("semgrep.app.scan_config.sleep")


@pytest.fixture
def handler(mock_state):
    return ScanHandler(enable_transitive_reachability=None)


@pytest.fixture
def mock_args(mocker):
    project_metadata = mocker.MagicMock()
    project_metadata.to_json.return_value = {}
    project_config = mocker.MagicMock()
    project_config.to_CiConfigFromRepo.return_value = None
    return project_metadata, project_config


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
def test_fetch_scan_config_success_immediate(
    mocker, mock_state, mock_sleep, handler, mock_args
):
    """Returns config immediately when ready on the first poll."""
    project_metadata, project_config = mock_args
    mock_state.app_session.post.return_value = _make_response(
        mocker, CREATE_SCAN_RESPONSE
    )
    mock_state.app_session.get.return_value = _make_response(
        mocker, SUCCESS_CONFIG_RESPONSE
    )

    result = fetch_scan_config(
        out.CreateScanRequestV2(
            scan_metadata=handler.scan_metadata,
            project_metadata=project_metadata,
            project_config=project_config.to_CiConfigFromRepo(),
        )
    )

    assert isinstance(result, ScanConfigResponse)
    assert result.info.id == 42
    assert mock_state.app_session.post.call_args.kwargs["headers"] == {}
    assert mock_state.app_session.get.call_count == 1
    mock_sleep.assert_not_called()


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
def test_fetch_scan_config_success_after_pending(
    mocker, mock_state, mock_sleep, handler, mock_args
):
    """Polls through Pending responses before returning config on Success."""
    project_metadata, project_config = mock_args
    mock_state.app_session.post.return_value = _make_response(
        mocker, CREATE_SCAN_RESPONSE
    )
    mock_state.app_session.get.side_effect = [
        _make_response(mocker, PENDING_CONFIG_RESPONSE),
        _make_response(mocker, PENDING_CONFIG_RESPONSE),
        _make_response(mocker, SUCCESS_CONFIG_RESPONSE),
    ]

    result = fetch_scan_config(
        out.CreateScanRequestV2(
            scan_metadata=handler.scan_metadata,
            project_metadata=project_metadata,
            project_config=project_config.to_CiConfigFromRepo(),
        )
    )

    assert isinstance(result, ScanConfigResponse)
    assert mock_state.app_session.get.call_count == 3
    assert mock_sleep.call_count == 2


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
def test_fetch_scan_config_config_failure(
    mocker, mock_state, mock_sleep, handler, mock_args
):
    """Raises immediately when the server signals config generation failed."""
    project_metadata, project_config = mock_args
    mock_state.app_session.post.return_value = _make_response(
        mocker, CREATE_SCAN_RESPONSE
    )
    mock_state.app_session.get.return_value = _make_response(
        mocker, FAILURE_CONFIG_RESPONSE
    )

    with pytest.raises(Exception, match="Config generation failed"):
        fetch_scan_config(
            out.CreateScanRequestV2(
                scan_metadata=handler.scan_metadata,
                project_metadata=project_metadata,
                project_config=project_config.to_CiConfigFromRepo(),
            )
        )

    assert mock_state.app_session.get.call_count == 1
    mock_sleep.assert_not_called()


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
def test_start_scan_uses_v2(mocker, mock_state, mock_sleep, mock_args, capsys):
    """start_scan always uses the v2 endpoint."""
    project_metadata, project_config = mock_args
    handler = ScanHandler(enable_transitive_reachability=None)
    mock_state.app_session.post.return_value = _make_response(
        mocker, CREATE_SCAN_RESPONSE
    )
    mock_state.app_session.get.return_value = _make_response(
        mocker, SUCCESS_CONFIG_RESPONSE
    )

    handler.start_scan(project_metadata, project_config)

    assert capsys.readouterr() == ("", "")
    post_url = mock_state.app_session.post.call_args[0][0]
    assert post_url == f"{SEMGREP_URL}/api/cli/v2/scans"
    assert mock_state.app_session.get.call_count == 1
    get_url = mock_state.app_session.get.call_args[0][0]
    assert "/api/cli/v2/scans/" in get_url
    assert get_url.endswith("/config")


def _with_notice(notice):
    return {"info": {**CREATE_SCAN_RESPONSE["info"], "version_notice": notice}}


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
@pytest.mark.parametrize("remaining", [2, 1])
def test_warning_before_first_poll_only(
    mocker, mock_state, handler, mock_args, capsys, remaining
):
    notice = {
        "status": "warning",
        "minors_until_deprecation": remaining,
        "upgrade_version": "1.200.3",
    }
    mock_state.app_session.post.return_value = _make_response(
        mocker, _with_notice(notice)
    )
    attempts = []

    def poll(request_id, info, timeout):
        attempts.append(capsys.readouterr())
        if len(attempts) == 1:
            raise _ConfigPollTimeout("timed out")
        return out.ScanResponse.from_json(
            {"info": info.to_json(), **SUCCESS_CONFIG_RESPONSE}
        )

    mocker.patch("semgrep.app.scan_config._poll_for_config_v2", side_effect=poll)
    handler.start_scan(*mock_args)

    assert mock_state.app_session.post.call_count == len(attempts) == 2
    first, second = attempts
    assert first.out == second.out == ""
    assert f"WARNING: Support for Semgrep CLI {__VERSION__}" in first.err
    assert f"in {remaining} minor release{'s' if remaining != 1 else ''}." in first.err
    assert first.err.count("semgrep/semgrep:1.200.3") == 1
    assert first.err.count("python -m pip install semgrep==1.200.3") == 1
    assert "Support for Semgrep" not in second.err


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
@pytest.mark.parametrize("target", [None, "latest", "1.2.3\nextra", "1.2.3rc1"])
def test_version_notice_without_verified_pin(
    mocker, mock_state, handler, mock_args, capsys, target
):
    notice = {
        "status": "deprecated",
        "minors_until_deprecation": None,
        "upgrade_version": target,
    }
    mock_state.app_session.post.return_value = _make_response(
        mocker, _with_notice(notice)
    )
    mock_state.app_session.get.return_value = _make_response(
        mocker, SUCCESS_CONFIG_RESPONSE
    )
    handler.start_scan(*mock_args)
    stderr = capsys.readouterr().err
    assert f"ERROR: Semgrep CLI {__VERSION__} is deprecated" in stderr
    assert "https://docs.semgrep.dev/update" in stderr
    assert "semgrep==" not in stderr
    assert "semgrep/semgrep:" not in stderr


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
def test_broken_stderr_does_not_prevent_config_poll(
    mocker, mock_state, handler, mock_args
):
    mock_state.app_session.post.return_value = _make_response(
        mocker, _with_notice({"status": "deprecated"})
    )
    mock_state.app_session.get.return_value = _make_response(
        mocker, SUCCESS_CONFIG_RESPONSE
    )
    mocker.patch("semgrep.app.scan_config.click.echo", side_effect=BrokenPipeError)
    handler.start_scan(*mock_args)
    assert handler.scan_id == 42
    assert mock_state.app_session.get.call_count == 1


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
@pytest.mark.parametrize(
    "notice",
    [
        None,
        [],
        {},
        {"status": "future"},
        {"status": "warning"},
        {"status": "warning", "minors_until_deprecation": True},
        {"status": "warning", "minors_until_deprecation": -1},
        {"status": "warning", "minors_until_deprecation": "2"},
        {"status": "deprecated", "upgrade_version": []},
    ],
)
def test_invalid_notice_does_not_relax_scan_validation(
    mocker, mock_state, handler, mock_args, capsys, notice
):
    response = _with_notice(notice)
    mock_state.app_session.post.return_value = _make_response(mocker, response)
    mock_state.app_session.get.return_value = _make_response(
        mocker, SUCCESS_CONFIG_RESPONSE
    )
    handler.start_scan(*mock_args)
    assert handler.scan_id == 42
    assert capsys.readouterr().err == ""

    del response["info"]["deployment_id"]
    with pytest.raises(ValueError, match="deployment_id"):
        handler.start_scan(*mock_args)
    assert mock_state.app_session.get.call_count == 1


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
@pytest.mark.parametrize("notice", [{"status": "deprecated"}, {"status": "future"}])
def test_saved_config_does_not_replay_version_notice(
    mock_state, handler, mock_args, capsys, tmp_path, notice
):
    saved = tmp_path / "saved.json"
    saved.write_text(json.dumps({**_with_notice(notice), **SUCCESS_CONFIG_RESPONSE}))
    handler.load_saved_scan_config_path = saved
    handler.start_scan(*mock_args)
    assert handler.scan_id == 42
    mock_state.app_session.post.assert_not_called()
    assert capsys.readouterr() == ("", "")


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
@pytest.mark.parametrize(
    "scan_id,job_context,environment,managed",
    [
        ("managed", None, "git", False),
        (None, '{"version":1,"job_id":"abc"}', "git", False),
        (None, None, "semgrep-managed-scan", False),
        (None, None, "github-actions", True),
    ],
)
def test_no_version_notice_for_managed_ci(
    mocker,
    monkeypatch,
    mock_state,
    handler,
    mock_args,
    capsys,
    scan_id,
    job_context,
    environment,
    managed,
):
    mock_state.app_session.post.return_value = _make_response(
        mocker, _with_notice({"status": "deprecated"})
    )
    mock_state.app_session.get.return_value = _make_response(
        mocker, SUCCESS_CONFIG_RESPONSE
    )
    handler.scan_metadata.sms_scan_id = scan_id
    mock_state.env.job_context = job_context
    project, config = mock_args
    project.scan_environment = environment
    if managed:
        monkeypatch.setenv("SEMGREP_MANAGED_SCAN", "true")
        monkeypatch.setenv("GITHUB_ACTIONS", "true")

    handler.start_scan(project, config)

    assert mock_state.app_session.get.call_count == 1
    assert capsys.readouterr() == ("", "")


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
def test_shared_config_fetch_is_silent_by_default(
    mocker, mock_state, handler, mock_args, capsys
):
    mock_state.app_session.post.return_value = _make_response(
        mocker, _with_notice({"status": "deprecated"})
    )
    mock_state.app_session.get.return_value = _make_response(
        mocker, SUCCESS_CONFIG_RESPONSE
    )
    project, _ = mock_args
    fetch_scan_config(out.CreateScanRequestV2(project, handler.scan_metadata))
    assert capsys.readouterr() == ("", "")


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
@pytest.mark.parametrize("missing_field", ["config", "engine_params"])
@pytest.mark.parametrize("dry_run", [False, True])
def test_start_scan_requires_config_and_engine_params(
    mocker, mock_state, handler, mock_args, missing_field, dry_run
):
    handler.scan_metadata.dry_run = dry_run
    project_metadata, project_config = mock_args
    mock_state.app_session.post.return_value = _make_response(
        mocker, CREATE_SCAN_RESPONSE
    )
    response = dict(SUCCESS_CONFIG_RESPONSE)
    del response[missing_field]
    mock_state.app_session.get.return_value = _make_response(mocker, response)
    handle_response = mocker.patch.object(handler, "_handle_scan_response")

    with pytest.raises(Exception, match=f"{missing_field} is missing"):
        handler.start_scan(project_metadata, project_config)

    assert mock_state.app_session.post.call_count == 1
    assert mock_state.app_session.get.call_count == 1
    handle_response.assert_not_called()


# ---------------------------------------------------------------------------
# POST-retry orchestration tests (mock _poll_for_config_v2 directly)
# ---------------------------------------------------------------------------


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
@pytest.mark.parametrize(
    "job_context",
    [
        '{"version":1,"job_id":"abc","task_key":"scan/one"}',
        '  {\n  "task_key": "scan/one"\n}',
        '{"task_key":"扫描/🚀"}',
        "not JSON",
        "null",
        "",
    ],
)
def test_fetch_scan_config_retries_post_all_timeouts(
    mocker, monkeypatch, mock_state, mock_sleep, handler, mock_args, job_context
):
    """Retries POST up to _V2_POST_MAX_ATTEMPTS times on repeated poll timeouts, then raises."""
    project_metadata, project_config = mock_args
    monkeypatch.setenv("SEMGREP_JOB_CONTEXT", job_context)
    mock_state.env.job_context = Env().job_context
    sent_headers = []

    def post(url, **kwargs):
        prepared = requests.Request("POST", url, **kwargs).prepare()
        connection = HTTPConnection("semgrep.dev")
        connection.putrequest("POST", "/api/cli/v2/scans")
        for name, value in prepared.headers.items():
            connection.putheader(name, value)
        sent_headers.append(prepared.headers["X-Semgrep-Job-Context"])
        mock_state.env.job_context = "changed after first attempt"
        return _make_response(mocker, CREATE_SCAN_RESPONSE)

    mock_state.app_session.post.side_effect = post
    poll = mocker.patch(
        "semgrep.app.scan_config._poll_for_config_v2",
        side_effect=_ConfigPollTimeout("timed out"),
    )

    with pytest.raises(Exception, match="timed out after 3 POST attempts"):
        fetch_scan_config(
            out.CreateScanRequestV2(
                scan_metadata=handler.scan_metadata,
                project_metadata=project_metadata,
                project_config=project_config.to_CiConfigFromRepo(),
            )
        )

    assert mock_state.app_session.post.call_count == 3
    post_calls = mock_state.app_session.post.call_args_list
    assert all(call == post_calls[0] for call in post_calls)
    assert poll.call_count == 3
    assert len(set(sent_headers)) == 1
    for header in sent_headers:
        assert header.startswith("base64:")
        assert (
            base64.b64decode(header.removeprefix("base64:"), validate=True).decode(
                "utf-8"
            )
            == job_context
        )


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
def test_fetch_scan_config_success_on_second_post_attempt(
    mocker, mock_state, mock_sleep, handler, mock_args
):
    """Returns successfully when the second POST attempt's poll resolves."""
    project_metadata, project_config = mock_args
    mock_state.app_session.post.return_value = _make_response(
        mocker, CREATE_SCAN_RESPONSE
    )
    scan_response = mocker.MagicMock()
    poll = mocker.patch(
        "semgrep.app.scan_config._poll_for_config_v2",
        side_effect=[_ConfigPollTimeout("timed out"), scan_response],
    )

    result = fetch_scan_config(
        out.CreateScanRequestV2(
            scan_metadata=handler.scan_metadata,
            project_metadata=project_metadata,
            project_config=project_config.to_CiConfigFromRepo(),
        )
    )

    assert result is scan_response
    assert mock_state.app_session.post.call_count == 2
    assert poll.call_count == 2


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
def test_fetch_scan_config_failure_does_not_retry_post(
    mocker, mock_state, mock_sleep, handler, mock_args
):
    """Does not retry the POST when the poll raises a hard failure (not _ConfigPollTimeout)."""
    project_metadata, project_config = mock_args
    mock_state.app_session.post.return_value = _make_response(
        mocker, CREATE_SCAN_RESPONSE
    )
    poll = mocker.patch(
        "semgrep.app.scan_config._poll_for_config_v2",
        side_effect=Exception("Config generation failed"),
    )

    with pytest.raises(Exception, match="Config generation failed"):
        fetch_scan_config(
            out.CreateScanRequestV2(
                scan_metadata=handler.scan_metadata,
                project_metadata=project_metadata,
                project_config=project_config.to_CiConfigFromRepo(),
            )
        )

    assert mock_state.app_session.post.call_count == 1
    assert poll.call_count == 1


# ---------------------------------------------------------------------------
# _poll_for_config_v2 tests
# ---------------------------------------------------------------------------


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
def test_poll_for_config_v2_raises_config_poll_timeout_when_expired(
    mocker, mock_state, handler
):
    """Raises _ConfigPollTimeout immediately when timeout_seconds=0 (deadline already past)."""
    scan_info = mocker.MagicMock()
    mock_state.app_session.get.return_value = _make_response(
        mocker, PENDING_CONFIG_RESPONSE
    )

    with pytest.raises(_ConfigPollTimeout):
        _poll_for_config_v2(SCAN_REQUEST_ID, scan_info, timeout_seconds=0)

    mock_state.app_session.get.assert_not_called()


# ---------------------------------------------------------------------------
# partial_scan_rule_ids tests
# ---------------------------------------------------------------------------


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
def test_partial_scan_rule_ids_default_absent(mock_state):
    """Without --x-partial-scan-rule-id, scan_metadata.partial_scan_rule_ids is None
    and the field is omitted from the serialized JSON body."""
    handler = ScanHandler(enable_transitive_reachability=None)
    assert handler.scan_metadata.partial_scan_rule_ids is None
    assert "partial_scan_rule_ids" not in handler.scan_metadata.to_json()


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
def test_partial_scan_rule_ids_populated(mock_state):
    """When the flag is passed (one or more values), scan_metadata.partial_scan_rule_ids
    is wrapped as a list of RuleId and serializes as a list of strings."""
    handler = ScanHandler(
        enable_transitive_reachability=None,
        partial_scan_rule_ids=("rules.foo", "rules.bar"),
    )
    assert handler.scan_metadata.partial_scan_rule_ids == [
        out.RuleId("rules.foo"),
        out.RuleId("rules.bar"),
    ]
    assert handler.scan_metadata.to_json()["partial_scan_rule_ids"] == [
        "rules.foo",
        "rules.bar",
    ]


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
def test_partial_scan_rule_ids_empty_tuple_is_absent(mock_state):
    """An empty tuple (the Click default when the flag isn't passed) is treated
    the same as omitted: field stays None and is not serialized."""
    handler = ScanHandler(
        enable_transitive_reachability=None,
        partial_scan_rule_ids=(),
    )
    assert handler.scan_metadata.partial_scan_rule_ids is None
    assert "partial_scan_rule_ids" not in handler.scan_metadata.to_json()


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
def test_is_partial_scan(mock_state):
    """is_partial_scan follows whether any rule ids were passed."""
    assert not ScanHandler(enable_transitive_reachability=None).is_partial_scan
    assert not ScanHandler(
        enable_transitive_reachability=None, partial_scan_rule_ids=()
    ).is_partial_scan
    assert ScanHandler(
        enable_transitive_reachability=None, partial_scan_rule_ids=("rules.foo",)
    ).is_partial_scan


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
@pytest.mark.parametrize("enabled", [None, False, True])
def test_gradle_module_attribution_engine_params(handler, mocker, enabled):
    assert handler.gradle_module_attribution is False
    params = {} if enabled is None else {"gradle_module_attribution": enabled}
    handler.scan_response = mocker.Mock(
        engine_params=out.EngineConfiguration.from_json(params)
    )
    assert handler.gradle_module_attribution is bool(enabled)


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
@pytest.mark.parametrize("unauthorized_on", ["post", "get"])
def test_start_scan_invalid_token(mocker, mock_state, mock_args, unauthorized_on):
    project_metadata, project_config = mock_args
    mock_state.app_session.post.return_value = _make_response(
        mocker, CREATE_SCAN_RESPONSE
    )
    getattr(mock_state.app_session, unauthorized_on).return_value = _make_response(
        mocker, {}, status_code=401
    )

    with pytest.raises(SystemExit) as exc:
        ScanHandler(enable_transitive_reachability=None).start_scan(
            project_metadata, project_config
        )

    assert exc.value.code == 13


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
@pytest.mark.parametrize("enabled", [None, False, True])
def test_compute_secret_hash_engine_params(handler, mocker, enabled):
    assert handler.compute_secret_hash is False
    params = {} if enabled is None else {"compute_secret_hash": enabled}
    handler.scan_response = mocker.Mock(
        engine_params=out.EngineConfiguration.from_json(params)
    )
    assert handler.compute_secret_hash is bool(enabled)
