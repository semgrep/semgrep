#
# Copyright (c) 2023-2025 Semgrep Inc.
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
from typing import Dict
from typing import List
from uuid import uuid4

import pytest

import semgrep.semgrep_interfaces.semgrep_output_v1 as out
from semgrep import __VERSION__
from semgrep.config_resolver import Config
from semgrep.config_resolver import ConfigFile
from semgrep.config_resolver import ConfigLoader
from semgrep.config_resolver import ConfigType
from semgrep.config_resolver import legacy_url_for_scan
from semgrep.config_resolver import parse_config_string
from semgrep.config_resolver import PRODUCT_NAMES
from semgrep.constants import DEFAULT_SEMGREP_APP_CONFIG_URL
from semgrep.error import InvalidRuleSchemaError
from semgrep.error import SemgrepError
from semgrep.rule_lang import RpcValidationError
from semgrep.rule_lang import RuleValidationMode
from semgrep.state import SemgrepState

FAKE_USER_AGENT = "user-agent"
API_URL = "https://semgrep.dev"


@pytest.fixture
def mock_env(monkeypatch):
    # Set the environment variable
    monkeypatch.setenv("SEMGREP_REPO_NAME", "test_repo")


@pytest.fixture
def mocked_state(mocker):
    mocked = mocker.MagicMock()
    mocked.local_scan_id = uuid4()
    mocked.env.semgrep_url = API_URL
    mocker.patch("semgrep.config_resolver.get_state", return_value=mocked)
    return mocked


@pytest.fixture
def mocked_rpc_validation_error(mocker):
    mocker.patch(
        "semgrep.rule_lang.run_rpc_validate_exn",
        side_effect=RpcValidationError(
            out.CoreError(
                error_type=out.ErrorType(value=out.InvalidYaml()),
                severity=out.ErrorSeverity(value=out.Warning_()),
                message="mock validation failure",
                details=None,
                location=None,
                rule_id=None,
            )
        ),
    )


@pytest.mark.quick
@pytest.mark.no_semgrep_cli
@pytest.mark.parametrize("include_engine_params", [False, True])
def test_platform_config_fetches_have_distinct_request_ids(
    mock_env, requests_mock, mocker, include_engine_params
):
    configs_by_id: Dict[str, List[str]] = {}

    def create_config(request, context):
        metadata = request.json()["scan_metadata"]
        configs_by_id.setdefault(metadata["unique_id"], metadata["requested_products"])
        return {
            "info": {
                "enabled_products": [],
                "deployment_id": 1,
                "deployment_name": "test",
            }
        }

    def get_config(request, context):
        request_id = request.path.split("/")[-2]
        response = {"status": "success", "config": {"rules": configs_by_id[request_id]}}
        if include_engine_params:
            response["engine_params"] = {}
        return response

    requests_mock.post(f"{API_URL}/api/cli/v2/scans", json=create_config)
    requests_mock.get(
        re.compile(f"^{API_URL}/api/cli/v2/scans/[^/]+/config$"), json=get_config
    )
    fallback = mocker.patch.object(
        ConfigLoader, "_download_semgrep_cloud_platform_fallback_scan_config"
    )

    for product in ["code", "secrets", "code"]:
        config = ConfigLoader(product).load_config()[0]
        assert json.loads(config.contents) == [PRODUCT_NAMES[product]]

    assert len(configs_by_id) == 3
    fallback.assert_not_called()


@pytest.mark.parametrize(
    "product",
    ["code", "secrets", "supply-chain", "code,secrets", "policy"],
)
class TestConfigLoaderForProducts:
    @pytest.fixture
    def config_loader(self, product) -> ConfigLoader:
        return ConfigLoader(product)

    @pytest.mark.quick
    @pytest.mark.osemfail
    def test_init(self, config_loader, product):
        assert config_loader._origin == ConfigType.SEMGREP_CLOUD_PLATFORM
        assert config_loader._config_path == product
        assert config_loader._supports_fallback_config is True

    @pytest.mark.quick
    @pytest.mark.osemfail
    def test_load_config(self, config_loader, mocker):
        config_file = ConfigFile(
            None,
            "rules: []",
            "https://semgrep.dev/c/p/ci",
        )

        patched_fetch = mocker.patch.object(
            ConfigLoader,
            "_fetch_semgrep_cloud_platform_scan_config",
            return_value=config_file,
        )

        config = config_loader.load_config()

        assert config[0] == config_file
        assert patched_fetch.call_count == 1

    @pytest.mark.quick
    @pytest.mark.osemfail
    def test__fetch_semgrep_cloud_platform_scan_config(
        self,
        config_loader,
        mocker,
        mock_env,
    ):
        config_file = ConfigFile(
            None,
            "rules: []",
            "https://semgrep.dev/c/p/ci",
        )

        patched_download = mocker.patch.object(
            ConfigLoader,
            "_download_semgrep_cloud_platform_scan_config",
            return_value=config_file,
        )

        config = config_loader._fetch_semgrep_cloud_platform_scan_config()

        products = [
            out.Product.from_json(PRODUCT_NAMES[p])
            for p in config_loader._config_path.split(",")
        ]

        assert config == config_file
        assert patched_download.call_count == 1
        assert (
            patched_download.call_args[0][0].scan_metadata.requested_products
            == products
        )

    @pytest.mark.quick
    @pytest.mark.osemfail
    def test__fetch_semgrep_cloud_platform_scan_config__fallback(
        self, config_loader, mocker, mock_env
    ):
        config_file = ConfigFile(
            None,
            "rules: []",
            "https://semgrep.dev/c/p/ci",
        )

        patched_download = mocker.patch.object(
            ConfigLoader,
            "_download_semgrep_cloud_platform_scan_config",
            side_effect=[
                SemgrepError(
                    "Failed to download configuration. HTTP 500 when fetching URL"
                ),
            ],
        )

        patched_fallback_download = mocker.patch.object(
            ConfigLoader,
            "_download_semgrep_cloud_platform_fallback_scan_config",
            return_value=config_file,
        )

        config = config_loader._fetch_semgrep_cloud_platform_scan_config()

        assert config == config_file
        assert patched_download.call_count == 1
        assert patched_fallback_download.call_count == 1

    @pytest.fixture
    def mocked_scan_request(
        self, config_loader: ConfigLoader
    ) -> out.CreateScanRequestV2:
        products = [
            out.Product.from_json(PRODUCT_NAMES[p])
            for p in config_loader._config_path.split(",")
        ]

        request = out.CreateScanRequestV2(
            scan_metadata=out.ScanMetadata(
                cli_version=out.Version(__VERSION__),
                unique_id=out.Uuid(str(uuid4())),
                requested_products=products,
                dry_run=True,
            ),
            project_metadata=config_loader._project_metadata_for_standalone_scan(
                require_repo_name=False
            ),
        )

        return request

    @pytest.fixture
    def mocked_scan_response(self, config_loader) -> out.ScanResponse:
        scan_info = out.ScanInfo(
            enabled_products=[
                out.Product.from_json(PRODUCT_NAMES[p])
                for p in config_loader._config_path.split(",")
            ],
            deployment_id=1,
            deployment_name="r2c",
        )
        scan_config = out.ScanConfiguration(rules=out.RawJson(value={}))
        engine_config = out.EngineConfiguration()

        return out.ScanResponse(
            info=scan_info,
            config=scan_config,
            engine_params=engine_config,
        )

    @pytest.mark.quick
    @pytest.mark.osemfail
    @pytest.mark.parametrize("pending", [False, True])
    @pytest.mark.parametrize("include_engine_params", [False, True])
    def test__download_semgrep_cloud_platform_scan_config_success(
        self,
        config_loader: ConfigLoader,
        mocked_scan_request: out.CreateScanRequestV2,
        mocked_scan_response: out.ScanResponse,
        requests_mock,
        mocker,
        pending,
        include_engine_params,
    ):
        requests_mock.post(
            "https://semgrep.dev/api/cli/v2/scans",
            json={"info": mocked_scan_response.info.to_json()},
        )

        sleep = mocker.patch("semgrep.app.scan_config.sleep")
        responses = [{"json": {"status": "pending"}}] if pending else []
        success = {
            "status": "success",
            "config": mocked_scan_response.config.to_json(),
        }
        if include_engine_params:
            success["engine_params"] = mocked_scan_response.engine_params.to_json()
        responses.append({"json": success})
        requests_mock.get(
            f"{API_URL}/api/cli/v2/scans/{mocked_scan_request.scan_metadata.unique_id.value}/config",
            responses,
        )

        config = config_loader._download_semgrep_cloud_platform_scan_config(
            mocked_scan_request
        )

        assert config.config_id is None
        assert config.config_path == f"{API_URL}/api/cli/v2/scans"
        assert config.contents == "{}"
        assert requests_mock.request_history[0].json() == mocked_scan_request.to_json()
        assert mocked_scan_request.scan_metadata.dry_run is True
        assert sleep.call_count == int(pending)

    @pytest.mark.quick
    @pytest.mark.osemfail
    def test__download_semgrep_cloud_platform_scan_config_unauthorized(
        self,
        config_loader: ConfigLoader,
        mocked_scan_request: out.CreateScanRequestV2,
        requests_mock,
    ):
        requests_mock.post(
            "https://semgrep.dev/api/cli/v2/scans",
            status_code=401,
        )

        with pytest.raises(SemgrepError) as exc:
            config_loader._download_semgrep_cloud_platform_scan_config(
                mocked_scan_request
            )

        assert "Invalid API Key" in str(exc.value)

    @pytest.mark.quick
    @pytest.mark.osemfail
    def test__project_metadata_for_standalone_scan(
        self, config_loader: ConfigLoader, monkeypatch
    ):
        monkeypatch.setenv("SEMGREP_REPO_NAME", "test_repo")
        metadata = config_loader._project_metadata_for_standalone_scan(
            require_repo_name=True
        )
        assert isinstance(metadata, out.ProjectMetadata)
        assert metadata.repository == "test_repo"

    @pytest.mark.quick
    @pytest.mark.osemfail
    def test__project_metadata_for_standalone_scan__no_repo_throws(
        self, config_loader: ConfigLoader, monkeypatch
    ):
        monkeypatch.delenv("SEMGREP_REPO_NAME", raising=False)
        with pytest.raises(SemgrepError):
            config_loader._project_metadata_for_standalone_scan(require_repo_name=True)

    @pytest.mark.quick
    @pytest.mark.osemfail
    def test__project_metadata_for_standalone_scan__no_repo_success(
        self, config_loader: ConfigLoader, monkeypatch
    ):
        monkeypatch.delenv("SEMGREP_REPO_NAME", raising=False)
        metadata = config_loader._project_metadata_for_standalone_scan(
            require_repo_name=False
        )
        assert metadata.repository == "unknown"


@pytest.mark.quick
@pytest.mark.osemfail
@pytest.mark.parametrize(
    "extra_params, repo_name, expected_url",
    [
        (
            {},
            None,
            f"{API_URL}/{DEFAULT_SEMGREP_APP_CONFIG_URL}?dry_run=True&full_scan=True&semgrep_version={__VERSION__}",
        ),
        (
            {"sca": True},
            None,
            f"{API_URL}/{DEFAULT_SEMGREP_APP_CONFIG_URL}?dry_run=True&full_scan=True&semgrep_version={__VERSION__}&sca=True",
        ),
        (
            {},
            "example_repo",
            f"{API_URL}/{DEFAULT_SEMGREP_APP_CONFIG_URL}?dry_run=True&full_scan=True&semgrep_version={__VERSION__}&repo_name=example_repo",
        ),
    ],
)
def test_legacy_url_for_scan(
    mocked_state: SemgrepState, mocker, extra_params, repo_name, expected_url
):
    if repo_name:
        mocker.patch("os.environ", {"SEMGREP_REPO_NAME": repo_name})

    assert legacy_url_for_scan(extra_params) == expected_url


@pytest.mark.quick
@pytest.mark.osemfail
def test_parse_config_string_jsonschema_fallback(mocked_rpc_validation_error):
    """
    Test that when RPC validation fails the fallback to jsonschema validation works correctly.
    """

    rule_config = """{
        "rules": [
            {
                "id": "test-rule",
                "message": "Test rule with emoji 🔥",
                "languages": ["python"],
                "severity": "WARNING",
                "pattern": "$X"
            }
        ]
    }"""

    result = parse_config_string("test", rule_config, None)
    assert len(result.rules) == 1
    assert result.rules[0].id == "test-rule"
    assert len(result.errors) == 0


@pytest.mark.quick
@pytest.mark.osemfail
def test_parse_config_string_as_rules_no_surrogate_pairs_in_rules_file(mocker):
    """
    Rules whose original source contains characters above U+FFFF (e.g. emoji)
    must reach semgrep-core in a form its parser can handle. For JSON input,
    we write the content with a .json suffix so semgrep-core's JSON parser
    (which handles \\uXXXX surrogate escapes natively) runs. For YAML input,
    we write it with a .yaml suffix so the YAML parser runs (which reads the
    raw UTF-8 bytes). Either way, RPC validation should succeed without a
    fallback to Python's jsonschema.
    """
    import semgrep.rule_lang

    spy = mocker.spy(semgrep.rule_lang, "run_rpc_validate_exn")

    # Input contains a surrogate pair (valid JSON for U+1F6AB 🚫)
    rule_config = """{
        "rules": [
            {
                "id": "emoji-rule",
                "message": "Test rule with non-BMP character",
                "languages": ["generic"],
                "severity": "WARNING",
                "pattern-regex": "(?:\\u274c|\\ud83d\\udeab|foo)"
            }
        ]
    }"""

    result = parse_config_string("test-config", rule_config, "rules.json")

    assert len(result.rules) == 1
    assert result.rules[0].id == "emoji-rule"
    assert len(result.errors) == 0
    # Verify semgrep-core accepted the rules file directly, rather than
    # falling back to Python's jsonschema validation.
    spy.assert_called_once()
    assert spy.spy_exception is None


@pytest.mark.quick
@pytest.mark.osemfail
def test_parse_config_string_skips_validation_when_none(mocker):
    import semgrep.config_resolver

    validate_rpc = mocker.patch.object(
        semgrep.config_resolver, "validate_via_rpc_with_fallback"
    )
    validate_jsonschema = mocker.patch.object(
        semgrep.config_resolver, "run_jsonschema_validation"
    )

    rule_config = """{
        "rules": [
            {
                "id": "test-rule",
                "message": "Test rule",
                "languages": ["python"],
                "severity": "WARNING",
                "pattern": "$X"
            }
        ]
    }"""

    result = parse_config_string(
        "test-config",
        rule_config,
        "rules.json",
        validation_mode=RuleValidationMode.NONE,
    )

    assert len(result.rules) == 1
    assert result.rules[0].id == "test-rule"
    assert len(result.errors) == 0
    validate_rpc.assert_not_called()
    validate_jsonschema.assert_not_called()


@pytest.mark.quick
@pytest.mark.osemfail
def test_parse_config_string_core_only_skips_jsonschema_under_force(mocker):
    # CORE_ONLY is a hard constraint: even when --validate sets
    # force_jsonschema=True, we must take the RPC path, not jsonschema.
    import semgrep.config_resolver

    validate_rpc = mocker.patch.object(
        semgrep.config_resolver, "validate_via_rpc_with_fallback"
    )
    validate_jsonschema = mocker.patch.object(
        semgrep.config_resolver, "run_jsonschema_validation"
    )

    rule_config = """{
        "rules": [
            {
                "id": "test-rule",
                "message": "Test rule",
                "languages": ["python"],
                "severity": "WARNING",
                "pattern": "$X"
            }
        ]
    }"""

    parse_config_string(
        "test-config",
        rule_config,
        "rules.json",
        force_jsonschema=True,
        validation_mode=RuleValidationMode.CORE_ONLY,
    )

    validate_jsonschema.assert_not_called()
    validate_rpc.assert_called_once()
    assert validate_rpc.call_args.args[-1] is RuleValidationMode.CORE_ONLY


@pytest.mark.quick
@pytest.mark.osemfail
def test_parse_config_string_validates_core_rules_by_default(mocker):
    import semgrep.config_resolver

    validate_rpc = mocker.patch.object(
        semgrep.config_resolver, "validate_via_rpc_with_fallback"
    )

    rule_config = """{
        "rules": [
            {
                "id": "test-rule",
                "message": "Test rule",
                "languages": ["python"],
                "severity": "WARNING",
                "pattern": "$X"
            }
        ]
    }"""

    result = parse_config_string("test-config", rule_config, "rules.json")

    assert len(result.rules) == 1
    assert result.rules[0].id == "test-rule"
    assert len(result.errors) == 0
    validate_rpc.assert_called_once()


@pytest.mark.quick
@pytest.mark.osemfail
def test_yaml_schema_error_points_to_correct_rule(mocked_rpc_validation_error):
    """Schema validation errors for YAML rules should point at the failing
    rule's location in the YAML file, not at 'a: b' / None."""

    yaml_contents = """\
rules:
  - id: missing-severity
    pattern: $X
    message: oops
    languages: [python]
"""

    with pytest.raises(InvalidRuleSchemaError) as exc_info:
        parse_config_string("test-config", yaml_contents, "rules.yaml")

    err = exc_info.value
    assert len(err.spans) == 1
    span = err.spans[0]
    assert span.file == "rules.yaml"
    # The span should point at the rule node (line 2: "- id: missing-severity")
    assert span.start.line == 2


@pytest.mark.quick
@pytest.mark.osemfail
def test_yaml_schema_error_picks_correct_rule_among_many(mocked_rpc_validation_error):
    """When multiple rules exist, the error span should point at the specific
    rule that failed validation, not the first one."""

    yaml_contents = """\
rules:
  - id: good-rule
    pattern: $X == $X
    message: dupe
    languages: [python]
    severity: WARNING
  - id: bad-rule
    pattern: $Y
    message: oops
    languages: [python]
"""

    with pytest.raises(InvalidRuleSchemaError) as exc_info:
        parse_config_string("test-config", yaml_contents, "rules.yaml")

    span = exc_info.value.spans[0]
    assert span.file == "rules.yaml"
    # bad-rule starts at line 7
    assert span.start.line == 7


@pytest.mark.quick
@pytest.mark.osemfail
def test_json_schema_error_shows_filename(mocked_rpc_validation_error):
    """JSON config schema errors should show the correct filename even though
    there are no YAML spans."""

    json_contents = '{"rules": [{"id": "bad", "pattern": "$X", "message": "m", "languages": ["python"]}]}'

    with pytest.raises(InvalidRuleSchemaError) as exc_info:
        parse_config_string("test-config", json_contents, "rules.json")

    span = exc_info.value.spans[0]
    assert span.file == "rules.json"
    # No rule_spans for JSON, falls back to whole-file span at line 1
    assert span.start.line == 1


@pytest.mark.quick
@pytest.mark.osemfail
def test_yaml_schema_error_message_content(mocked_rpc_validation_error):
    """The error message itself should still describe the actual problem."""

    yaml_contents = """\
rules:
  - id: no-severity
    pattern: $X
    message: oops
    languages: [python]
"""

    with pytest.raises(InvalidRuleSchemaError) as exc_info:
        parse_config_string("test-config", yaml_contents, "rules.yaml")

    assert exc_info.value.long_msg is not None
    assert "severity" in exc_info.value.long_msg.lower()


def _write_rule(path, rule_id, extra=""):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(
        "rules:\n"
        f"  - id: {rule_id}\n"
        "    pattern: $X == $X\n"
        "    message: test rule\n"
        "    languages: [python]\n"
        "    severity: WARNING\n"
        f"{extra}"
    )
    return path


def _rule_ids(configs, **kwargs):
    config, errors = Config.from_config_list(
        configs,
        None,
        validation_mode=RuleValidationMode.NONE,
        **kwargs,
    )
    assert errors == []
    return sorted(rule.id for rule in config.get_rules(False))


@pytest.mark.quick
@pytest.mark.osemfail
def test_rewrite_rule_ids_relative_to_config_folder(tmp_path):
    rules_dir = tmp_path / "semgrep-rules"
    _write_rule(rules_dir / "php" / "myrule.yml", "myrule")
    _write_rule(rules_dir / "toprule.yml", "toprule")

    # Without the flag, the config folder itself is part of the prefix.
    default_ids = _rule_ids([str(rules_dir)])
    assert any(rule_id.endswith("semgrep-rules.php.myrule") for rule_id in default_ids)

    # With the flag, only the path inside the config folder is used, and
    # a rule at the top of the folder gets no prefix at all.
    relative_ids = _rule_ids([str(rules_dir)], rewrite_rule_ids_relative_to_config=True)
    assert relative_ids == ["php.myrule", "toprule"]


@pytest.mark.quick
@pytest.mark.osemfail
def test_rewrite_rule_ids_relative_to_config_file(tmp_path):
    rule_file = _write_rule(tmp_path / "semgrep-rules" / "php" / "myrule.yml", "myrule")

    default_ids = _rule_ids([str(rule_file)])
    assert any(rule_id.endswith("php.myrule") for rule_id in default_ids)

    # A single config file is its own baseline, so no directory
    # components end up in the rewritten rule ID.
    relative_ids = _rule_ids([str(rule_file)], rewrite_rule_ids_relative_to_config=True)
    assert relative_ids == ["myrule"]


@pytest.mark.quick
@pytest.mark.osemfail
def test_rewrite_rule_ids_relative_to_each_config_folder(tmp_path):
    first = tmp_path / "first-rules"
    second = tmp_path / "second-rules"
    _write_rule(first / "php" / "one.yml", "one")
    _write_rule(second / "php" / "two.yml", "two")

    relative_ids = _rule_ids(
        [str(first), str(second)], rewrite_rule_ids_relative_to_config=True
    )
    assert relative_ids == ["php.one", "php.two"]


@pytest.mark.quick
@pytest.mark.osemfail
def test_rewrite_rule_ids_relative_to_config_version_error(tmp_path):
    rules_dir = tmp_path / "semgrep-rules"
    _write_rule(
        rules_dir / "php" / "myrule.yml",
        "myrule",
        extra="    min-version: 999.0.0\n",
    )

    config, errors = Config.from_config_list(
        [str(rules_dir)],
        None,
        validation_mode=RuleValidationMode.NONE,
        rewrite_rule_ids_relative_to_config=True,
    )

    # The version-incompatibility error reports the same relative rule ID
    # the rule would have had if it had run.
    assert config.get_rules(False) == []
    assert len(errors) == 1
    assert errors[0].core.rule_id.value == "php.myrule"
