#
# Copyright (c) 2020-2025 Semgrep Inc.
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
##############################################################################
# Prelude
##############################################################################
# Entry point of the 'pysemgrep scan' command
#
# THIS FILE IS DEPRECATED! DO NOT MODIFY FLAGS HERE! INSTEAD MODIFY Scan_CLI.ml
import logging
import os
import platform
import tempfile
from dataclasses import dataclass
from itertools import chain
from pathlib import Path
from typing import Callable
from typing import Dict
from typing import List
from typing import Optional
from typing import Sequence
from typing import Tuple

import click
from click_option_group import MutuallyExclusiveOptionGroup
from click_option_group import optgroup

import semgrep.app.auth as auth
import semgrep.run_scan
import semgrep.test
from semgrep import __VERSION__
from semgrep import bytesize
from semgrep import simple_profiling as simple_profiling_module
from semgrep import telemetry
from semgrep.app.version import get_no_findings_msg
from semgrep.app.version import get_too_many_findings_msg
from semgrep.app.version import TOO_MANY_FINDINGS_THRESHOLD
from semgrep.commands.install import determine_semgrep_pro_path
from semgrep.commands.wrapper import handle_command_errors
from semgrep.config_resolver import adjust_for_docker
from semgrep.config_resolver import Config
from semgrep.constants import Colors
from semgrep.constants import DEFAULT_MAX_CHARS_PER_LINE
from semgrep.constants import DEFAULT_MAX_LINES_PER_FINDING
from semgrep.constants import DEFAULT_MAX_LOG_LIST_ENTRIES
from semgrep.constants import DEFAULT_MAX_MATCH_CONTEXT_SIZE
from semgrep.constants import DEFAULT_MAX_TARGET_SIZE
from semgrep.constants import DEFAULT_TIMEOUT
from semgrep.constants import MemoryPolicy
from semgrep.constants import OutputFormat
from semgrep.core_runner import CoreRunner
from semgrep.engine import EngineType
from semgrep.error import mark_semgrep_error_as_reported
from semgrep.error import SemgrepError
from semgrep.git import get_project_url
from semgrep.metrics import METRICS_STATE_TYPE
from semgrep.metrics import MetricsState
from semgrep.notifications import possibly_notify_user
from semgrep.output import OutputHandler
from semgrep.output import OutputSettings
from semgrep.rule import Rule
from semgrep.rule_lang import RuleValidationMode
from semgrep.rule_match import RuleMatchMap
from semgrep.run_scan import AutofixBehavior
from semgrep.semgrep_core import SemgrepCore
from semgrep.state import get_state
from semgrep.structured_logging import log
from semgrep.target_manager import ALL_PRODUCTS
from semgrep.target_manager import write_pipes_to_disk
from semgrep.types import FilteredMatches
from semgrep.types import TargetInfoAccumulator
from semgrep.util import abort
from semgrep.util import with_color
from semgrep.verbose_logging import getLogger

logger = getLogger(__name__)

##############################################################################
# Command-line parsing
##############################################################################


def validate_mem_policy(
    _ctx: click.Context, _param: click.Parameter, value: Optional[str]
) -> Optional[MemoryPolicy]:
    """Validate and convert x-mem-policy string to MemoryPolicy enum."""
    if value is None:
        return None
    try:
        return MemoryPolicy[value.upper()]
    except KeyError:
        valid_options = MemoryPolicy.all_policies()
        abort(
            f"Invalid value for '--x-mem-policy': '{value}' is not one of {valid_options}"
        )


_VALIDATION_MODE_BY_NAME = {
    "none": RuleValidationMode.NONE,
    "core-only": RuleValidationMode.CORE_ONLY,
    "full": RuleValidationMode.FULL,
}


def _parse_validation_mode(
    _ctx: click.Context, _param: click.Parameter, value: str
) -> RuleValidationMode:
    return _VALIDATION_MODE_BY_NAME[value]


# This subset of scan options is reused in ci.py
# coupling: if you add an option below, you'll need to modify also the
# list of parameters of scan() further below, of run_scan() in run_scan.py,
# of ci() in ci.py and adjust run_sca_args in ci.py and the call to
# semgrep.run_scan.run_scan() in this file.
_scan_options: List[Callable] = [
    click.help_option("--help", "-h"),
    click.option(
        "-a",
        "--autofix/--no-autofix",
        is_flag=True,
    ),
    click.option(
        "--baseline-commit",
        envvar=["SEMGREP_BASELINE_COMMIT", "SEMGREP_BASELINE_REF"],
    ),
    click.option(
        "--metrics",
        "metrics",
        type=METRICS_STATE_TYPE,
        envvar="SEMGREP_SEND_METRICS",
    ),
    optgroup.group(
        "Path options",
    ),
    # temporary option, specific to pysemgrep. Will be removed
    # once everyone is happy with Semgrepignore v2 (OCaml file targeting)
    optgroup.option(
        "--semgrepignore-v2/--no-semgrepignore-v2",
        "semgrepignore_v2",
        is_flag=True,
        default=None,
    ),
    optgroup.option(
        "--x-semgrepignore-filename",
    ),
    optgroup.option(
        "--exclude",
        multiple=True,
        default=[],
    ),
    optgroup.option(
        "--exclude-rule",
        multiple=True,
        default=[],
    ),
    optgroup.option(
        "--exclude-binary-files/--no-exclude-binary-files",
        is_flag=True,
        default=True,
    ),
    optgroup.option(
        "--include",
        multiple=True,
        default=[],
    ),
    optgroup.option(
        "--max-target-bytes",
        type=bytesize.ByteSizeType(),
        default=DEFAULT_MAX_TARGET_SIZE,
    ),
    optgroup.option(
        "--use-git-ignore/--no-git-ignore",
        is_flag=True,
        default=True,
    ),
    optgroup.option(
        # semgrepignore v2 only; scan only (not ci)
        "--novcs",
        "force_novcs_project",
        is_flag=True,
    ),
    optgroup.option(
        # semgrepignore v2 only; scan only (not ci)
        "--project-root",
        "force_project_root",
        type=str,
    ),
    optgroup.option(
        "--scan-unknown-extensions/--skip-unknown-extensions",
        is_flag=True,
        default=False,
    ),
    optgroup.group("Performance and memory options"),
    optgroup.option(
        "--enable-version-check/--disable-version-check",
        is_flag=True,
        default=True,
        envvar="SEMGREP_ENABLE_VERSION_CHECK",
    ),
    optgroup.option(
        "-j",
        "--jobs",
        type=int,
    ),
    optgroup.option(
        "--max-memory",
        type=int,
    ),
    optgroup.option(
        "--optimizations",
        default="all",
        type=click.Choice(["all", "none"]),
    ),
    optgroup.option(
        "--x-simple-profiling/--x-no-simple-profiling",
        is_flag=True,
    ),
    optgroup.option(
        "--timeout",
        type=int,
        default=DEFAULT_TIMEOUT,
        envvar="SEMGREP_TIMEOUT",
    ),
    optgroup.option(
        "--timeout-threshold",
        type=int,
        default=3,
    ),
    # TODO: Move to Semgrep Pro Engine group ?
    optgroup.option(
        "--interfile-timeout",
        type=int,
    ),
    optgroup.group("Display options"),
    optgroup.option(
        "--enable-nosem/--disable-nosem",
        is_flag=True,
        default=True,
    ),
    optgroup.option(
        "--force-color/--no-force-color",
        is_flag=True,
    ),
    optgroup.option(
        "--max-chars-per-line",
        type=int,
        default=DEFAULT_MAX_CHARS_PER_LINE,
    ),
    optgroup.option(
        "--max-lines-per-finding",
        type=int,
        default=DEFAULT_MAX_LINES_PER_FINDING,
    ),
    optgroup.option(
        "--max-log-list-entries",
        type=int,
        default=DEFAULT_MAX_LOG_LIST_ENTRIES,
    ),
    optgroup.option(
        "--max-match-context-size",
        type=int,
        default=DEFAULT_MAX_MATCH_CONTEXT_SIZE,
        help="Maximum number of characters of source code to include as context "
        "for a match in the output. Prevents very long lines (e.g., minified "
        "JavaScript) from producing enormous output. Set to 0 for unlimited.",
    ),
    optgroup.option(
        "--dataflow-traces",
        default=None,
        is_flag=True,
    ),
    optgroup.option(
        "-o",
        "--output",
    ),
    optgroup.option(
        "--rewrite-rule-ids/--no-rewrite-rule-ids",
        is_flag=True,
        default=True,
    ),
    optgroup.option(
        "--rewrite-rule-ids-relative-to-config",
        is_flag=True,
        default=False,
        help=(
            "When rewriting rule IDs, use paths relative to each local "
            "--config file or folder instead of including the config path "
            "itself. For example, a rule in 'semgrep-rules/php/myrule.yml' "
            "loaded with '--config semgrep-rules' is reported as "
            "'php.<rule-id>' instead of 'semgrep-rules.php.<rule-id>'. "
            "Has no effect with --no-rewrite-rule-ids or for registry and "
            "remote configs."
        ),
    ),
    optgroup.option(
        "--time/--no-time",
        "time_flag",
        is_flag=True,
        default=False,
    ),
    optgroup.option(
        "--trace/--no-trace",
        "trace",
        is_flag=True,
        default=False,
    ),
    optgroup.option(
        "--trace-endpoint",
        envvar="SEMGREP_OTEL_ENDPOINT",
        default=None,
    ),
    optgroup.option(
        "--profile/--no-profile",
        is_flag=True,
        default=False,
        hidden=True,
    ),
    optgroup.option(
        "--matching-explanations",
        is_flag=True,
        default=False,
    ),
    optgroup.group("Verbosity options", cls=MutuallyExclusiveOptionGroup),
    optgroup.option(
        "-q",
        "--quiet",
        is_flag=True,
    ),
    optgroup.option(
        "-v",
        "--verbose",
        is_flag=True,
    ),
    optgroup.option(
        "--debug",
        is_flag=True,
    ),
    optgroup.group(
        "Output formats",
        cls=MutuallyExclusiveOptionGroup,
    ),
    optgroup.option(
        "--text",
        "output_format",
        type=OutputFormat,
        flag_value=OutputFormat.TEXT,
        default=True,
    ),
    optgroup.option(
        "--emacs",
        "output_format",
        type=OutputFormat,
        flag_value=OutputFormat.EMACS,
    ),
    optgroup.option(
        "--json",
        "output_format",
        type=OutputFormat,
        flag_value=OutputFormat.JSON,
    ),
    optgroup.option(
        "--gitlab-sast",
        "output_format",
        type=OutputFormat,
        flag_value=OutputFormat.GITLAB_SAST,
    ),
    optgroup.option(
        "--gitlab-secrets",
        "output_format",
        type=OutputFormat,
        flag_value=OutputFormat.GITLAB_SECRETS,
    ),
    optgroup.option(
        "--junit-xml",
        "output_format",
        type=OutputFormat,
        flag_value=OutputFormat.JUNIT_XML,
    ),
    optgroup.option(
        "--sarif",
        "output_format",
        type=OutputFormat,
        flag_value=OutputFormat.SARIF,
    ),
    optgroup.option(
        "--vim",
        "output_format",
        type=OutputFormat,
        flag_value=OutputFormat.VIM,
    ),
    # Names of this group are "outputs_<format>" so that they end up
    # next to "output" and "output_format" in argument lists.
    optgroup.group(
        "Write additional outputs to file",
    ),
    optgroup.option(
        "--text-output",
        "outputs_text",
        multiple=True,
        default=[],
    ),
    optgroup.option("--emacs-output", "outputs_emacs", multiple=True, default=[]),
    optgroup.option("--json-output", "outputs_json", multiple=True, default=[]),
    optgroup.option(
        "--gitlab-sast-output", "outputs_gitlab_sast", multiple=True, default=[]
    ),
    optgroup.option(
        "--gitlab-secrets-output", "outputs_gitlab_secrets", multiple=True, default=[]
    ),
    optgroup.option(
        "--junit-xml-output", "outputs_junit_xml", multiple=True, default=[]
    ),
    optgroup.option("--sarif-output", "outputs_sarif", multiple=True, default=[]),
    optgroup.option("--vim-output", "outputs_vim", multiple=True, default=[]),
    optgroup.group("Semgrep Pro Engine options"),
    optgroup.option(
        "--pro",
        "requested_engine",
        type=EngineType,
        flag_value=EngineType.PRO_INTERFILE,
    ),
    optgroup.option(
        "--pro-intrafile",
        "requested_engine",
        type=EngineType,
        flag_value=EngineType.PRO_INTRAFILE,
    ),
    optgroup.option(
        "--pro-languages",
        "requested_engine",
        type=EngineType,
        flag_value=EngineType.PRO_LANG,
    ),
    optgroup.option(
        "--pro-path-sensitive", "path_sensitive", is_flag=True, default=False
    ),
    optgroup.option(
        "--oss-only",
        "requested_engine",
        type=EngineType,
        flag_value=EngineType.OSS,
    ),
    optgroup.option("--dump-command-for-core", "-d", is_flag=True, hidden=True),
    optgroup.option(
        "--no-secrets-validation",
        "disable_secrets_validation_flag",
        is_flag=True,
        hidden=True,
    ),
    optgroup.option(
        "--compute-secret-hash",
        "compute_secret_hash_flag",
        is_flag=True,
        help="Compute a secret_hash for Secrets findings.",
    ),
    optgroup.option(
        "--historical-secrets",
        "historical_secrets",
        is_flag=True,
    ),
    optgroup.option(
        "--allow-untrusted-validators",
        "allow_untrusted_validators",
        is_flag=True,
    ),
    optgroup.option(
        "--secrets-timeout",
        type=int,
        default=None,
    ),
    optgroup.option(
        "--allow-local-builds",
        "allow_local_builds",
        is_flag=True,
        default=False,
    ),
    optgroup.option(
        "--x-gradle-module-attribution",
        "gradle_module_attribution",
        is_flag=True,
        default=False,
        hidden=True,
        help="(experimental) Report Gradle dependencies from their module build files.",
    ),
    optgroup.option(
        "--x-enable-transitive-reachability",
        "--x-tr",
        "enable_transitive_reachability",
        flag_value=True,
        default=None,
    ),
    optgroup.option(
        "--x-disable-transitive-reachability",
        "enable_transitive_reachability",
        flag_value=False,
        default=None,
    ),
    optgroup.option(
        "--x-dependency-paths",
        "x_dependency_paths",
        is_flag=True,
        default=False,
        help="(experimental) Include the full dependency path(s) for transitive "
        "supply-chain findings in --json and --sarif output.",
    ),
    optgroup.option(
        "--x-eio",
        "x_eio",
        is_flag=True,
        default=False,
    ),
    optgroup.option(
        "--x-parmap",
        "x_parmap",
        is_flag=True,
        default=False,
    ),
    optgroup.option(
        "--x-pro-naming",
        "x_pro_naming",
        is_flag=True,
        default=False,
    ),
    optgroup.option(
        "--x-run-taint-once/--no-x-run-taint-once",
        "x_run_taint_once",
        is_flag=True,
        default=True,
        help="Run taint analysis just once instead of twice (default: enabled). "
        "Use --no-x-run-taint-once to disable.",
    ),
    optgroup.option(
        "--x-group-taint-rules",
        "x_group_taint_rules",
        is_flag=True,
        default=False,
    ),
    optgroup.option(
        "--x-rule-validation",
        "validation_mode",
        type=click.Choice(list(_VALIDATION_MODE_BY_NAME.keys())),
        default="full",
        callback=_parse_validation_mode,
        help="Control rule pre-validation. 'full' (default) runs Python "
        "jsonschema + semgrep-core RPC validation. 'core-only' runs only the "
        "RPC validation. 'none' skips both; rule errors surface from the scan "
        "subprocess instead.",
    ),
    optgroup.option(
        # Deprecated; superseded by --x-rule-validation. Kept as a hidden
        # no-op so existing scripts don't break; a warning is logged in the
        # command body and the flag will be removed in a future release.
        "--x-no-python-schema-validation",
        "x_no_python_schema_validation",
        is_flag=True,
        default=False,
        hidden=True,
    ),
    optgroup.option(
        "--x-dump-symbol-analysis",
        "x_dump_symbol_analysis",
        is_flag=True,
        default=False,
    ),
    optgroup.option(
        "--x-mem-policy",
        "x_mem_policy",
        type=str,
        callback=validate_mem_policy,
        help=f"[INTERNAL] Memory management policy (options: {MemoryPolicy.all_policies()})",
    ),
]


def collect_additional_outputs(
    outputs_text: List[str],
    outputs_emacs: List[str],
    outputs_json: List[str],
    outputs_vim: List[str],
    outputs_gitlab_sast: List[str],
    outputs_gitlab_secrets: List[str],
    outputs_junit_xml: List[str],
    outputs_sarif: List[str],
) -> Dict[Optional[str], OutputFormat]:
    output_formats = [
        (OutputFormat.TEXT, outputs_text),
        (OutputFormat.EMACS, outputs_emacs),
        (OutputFormat.VIM, outputs_vim),
        (OutputFormat.JSON, outputs_json),
        (OutputFormat.GITLAB_SAST, outputs_gitlab_sast),
        (OutputFormat.GITLAB_SECRETS, outputs_gitlab_secrets),
        (OutputFormat.JUNIT_XML, outputs_junit_xml),
        (OutputFormat.SARIF, outputs_sarif),
    ]
    outputs: Dict[Optional[str], OutputFormat] = {}

    for output_format, output_destinations in output_formats:
        for output_destination in output_destinations:
            if output_destination in outputs:
                other_format = outputs[output_destination]
                if other_format != output_format:
                    abort(
                        f"Can't write multiple outputs to the same desitination: "
                        f"{other_format} and {output_format} "
                        f"both output to {output_destination}."
                    )
            else:
                outputs[output_destination] = output_format
    return outputs


def scan_options(func: Callable) -> Callable:
    for option in reversed(_scan_options):
        func = option(func)
    return func


##############################################################################
# Logging
##############################################################################


def log_findings(
    filtered_matches_by_rule: RuleMatchMap, engine_type: EngineType
) -> None:
    findings_count = sum(len(matches) for matches in filtered_matches_by_rule.values())
    no_findings = findings_count == 0

    if no_findings:
        try:
            msg = get_no_findings_msg()
            if msg:
                logger.info(msg)
        except Exception as e:
            logger.debug(f"Error getting no findings message: {e}")

    if findings_count > TOO_MANY_FINDINGS_THRESHOLD and engine_type is EngineType.OSS:
        try:
            msg = get_too_many_findings_msg()
            if msg:
                logger.info(msg)
        except Exception as e:
            logger.debug(f"Error getting too many findings message: {e}")


##############################################################################
# Scan entry point
##############################################################################


# kw_only=True is desirable to but requires python >= 3.10
# @dataclass(kw_only=True)
@dataclass
class ScanResult:
    """The return type of the scan function"""

    filtered_matches_by_rule: RuleMatchMap
    semgrep_errors: List[SemgrepError]
    filtered_rules: List[Rule]
    all_targets: TargetInfoAccumulator


# Those are the scan-only options (not reused in ci.py)
@click.command()
@click.argument("scanning_roots", nargs=-1, type=click.Path(allow_dash=True))
@click.option(
    "--replacement",
)
@optgroup.group("Configuration options", cls=MutuallyExclusiveOptionGroup)
@optgroup.option(
    "--config",
    "-c",
    "-f",
    multiple=True,
    envvar="SEMGREP_RULES",
)
@optgroup.option(
    "--pattern",
    "-e",
)
@click.option(
    "--lang",
    "-l",
)
@click.option(
    "--dryrun/--no-dryrun",
    is_flag=True,
    default=False,
)
@click.option(
    "--severity",
    multiple=True,
    type=click.Choice(["INFO", "WARNING", "ERROR"]),
)
@optgroup.group("Alternate modes")
@optgroup.option(
    "--validate",
    is_flag=True,
    default=False,
)
@optgroup.option("--version", is_flag=True, default=False)
@optgroup.option(
    "--x-ignore-semgrepignore-files",
    is_flag=True,
    default=False,
)
@optgroup.option(
    "--x-ls",
    is_flag=True,
    default=False,
)
@optgroup.option(
    "--x-ls-long",
    is_flag=True,
    default=False,
)
@optgroup.group("Test and debug options")
@optgroup.option("--test", is_flag=True, default=False)
@optgroup.option(
    "--test-ignore-todo/--no-test-ignore-todo",
    is_flag=True,
    default=False,
)
@click.option(
    "--error/--no-error",
    "error_on_findings",
    is_flag=True,
)
@click.option(
    "--strict/--no-strict",
    is_flag=True,
    default=False,
)
# These flags are deprecated or experimental - users should not
# rely on their existence, or their output being stable
@click.option("--dump-engine-path", is_flag=True, hidden=True)
@click.option(
    "--secrets",
    "run_secrets_flag",
    is_flag=True,
)
@click.option(
    "--x-mcp",
    is_flag=True,
    default=False,
)
@scan_options
@handle_command_errors
def scan(
    # coupling: we use the names/values of some of these args in telemetry.py for tagging traces
    *,
    allow_untrusted_validators: bool,
    autofix: bool,
    baseline_commit: Optional[str],
    config: Optional[Tuple[str, ...]],
    debug: bool,
    dump_engine_path: bool,
    requested_engine: Optional[EngineType],
    run_secrets_flag: bool,
    disable_secrets_validation_flag: bool,
    compute_secret_hash_flag: bool,
    historical_secrets: bool,
    dryrun: bool,
    dump_command_for_core: bool,
    enable_nosem: bool,
    enable_version_check: bool,
    error_on_findings: bool,
    exclude: Optional[Tuple[str, ...]],
    exclude_rule: Optional[Tuple[str, ...]],
    exclude_binary_files: bool,
    force_color: bool,
    force_novcs_project: bool,
    force_project_root: Optional[str],
    include: Optional[Tuple[str, ...]],
    jobs: Optional[int],
    lang: Optional[str],
    matching_explanations: bool,
    max_chars_per_line: int,
    max_lines_per_finding: int,
    max_log_list_entries: int,
    max_match_context_size: int,
    max_memory: Optional[int],
    max_target_bytes: int,
    metrics: Optional[MetricsState],
    optimizations: str,
    dataflow_traces: bool,
    output: Optional[str],
    output_format: OutputFormat,
    outputs_text: List[str],
    outputs_emacs: List[str],
    outputs_json: List[str],
    outputs_vim: List[str],
    outputs_gitlab_sast: List[str],
    outputs_gitlab_secrets: List[str],
    outputs_junit_xml: List[str],
    outputs_sarif: List[str],
    pattern: Optional[str],
    quiet: bool,
    replacement: Optional[str],
    rewrite_rule_ids: bool,
    rewrite_rule_ids_relative_to_config: bool,
    scan_unknown_extensions: bool,
    secrets_timeout: Optional[int],
    severity: Optional[Tuple[str, ...]],
    strict: bool,
    scanning_roots: Sequence[str],
    test: bool,
    test_ignore_todo: bool,
    time_flag: bool,
    timeout: int,
    timeout_threshold: int,
    interfile_timeout: Optional[int],
    trace: bool,
    trace_endpoint: Optional[str],
    profile: bool,
    use_git_ignore: bool,
    semgrepignore_v2: Optional[bool],
    validate: bool,
    verbose: bool,
    version: bool,
    x_ignore_semgrepignore_files: bool,
    x_ls: bool,
    x_ls_long: bool,
    gradle_module_attribution: bool,
    enable_transitive_reachability: Optional[bool],
    x_dependency_paths: bool,
    x_eio: bool,
    x_parmap: bool,
    x_pro_naming: bool,
    x_run_taint_once: bool,
    validation_mode: RuleValidationMode,
    x_no_python_schema_validation: bool,
    x_semgrepignore_filename: Optional[str],
    x_simple_profiling: bool,
    path_sensitive: bool,
    allow_local_builds: bool,
    x_group_taint_rules: bool,
    x_mcp: bool,
    x_dump_symbol_analysis: bool,
    x_mem_policy: Optional[MemoryPolicy],
) -> Optional[ScanResult]:
    if version:
        print(__VERSION__)
        if enable_version_check:
            from semgrep.app.version import version_check

            version_check()
        return None
    if x_simple_profiling:
        simple_profiling_module.enabled_simple_profiling = True

    if x_eio:
        if x_parmap:
            logger.warning(
                with_color(
                    Colors.yellow,
                    "WARN: --x-eio and --x-parmap both set.  Choosing the latter.",
                )
            )
        else:
            logger.warning(
                with_color(
                    Colors.yellow,
                    "WARN: --x-eio (Multicore Semgrep) now enabled by default.  "
                    + "This flag will be removed in a future version of Semgrep.",
                )
            )

    if x_parmap:
        logger.warning(
            with_color(
                Colors.yellow,
                "WARN: --x-parmap (process-based parallelism) is deprecated and "
                "will be removed soon.",
            )
        )

    if x_no_python_schema_validation:
        logger.warning(
            with_color(
                Colors.yellow,
                "WARN: --x-no-python-schema-validation is deprecated and now "
                "a no-op. Use --x-rule-validation=core-only for the previous "
                "behavior. This flag will be removed in a future version of "
                "Semgrep.",
            )
        )

    # 2025-04-14: Feel free to remove these messages after a while.
    # This was a temporary flag for the Semgrepignore v1->v2 transition.
    if semgrepignore_v2 is not None:
        if semgrepignore_v2:
            logger.warning(
                with_color(
                    Colors.yellow, "The --semgrepignore-v2 flag is no longer needed!"
                )
            )
        else:
            abort("The --no-semgrepignore-v2 flag is no longer supported.")

    # I wish there was an easy way to leverage the engine_params from the
    # new GET /api/cli/scans endpoint here but that info is not available
    # until we fetch the rules which happens further along when processing
    # the config.
    if config and "secrets" in config:
        # If the user has specified --config secrets, we should enable secrets
        # so the engine is properly chosen.
        run_secrets_flag = True

    # Handled error outside engine type for more actionable advice.
    if run_secrets_flag and requested_engine is EngineType.OSS:
        abort(
            "Cannot run secrets scan with OSS engine (--oss specified). Semgrep Secrets is a proprietary extension."
        )

    # Define engine_type for later use in the scan output messages
    engine_type: Optional[EngineType] = None

    state = get_state()
    if trace_endpoint and not trace:
        logger.warning(
            with_color(
                Colors.yellow,
                "The --trace-endpoint flag or SEMGREP_OTEL_ENDPOINT environment variable is specified without --trace.\n"
                "If you intend to enable tracing, please also add the --trace flag.",
            )
        )
    state.telemetry.configure(
        trace, trace_endpoint, attributes=telemetry.cli_args_to_attrs(locals())
    )
    with telemetry.TRACER.start_as_current_span(
        "semgrep.commands.scan", kind=telemetry.TOP_LEVEL_SPAN_KIND
    ) as semgrep_commands_scan_span:
        engine_type = EngineType.decide_engine_type(
            logged_in=auth.is_logged_in_weak(),
            engine_flag=requested_engine,
            run_secrets=run_secrets_flag,
        )
        state.telemetry.add_resource_attrs(
            {telemetry.ENGINE_KIND_ATTR: str(engine_type)}
        )

        # this is useful for our CI job to find where semgrep-core (or semgrep-core-proprietary)
        # is installed and check if the binary is statically linked.
        if dump_engine_path:
            if engine_type == EngineType.OSS:
                print(SemgrepCore.path())
            else:
                print(determine_semgrep_pro_path())
            return None

        if dataflow_traces is None:
            dataflow_traces = engine_type.has_dataflow_traces

        state.metrics.configure(
            metrics if not x_mcp else MetricsState.OFF,
            top_level_span=semgrep_commands_scan_span,
        )  # the MCP handles metrics separately so metrics should be turn off here to avoid duplicates
        state.terminal.configure(
            verbose=verbose,
            debug=debug,
            quiet=quiet,
            force_color=force_color,
            output_format=output_format,
        )
        if log.is_enabled_for(logging.INFO):
            log.info(
                "scan environment initialized",
                **{
                    "semgrep.version": __VERSION__,
                    "python.version": platform.python_version(),
                },
            )
            binary_path = engine_type.get_binary_path()
            log.info(
                "scan engine selected",
                **{
                    "engine.kind": engine_type.name.lower().replace("_", "."),
                    "engine.path": str(binary_path) if binary_path else None,
                    "engine.version": __VERSION__ if not engine_type.is_pro else None,
                    "engine.requested": requested_engine.name.lower().replace("_", ".")
                    if requested_engine
                    else None,
                    "engine.secrets.required": run_secrets_flag,
                },
            )
        if trace:
            logger.verbose(f"Trace ID: {state.telemetry.get_trace_id():x}")
        # to capture the stderr of semgrep-core or to let semgrep-core reuse
        # the stderr of pysemgrep to display telemetry soon as they are produced
        # pysemgrep-only: not needed for osemgrep obviously
        capture_core_stderr = not debug

        if include and exclude:
            logger.warning(
                with_color(
                    Colors.yellow,
                    "Paths that match both --include and --exclude will be skipped by Semgrep.",
                )
            )

        if pattern is not None and lang is None:
            abort("-e/--pattern and -l/--lang must both be specified")

        if config and "auto" in config and metrics == MetricsState.OFF:
            abort(
                "Cannot create auto config when metrics are off. Please allow metrics or run with a specific config."
            )

        # People have more flexibility on local scans so --max-memory and --pro-timeout is set to unlimited
        if not max_memory:
            max_memory = 0  # unlimited
        if not interfile_timeout:
            interfile_timeout = 0  # unlimited

        # Note this must be after the call to `terminal.configure` so that verbosity is respected
        possibly_notify_user()

        # change cwd if using docker
        if not scanning_roots:
            adjust_for_docker()
            scanning_roots = (os.curdir,)

        outputs = collect_additional_outputs(
            outputs_text=outputs_text,
            outputs_emacs=outputs_emacs,
            outputs_json=outputs_json,
            outputs_vim=outputs_vim,
            outputs_gitlab_sast=outputs_gitlab_sast,
            outputs_gitlab_secrets=outputs_gitlab_secrets,
            outputs_junit_xml=outputs_junit_xml,
            outputs_sarif=outputs_sarif,
        )

        output_settings = OutputSettings(
            outputs=outputs,
            output_format=output_format,
            output_destination=output,
            verbose_errors=verbose,
            timeout_threshold=timeout_threshold,
            output_time=time_flag,
            output_per_finding_max_lines_limit=max_lines_per_finding,
            output_per_line_max_chars_limit=max_chars_per_line,
            dataflow_traces=dataflow_traces,
            max_log_list_entries=max_log_list_entries,
            max_match_context_size=max_match_context_size,
            # those are not set in ci.py as they are scan-specific flags
            error_on_findings=error_on_findings,
            strict=strict,
        )

        if test:
            if len(outputs) > 0:
                abort("The --test option doesn't support additional outputs to files.")
            # the test code (which isn't a "test" per se but is actually
            # machinery to evaluate semgrep performance) uses
            # managed_output internally
            semgrep.test.test_main(
                scanning_roots=scanning_roots,
                config=config,
                test_ignore_todo=test_ignore_todo,
                strict=strict,
                json=output_format == OutputFormat.JSON,
                optimizations=optimizations,
                engine_type=engine_type,
            )

        filtered_matches_by_rule: FilteredMatches = FilteredMatches(kept={}, removed={})

        match (autofix, dryrun):
            case (True, True):
                autofix_behavior = AutofixBehavior.REPORT
            case (True, False):
                autofix_behavior = AutofixBehavior.APPLY
            case (False, _):
                autofix_behavior = AutofixBehavior.IGNORE

        # The 'optional_stdin_target' context manager must remain before
        # 'managed_output'. Output depends on file contents so we cannot have
        # already deleted the temporary stdin file.
        with tempfile.TemporaryDirectory() as pipes_dir:
            # mostly repeating the loop in write_pipes_to_disk to detect if we
            # need --scan-unknown-extensions.
            for t in scanning_roots:
                path = Path(t)
                if t == "-" or (os.access(path, os.R_OK) and path.is_fifo()):
                    logger.debug(
                        "stdin or piped targets, adding --scan-unknown-extensions"
                    )
                    scan_unknown_extensions = True

            scanning_roots = write_pipes_to_disk(scanning_roots, Path(pipes_dir))

            output_handler = OutputHandler(
                output_settings, disable_nosem=(not enable_nosem)
            )
            return_data: Optional[ScanResult] = None

            if validate:
                if not (pattern or lang or config):
                    logger.error(
                        "Nothing to validate, use the --config or --pattern flag to specify a rule"
                    )
                else:
                    if pattern:
                        if not lang:
                            raise SemgrepError(
                                "language must be specified when a pattern is passed"
                            )
                        resolved_configs, config_errors = Config.from_pattern_lang(
                            pattern, lang
                        )
                    else:
                        resolved_configs, config_errors = Config.from_config_list(
                            config or [],
                            get_project_url(),
                            force_jsonschema=True,
                            validation_mode=validation_mode,
                            rewrite_rule_ids_relative_to_config=(
                                rewrite_rule_ids_relative_to_config
                            ),
                        )

                    # Run `semgrep-core -check_rules` on the config files. This
                    # checks that the files are parsable by the OCaml rule
                    # parser, and also runs metachecks on them.
                    validation_errors: Sequence[SemgrepError] = []
                    if config:
                        try:
                            validation_errors = CoreRunner(
                                jobs=jobs,
                                engine_type=engine_type,
                                timeout=timeout,
                                max_memory=max_memory,
                                timeout_threshold=timeout_threshold,
                                interfile_timeout=interfile_timeout,
                                trace=trace,
                                trace_endpoint=trace_endpoint,
                                profile=profile,
                                capture_stderr=capture_core_stderr,
                                optimizations=optimizations,
                                allow_untrusted_validators=allow_untrusted_validators,
                                path_sensitive=path_sensitive,
                                group_taint_rules=x_group_taint_rules,
                            ).validate_configs(config)
                        except SemgrepError as e:
                            validation_errors = [e]

                    config_errors = list(chain(config_errors, validation_errors))
                    valid_str = "invalid" if config_errors else "valid"
                    # NOTE: get_rules will de-duplicate rules as the same rule can appear across multiple config packs
                    rule_count = len(resolved_configs.get_rules(True))
                    logger.info(
                        f"Configuration is {valid_str} - found {len(config_errors)} configuration error(s), and {rule_count} rule(s)."
                    )
                    if config_errors:
                        output_handler.handle_semgrep_errors(config_errors)
                        output_handler.output(
                            {},
                            all_targets_acc=TargetInfoAccumulator(),
                            filtered_rules=[],
                        )
                        raise SemgrepError("Please fix the above errors and try again.")
            else:
                try:
                    (
                        filtered_matches_by_rule,
                        semgrep_errors,
                        _renamed_targets,
                        ignore_log,
                        filtered_rules,
                        profiler,
                        output_extra,
                        shown_severities,
                        _dependencies,
                        _dependency_parser_errors,
                        executed_rule_count,
                        missed_rule_count,
                        _all_subprojects,
                        _sca_symbol_analysis,
                        _changed_dependency_sources,
                    ) = semgrep.run_scan.run_scan(
                        dump_command_for_core=dump_command_for_core,
                        time_flag=time_flag,
                        matching_explanations=matching_explanations,
                        engine_type=engine_type,
                        run_secrets=run_secrets_flag,
                        disable_secrets_validation=disable_secrets_validation_flag,
                        compute_secret_hash=compute_secret_hash_flag,
                        historical_secrets=historical_secrets,
                        output_handler=output_handler,
                        scanning_roots=scanning_roots,
                        pattern=pattern,
                        lang=lang,
                        config_strs=(config or ["auto"]),
                        no_rewrite_rule_ids=(not rewrite_rule_ids),
                        rewrite_rule_ids_relative_to_config=(
                            rewrite_rule_ids_relative_to_config
                        ),
                        jobs=jobs,
                        include=include,
                        exclude={product: (exclude or ()) for product in ALL_PRODUCTS},
                        exclude_rule=exclude_rule,
                        exclude_binary_files=exclude_binary_files,
                        max_target_bytes=max_target_bytes,
                        replacement=replacement,
                        strict=strict,
                        autofix=autofix_behavior,
                        write_to_tr_cache=not dryrun,
                        disable_nosem=(not enable_nosem),
                        no_git_ignore=(not use_git_ignore),
                        force_novcs_project=force_novcs_project,
                        force_project_root=force_project_root,
                        respect_semgrepignore=(not x_ignore_semgrepignore_files),
                        semgrepignore_filename=x_semgrepignore_filename,
                        timeout=timeout,
                        max_memory=max_memory,
                        timeout_threshold=timeout_threshold,
                        interfile_timeout=interfile_timeout,
                        trace=trace,
                        trace_endpoint=trace_endpoint,
                        profile=profile,
                        skip_unknown_extensions=(not scan_unknown_extensions),
                        allow_untrusted_validators=allow_untrusted_validators,
                        secrets_timeout=secrets_timeout,
                        severity=severity,
                        optimizations=optimizations,
                        baseline_commit=baseline_commit,
                        x_ls=x_ls,
                        x_ls_long=x_ls_long,
                        gradle_module_attribution=gradle_module_attribution,
                        enable_transitive_reachability=enable_transitive_reachability,
                        x_dependency_paths=x_dependency_paths,
                        x_parmap=x_parmap,
                        x_pro_naming=x_pro_naming,
                        x_run_taint_once=x_run_taint_once,
                        validation_mode=validation_mode,
                        path_sensitive=path_sensitive,
                        capture_core_stderr=capture_core_stderr,
                        allow_local_builds=allow_local_builds,
                        x_group_taint_rules=x_group_taint_rules,
                        x_dump_symbol_analysis=x_dump_symbol_analysis,
                        x_mem_policy=x_mem_policy,
                    )
                except SemgrepError as e:
                    output_handler.handle_semgrep_errors([e])
                    output_handler.output(
                        {},
                        all_targets_acc=TargetInfoAccumulator(),
                        filtered_rules=[],
                    )
                    # Avoid double reporting (ideally: don't reraise)
                    mark_semgrep_error_as_reported(e)
                    raise e

                output_handler.output(
                    filtered_matches_by_rule.kept,
                    all_targets_acc=output_extra.all_targets,
                    ignore_log=ignore_log,
                    profiler=profiler,
                    filtered_rules=filtered_rules,
                    extra=output_extra,
                    explanations=output_extra.core.explanations,
                    severities=shown_severities,
                    print_summary=True,
                    engine_type=engine_type,
                    executed_rule_count=executed_rule_count,
                    missed_rule_count=missed_rule_count,
                    all_subprojects=_all_subprojects,
                )

                return_data = ScanResult(
                    filtered_matches_by_rule=filtered_matches_by_rule.kept,
                    semgrep_errors=semgrep_errors,
                    filtered_rules=filtered_rules,
                    all_targets=output_extra.all_targets,
                )

        if enable_version_check:
            from semgrep.app.version import version_check

            # Fetch the latest version and potentially display a banner
            version_check()
            # TODO? this should be guarded by enable_version_check too??
            log_findings(filtered_matches_by_rule.kept, engine_type)

        return return_data
