#
# Copyright (c) 2022-2025 Semgrep Inc.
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
import atexit
import json
import logging
import os
import sys
import time
from collections import defaultdict
from pathlib import Path
from typing import Dict
from typing import List
from typing import Mapping
from typing import Optional
from typing import Sequence
from typing import Tuple

import click
from attr import evolve
from rich.padding import Padding
from rich.progress import Progress
from rich.progress import SpinnerColumn
from rich.progress import TextColumn
from rich.table import Table
from structlog.contextvars import bind_contextvars
from structlog.contextvars import bound_contextvars

import semgrep.app.auth as auth
import semgrep.rpc_call
import semgrep.run_scan
import semgrep.semgrep_interfaces.semgrep_output_v1 as out
from semgrep import simple_profiling as simple_profiling_module
from semgrep import telemetry
from semgrep.app.project_config import ProjectConfig
from semgrep.app.scans import ScanHandler
from semgrep.commands.install import run_install_semgrep_pro
from semgrep.commands.scan import collect_additional_outputs
from semgrep.commands.scan import scan_options
from semgrep.commands.wrapper import handle_command_errors
from semgrep.console import console
from semgrep.console import Title
from semgrep.constants import MemoryPolicy
from semgrep.constants import OutputFormat
from semgrep.engine import EngineType
from semgrep.error import default_level
from semgrep.error import DependencyResolutionSemgrepError
from semgrep.error import FATAL_EXIT_CODE
from semgrep.error import INVALID_API_KEY_EXIT_CODE
from semgrep.error import MISSING_CONFIG_EXIT_CODE
from semgrep.error import sanitize_resolution_error_kind
from semgrep.error import sanitize_resolution_output
from semgrep.error import SemgrepCoreError
from semgrep.error import SemgrepError
from semgrep.git import git_check_output
from semgrep.git import is_git_repo_empty
from semgrep.git import is_git_repo_root_approx
from semgrep.meta import generate_meta_from_environment
from semgrep.meta import GithubMeta
from semgrep.meta import GitMeta
from semgrep.metrics import MetricsState
from semgrep.output import OutputHandler
from semgrep.output import OutputSettings
from semgrep.parsing_data import ParsingData
from semgrep.rule import Rule
from semgrep.rule_lang import RuleValidationMode
from semgrep.rule_match import RuleMatch
from semgrep.rule_match import RuleMatchMap
from semgrep.run_scan import AutofixBehavior
from semgrep.simple_profiling import profiling
from semgrep.state import get_state
from semgrep.structured_logging import log
from semgrep.subproject import find_resolution_failures
from semgrep.subproject import ResolutionFailure
from semgrep.target_manager import ALL_PRODUCTS
from semgrep.target_manager import SAST_PRODUCT
from semgrep.types import FilteredMatches
from semgrep.types import TargetInfoAccumulator
from semgrep.verbose_logging import getLogger

logger = getLogger(__name__)


def _resolution_failure_errors(failure: ResolutionFailure) -> List[SemgrepError]:
    """
    The errors that say why a subproject's dependency resolution failed, for
    the structured output (e.g. the `errors` of the JSON output).

    There is one per error the resolver reported, and one per lockfile parse
    error. If there are none (e.g. the resolver crashed), there is a generic
    one, so that the failure is never silent.

    The resolver's command and output, and the reason a lockfile could not be
    parsed, may contain credentials and can be long, and this output is often
    stored, so they are redacted and truncated. The line of the lockfile that
    could not be parsed (`text`) is left out, since it could hold credentials.
    """
    errors: List[SemgrepError] = [
        DependencyResolutionSemgrepError(
            type_=sanitize_resolution_error_kind(error.type_),
            dependency_source_file=Path(error.dependency_source_file.value),
            code=FATAL_EXIT_CODE,
            level=default_level,
        )
        for error in failure.errors
    ]
    errors.extend(
        DependencyResolutionSemgrepError(
            type_=out.ResolutionErrorKind(out.ScaParseError(parse_error.parser)),
            dependency_source_file=Path(parse_error.path.value),
            code=FATAL_EXIT_CODE,
            level=default_level,
            detail=sanitize_resolution_output(parse_error.reason),
        )
        for parse_error in failure.parse_errors
    )
    if errors:
        return errors
    return [
        SemgrepError(
            f"Failed to resolve dependencies for {failure.describe()}",
            code=FATAL_EXIT_CODE,
        )
    ]


# Conversion of product codes to product names
PRODUCT_NAMES_MAP = {
    "sast": "Code",
    "sca": "Supply Chain",
    "secrets": "Secrets",
}


def is_valid_pattern(pattern: str) -> bool:
    """
    Parses patterns from semgrep.dev and returns the lines that
    are non-empty and do not start with #
    """
    pattern = pattern.strip()
    return pattern != "" and not pattern.startswith("#")


def get_exclude_paths(
    requested_patterns: Optional[Mapping[out.Product, Sequence[str]]],
) -> Mapping[out.Product, Sequence[str]]:
    patterns = {
        product: (
            [
                pattern.strip()
                for pattern in requested_patterns.get(product, [])
                if is_valid_pattern(pattern)
            ]
            if requested_patterns
            else []
        )
        for product in ALL_PRODUCTS
    }

    return patterns


def _filter_app_ignored_matches(
    matches_by_rule: Mapping[Rule, Sequence[RuleMatch]],
    skipped_syntactic_ids: List[str],
    skipped_match_based_ids: List[str],
) -> Dict[Rule, List[RuleMatch]]:
    skipped_syntactic_id_set = set(skipped_syntactic_ids)
    skipped_match_based_id_set = set(skipped_match_based_ids)
    return {
        rule: [
            match
            for match in matches
            if match.syntactic_id not in skipped_syntactic_id_set
            and match.match_based_id not in skipped_match_based_id_set
        ]
        for rule, matches in matches_by_rule.items()
    }


def fix_head_if_github_action(metadata: GitMeta) -> None:
    """
    GHA can checkout the incorrect commit for a PR (it will create a fake merge commit),
    so we need to reset the head to the actual PR branch head before continuing.

    Assumes cwd is a valid git project and that if we are in github-actions pull_request,
    metadata.head_branch_hash point to head commit of current branch
    """
    if not (isinstance(metadata, GithubMeta) and metadata.is_pull_request_event):
        return

    assert metadata.head_branch_hash is not None  # Not none when github action PR
    assert metadata.base_branch_hash is not None

    logger.info("Fixing git state for github action pull request")

    logger.debug("Calling git rev-parse HEAD")
    stashed_rev = git_check_output(["git", "rev-parse", "HEAD"])
    logger.debug(f"stashed_rev: {stashed_rev}")

    logger.info(f"Not on head ref: {metadata.head_branch_hash}; checking that out now.")
    git_check_output(["git", "checkout", metadata.head_branch_hash])

    atexit.register(git_check_output, ["git", "checkout", stashed_rev], os.getcwd())


@click.command()
@click.pass_context
@scan_options
@click.option(
    "--audit-on",
    envvar="SEMGREP_AUDIT_ON",
    multiple=True,
    type=str,
    hidden=True,
)
@click.option(
    "--config",
    "-c",
    "-f",
    multiple=True,
    envvar="SEMGREP_RULES",
)
@click.option(
    "--dry-run",
    is_flag=True,
)
@click.option(
    "--supply-chain",
    is_flag=True,
)
@click.option("--code", is_flag=True, hidden=True)
@click.option(
    "--secrets",
    "run_secrets_flag",
    is_flag=True,
)
@click.option(
    "--suppress-errors/--no-suppress-errors",
    "suppress_errors",
    default=True,
    envvar="SEMGREP_SUPPRESS_ERRORS",
)
@click.option(
    "--subdir",
    type=click.Path(allow_dash=True, path_type=Path),
)
@click.option(
    "--internal-ci-scan-results",
    "internal_ci_scan_results",
    is_flag=True,
    hidden=True,
)
@click.option(
    "--x-dump-rule-partitions",
    "dump_n_rule_partitions",
    type=int,
    default=0,
    hidden=True,
)
@click.option(
    "--x-dump-rule-partitions-dir",
    "dump_rule_partitions_dir",
    type=click.Path(allow_dash=True, path_type=Path),
    hidden=True,
)
@click.option(
    "--x-dump-rule-partitions-strategy",
    "dump_rule_partitions_strategy",
    type=str,
    hidden=True,
)
@click.option(
    "--x-heavy-rule-id",
    "heavy_rule_ids",
    multiple=True,
    type=str,
    hidden=True,
)
@click.option(
    "--x-partial-config",
    "partial_config",
    type=click.Path(allow_dash=True, path_type=Path),
    hidden=True,
)
@click.option(
    "--x-partial-output",
    "partial_output",
    type=click.Path(allow_dash=True, path_type=Path),
    hidden=True,
)
@click.option(
    "--x-enable-mal-deps",
    "enable_mal_deps",
    is_flag=True,
    help="Enable malicious dependency rules for this scan.",
)
@click.option(
    # for internal use, provides a path to dump subproject info to then exit
    # subproject info includes subproject IDs that can be used to construct computed-dependency information
    # for use with --x-computed-dependencies-dir.
    "--x-dump-subprojects-and-exit",
    "x_dump_subprojects_and_exit",
    type=click.Path(allow_dash=True, path_type=Path),
    hidden=True,
)
@click.option(
    # for internal use, holds files with precomputed dependency information per subproject.
    # Dependency information is keyed by subproject ID, which can be produced using
    # --x-dump-subprojects-and-exit
    "--x-computed-dependencies-dir",
    "x_computed_dependencies_dir",
    type=click.Path(allow_dash=True, path_type=Path),
    hidden=True,
)
@click.option(
    # for internal use, save the scan config (ScanResponse) to a file for reuse
    "--x-dump-scan-config-path",
    "x_dump_scan_config_path",
    type=click.Path(allow_dash=True, path_type=Path),
    hidden=True,
)
@click.option(
    # for internal use, load a previously saved scan config instead of calling start_scan()
    "--x-use-saved-scan-config-path",
    "x_use_saved_scan_config_path",
    type=click.Path(allow_dash=True, path_type=Path),
    hidden=True,
)
@click.option(
    # Used by Semgrep Managed Scanning to run fast supply-chain incident scans
    # restricted to a small set of rules. The backend uses this list to filter
    # the generated scan config. May be repeated.
    "--x-partial-scan-rule-id",
    "x_partial_scan_rule_ids",
    multiple=True,
    type=str,
    hidden=True,
)
@handle_command_errors
def ci(
    # coupling: we use the names/values of some of these args in telemetry.py for tagging traces
    ctx: click.Context,
    *,
    audit_on: Sequence[str],
    autofix: bool,
    baseline_commit: Optional[str],
    historical_secrets: bool,
    internal_ci_scan_results: bool,
    code: bool,
    config: Optional[Tuple[str, ...]],
    debug: bool,
    dump_command_for_core: bool,
    dry_run: bool = False,
    enable_nosem: bool,
    enable_version_check: bool,
    exclude: Optional[Tuple[str, ...]],
    exclude_rule: Optional[Tuple[str, ...]],
    exclude_binary_files: bool,
    suppress_errors: bool,
    force_color: bool,
    include: Optional[Tuple[str, ...]],
    jobs: int,
    matching_explanations: bool,
    max_chars_per_line: int,
    max_lines_per_finding: int,
    max_log_list_entries: int,
    max_match_context_size: int,
    max_memory: Optional[int],
    max_target_bytes: int,
    metrics: Optional[MetricsState],
    optimizations: str,
    dataflow_traces: Optional[bool],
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
    requested_engine: EngineType,
    quiet: bool,
    rewrite_rule_ids: bool,
    rewrite_rule_ids_relative_to_config: bool,
    run_secrets_flag: bool,
    disable_secrets_validation_flag: bool,
    compute_secret_hash_flag: bool,
    allow_untrusted_validators: bool,
    supply_chain: bool,
    scan_unknown_extensions: bool,
    secrets_timeout: Optional[int],
    subdir: Optional[Path],
    time_flag: bool,
    timeout_threshold: int,
    timeout: int,
    interfile_timeout: Optional[int],
    trace: bool,
    trace_endpoint: str,
    profile: bool,
    use_git_ignore: bool,
    semgrepignore_v2: Optional[bool],  # ignored legacy option
    force_novcs_project: bool,  # unused but needed to receive options from 'scan'
    force_project_root: Optional[
        str
    ],  # unused but needed to receive options from 'scan'
    verbose: bool,
    x_eio: bool,
    x_parmap: bool,
    gradle_module_attribution: bool,
    enable_transitive_reachability: Optional[bool],
    x_dependency_paths: bool,
    x_pro_naming: bool,
    x_run_taint_once: bool,
    validation_mode: RuleValidationMode,
    x_no_python_schema_validation: bool,
    x_semgrepignore_filename: Optional[str],
    x_simple_profiling: bool,
    path_sensitive: bool,
    allow_local_builds: bool,
    dump_n_rule_partitions: Optional[int],
    dump_rule_partitions_dir: Optional[Path],
    dump_rule_partitions_strategy: Optional[str],
    heavy_rule_ids: Tuple[str, ...],
    partial_config: Optional[Path],
    partial_output: Optional[Path],
    x_group_taint_rules: bool,
    x_dump_symbol_analysis: bool,
    enable_mal_deps: bool,
    x_mem_policy: Optional[MemoryPolicy],
    x_dump_subprojects_and_exit: Optional[Path],
    x_computed_dependencies_dir: Optional[Path],
    x_dump_scan_config_path: Optional[Path],
    x_use_saved_scan_config_path: Optional[Path],
    x_partial_scan_rule_ids: Tuple[str, ...],
) -> None:
    if x_dump_scan_config_path and x_use_saved_scan_config_path:
        raise click.UsageError(
            "--x-dump-scan-config-path and --x-use-saved-scan-config-path are mutually exclusive"
        )

    if x_simple_profiling:
        simple_profiling_module.enabled_simple_profiling = True

    state = get_state()

    state.telemetry.configure(
        trace, trace_endpoint, attributes=telemetry.cli_args_to_attrs(locals())
    )
    with telemetry.TRACER.start_as_current_span(
        "semgrep.commands.ci", kind=telemetry.TOP_LEVEL_SPAN_KIND
    ) as semgrep_commands_ci_span:
        state.terminal.configure(
            verbose=verbose,
            debug=debug,
            quiet=quiet,
            force_color=force_color,
            output_format=output_format,
        )

        if trace:
            logger.verbose(f"Trace ID: {state.telemetry.get_trace_id():x}")

        state.metrics.configure(metrics, top_level_span=semgrep_commands_ci_span)
        state.error_handler.configure(suppress_errors)
        scan_handler = None
        capture_core_stderr = not debug

        if subdir:
            subdir = subdir.resolve()  # normalize path & resolve symlinks
            # subdir.is_relative_to(Path.cwd()) is only available from Python 3.9
            try:
                subdir = subdir.relative_to(Path.cwd())
            except ValueError:
                logger.info(
                    "`semgrep ci --subdir` must be given a directory that is actually a subdirectory of the current directory"
                )
                log.error(
                    "scan subdirectory must be inside the current directory",
                    **{"scan.subdirectory": str(subdir)},
                )
                sys.exit(FATAL_EXIT_CODE)

        if not is_git_repo_root_approx():
            log.warning(
                "scan is not running at the repository root; uploaded finding links and git operations may be unavailable",
            )
            logger.info(
                "WARNING: `semgrep ci` is meant to be run from the root of a git repo.\nWhen `semgrep ci` is not run from a git repo, it will not be able to perform all operations.\nWhen `semgrep ci` is run from a git repo, but not the root, links in the uploaded findings may be broken.\n\nTo run `semgrep ci` on only a subdirectory of a git repo, see `--subdir`."
            )

        if x_eio:
            if x_parmap:
                logger.warning(
                    "WARN: --x-eio and --x-parmap both set.  Choosing the latter."
                )
            else:
                logger.warning(
                    "WARN: --x-eio (Multicore Semgrep) now enabled by default.  "
                    + "This flag will be removed in a future version of Semgrep."
                )

        if x_parmap:
            logger.warning(
                "WARN: --x-parmap (process-based parallelism) is deprecated and "
                "will be removed soon."
            )

        if x_no_python_schema_validation:
            logger.warning(
                "WARN: --x-no-python-schema-validation is deprecated and now "
                "a no-op. Use --x-rule-validation=core-only for the previous "
                "behavior. This flag will be removed in a future version of "
                "Semgrep."
            )

        if config and partial_config:
            log.error(
                "config and partial config flags are mutually exclusive",
            )
            logger.info(
                "The `--config` and `--x-partial-config` flags are mutually exclusive. They serve different purposes."
            )
            sys.exit(FATAL_EXIT_CODE)

        if (dump_n_rule_partitions and not dump_rule_partitions_dir) or (
            not dump_n_rule_partitions and dump_rule_partitions_dir
        ):
            log.error(
                "rule partition count and output directory must be specified together",
            )
            logger.info(
                "Both or none of --x-dump-rule-partitions and --x-dump-rule-partitions-dir must be specified."
            )
            sys.exit(FATAL_EXIT_CODE)

        dump_rule_partitions_params: Optional[out.DumpRulePartitionsParams] = None
        if dump_n_rule_partitions:
            dump_rule_partitions_params = out.DumpRulePartitionsParams(
                rules=out.RawJson([]),  # populated later before actual dumping
                n_partitions=dump_n_rule_partitions,
                output_dir=out.Fpath(str(dump_rule_partitions_dir)),
                strategy=dump_rule_partitions_strategy,
                heavy_rule_ids=list(heavy_rule_ids) or None,
            )

        if partial_config and not partial_output:
            log.error(
                "partial config requires partial output",
            )
            logger.info(
                "When --x-partial-config is specified, --x-partial-output must also be specified."
            )
            sys.exit(FATAL_EXIT_CODE)

        token = state.app_session.token
        if not token and not config:
            # Not logged in and no explicit config
            log.error(
                "log in before using semgrep ci or provide a config to semgrep scan",
            )
            logger.info(
                "run `semgrep login` before using `semgrep ci` or use `semgrep scan` and set `--config`"
            )
            sys.exit(INVALID_API_KEY_EXIT_CODE)
        elif not token and config:
            # Not logged in but has explicit config
            pass
        elif token and config:
            # Logged in but has explicit config
            log.error(
                "authenticated ci scans must use rules configured in the app; remove the config flag or log out",
            )
            logger.info(
                "Cannot run `semgrep ci` with --config while logged in. The `semgrep ci` command will upload findings to semgrep-app and those findings must come from rules configured there. Drop the `--config` to use rules configured on semgrep.dev or log out."
            )
            sys.exit(FATAL_EXIT_CODE)
        elif token:
            # Dumping partitions also signals the start of a scan.
            # Save the scan ID here so it can be used at a later stage.
            dump_scan_id_path = None
            if dump_rule_partitions_dir:
                dump_scan_id_path = dump_rule_partitions_dir / "scan_id.txt"

            # Partial scans also implies a dry run. We'll be saving results
            # to disk, but not upload them yet.
            if partial_output:
                dry_run = True

            # When --secrets is set, every rule eligible for validators must
            # come directly from the appsec platform. A saved scan
            # config is a JSON file on a filesystem, and rules could
            # be substituted, so we discard the saved path and let
            # ScanHandler re-fetch from the app.
            saved_scan_config_path = x_use_saved_scan_config_path
            if run_secrets_flag and saved_scan_config_path:
                logger.warning(
                    f"Ignoring saved scan config at {saved_scan_config_path} "
                    "because --secrets is set. Re-fetching from app so only "
                    "platform-served rules are eligible for validators."
                )
                saved_scan_config_path = None

            scan_handler = ScanHandler(
                enable_transitive_reachability=enable_transitive_reachability,
                dry_run=dry_run,
                partial_output=partial_output,
                dump_scan_id_path=dump_scan_id_path,
                enable_mal_deps=enable_mal_deps,
                dump_scan_config_path=x_dump_scan_config_path,
                load_saved_scan_config_path=saved_scan_config_path,
                partial_scan_rule_ids=x_partial_scan_rule_ids,
            )
        else:  # impossible state… until we break the code above
            raise RuntimeError("The token and/or config are misconfigured")

        # Empty repo case:
        # `semgrep ci` should report success if we are scanning an empty repo;
        # check if the repo was empty and exit accordingly only after
        # 1) Informing the App that a scan started
        # 2) Sending scan results to the App
        #
        # The rest of the ``
        if is_git_repo_empty():
            # Prep any necessary metadata
            engine_type = EngineType.decide_engine_type(
                logged_in=auth.is_logged_in_weak(),
                engine_flag=requested_engine,
                ci_scan_handler=scan_handler,
            )
            state.telemetry.add_resource_attrs(
                {telemetry.ENGINE_KIND_ATTR: str(engine_type)}
            )

            # A lot of project metadata depends on git commands that fail in
            # empty repos; we gather whatever metadata we can and move forwards
            metadata = generate_meta_from_environment(None, subdir)
            project_metadata = metadata.to_project_metadata()
            state.telemetry.add_resource_attrs(metadata.to_otel_attrs())
            project_config = ProjectConfig.load_all()
            contributions = semgrep.rpc_call.contributions()
            if scan_handler:
                with Progress(
                    TextColumn("  {task.description}"),
                    SpinnerColumn(spinner_name="simpleDotsScrolling"),
                    console=console,
                ) as progress_bar:
                    # Inform the App that the scan started & ended
                    scan_handler.start_scan(project_metadata, project_config)
                    scan_handler.report_findings(
                        matches_by_rule=FilteredMatches(kept={}, removed={}),
                        rules=[],
                        targets=set(),
                        skipped_paths=set(),
                        renamed_targets=set(),
                        ignored_targets=frozenset(),
                        cli_suggested_exit_code=0,  # Inform app that we are exiting with code 0
                        parse_rate=ParsingData(),
                        total_time=0.0,
                        commit_date="",
                        lockfile_dependencies=dict(),
                        dependency_parser_errors=[],
                        changed_dependency_sources=None,
                        all_subprojects=[],
                        contributions=contributions,
                        engine_requested=engine_type,
                        progress_bar=progress_bar,
                        disable_nosem=(not enable_nosem),
                    )
                    sys.exit(0)

        # For account admins to force suppressing errors. This overrides the CLI flag!
        if scan_handler and scan_handler.always_suppress_errors:
            state.error_handler.configure(suppress_errors=True)

        metadata = generate_meta_from_environment(baseline_commit, subdir)

        bind_contextvars(**{"scan.command": "ci", "scan.phase": "current"})
        log.info(
            "scan environment initialized",
            **{
                "semgrep.version": semgrep.__VERSION__,
                "python.version": f"{sys.version_info.major}.{sys.version_info.minor}.{sys.version_info.micro}",
                "scan.environment": metadata.environment,
                "scan.trigger": metadata.event_name,
            },
        )
        console.print(Title("Debugging Info"))
        debugging_table = Table.grid(padding=(0, 1))
        debugging_table.add_row(
            "versions",
            "-",
            f"semgrep [bold]{semgrep.__VERSION__}[/bold] on python [bold]{sys.version_info.major}.{sys.version_info.minor}.{sys.version_info.micro}[/bold]",
        )
        debugging_table.add_row(
            "environment",
            "-",
            f"running in environment [bold]{metadata.environment}[/bold], triggering event is [bold]{metadata.event_name}[/bold]",
        )

        console.print(Title("Scan Environment", order=2))
        console.print(debugging_table, markup=True)

        fix_head_if_github_action(metadata)

        rules_string = None
        try:
            # Note this needs to happen within fix_head_if_github_action
            # so that metadata of current commit is correct
            if scan_handler:
                console.print(Title("Connection", order=2))

                # Build project_metadata
                project_meta: out.ProjectMetadata = metadata.to_project_metadata()
                project_meta.is_sca_scan = supply_chain
                project_meta.is_code_scan = code
                project_meta.is_secrets_scan = run_secrets_flag

                # TODO: move ProjectConfig to ATD too
                project_config = ProjectConfig.load_all()

                # Build scan_metadata
                if code:
                    scan_handler.scan_metadata.requested_products.append(
                        out.Product(out.SAST())
                    )
                if supply_chain:
                    scan_handler.scan_metadata.requested_products.append(
                        out.Product(out.SCA())
                    )
                if run_secrets_flag:
                    scan_handler.scan_metadata.requested_products.append(
                        out.Product(out.Secrets())
                    )

                with profiling("Initializing scan"):
                    with Progress(
                        TextColumn("  {task.description}"),
                        SpinnerColumn(spinner_name="simpleDotsScrolling"),
                        console=console,
                    ) as progress_bar:
                        start_scan_desc = "Initializing scan"

                        start_scan_task = progress_bar.add_task(start_scan_desc)
                        log.info("initializing scan")
                        scan_handler.start_scan(project_meta, project_config)
                        bind_contextvars(**{"scan.id": scan_handler.scan_id})
                        log.info(
                            "scan initialized",
                            **{
                                "deployment.name": scan_handler.deployment_name,
                                "scan.products": scan_handler.enabled_products,
                                "scan.fips.enabled": scan_handler.fips_mode,
                            },
                        )
                        extra_fields = []
                        if scan_handler.fips_mode:
                            extra_fields.append("fips=true")
                        if scan_handler.deployment_name:
                            extra_fields.append(
                                f"deployment={scan_handler.deployment_name}"
                            )
                        if scan_handler.scan_id:
                            extra_fields.append(f"scan_id={scan_handler.scan_id}")
                        if extra_fields:
                            start_scan_desc += f" ({', '.join(extra_fields)})"
                        progress_bar.update(
                            start_scan_task, completed=100, description=start_scan_desc
                        )

                        product_names = [
                            PRODUCT_NAMES_MAP.get(p) or p
                            for p in scan_handler.enabled_products
                        ]
                        products_str = ", ".join(product_names) or "None"
                        products_task = progress_bar.add_task(
                            f"Enabled products: [bold]{products_str}[/bold]"
                        )
                        progress_bar.update(products_task, completed=100)

                if scan_handler.rules == '{"rules":[]}' and set(
                    scan_handler.enabled_products
                ).issubset({"sast", "secrets"}):
                    log.error(
                        "no rules configured",
                        **{
                            "scan.configuration.url": f"{state.env.semgrep_url}/orgs/-/policies"
                        },
                    )
                    console.print(
                        f"No rules configured. Visit {state.env.semgrep_url}/orgs/-/policies to configure rules to scan your code.\n"
                    )
                    sys.exit(MISSING_CONFIG_EXIT_CODE)

                # start_scan above has populated scan_handler.scan_response
                # with everything beyond rules: enabled_products, deployment_id,
                # deployment_name, scan_id, ignore_patterns, fips_mode,
                # symbol_analysis. Here we only override the rules string. The
                # allowlist below is built from scan_handler.rules (the
                # network-served set), so start_scan must always run, even when
                # partial_config is set.
                if partial_config:
                    # For security, only allow rules that are actually
                    # downloaded from the app. The partial config can only
                    # select which subset of network-served rules to run.
                    # It cannot supply the rule content (pattern, message,
                    # metadata, etc.). A malicious user could otherwise
                    # craft a partial config with a legitimate rule ID but
                    # attacker-controlled body and bypass the allowlist.
                    rules_from_network_json = json.loads(scan_handler.rules)
                    network_rules_by_id = {
                        rule["id"]: rule for rule in rules_from_network_json["rules"]
                    }
                    try:
                        with partial_config.open() as f:
                            partial_config_json = json.load(f)
                    except FileNotFoundError:
                        logger.warning(
                            f"Partial config file not found: {partial_config}"
                        )
                        scan_handler.report_failure(MISSING_CONFIG_EXIT_CODE)
                        sys.exit(MISSING_CONFIG_EXIT_CODE)
                    partial_config_rules = partial_config_json.get("rules")
                    if partial_config_rules is None:
                        logger.warning(
                            f"Partial config missing 'rules' key: {partial_config}"
                        )
                        scan_handler.report_failure(MISSING_CONFIG_EXIT_CODE)
                        sys.exit(MISSING_CONFIG_EXIT_CODE)
                    safe_partial_config_json = {
                        "rules": [
                            network_rules_by_id[rule["id"]]
                            for rule in partial_config_rules
                            if rule["id"] in network_rules_by_id
                        ]
                    }
                    rules_string = json.dumps(safe_partial_config_json)
                else:
                    rules_string = scan_handler.rules

        except SemgrepError:
            raise
        except Exception as e:
            raise SemgrepError(
                f"Could not start scan: {e}", code=FATAL_EXIT_CODE
            ) from e

        # Handled error outside engine type for more actionable advice.
        if run_secrets_flag and requested_engine is EngineType.OSS:
            log.error(
                "secrets and oss only flags are incompatible",
            )
            logger.info(
                "The --secrets and --oss-only flags are incompatible. Semgrep Secrets is a proprietary extension of Open Source Semgrep."
            )
            sys.exit(FATAL_EXIT_CODE)

        run_secrets = run_secrets_flag or bool(
            # Run without secrets, regardless of the enabled products, if the --oss-only flag was passed.
            (not requested_engine is EngineType.OSS)
            and scan_handler
            and "secrets" in scan_handler.enabled_products
        )
        enabled_products = set(scan_handler.enabled_products) if scan_handler else set()
        state.telemetry.add_resource_attrs(
            telemetry.scan_product_attrs(
                code=code or "sast" in enabled_products,
                supply_chain=supply_chain or "sca" in enabled_products,
                secrets=run_secrets,
            )
        )

        if not run_secrets and historical_secrets:
            log.error(
                "historical secrets scanning requires secrets to be enabled",
            )
            logger.info("Cannot run historical secrets scan without secrets enabled.")
            sys.exit(FATAL_EXIT_CODE)

        supply_chain_only = supply_chain and not code and not run_secrets
        engine_type = EngineType.decide_engine_type(
            logged_in=auth.is_logged_in_weak(),
            engine_flag=requested_engine,
            run_secrets=run_secrets,
            ci_scan_handler=scan_handler,
            git_meta=metadata,
            supply_chain_only=supply_chain_only,
        )
        state.telemetry.add_resource_attrs(
            {telemetry.ENGINE_KIND_ATTR: str(engine_type)}
        )

        # set default settings for selected engine type
        if dataflow_traces is None:
            dataflow_traces = engine_type.has_dataflow_traces

        if max_memory is None:
            max_memory = engine_type.default_max_memory()

        if interfile_timeout is None:
            interfile_timeout = engine_type.default_interfile_timeout

        engine_version = semgrep.__VERSION__
        if engine_type.is_pro:
            console.print(Padding(Title("Engine", order=2), (1, 0, 0, 0)))
            if run_secrets:
                console.print("Semgrep Secrets requires Semgrep Pro Engine")
            if engine_type.check_if_installed():
                engine_version = engine_type.get_pro_version()
                console.print(
                    f"Using Semgrep Pro Version: [bold]{engine_version}[/bold]",
                    markup=True,
                )
                console.print(
                    f"Installed at [bold]{engine_type.get_binary_path()}[/bold]",
                    markup=True,
                    soft_wrap=True,
                )
            else:
                run_install_semgrep_pro()

        log.info(
            "scan engine selected",
            **{
                "engine.kind": engine_type.name.lower(),
                "engine.version": engine_version,
                "engine.path": str(engine_type.get_binary_path()),
                "engine.selection.reason": (
                    "secrets.requires.pro" if run_secrets else "scan.configuration"
                ),
            },
        )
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
        )
        # Resolve nosemgrep handling. An explicit --enable-nosem/--disable-nosem
        # on the command line always wins, so the config value is ignored. When
        # neither flag was passed, honor the org-wide nosemgrep_disabled setting
        # the app sent in the scan config.
        nosem_flag_passed = (
            ctx.get_parameter_source("enable_nosem")
            != click.core.ParameterSource.DEFAULT
        )
        if not nosem_flag_passed and scan_handler and scan_handler.nosemgrep_disabled:
            enable_nosem = False

        output_handler = OutputHandler(
            output_settings, disable_nosem=(not enable_nosem)
        )

        per_product_excludes = {
            product: [*exclude] if exclude else [] for product in ALL_PRODUCTS
        }
        excludes_from_app = (
            {
                product: [ignore.value for ignore in ignores]
                for product, ignores in scan_handler.ignore_patterns.value.items()
            }
            if scan_handler
            else None
        )
        additional_exclude_paths = get_exclude_paths(excludes_from_app)
        for product in ALL_PRODUCTS:
            per_product_excludes[product].extend(additional_exclude_paths[product])

        scanning_root = os.curdir
        if subdir:
            scanning_root += f"/{subdir}"

        # use the app's suggested git merge base if available, otherwise use the
        # one we've calculated from the environment
        final_baseline_commit: str | None = None
        if not baseline_commit and scan_handler and scan_handler.project_merge_base:
            logger.info(
                f"\n  Using app provided merge base for diff scans: {scan_handler.project_merge_base}"
            )
            final_baseline_commit = scan_handler.project_merge_base
        else:
            if metadata.merge_base_ref:
                logger.info(
                    f"\n  Using git merge base detected from environment for diff scans: {metadata.merge_base_ref}"
                )
            final_baseline_commit = metadata.merge_base_ref

        log.info(
            "scan baseline selected" if final_baseline_commit else "full scan selected",
            **{
                "scan.mode": "diff" if final_baseline_commit else "full",
                "baseline.commit": final_baseline_commit,
                "baseline.source": (
                    "app"
                    if not baseline_commit
                    and scan_handler
                    and scan_handler.project_merge_base
                    else (
                        "argument"
                        if baseline_commit
                        else "environment"
                        if final_baseline_commit
                        else None
                    )
                ),
            },
        )
        # If we record this metadata any earlier then we may trigger merge base
        # reef code before we normally do
        state.telemetry.add_resource_attrs(metadata.to_otel_attrs())
        autofix_behavior = (
            AutofixBehavior.REPORT
            if scan_handler and scan_handler.autofix
            else AutofixBehavior.IGNORE
        )

        # rules_string is assigned only from ScanHandler.rules, i.e.
        # ScanResponse.config.rules returned by the App start-scan flow.
        # For that path, skip all CLI-side rule pre-validation; the scan
        # subprocess parses the same rules before matching, so doing it here
        # would just validate the cloud rules twice.
        if rules_string is not None:
            effective_validation_mode = RuleValidationMode.NONE
        else:
            effective_validation_mode = validation_mode

        # Base arguments for actually running the scan. This is done here so we can
        # re-use this in the event we need to perform a second scan. Currently the
        # only case for this is a separate "historical" scan, where we scan the git
        # history for secrets. This must be split since the targeting logic for the
        # historical scans is entirely in pro, but otherwise here is still
        # performed by the python. Once osemgrep is complete we need only combine
        # the two target lists and perform one scan.
        run_scan_args = {
            "engine_type": engine_type,
            "run_secrets": run_secrets,
            "disable_secrets_validation": disable_secrets_validation_flag,
            "compute_secret_hash": compute_secret_hash_flag
            or bool(scan_handler and scan_handler.compute_secret_hash),
            "output_handler": output_handler,
            "scanning_roots": [scanning_root],
            "pattern": None,
            "lang": None,
            "rules_string": rules_string,
            "config_strs": config,
            "validation_mode": effective_validation_mode,
            "no_rewrite_rule_ids": (not rewrite_rule_ids),
            "rewrite_rule_ids_relative_to_config": (
                rewrite_rule_ids_relative_to_config
            ),
            "dump_command_for_core": dump_command_for_core,
            "jobs": jobs,
            "include": include,
            "exclude": per_product_excludes,
            "exclude_rule": exclude_rule,
            "exclude_binary_files": exclude_binary_files,
            "max_target_bytes": max_target_bytes,
            "autofix": autofix_behavior,
            "write_to_tr_cache": not dry_run,
            # Determine whether or not we will sort ignored matches into the
            # `kept` category of FilteredMatches.
            # If there are multiple outputs and any request to keep_ignores
            # then all outputs keep the ignores. The only output format that
            # keep ignored matches currently is sarif.
            "disable_nosem": not enable_nosem or output_handler.keep_ignores(),
            "no_git_ignore": (not use_git_ignore),
            "timeout": timeout,
            "max_memory": max_memory,
            "interfile_timeout": interfile_timeout,
            "trace": trace,
            "trace_endpoint": trace_endpoint,
            "profile": profile,
            "timeout_threshold": timeout_threshold,
            "skip_unknown_extensions": (not scan_unknown_extensions),
            "allow_untrusted_validators": allow_untrusted_validators,
            "secrets_timeout": secrets_timeout,
            "optimizations": optimizations,
            "baseline_commit": final_baseline_commit,
            "baseline_commit_is_mergebase": True,
            "capture_core_stderr": capture_core_stderr,
            "allow_local_builds": allow_local_builds,
            "x_parmap": x_parmap,
            "enable_transitive_reachability": (
                scan_handler.transitive_reachability_enabled
                if scan_handler
                else enable_transitive_reachability
            ),
            # flag-only: emitting dependency paths is controlled by the CLI flag,
            # not by any platform/deployment setting
            "x_dependency_paths": x_dependency_paths,
            "x_pro_naming": x_pro_naming,
            "x_run_taint_once": x_run_taint_once,
            "dump_rule_partitions_params": dump_rule_partitions_params,
            "ptt_enabled": scan_handler.ptt_enabled if scan_handler else False,
            "gradle_module_attribution": gradle_module_attribution
            or (scan_handler.gradle_module_attribution if scan_handler else False),
            "resolve_all_deps_in_diff_scan": (
                scan_handler.resolve_all_deps_in_diff_scan if scan_handler else False
            ),
            "run_symbol_analysis": (
                scan_handler.symbol_analysis if scan_handler else False
            ),
            "fips_mode": scan_handler.fips_mode if scan_handler else False,
            "semgrepignore_filename": x_semgrepignore_filename,
            "x_group_taint_rules": x_group_taint_rules,
            "x_dump_symbol_analysis": x_dump_symbol_analysis,
            **({"x_mem_policy": x_mem_policy} if x_mem_policy else {}),
            "x_dump_subprojects_and_exit": x_dump_subprojects_and_exit,
            "x_computed_dependencies_dir": x_computed_dependencies_dir,
            "code_enabled": (
                "sast" in scan_handler.enabled_products if scan_handler else None
            ),
            # deferring to the scan handler keeps this in sync with the value
            # that decides whether skipped subprojects are reported to the app
            "is_partial_scan": (
                scan_handler.is_partial_scan
                if scan_handler
                else bool(x_partial_scan_rule_ids)
            ),
        }

        try:
            start = time.time()

            if scan_handler:
                if not scan_handler.enabled_products:
                    raise SemgrepError(
                        "No products are enabled for this organization. Please enable a product in the Settings > Deployment tab of Semgrep Cloud Platform or reach out to support@semgrep.com for assistance."
                    )

            # TODO? we're not passing time_flag below (or matching_explanations),
            # is it intended?
            (
                filtered_matches_by_rule,
                semgrep_errors,
                renamed_targets,
                ignore_log,
                filtered_rules,
                profiler,
                output_extra,
                shown_severities,
                dependencies,
                dependency_parser_errors,
                _executed_rule_count,
                _missed_rule_count,
                all_subprojects,
                sca_symbol_analysis,
                changed_dependency_sources,
            ) = semgrep.run_scan.run_scan(
                **run_scan_args  # type: ignore
            )
        except SemgrepError as e:
            # We place output_handler calls after scan_handler calls
            # because the output handler may raise an exception further
            # for the top-level error handler to handle.
            #
            # We'd still like scan_handler to notify the app for failures
            # so we do it before calling output handler.
            if isinstance(e, SemgrepError):
                exit_code = e.code
            else:
                exit_code = FATAL_EXIT_CODE

            semgrep_commands_ci_span.set_attribute("scan.cli_exitcode", exit_code)
            if scan_handler:
                scan_handler.report_failure(exit_code)

            output_handler.handle_semgrep_errors([e])
            output_handler.output(
                {},
                all_targets_acc=TargetInfoAccumulator(),
                filtered_rules=[],
            )
            logger.info(f"Encountered error when running rules: {e}")
            log.error(
                "scan execution failed",
                **{
                    "exit.code": exit_code,
                    "error.type": type(e).__name__,
                    "error.message": str(e),
                },
            )

            sys.exit(exit_code)

        # With --no-suppress-errors, a subproject whose dependency resolution
        # failed (or is known to be incomplete) fails the scan, like other
        # errors that flag surfaces.
        #
        # An admin can force errors to be suppressed. That is checked here, on
        # the scan handler, because it is only known once the scan has started.
        # (The override near the top of this function runs before that, so it
        # does not take effect.)
        #
        # This only applies when local builds are allowed, since that is how a
        # build fails or comes back incomplete. Without them nothing changes,
        # even if a lockfile fails to parse. With them, any failed resolution
        # counts, including a lockfile that fails to parse entirely.
        #
        # It is also skipped for --internal-ci-scan-results, where the results
        # are not output through `output_handler`, so other errors never fail
        # the run either.
        #
        # And it is skipped for Semgrep Managed Scanning (SMS) scans. The SMS
        # agent always passes --no-suppress-errors (and --allow-local-builds
        # when enabled), so nobody opted in, and it reports any exit code other
        # than 0 or 1 as a failed job. SMS scans are recognized by their scan
        # id, which is how the CLI already identifies them to the app.
        errors_suppressed = state.error_handler.suppress_errors or bool(
            scan_handler and scan_handler.always_suppress_errors
        )
        resolution_failures = (
            find_resolution_failures(all_subprojects)
            if allow_local_builds
            and not errors_suppressed
            and not internal_ci_scan_results
            and not state.env.sms_scan_id
            else []
        )
        failed_subprojects = ""
        scan_failure_reason = None
        if resolution_failures:
            failed_subprojects = (
                f"{len(resolution_failures)} "
                f"subproject{'s' if len(resolution_failures) != 1 else ''}"
            )
            scan_failure_reason = (
                f"dependency resolution failed for {failed_subprojects}"
            )
            # Logged here, not with the exit code at the end, so that it is not
            # lost if `output_handler.output` raises because of another error.
            logger.error(f"  Dependency resolution failed for {failed_subprojects}:")
            for failure in resolution_failures:
                logger.error(f"    - {failure.describe()}")
            # So that the JSON (and other structured) output says why the scan
            # failed, not only the exit code.
            output_handler.record_dependency_resolution_errors(
                [
                    error
                    for failure in resolution_failures
                    for error in _resolution_failure_errors(failure)
                ]
            )

        # Run a separate scan for historical. This is due to the split in how the
        # file targeting works. If file targeting could all be handled in the same
        # place we wouldn't need this seprarately. There are some benefits
        # (e.g., separate progress bar), but it would simplify output logic if we
        # simply had one "scan".
        run_historical_secrets_scan = (
            run_secrets and scan_handler and scan_handler.historical_config.enabled
        ) or historical_secrets

        if run_historical_secrets_scan and metadata.merge_base_ref:
            log.info(
                "historical scanning is not supported for diff scans",
                **{
                    "scan.phase": "historical",
                    "scan.skip.reason": "diff.scan",
                    "baseline.commit": metadata.merge_base_ref,
                },
            )
            logger.info(
                f"Historical scanning was enabled, but is not yet supported on diff scans."
            )
        elif run_historical_secrets_scan and not any(
            isinstance(rule.product.value, out.Secrets) for rule in filtered_rules
        ):
            log.info(
                "skipping historical secrets scan because no secrets rules remain",
                **{
                    "scan.phase": "historical",
                    "scan.skip.reason": "no.secrets.rules",
                },
            )
            logger.info(
                "Historical scanning was enabled, but no Secrets rules are configured."
            )
        elif run_historical_secrets_scan:
            with bound_contextvars(**{"scan.phase": "historical"}):
                try:
                    console.print(Title("Secrets Historical Scan"))

                    (
                        historical_filtered_matches_by_rule,
                        historical_semgrep_errors,
                        # Don't care about historically renamed targets
                        # Seems like this is just ignored by app anyway.
                        _historical_renamed_targets,
                        # Only used in metrics; too noisy for now.
                        _historical_ignore_log,
                        historical_filtered_rules,
                        # For metrics; not yet sent.
                        _historical_profiler,
                        # Wrapper for some extra info; not currently sent for
                        # historical scans.
                        _historical_output_extra,
                        # Severity filtering should be the same, since the same
                        # settings have been passed. So we can just use the "normal"
                        # shown_severities.
                        _historical_shown_severities,
                        # Not relevant for secrets.
                        _historical_dependencies,
                        _historical_dependency_parser_errors,
                        # Usage limits currently only consider last 90 days.
                        _executed_rule_count,
                        _missed_rule_count,
                        _historical_all_subprojects,
                        _sca_symbol_analysis,
                        _changed_dependency_sources,
                    ) = semgrep.run_scan.run_scan(
                        **run_scan_args,  # type: ignore
                        historical_secrets=True,
                        record_scan_product_attrs=False,
                        record_metrics=False,
                    )

                    for key, value in historical_filtered_matches_by_rule.kept.items():
                        filtered_matches_by_rule.kept[key].extend(value)

                    semgrep_errors.extend(historical_semgrep_errors)
                    existing_rule_ids = {rule.id for rule in filtered_rules}
                    filtered_rules.extend(
                        rule
                        for rule in historical_filtered_rules
                        if rule.id not in existing_rule_ids
                    )

                except SemgrepError as e:
                    # We know the non-historical scan completed successfully (since
                    # otherwise the program would exit), so we can just inform the
                    # user of the issue here.
                    output_handler.handle_semgrep_errors([e])
                    logger.info(
                        f"Encountered error when running rules for historical scan: {e}"
                    )
                    logger.info(f"Finalizing non-historical results")
                    log.error(
                        "historical scan failed; finalizing current scan results",
                        **{"error.type": type(e).__name__, "error.message": str(e)},
                    )

        total_time = time.time() - start

        # Split up rules into respective categories:
        blocking_rules: List[Rule] = []
        nonblocking_rules: List[Rule] = []
        for rule in filtered_rules:
            if "r2c-internal-cai" in rule.id:
                pass
            elif rule.from_transient_scan:
                pass
            elif rule.is_blocking:
                blocking_rules.append(rule)
            else:
                nonblocking_rules.append(rule)

        # Split up matches into respective categories
        non_cai_matches_by_rule: RuleMatchMap = defaultdict(list)
        blocking_matches: List[RuleMatch] = []
        nonblocking_matches: List[RuleMatch] = []

        # Remove the prev scan matches by the rules that are in the current scan
        # Done before the next loop to avoid interfering with ignore logic
        removed_prev_scan_matches = {
            rule: [match for match in matches]
            for rule, matches in filtered_matches_by_rule.kept.items()
            if (not rule.from_transient_scan)
        }

        if scan_handler:
            removed_prev_scan_matches = _filter_app_ignored_matches(
                removed_prev_scan_matches,
                scan_handler.skipped_syntactic_ids,
                scan_handler.skipped_match_based_ids,
            )

        for rule, matches in removed_prev_scan_matches.items():
            for match in matches:
                # CAI (r2c-internal-cai-*) findings are uploaded to the
                # Semgrep App via filtered_matches_by_rule but excluded
                # from local exit code and CLI output.
                if "r2c-internal-cai" in rule.id:
                    continue
                non_cai_matches_by_rule[rule].append(match)
                # Nosemgrep-suppressed matches must not be bucketed as
                # blocking/nonblocking (they should not fail the scan), but
                # they still reach output_handler.output() above so the
                # SARIF formatter can emit them with `suppressions` entries.
                is_suppressed = enable_nosem and match.match.extra.is_ignored
                if not is_suppressed:
                    applicable_result_list = (
                        blocking_matches if match.is_blocking else nonblocking_matches
                    )
                    applicable_result_list.append(match)

        num_nonblocking_findings = len(nonblocking_matches)
        num_blocking_findings = len(blocking_matches)
        filtered_rules = [*blocking_rules, *nonblocking_rules]

        # After computing the number of blocking/non-blocking findings, here
        # is were the cli comes up with the suggested exit code that we send
        # to the semgrep app
        #
        # NOTE: this is not the exit code the cli will use to exit with, as
        # the cli depends on the apps response to compute its own exit code!
        cli_suggested_exit_code = 1 if num_blocking_findings > 0 else 0

        if scan_handler is None:
            # This is a slightly weird case, where we're running `semgrep ci` while logged out with an explicitly provided config
            # There's no app to report to, so we just print the results immediately
            if not internal_ci_scan_results:
                output_handler.output(
                    non_cai_matches_by_rule,
                    all_targets_acc=output_extra.all_targets,
                    engine_type=engine_type,
                    ignore_log=ignore_log,
                    profiler=profiler,
                    filtered_rules=filtered_rules,
                    extra=output_extra,
                    severities=shown_severities,
                    is_ci_invocation=True,
                    print_summary=False,
                    all_subprojects=all_subprojects,
                    scan_failure_reason=scan_failure_reason,
                )

            if not resolution_failures:
                logger.info("CI scan completed successfully.")

        # Collect paths that failed to scan (timeout, OOM, etc.)
        skipped_paths: set[Path] = set()
        for err in semgrep_errors:
            if isinstance(err, SemgrepCoreError) and err.is_scan_failure():
                if err.core.location and err.core.location.path:
                    fpath = Path(err.core.location.path.value)
                    logger.info(f"Skipping {fpath} due to scan failures. Error: {err}")
                    skipped_paths.add(fpath)

        complete_result: out.CiScanCompleteResponse | None = None
        contributions = semgrep.rpc_call.contributions()
        if scan_handler:
            # Before we finish the scan, let's upload our symbol analysis if we have it.
            # This is "scan-adjacent information", which is information we want to save,
            # but doesn't really have to do with the meat of the scan (findings, etc).
            # We upload it separately, and outsource to `osemgrep` so we don't duplicate
            # the implementation.
            #
            # This upload takes place before findings are reported to the app via the
            # /complete endpoint, so that the symbol analysis is available by the time
            # the dependencies are processed.
            if scan_handler.symbol_analysis and scan_handler.scan_id and token:
                with Progress(
                    TextColumn("  {task.description}"),
                    SpinnerColumn(spinner_name="simpleDotsScrolling"),
                    console=console,
                ) as progress_bar:
                    upload_task = progress_bar.add_task("Uploading symbol analysis")

                    if sca_symbol_analysis is not None:
                        for subproject_symbol_analysis in sca_symbol_analysis:
                            manifest = subproject_symbol_analysis.manifest
                            manifest_path = manifest.path if manifest else None

                            lockfile = subproject_symbol_analysis.lockfile
                            lockfile_path = lockfile.path if lockfile else None

                            try:
                                semgrep.rpc_call.upload_subproject_symbol_analysis(
                                    token,
                                    scan_handler.scan_id,
                                    manifest_path,
                                    lockfile_path,
                                    subproject_symbol_analysis.symbol_analysis,
                                )
                            except Exception as e:
                                logger.error(f"Failed to upload symbol analysis: {e}")

                    progress_bar.update(upload_task, completed=100)

            with Progress(
                TextColumn("  {task.description}"),
                SpinnerColumn(spinner_name="simpleDotsScrolling"),
                console=console,
            ) as progress_bar:
                complete_result = scan_handler.report_findings(
                    matches_by_rule=filtered_matches_by_rule,
                    rules=filtered_rules,
                    targets=output_extra.all_targets.targets,
                    skipped_paths=skipped_paths,
                    renamed_targets=renamed_targets,
                    ignored_targets=ignore_log.unsupported_lang_paths(
                        product=SAST_PRODUCT
                    ),
                    cli_suggested_exit_code=cli_suggested_exit_code,
                    parse_rate=output_extra.parsing_data,
                    total_time=total_time,
                    commit_date=metadata.commit_datetime,
                    lockfile_dependencies=dependencies,
                    dependency_parser_errors=dependency_parser_errors,
                    changed_dependency_sources=changed_dependency_sources,
                    all_subprojects=all_subprojects,
                    contributions=contributions,
                    engine_requested=engine_type,
                    progress_bar=progress_bar,
                    disable_nosem=(not enable_nosem),
                )
            app_blocked_mids = set()
            if (
                complete_result.app_block_override
                and len(complete_result.app_blocking_match_based_ids) > 0
            ):
                num_blocking_findings = 0
                num_nonblocking_findings = 0
                app_blocked_mids = set(
                    [x.value for x in complete_result.app_blocking_match_based_ids]
                )
                for matches in non_cai_matches_by_rule.values():
                    for i in range(len(matches)):
                        if matches[i].match_based_id in app_blocked_mids:
                            matches[i] = evolve(matches[i], blocked_by_app=True)

                        if matches[i].is_blocking:
                            num_blocking_findings += 1
                        else:
                            num_nonblocking_findings += 1

            if not internal_ci_scan_results:
                output_handler.output(
                    non_cai_matches_by_rule,
                    all_targets_acc=output_extra.all_targets,
                    engine_type=engine_type,
                    ignore_log=ignore_log,
                    profiler=profiler,
                    filtered_rules=filtered_rules,
                    extra=output_extra,
                    severities=shown_severities,
                    is_ci_invocation=True,
                    print_summary=False,
                    all_subprojects=all_subprojects,
                    scan_failure_reason=scan_failure_reason,
                )

            if not resolution_failures:
                logger.info("CI scan completed successfully.")

            if internal_ci_scan_results:
                # console.print() would go to stderr; here we print() directly to stdout
                print(
                    json.dumps(
                        (
                            scan_handler.ci_scan_results.to_json()
                            if scan_handler.ci_scan_results
                            else {}
                        ),
                        sort_keys=True,
                        default=lambda x: x.to_json(),
                    )
                )

            # These logs are not relevant when dry running
            if not dry_run:
                if complete_result.success:
                    logger.info("  View results in Semgrep Cloud Platform:")
                else:
                    logger.info(
                        "  Semgrep Cloud Platform is still processing the results of the scan, they will be available soon:"
                    )

                ref_if_available = f"&ref={metadata.branch}" if metadata.branch else ""
                result_paths = {
                    "sast": "findings",
                    "sca": "supply-chain/vulnerabilities",
                    "secrets": "secrets",
                }
                log.info(
                    "scan result links available",
                    **{
                        "scan.results.ready": complete_result.success,
                        "scan.results.urls": {
                            product: f"{state.env.semgrep_url}/orgs/{scan_handler.deployment_name}/{path}?repo={metadata.repo_display_name}{ref_if_available}"
                            for product, path in result_paths.items()
                            if product in scan_handler.enabled_products
                        },
                    },
                )
                if "sast" in scan_handler.enabled_products:
                    logger.info(
                        f"    {state.env.semgrep_url}/orgs/{scan_handler.deployment_name}/findings?repo={metadata.repo_display_name}{ref_if_available}"
                    )
                if "sca" in scan_handler.enabled_products:
                    logger.info(
                        f"    {state.env.semgrep_url}/orgs/{scan_handler.deployment_name}/supply-chain/vulnerabilities?repo={metadata.repo_display_name}{ref_if_available}"
                    )
                if "secrets" in scan_handler.enabled_products:
                    logger.info(
                        f"    {state.env.semgrep_url}/orgs/{scan_handler.deployment_name}/secrets?repo={metadata.repo_display_name}{ref_if_available}"
                    )

        # Although the cli came up with a suggested exit code, we could still
        # exit with a different exit code, as the cli depends on the app to
        # compute its own exit code.
        audit_mode = metadata.event_name in audit_on

        # The app is saying that some specific findings are blocking
        app_policy_block = (
            complete_result
            and complete_result.app_block_override
            and complete_result.app_blocking_match_based_ids
        )

        # The app is saying that there is some other reason for blocking (currently only ever used for SCA license scanning)
        app_other_block = (
            complete_result
            and complete_result.app_block_override
            and complete_result.app_block_reason
        )

        if resolution_failures:
            # This takes precedence over findings, and audit mode does not turn
            # it into a success: audit mode only relaxes blocking findings.
            # Other errors raised by `output_handler.output` behave the same.
            #
            # NOTE: the app is not told about this exit code. Like those other
            # errors, it is decided once /complete has already been sent with
            # `cli_suggested_exit_code`.
            logger.error(
                f"  Dependency resolution failed for {failed_subprojects}, so "
                f"exiting with code {FATAL_EXIT_CODE} (--no-suppress-errors is set)"
            )
            if cli_suggested_exit_code == 1 or app_policy_block:
                logger.info(
                    "  There are also findings for blocking rules, but the dependency resolution failure takes precedence"
                )
            if app_other_block and not audit_mode:
                assert (
                    complete_result is not None
                )  # Here to appease mypy. This must be true by the definition of `app_other_block`
                logger.info(
                    f"  semgrep.dev is also suggesting a non-zero exit code ({complete_result.app_block_reason})"
                )
            exit_code = FATAL_EXIT_CODE
            exit_reason = "dependency.resolution.failed"
        elif cli_suggested_exit_code == 1 or app_policy_block:
            if audit_mode:
                logger.info(
                    f"  Audit mode is on for {metadata.event_name}, so exiting with code 0 even if matches found",
                )
                exit_code = 0
                exit_reason = "audit.mode"
            else:
                exit_code = 1
                exit_reason = "blocking.findings"
                logger.info("  Has findings for blocking rules so exiting with code 1")
                if app_other_block:
                    assert (
                        complete_result is not None
                    )  # Here to appease mypy. This must be true by the definition of `app_other_block`
                    logger.info(complete_result.app_block_reason)
        else:
            if app_other_block and not audit_mode:
                # When the app causes the CLI to block for SCA license reasons, we need to make
                # it clear to the user that there is a reason for the block, but when
                # the app causes the CLI to block because of certain findings, we already
                # display them as blocking, so there's no need to say
                # "we blocked because the app said these are blocking"
                assert (
                    complete_result is not None
                )  # Here to appease mypy. This must be true by the definition of `app_other_block`
                logger.info(
                    f"  semgrep.dev is suggesting a non-zero exit code ({complete_result.app_block_reason})"
                )
                exit_code = 1
                exit_reason = "app.policy"
            else:
                logger.info("  No blocking findings so exiting with code 0")
                exit_code = 0
                exit_reason = "no.blocking.findings"

        if enable_version_check:
            from semgrep.app.version import version_check

            version_check()

        log.log(
            logging.ERROR if resolution_failures else logging.INFO,
            "ci scan completed" if not resolution_failures else "ci scan failed",
            **{
                "scan.findings.count": num_nonblocking_findings + num_blocking_findings,
                "scan.findings.blocking.count": num_blocking_findings,
                "scan.findings.nonblocking.count": num_nonblocking_findings,
                "scan.audit.enabled": audit_mode,
                "exit.code": exit_code,
                "exit.reason": exit_reason,
                "scan.app.block.reason": (
                    complete_result.app_block_reason if complete_result else None
                ),
            },
        )
        semgrep_commands_ci_span.set_attribute("scan.cli_exitcode", exit_code)
        sys.exit(exit_code)
