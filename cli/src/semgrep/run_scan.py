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
# Running a semgrep scan and returning a structured result (RuleMatchMap,
# List[SemgrepError], etc.). Most of the CLI arguments processing is done
# in commands/scan.py (but some of the CLI argument sanity checking is
# still done here).
#
# old: this file used to be the entry point of semgrep but became a regular
# file when we introduced semgrep commands (e.g., scan, login). This file
# is now called from commands/scan.py and commands/ci.py instead.
# old: this file used to be called semgrep_main.py
#
import dataclasses
import enum
import json
import os
import sys
import time
import traceback
from io import StringIO
from os import environ
from pathlib import Path
from sys import getrecursionlimit
from sys import setrecursionlimit
from typing import Any
from typing import Collection
from typing import Dict
from typing import FrozenSet
from typing import Iterable
from typing import List
from typing import Mapping
from typing import Optional
from typing import Sequence
from typing import Set
from typing import Tuple
from typing import Union

from boltons.iterutils import partition
from rich.progress import MofNCompleteColumn
from rich.progress import Progress
from rich.progress import SpinnerColumn
from rich.progress import TextColumn
from structlog.contextvars import bound_contextvars

import semgrep.scan_report as scan_report
import semgrep.semgrep_interfaces.semgrep_output_v1 as out
from semdep.parsers.util import DependencyParserError
from semgrep import __VERSION__
from semgrep import telemetry
from semgrep.autofix import apply_fixes
from semgrep.config_resolver import Config
from semgrep.config_resolver import ConfigLoader
from semgrep.console import console
from semgrep.constants import DEFAULT_TIMEOUT
from semgrep.constants import MemoryPolicy
from semgrep.constants import OutputFormat
from semgrep.constants import TOO_MUCH_DATA
from semgrep.core_runner import CoreRunner
from semgrep.dependency_aware_rule import dependencies_range_match_any
from semgrep.dependency_aware_rule import parse_depends_on_yaml
from semgrep.dependency_aware_rule import SubprojectDependencyIndex
from semgrep.dependency_path import DependencyParentIndex
from semgrep.engine import EngineType
from semgrep.error import InvalidScanningRootError
from semgrep.error import MISSING_CONFIG_EXIT_CODE
from semgrep.error import select_real_errors
from semgrep.error import SemgrepCoreError
from semgrep.error import SemgrepError
from semgrep.exclude_rules import filter_exclude_rule
from semgrep.git import BaselineHandler
from semgrep.git import get_project_url
from semgrep.metrics import Metrics
from semgrep.nosemgrep import filter_ignored
from semgrep.output import DEFAULT_SHOWN_SEVERITIES
from semgrep.output import OutputHandler
from semgrep.output import OutputSettings
from semgrep.output_extra import OutputExtra
from semgrep.parsing_data import ParsingData
from semgrep.profile_manager import ProfileManager
from semgrep.resolve_subprojects import compute_sca_reachability_targets
from semgrep.resolve_subprojects import dump_subprojects_and_exit
from semgrep.resolve_subprojects import resolve_subprojects
from semgrep.rpc import RpcSession
from semgrep.rpc_call import dump_rule_partitions
from semgrep.rule import Rule
from semgrep.rule_lang import RuleValidationMode
from semgrep.rule_match import RuleMatches
from semgrep.rule_match import RuleMatchMap
from semgrep.semgrep_interfaces.semgrep_metrics import Any_ as AnySecretsOrigin
from semgrep.semgrep_interfaces.semgrep_metrics import CodeConfig
from semgrep.semgrep_interfaces.semgrep_metrics import SecretsConfig
from semgrep.semgrep_interfaces.semgrep_metrics import SecretsOrigin
from semgrep.semgrep_interfaces.semgrep_metrics import Semgrep as SemgrepSecretsOrigin
from semgrep.semgrep_interfaces.semgrep_metrics import SupplyChainConfig
from semgrep.semgrep_interfaces.semgrep_output_v1 import Ecosystem
from semgrep.semgrep_interfaces.semgrep_output_v1 import Product
from semgrep.semgrep_types import JOIN_MODE
from semgrep.semgrep_types import Language
from semgrep.simple_profiling import profiling
from semgrep.simple_profiling import simple_profiling
from semgrep.state import get_state
from semgrep.state import SemgrepState
from semgrep.structured_logging import log
from semgrep.structured_logging import log_phase
from semgrep.subproject import DependencyResolutionConfig
from semgrep.subproject import get_all_source_files
from semgrep.subproject import iter_found_dependencies
from semgrep.subproject import make_dependencies_by_source_path
from semgrep.symbol_analysis import count_subprojects_for_symbol_analysis
from semgrep.symbol_analysis import dump_symbol_analysis_and_exit
from semgrep.symbol_analysis import run_subproject_symbol_analysis
from semgrep.symbol_analysis import SubprojectSymbolAnalysis
from semgrep.target_manager import FileTargetingLog
from semgrep.target_manager import SAST_PRODUCT
from semgrep.target_manager import TargetManager
from semgrep.target_mode import TargetModeConfig
from semgrep.types import FilteredMatches
from semgrep.types import fpaths_of_targets
from semgrep.types import Target
from semgrep.types import TargetAccumulator
from semgrep.types import TargetInfo
from semgrep.types import TargetInfoAccumulator
from semgrep.util import flatten
from semgrep.util import unit_str
from semgrep.verbose_logging import getLogger

logger = getLogger(__name__)

##############################################################################
# Helper functions
##############################################################################


# Some of the lockfile parsers are defined recursively
# This does not play well with python's conservative recursion limit, so we
# manually increase
def adjust_python_recursion_limit() -> None:
    if "SEMGREP_PYTHON_RECURSION_LIMIT_INCREASE" in environ:
        recursion_limit_increase = int(
            environ["SEMGREP_PYTHON_RECURSION_LIMIT_INCREASE"]
        )
    else:
        recursion_limit_increase = 500
    setrecursionlimit(getrecursionlimit() + recursion_limit_increase)


# This is used for testing and comparing with osemgrep.
def list_targets_and_exit(
    target_manager: TargetManager, product: out.Product, long_format: bool = False
) -> None:
    targets = target_manager.get_files_for_language(lang=None, product=product)
    kept_targets = sorted(targets.kept, key=lambda x: x.fpath)
    for target in kept_targets:
        if long_format:
            print(f"selected {target.fpath}")
        else:
            print(f"{target.fpath}")
    if long_format:
        for path, reason in target_manager.ignore_log.list_skipped_paths_with_reason():
            print(f"ignored {path} [{reason}]")
    exit(0)


def dump_partitions_and_exit(
    rules: List[Rule], params: out.DumpRulePartitionsParams
) -> None:
    # Only Code is supported now, and anything that looks like SCA is filtered out.
    sca_product = out.Product(out.SCA())
    sca_rule_ids = [r.id for r in rules if r.product == sca_product]
    if sca_rule_ids:
        logger.warning(
            f"Skipping {len(sca_rule_ids)} Supply Chain rule(s). Not supported: "
            f"{', '.join(sca_rule_ids)}"
        )
        rules = [r for r in rules if r.product != sca_product]
    params.rules = out.RawJson({"rules": [r.raw for r in rules]})
    ok = dump_rule_partitions(params)
    if not ok:
        logger.error("An error occurred while dumping rule partitions.")
        sys.exit(2)
    logger.info(f"Successfully dumped rule partitions to {params.output_dir.value}")
    sys.exit(0)


def target_mode_conf(
    historical_secrets: bool,
    baseline_handler: Optional[BaselineHandler],
    engine_type: EngineType,
    target_manager: TargetManager,
) -> TargetModeConfig:
    if historical_secrets:
        return TargetModeConfig.historical_scan()
    elif baseline_handler is not None:
        return TargetModeConfig.diff_scan()
    else:
        return TargetModeConfig.whole_scan()


##############################################################################
# Error management
##############################################################################


def sanity_check_resolved_config(
    real_config_errors: List[SemgrepError], configs_obj: Config
) -> None:
    if len(real_config_errors) > 0:
        raise SemgrepError(
            f"invalid configuration file found ({len(real_config_errors)} configs were invalid)",
            code=MISSING_CONFIG_EXIT_CODE,
        )
    # NOTE: We should default to config auto if no config was passed in an
    # earlier step, but if we reach this step without a config, we emit the
    # error below.
    if len(configs_obj.valid) == 0:
        raise SemgrepError(
            """No config given. Run with `--config auto` or see https://semgrep.dev/docs/running-rules/ for instructions on running with a specific config""",
            code=MISSING_CONFIG_EXIT_CODE,
        )


def _raise_skipped_rule_validation_errors(
    errors: Sequence[SemgrepError],
    validation_mode: RuleValidationMode,
) -> None:
    """Preserve config-loading error semantics when pre-validation was skipped.

    When `validation_mode` is NONE we skip the Python-side schema check; rule
    schema errors then surface from the scan subprocess as RuleParseError.
    Convert those back into the config-style error before regular scan error
    handling so the historical missing-config exit code and error wording are
    preserved (matters in particular for the `semgrep ci` App-rules path).
    """
    if validation_mode is not RuleValidationMode.NONE:
        return

    rule_errors = [
        error
        for error in errors
        if isinstance(error, SemgrepCoreError)
        and isinstance(error.core.error_type.value, out.RuleParseError)
    ]
    if not rule_errors:
        return

    message = "\n".join(str(error) for error in rule_errors)
    raise SemgrepError(
        f"Invalid rule schema\n{message}",
        code=MISSING_CONFIG_EXIT_CODE,
    )


##############################################################################
# Logging
##############################################################################


@telemetry.trace()
def log_running_rules(
    configs_obj: Config,
    config_errors: Sequence[SemgrepError],
    filtered_rules: List[Rule],
) -> None:
    config_id_if_single = (
        list(configs_obj.valid.keys())[0] if len(configs_obj.valid) == 1 else ""
    )
    invalid_msg = (
        f"({unit_str(len(config_errors), 'config error')})"
        if len(config_errors)
        else ""
    )
    logger.verbose(
        f"running {len(filtered_rules)} rules from {unit_str(len(configs_obj.valid), 'config')} {config_id_if_single} {invalid_msg}".strip()
    )


@telemetry.trace()
def log_rules(filtered_rules: List[Rule], too_many_entries: int) -> None:
    experimental_rules, normal_rules = partition(
        filtered_rules, lambda rule: (isinstance(rule.severity.value, out.Experiment))
    )

    if logger.isEnabledFor(logger.VERBOSE_LOG_LEVEL):
        logger.verbose("Rules:")
        if too_many_entries > 0 and len(normal_rules) > too_many_entries:
            logger.verbose(TOO_MUCH_DATA)
        else:
            for ruleid in sorted(rule.id for rule in normal_rules):
                logger.verbose(f"- {ruleid}")

        if len(experimental_rules) > 0:
            logger.verbose("Experimental Rules:")
            if too_many_entries > 0 and len(experimental_rules) > too_many_entries:
                logger.verbose(TOO_MUCH_DATA)
            else:
                for ruleid in sorted(rule.id for rule in experimental_rules):
                    logger.verbose(f"- {ruleid}")


##############################################################################
# Metrics
##############################################################################


# TODO: group the diff scan params and secrets stuff in separate dataclasses
@telemetry.trace()
def add_metrics_part1(
    metrics: Metrics,
    project_url: Optional[str],
    engine_type: EngineType,
    configs: Sequence[str],
    configs_obj: Config,
    baseline_commit: Optional[str],
    run_secrets: bool,
    allow_untrusted_validators: bool,
    disable_secrets_validation: bool,
) -> None:
    # We determine if SAST / SCA is enabled based on the config str
    with_code_rules = configs_obj.with_code_rules
    with_supply_chain = configs_obj.with_supply_chain
    if metrics.is_enabled:
        metrics.add_project_url(project_url)
        metrics.add_integration_name(environ.get("SEMGREP_INTEGRATION_NAME"))
        metrics.add_configs(configs)
        metrics.add_engine_config(
            engine_type,
            CodeConfig() if with_code_rules else None,
            (
                SecretsConfig(
                    SecretsOrigin(AnySecretsOrigin())
                    if allow_untrusted_validators
                    else SecretsOrigin(SemgrepSecretsOrigin())
                )
                if run_secrets and not disable_secrets_validation
                else None
            ),
            SupplyChainConfig() if with_supply_chain else None,
        )
        metrics.add_is_diff_scan(baseline_commit is not None)


@telemetry.trace()
def add_metrics_part2(
    metrics: Metrics,
    filtered_rules: List[Rule],
    output_extra: OutputExtra,
    filtered_matches_by_rule: FilteredMatches,
    semgrep_errors: List[SemgrepError],
    profiler: ProfileManager,
    engine_type: EngineType,
) -> None:
    if metrics.is_enabled:
        metrics.add_rules(filtered_rules, output_extra.core.time)
        metrics.add_max_memory_bytes(output_extra.core.time)
        metrics.add_targets(output_extra.all_targets.targets, output_extra.core.time)
        metrics.add_findings(filtered_matches_by_rule)
        metrics.add_errors(semgrep_errors)
        metrics.add_profiling(profiler)
        metrics.add_parse_rates(output_extra.parsing_data)
        metrics.add_interfile_languages_used(output_extra.core.interfile_languages_used)


##############################################################################
# DiffScan
##############################################################################


@telemetry.trace()
def baseline_handler_opt(
    baseline_commit: Optional[str], baseline_commit_is_mergebase: bool
) -> Optional[BaselineHandler]:
    baseline_handler = None
    if baseline_commit:
        try:
            baseline_handler = BaselineHandler(
                baseline_commit, is_mergebase=baseline_commit_is_mergebase
            )
        except Exception:
            # Display a trace because we have no idea where the exn was raised.
            exception_with_trace: str = traceback.format_exc()
            raise SemgrepError(
                f"Exception in BaselineHandler initialization: {exception_with_trace}"
            )
    return baseline_handler


def _baseline_scan_failure_suppression_sets(
    baseline_errors: Sequence[SemgrepError],
) -> Tuple[Set[Path], Set[Tuple[Path, str]]]:
    """Paths where baseline scan failures make ``(rule, path)`` comparisons unreliable."""
    """Return two sets:
    - file_wide_paths: paths where the baseline scan failed without a specific rule
    - rule_scoped_path_and_rule: (path, rule_id) pairs where the baseline scan failed for that rule on that file
    """
    file_wide_paths: Set[Path] = set()
    rule_scoped_path_and_rule: Set[Tuple[Path, str]] = set()
    for err in baseline_errors:
        if not isinstance(err, SemgrepCoreError) or not err.is_scan_failure():
            continue
        loc = err.core.location
        if not loc or not loc.path or not (path_val := loc.path.value):
            continue
        path = Path(path_val)
        if (rule_id := err.core.rule_id) and rule_id.value:
            rule_scoped_path_and_rule.add((path, rule_id.value))
        else:
            file_wide_paths.add(path)
    return file_wide_paths, rule_scoped_path_and_rule


@telemetry.trace()
def remove_matches_in_baseline(
    head_matches_by_rule: RuleMatchMap,
    baseline_matches_by_rule: RuleMatchMap,
    file_renames: Dict[str, Path],
    baseline_errors: Sequence[SemgrepError],
) -> RuleMatchMap:
    """
    Remove the matches in head_matches_by_rule that also occur in baseline_matches_by_rule.

    Additionally drops head matches when the baseline scan could not produce
    reliable data for the comparison:

    - If a baseline scan failure has **no** ``rule_id`` (e.g. engine error tied
      only to the file), every finding on that path is suppressed as "cannot
      prove new".
    - If the failure **has** a ``rule_id`` (e.g. per-rule timeout), only findings
      for that rule on that path are suppressed; other rules on the same file
      are unchanged.
    """
    logger.verbose("Removing matches that exist in baseline scan")
    kept_matches_by_rule: RuleMatchMap = {}
    num_removed = 0
    num_suppressed_file_wide = 0
    num_suppressed_rule_scoped = 0
    (
        file_wide_paths,
        rule_scoped_path_and_rule,
    ) = _baseline_scan_failure_suppression_sets(baseline_errors)

    for rule, matches in head_matches_by_rule.items():
        if len(matches) == 0:
            continue
        baseline_matches = {
            match.ci_unique_key for match in baseline_matches_by_rule.get(rule, [])
        }
        kept = []
        for match in matches:
            if match.path in file_wide_paths:
                num_suppressed_file_wide += 1
            elif (match.path, rule.id) in rule_scoped_path_and_rule:
                num_suppressed_rule_scoped += 1
            elif match.get_path_changed_ci_unique_key(file_renames) in baseline_matches:
                num_removed += 1
            else:
                kept.append(match)
        kept_matches_by_rule[rule] = kept

    logger.verbose(
        f"Removed {unit_str(num_removed, 'finding')} that were in baseline scan"
    )
    n_suppressed = num_suppressed_file_wide + num_suppressed_rule_scoped
    if n_suppressed > 0:
        parts = []
        if num_suppressed_file_wide:
            parts.append(
                f"{unit_str(num_suppressed_file_wide, 'finding')} on file(s) where "
                "the baseline scan failed without a specific rule"
            )
        if num_suppressed_rule_scoped:
            parts.append(
                f"{unit_str(num_suppressed_rule_scoped, 'finding')} where the "
                "baseline scan failed for that rule on that file"
            )
        detail = "; ".join(parts)
        logger.info(
            f"Suppressed {unit_str(n_suppressed, 'finding')} from being reported as "
            f"new because baseline data was incomplete ({detail}). Re-run with a "
            "higher --timeout to evaluate them."
        )
    return kept_matches_by_rule


# TODO: group some params in separate dataclasses because ugly to have that many
# params, insane


@telemetry.trace()
def baseline_run(
    baseline_handler: BaselineHandler,
    baseline_commit: Optional[str],
    rule_matches_by_rule: RuleMatchMap,
    all_subprojects: List[Union[out.UnresolvedSubproject, out.ResolvedSubproject]],
    scanning_root_strings: FrozenSet[Path],
    target_mode_config: TargetModeConfig,
    output_extra: OutputExtra,
    include: Sequence[str],
    exclude: Mapping[out.Product, Sequence[str]],
    exclude_binary_files: bool,
    max_target_bytes: int,
    respect_git_ignore: bool,
    skip_unknown_extensions: bool,
    too_many_entries: int,
    respect_semgrepignore: bool,
    semgrepignore_filename: Optional[str],
    core_runner: CoreRunner,
    output_handler: OutputHandler,
    dump_command_for_core: bool,
    time_flag: bool,
    matching_explanations: bool,
    engine_type: EngineType,
    strict: bool,
    run_secrets: bool,
    disable_secrets_validation: bool,
    write_to_tr_cache: bool,
    fips_mode: bool,
    x_parmap: bool,
    dependency_resolution_config: DependencyResolutionConfig,
    sca_reachability_targets: Optional[
        Dict[Tuple[str, Language], FrozenSet[Target]]
    ] = None,
) -> RuleMatchMap:
    """
    Run baseline scan and return the updated rule_matches_by_rule with baseline matches removed.

    The baseline phase starts its own RPC session inside the baseline checkout
    instead of reusing the head scan's session; see the comment below.
    """
    findings_count = sum(
        len([match for match in matches if not match.from_transient_scan])
        for matches in rule_matches_by_rule.values()
    )
    log.info(
        "current version analysis completed",
        **{"scan.findings.count": findings_count},
    )
    logger.info(f"  Current version has {unit_str(findings_count, 'finding')}.")
    logger.info("")

    # The idea of the baseline scan is that we want to find out which of the
    # findings from the head commit that we just scanned are really "new", and
    # not already present on the baseline commit.
    # We don't want to bother scanning the entire project on the baseline
    # commit, because if we only found matches in one file of a huge monorepo
    # on our head commit scan, it would be a waste of time to scan the entire
    # monorepo on the baseline commit to find out which of those matches were
    # aleady present
    # To this end, the files we want to scan on the baseline commit are the
    # following:

    # All the files that had a match in the head commit
    paths_with_matches = list(
        {match.path for matches in rule_matches_by_rule.values() for match in matches}
    )
    baseline_targets = set(paths_with_matches)

    # For each dependency subproject, if we resolved it in the head commit,
    # and there was a match in any file associated with that subproject,
    # either a code file or a lockfile, we want to include the lockfile and
    # (if present) the manifest file of that subproject.
    # Instead of trying to compute this, we just include all the resolved
    # subprojects, which is guaranteed to include all the files we really need
    baseline_targets |= set(
        flatten(
            [
                get_all_source_files(x.info.dependency_source)
                for x in all_subprojects
                if isinstance(x, out.ResolvedSubproject)
            ]
        )
    )

    # If a file was renamed between the baseline commit and the head commit,
    # [baseline_handler.status.renamed] maps the new path to the old path
    # If a renamed file had matches in the head commit, we still want to
    # scan it in the baseline commit, so we add the original path of all
    # renamed files this technically includes more targets than necessary:
    # if `foo.py` is renamed to `bar.py`, and `bar.py` had no matches in the
    # head commit, we still scan `foo.py` in the baseline commit, but it seems
    # safer to not change this
    baseline_targets |= set(baseline_handler.status.renamed.values())

    # We want to *exclude* any files that were added between the baseline commit
    # and the head commit, because they won't exist on the baseline commit
    baseline_targets -= set(baseline_handler.status.added)

    if not paths_with_matches:
        log.info(
            "baseline scan skipped",
            **{"baseline.skip.reason": "no.current.findings"},
        )
        logger.info("Skipping baseline scan, because there are no current findings.")
    elif not baseline_targets:
        log.info(
            "baseline scan skipped",
            **{"baseline.skip.reason": "findings.only.in.added.files"},
        )
        logger.info(
            "Skipping baseline scan, because all current findings are in files that didn't exist in the baseline commit."
        )
    else:
        logger.info(f"Creating git worktree from '{baseline_commit}' to scan baseline.")
        baseline_handler.print_git_log()
        logger.info("")
        try:
            with (
                bound_contextvars(**{"scan.phase": "baseline"}),
                baseline_handler.baseline_context(),
                # A running RPC process keeps its original working directory.
                # Start this session after entering the baseline checkout so
                # relative paths resolve against the baseline, including when
                # a dirty checkout requires a separate worktree.
                RpcSession.start() as baseline_rpc_session,
            ):
                log.info(
                    "baseline worktree prepared",
                    **{"baseline.commit": baseline_commit},
                )
                rules_of_matches = [
                    rule for rule, matches in rule_matches_by_rule.items() if matches
                ]

                baseline_scanning_root_strings = scanning_root_strings
                baseline_target_mode_config = target_mode_config
                baseline_scanning_root_strings = frozenset(
                    Path(t)
                    for t in baseline_targets
                    if t.exists() and not t.is_symlink()
                )
                telemetry.record_phase_data(
                    telemetry.get_current_span(),
                    baseline_scanning_root_strings,
                    rules_of_matches,
                )
                baseline_target_manager = TargetManager(
                    scanning_root_strings=baseline_scanning_root_strings,
                    includes=include,
                    excludes=exclude,
                    exclude_binary_files=exclude_binary_files,
                    max_target_bytes=max_target_bytes,
                    # only target the paths that had a match, ignoring symlinks
                    # and non-existent files
                    respect_git_ignore=respect_git_ignore,
                    allow_unknown_extensions=not skip_unknown_extensions,
                    respect_semgrepignore=respect_semgrepignore,
                    semgrepignore_filename=semgrepignore_filename,
                )
                # Judge the head's unchanged files with the rules they were
                # scanned with at head (see run_rules).
                baseline_target_manager.sca_reachability_targets = (
                    sca_reachability_targets or {}
                )

                base_dependency_resolution_config = dataclasses.replace(
                    dependency_resolution_config, is_baseline_scan=True
                )

                (
                    baseline_rule_matches_by_rule,
                    baseline_semgrep_errors,
                    _,
                    _,
                    _,
                    _,
                    _,
                    _,
                ) = run_rules(
                    # only the rules that had a match
                    rules_of_matches,
                    baseline_target_manager,
                    baseline_target_mode_config,
                    core_runner,
                    output_handler,
                    dump_command_for_core,
                    time_flag,
                    matching_explanations,
                    engine_type,
                    strict,
                    base_dependency_resolution_config,
                    run_secrets,
                    disable_secrets_validation,
                    write_to_tr_cache=write_to_tr_cache,
                    fips_mode=fips_mode,
                    x_parmap=x_parmap,
                    rpc_session=baseline_rpc_session,
                )
                rule_matches_by_rule = remove_matches_in_baseline(
                    rule_matches_by_rule,
                    baseline_rule_matches_by_rule,
                    baseline_handler.status.renamed,
                    baseline_errors=baseline_semgrep_errors,
                )
                output_handler.handle_semgrep_errors(baseline_semgrep_errors)
        except Exception as e:
            raise SemgrepError(e)
    return rule_matches_by_rule


##############################################################################
# Join rules
##############################################################################


@telemetry.trace()
def adjust_matches_for_join_rules(
    rule_matches_by_rule: RuleMatchMap,
    join_rules: List[Rule],
    target_manager: TargetManager,
    allow_local_builds: bool,
    ptt_enabled: bool,
    output_handler: OutputHandler,
    fips_mode: bool,
) -> None:
    import semgrep.join_rule as join_rule

    for rule in join_rules:
        join_rule_matches, join_rule_errors = join_rule.run_join_rule(
            rule.raw,
            [scanning_root.path for scanning_root in target_manager.scanning_roots],
            allow_local_builds=allow_local_builds,
            ptt_enabled=ptt_enabled,
            fips_mode=fips_mode,
        )
        join_rule_matches_set = RuleMatches(rule)
        for m in join_rule_matches:
            join_rule_matches_set.add(m)
        join_rule_matches_by_rule = {
            Rule.from_json(rule.raw): list(join_rule_matches_set)
        }
        rule_matches_by_rule.update(join_rule_matches_by_rule)
        output_handler.handle_semgrep_errors(join_rule_errors)


##############################################################################
# SCA
##############################################################################


# ??
@telemetry.trace(telemetry.TraceOwner.SSC)
def filter_dependency_aware_rules(
    dependency_aware_rules: List[Rule],
    resolved_deps: Dict[Ecosystem, List[out.ResolvedSubproject]],
) -> List[Rule]:
    """Returns the list of filtered rules that have matching dependencies in the project"""
    rules_to_check = [r for r in dependency_aware_rules if r.should_run_on_semgrep_core]
    # List to store filtered rules
    filtered_rules = []

    # Loop through each rule to check for matching dependencies
    for rule in rules_to_check:
        depends_on_keys = rule.project_depends_on
        depends_on_entries = list(parse_depends_on_yaml(depends_on_keys))
        ecosystems = list(rule.ecosystems)

        # Flag to track if we found a matching dependency
        has_matching_dependency = False
        # Check for each ecosystem in the rule
        for ecosystem in ecosystems:
            for sca_project in resolved_deps.get(ecosystem, []):
                deps = list(iter_found_dependencies(sca_project.resolved_dependencies))
                # Match the dependencies based on version ranges
                dependency_matches = list(
                    dependencies_range_match_any(depends_on_entries, deps)
                )

                # If any dependency matches, we flag it as a match
                if dependency_matches:
                    has_matching_dependency = True
                    break

            if has_matching_dependency:
                break

        # If we found a matching dependency, include this rule
        if has_matching_dependency:
            filtered_rules.append(rule)

    return filtered_rules


@telemetry.trace(telemetry.TraceOwner.SSC)
@simple_profiling
def resolve_dependencies(
    dependency_aware_rules: List[Rule],
    target_manager: TargetManager,
    dependency_resolution_config: DependencyResolutionConfig,
    rpc_session: Optional[RpcSession] = None,
) -> Tuple[
    List[Rule],  # filtered_dependency_aware_rules
    List[out.ScaError],  # dependency_parser_errors
    List[Path],  # sca_dependency_targets
    List[Union[out.ResolvedSubproject, out.UnresolvedSubproject]],  # all_subprojects
    Dict[Ecosystem, List[out.ResolvedSubproject]],  # resolved_subprojects
]:
    """
    Resolve dependencies and process dependency-related errors.

    Args:
        dependency_aware_rules: Rules that depend on project dependencies
        target_manager: Manager for scan targets
        allow_local_builds: Whether to allow local builds
        ptt_enabled: Whether PTT is enabled
        resolve_all_deps_in_diff_scan: Whether to resolve all dependencies in diff scan

    Returns:
        Tuple containing:
        - Filtered dependency-aware rules
        - Dependency parser errors
        - SCA dependency targets
        - All subprojects (resolved and unresolved)
    """
    # Initialize data structures
    filtered_dependency_aware_rules: List[Rule] = []
    dependency_resolution_errors: List[out.ScaError] = []
    sca_dependency_targets: List[Path] = []
    all_subprojects: List[Union[out.ResolvedSubproject, out.UnresolvedSubproject]] = []
    resolved_subprojects: Dict[Ecosystem, List[out.ResolvedSubproject]] = {}

    # With no dependency-aware rules there is nothing to resolve for, so we skip
    # subproject discovery entirely.
    #
    # Not so when resolution is restricted to the rules' ecosystems: there we
    # still have to discover subprojects, because every one of them is being
    # deliberately left unresolved and the app has to be told which, or it will
    # read their absence from the reported dependencies as a removal.
    if (
        not dependency_aware_rules
        and not dependency_resolution_config.restrict_resolution_to_rule_ecosystems
    ):
        return (
            filtered_dependency_aware_rules,
            dependency_resolution_errors,
            sca_dependency_targets,
            all_subprojects,
            resolved_subprojects,
        )

    # Parse lockfiles to get dependency information
    (
        unresolved_subprojects,
        resolved_subprojects,
        sca_dependency_targets,
    ) = resolve_subprojects(
        target_manager,
        dependency_aware_rules,
        dependency_resolution_config,
        rpc_session=rpc_session,
    )

    # Process subprojects and their errors
    all_subprojects.extend(unresolved_subprojects)
    for subprojects in resolved_subprojects.values():
        all_subprojects.extend(subprojects)

    # Handle errors from subprojects
    for subproject in all_subprojects:
        dependency_resolution_errors.extend(subproject.errors)

    # Filter rules that match the dependencies
    filtered_dependency_aware_rules = filter_dependency_aware_rules(
        dependency_aware_rules, resolved_subprojects
    )
    telemetry.record_phase_data(
        telemetry.get_current_span(),
        sca_dependency_targets,
        dependency_aware_rules,
    )

    return (
        filtered_dependency_aware_rules,
        dependency_resolution_errors,
        sca_dependency_targets,
        all_subprojects,
        resolved_subprojects,
    )


@simple_profiling
@telemetry.trace(telemetry.TraceOwner.SSC)
def adjust_matches_for_sca_rules(
    rule_matches_by_rule: RuleMatchMap,
    dependency_aware_rules: List[Rule],
    resolved_subprojects: Dict[Ecosystem, List[out.ResolvedSubproject]],
    sca_dependency_targets: List[Path],
    output_handler: OutputHandler,
    output_extra: OutputExtra,
    fips_mode: bool,
    write_to_tr_cache: bool = True,
    rpc_session: Optional[RpcSession] = None,
    enable_transitive_reachability: Optional[bool] = False,
    x_dependency_paths: bool = False,
    gradle_module_attribution: bool = False,
) -> None:
    """
    Generates SCA findings based on the dependency-aware rules and the resolved subprojects.

    The function modifies `rule_matches_by_rule` in place by adding these generated SCA
    findings. It also logs the number of adjustments made and handles any errors
    encountered during generation via the `output_handler`.
    """
    from semgrep.dependency_aware_rule import (
        generate_reachable_sca_findings,
        generate_unreachable_sca_findings,
    )

    # Statistics to attach to the trace for performance analysis
    # Adjustments are just new SCA findings added to the rule_matches_by_rule map.
    unreachable_sca_adjustments = 0
    reachable_sca_adjustments = 0
    num_reachability_rules = 0
    num_dependencies = 0

    # create an index to help us find relevant dependencies by name quickly
    dependency_index: dict[
        Ecosystem, list[tuple[out.ResolvedSubproject, SubprojectDependencyIndex]]
    ] = {}

    for ecosystem, subprojects in resolved_subprojects.items():
        dependency_index[ecosystem] = []
        for subproject in subprojects:
            idx = SubprojectDependencyIndex.from_subproject(
                subproject, gradle_module_attribution=gradle_module_attribution
            )
            dependency_index[ecosystem].append((subproject, idx))
            num_dependencies += idx.num_deps

    # The reverse dependency graph used for dependency paths is built once per
    # scan (and reused across every reachability rule below) only when the
    # feature is on -- this is the single place the flag gates the work. Keyed
    # by subproject identity; a present entry tells the generators to emit paths.
    parent_indexes: Dict[int, DependencyParentIndex] = (
        {
            id(subproject): DependencyParentIndex.from_dependencies(idx.deps)
            for entries in dependency_index.values()
            for subproject, idx in entries
        }
        if x_dependency_paths
        else {}
    )

    for rule in dependency_aware_rules:
        if rule.should_run_on_semgrep_core:
            # If we have a reachability rule (contains a pattern)
            # First we check if each match has a lockfile with the correct
            # vulnerability and turn these into SCA findings
            # Then we generate unreachable findings in all the remaining
            # targeted lockfiles
            # For each rule, we do not want to generate an unreachable
            # finding in a lockfile
            # that already has a reachable finding, so we exclude them
            (
                dep_rule_matches,
                dep_rule_errors,
                already_reachable,
            ) = generate_reachable_sca_findings(
                rule_matches_by_rule.get(rule, []),
                rule,
                dependency_index,
                parent_indexes=parent_indexes,
                gradle_module_attribution=gradle_module_attribution,
            )

            rule_matches_by_rule[rule] = dep_rule_matches
            output_handler.handle_semgrep_errors(dep_rule_errors)
            reachable_sca_adjustments += len(dep_rule_matches)
            num_reachability_rules += 1

            (
                dep_rule_matches,
                dep_rule_errors,
            ) = generate_unreachable_sca_findings(
                rule,
                already_reachable,
                dependency_index,
                fips_mode=fips_mode,
                enable_transitive_reachability=enable_transitive_reachability,
                write_to_tr_cache=write_to_tr_cache,
                rpc_session=rpc_session,
                parent_indexes=parent_indexes,
            )

            rule_matches_by_rule[rule].extend(dep_rule_matches)
            output_handler.handle_semgrep_errors(dep_rule_errors)
            unreachable_sca_adjustments += len(dep_rule_matches)

        else:
            (
                dep_rule_matches,
                dep_rule_errors,
            ) = generate_unreachable_sca_findings(
                rule,
                lambda p, d: False,
                dependency_index,
                fips_mode=fips_mode,
                enable_transitive_reachability=False,
                write_to_tr_cache=write_to_tr_cache,
                rpc_session=rpc_session,
                parent_indexes=parent_indexes,
            )

            rule_matches_by_rule[rule] = dep_rule_matches
            output_handler.handle_semgrep_errors(dep_rule_errors)
            unreachable_sca_adjustments += len(dep_rule_matches)

    span = telemetry.get_current_span()
    span.set_attribute("num_dependencies", num_dependencies)
    span.set_attribute("num_subprojects", len(resolved_subprojects))
    span.set_attribute("num_rules", len(dependency_aware_rules))
    span.set_attribute("num_reachable_matches", reachable_sca_adjustments)
    span.set_attribute("num_unreachable_matches", unreachable_sca_adjustments)

    logger.verbose(
        f"SCA findings adjustment: Added {reachable_sca_adjustments} reachable and {unreachable_sca_adjustments} unreachable SCA findings\n"
    )

    for fpath in sca_dependency_targets:
        target = TargetInfo(
            fpath=fpath,
            original=None,
        )
        output_extra.all_targets.targets.add(target)


@telemetry.trace(telemetry.TraceOwner.SSC)
def build_dependencies_by_lockfile(
    resolved_subprojects: Dict[Ecosystem, List[out.ResolvedSubproject]],
) -> Dict[str, List[out.FoundDependency]]:
    """
    Produce a map from lockfile path to `FoundDependency` items for each lockfile. This is the
    format that the app expects to receive dependencies in.
    """
    # TODO(sal): anything below this line should be in a separate function.
    # It seems like we process something totally different here, and doesn't
    # make sense with adjusting matches.

    # The caller expects a map from lockfile path to `FoundDependency` items
    # rather than our Subproject representation
    deps_by_lockfile: Dict[str, List[out.FoundDependency]] = {}

    for ecosystem in resolved_subprojects:
        for proj in resolved_subprojects[ecosystem]:
            (
                proj_deps_by_lockfile,
                unknown_lockfile_deps,
            ) = make_dependencies_by_source_path(proj.resolved_dependencies)
            deps_by_lockfile.update(proj_deps_by_lockfile)

            # We don't really expect to have any dependencies with an
            # unknown lockfile, but we can't enforce this with types due to
            # backwards compatibility guarantees on FoundDependency. If we
            # see any dependencies without lockfile path, we assign them to
            # a fake lockfile at the root of each subproject.
            for dep in unknown_lockfile_deps:
                if (
                    str(
                        Path(proj.info.root_dir.value).joinpath(
                            Path("unknown_lockfile")
                        )
                    )
                    not in deps_by_lockfile
                ):
                    deps_by_lockfile[
                        str(
                            Path(proj.info.root_dir.value).joinpath(
                                Path("unknown_lockfile")
                            )
                        )
                    ] = []
                deps_by_lockfile[
                    str(
                        Path(proj.info.root_dir.value).joinpath(
                            Path("unknown_lockfile")
                        )
                    )
                ].append(dep)

    return deps_by_lockfile


##############################################################################
# Run rules
##############################################################################


# Diff scans only: the time after which no new batch of unchanged files starts
# in the reachability check (see run_sca_reachability_scan).
SCA_REACHABILITY_TIME_LIMIT_SECONDS = 120
# The size of those batches, per semgrep-core job.
SCA_REACHABILITY_BATCH_BYTES_PER_JOB = 1_000_000


def drop_unselected_sca_reachability_matches(
    rule_matches_by_rule: RuleMatchMap,
    sca_reachability_targets: Dict[Tuple[str, Language], FrozenSet[Target]],
) -> None:
    """
    Diff scans only: drop the matches of supply chain rules in the unchanged
    files of `sca_reachability_targets` that the rule was not selected for.

    semgrep-core runs every supply chain rule it is given on every file it is
    given, and the baseline scan rescans a file with every rule that matched
    anywhere at head. Applying this on both the head and the baseline runs
    makes them agree on which rules saw which unchanged files, so that, for
    instance, the lockfile finding of a rule that was not selected at head is
    matched by the same lockfile finding at base.
    """
    if not sca_reachability_targets:
        return
    unchanged = fpaths_of_targets(
        target for targets in sca_reachability_targets.values() for target in targets
    )
    selected: Dict[str, Set[Path]] = {}
    for (rule_id, _), targets in sca_reachability_targets.items():
        selected.setdefault(rule_id, set()).update(fpaths_of_targets(targets))
    for rule, matches in rule_matches_by_rule.items():
        if not rule.project_depends_on:
            continue
        allowed = selected.get(rule.id, set())
        rule_matches_by_rule[rule] = [
            match
            for match in matches
            if match.path not in unchanged or match.path in allowed
        ]


@telemetry.trace(telemetry.TraceOwner.SSC)
def run_sca_reachability_scan(
    dependency_aware_rules: List[Rule],
    target_manager: TargetManager,
    core_runner: CoreRunner,
    engine_type: EngineType,
    strict: bool,
    disable_secrets_validation: bool,
    target_mode_config: TargetModeConfig,
    all_subprojects: List[Union[out.ResolvedSubproject, out.UnresolvedSubproject]],
    x_parmap: bool,
    rule_matches_by_rule: RuleMatchMap,
    output_extra: OutputExtra,
) -> None:
    """
    Diff scans only: run each supply chain rule that needs it on the unchanged
    code of the subprojects whose dependencies changed
    (`TargetManager.sca_reachability_targets`), and merge the results into
    those of the main semgrep-core run.

    This is a separate semgrep-core run because semgrep-core runs every rule
    of a product on every target it is given, so adding these files to the
    main run would scan them with every supply chain rule.

    The files are scanned in batches, smallest first, and no new batch starts
    after SCA_REACHABILITY_TIME_LIMIT_SECONDS. The files left unchecked, if
    any, are dropped from `TargetManager.sca_reachability_targets` and judged
    as before this check existed.
    """
    all_targets = target_manager.sca_reachability_targets
    rule_ids = {rule_id for rule_id, _ in all_targets}
    rules = [rule for rule in dependency_aware_rules if rule.id in rule_ids]
    span = telemetry.get_current_span()
    span.set_attribute("sca_reachability.rules", len(rules))
    if not rules:
        return
    # Reachability patterns match within a file; interfile analysis would
    # analyze the whole project.
    engine = (
        EngineType.PRO_INTRAFILE
        if engine_type is EngineType.PRO_INTERFILE
        else engine_type
    )
    # Without -j, semgrep-core picks its own number of jobs; the CPU count is
    # close enough to size batches.
    jobs = core_runner.jobs or os.cpu_count() or 1
    batches = _batch_by_size(
        (target for targets in all_targets.values() for target in targets),
        SCA_REACHABILITY_BATCH_BYTES_PER_JOB * jobs,
    )
    num_files = sum(len(batch) for batch in batches)
    span.set_attribute("sca_reachability.batches_total", len(batches))
    span.set_attribute(
        "sca_reachability.time_limit_seconds", SCA_REACHABILITY_TIME_LIMIT_SECONDS
    )
    logger.verbose(
        f"Checking reachability of {unit_str(len(rules), 'supply chain rule')}"
        f" in {unit_str(num_files, 'unchanged file')}"
    )

    # Smallest files first, until the time limit: large files are the slowest
    # to scan and the least likely to call a dependency (often bundled
    # third-party code). The limit is checked between batches only, so a
    # batch that has started always finishes.
    deadline = time.monotonic() + SCA_REACHABILITY_TIME_LIMIT_SECONDS
    checked: Set[Target] = set()
    reachability_errors: List[SemgrepError] = []
    batches_run = 0
    time_limit_reached = False
    failure: Optional[Exception] = None
    target_manager.sca_reachability_only = True
    try:
        for batch in batches:
            if batches_run > 0 and time.monotonic() >= deadline:
                time_limit_reached = True
                break
            batch_targets = frozenset(batch)
            target_manager.sca_reachability_targets = {
                key: targets & batch_targets
                for key, targets in all_targets.items()
                if not targets.isdisjoint(batch_targets)
            }
            batch_rule_ids = {
                rule_id for rule_id, _ in target_manager.sca_reachability_targets
            }
            try:
                (
                    batch_matches_by_rule,
                    batch_errors,
                    batch_output_extra,
                ) = core_runner.invoke_semgrep_core(
                    target_manager,
                    [rule for rule in rules if rule.id in batch_rule_ids],
                    False,  # dump_command_for_core
                    False,  # time_flag
                    False,  # matching_explanations
                    engine,
                    strict,
                    False,  # run_secrets
                    disable_secrets_validation,
                    target_mode_config,
                    all_subprojects,
                    x_parmap,
                )
            except Exception as e:
                if batches_run == 0:
                    # Nothing is merged yet: the caller falls back entirely.
                    raise
                # Keep what earlier batches found, as when the time is up.
                failure = e
                break
            for rule, matches in batch_matches_by_rule.items():
                rule_matches_by_rule.setdefault(rule, []).extend(matches)
            output_extra.all_targets.targets.update(
                batch_output_extra.all_targets.targets
            )
            reachability_errors.extend(batch_errors)
            checked.update(batch)
            batches_run += 1
    finally:
        target_manager.sca_reachability_only = False
        # Files that were not checked are judged as if they had not been
        # selected, at head (drop_unselected_sca_reachability_matches) and at
        # base (which copies these targets), so that both agree.
        checked_targets = frozenset(checked)
        target_manager.sca_reachability_targets = {
            key: targets & checked_targets
            for key, targets in all_targets.items()
            if not targets.isdisjoint(checked_targets)
        }

    num_unchecked = num_files - len(checked)
    span.set_attribute("sca_reachability.batches", batches_run)
    span.set_attribute("sca_reachability.files_checked", len(checked))
    span.set_attribute("sca_reachability.files_unchecked", num_unchecked)
    span.set_attribute("sca_reachability.time_limit_reached", time_limit_reached)
    if failure is not None:
        span.set_attribute("sca_reachability.failed_step", "scanning unchanged code")
        span.set_attribute("sca_reachability.error_type", type(failure).__name__)
        logger.debug(f"Reachability check in unchanged code failed: {failure}")
    if num_unchecked:
        reason = (
            f"the {SCA_REACHABILITY_TIME_LIMIT_SECONDS} s time limit was reached"
            if failure is None
            else "of an error"
        )
        logger.warning(
            f"Stopped checking supply chain reachability in unchanged code because"
            f" {reason}: {num_unchecked} of {unit_str(num_files, 'file')} were not"
            " checked, so findings for dependencies changed by this diff may be"
            " reported as unreachable."
        )
        logger.verbose(
            "Files not checked for reachability:\n"
            + "\n".join(
                f"  {target.fpath}"
                for batch in batches
                for target in batch
                if target not in checked
            )
        )
        log.warning(
            "supply chain reachability check in unchanged code stopped early",
            **{
                "sca_reachability.stop_reason": (
                    "time_limit" if failure is None else "error"
                ),
                "sca_reachability.files_checked": len(checked),
                "sca_reachability.files_unchecked": num_unchecked,
                "sca_reachability.time_limit_seconds": (
                    SCA_REACHABILITY_TIME_LIMIT_SECONDS
                ),
            },
        )

    # These errors are about files the diff did not change, such as parse
    # errors that full scans report already, so they are only counted. Errors
    # about the rules themselves come from the main run too.
    span.set_attribute("sca_reachability.errors", len(reachability_errors))
    if reachability_errors:
        logger.verbose(
            f"{unit_str(len(reachability_errors), 'error')} while checking"
            " reachability in unchanged code"
        )
    # Parse errors in unchanged files are for full scans to report, but a file
    # the check gave up on (e.g. a timeout) may hide a reachable call.
    not_fully_checked = _files_not_fully_checked(reachability_errors)
    span.set_attribute(
        "sca_reachability.files_not_fully_checked", len(not_fully_checked)
    )
    if not_fully_checked:
        logger.warning(
            f"Could not fully check supply chain reachability in"
            f" {unit_str(len(not_fully_checked), 'unchanged file')} (for example"
            " because of a timeout), so findings for dependencies changed by this"
            " diff may be reported as unreachable."
        )
        logger.verbose(
            "Files not fully checked for reachability:\n"
            + "\n".join(f"  {path}" for path in sorted(not_fully_checked))
        )
        log.warning(
            "supply chain reachability not fully checked in some unchanged files",
            **{"sca_reachability.files_not_fully_checked": len(not_fully_checked)},
        )


def _batch_by_size(
    targets: Iterable[Target], max_batch_bytes: int
) -> List[List[Target]]:
    """
    TARGETS without duplicates, smallest first, in batches of at most
    MAX_BATCH_BYTES each, except that a larger file gets a batch of its own.
    """

    def size(target: Target) -> int:
        try:
            return target.fpath.stat().st_size
        except OSError:
            # semgrep-core reports the file if it cannot read it.
            return 0

    sized = sorted(
        ((size(target), target) for target in set(targets)),
        key=lambda sized_target: (sized_target[0], str(sized_target[1].fpath)),
    )
    batches: List[List[Target]] = []
    batch: List[Target] = []
    batch_bytes = 0
    for target_size, target in sized:
        if batch and batch_bytes + target_size > max_batch_bytes:
            batches.append(batch)
            batch, batch_bytes = [], 0
        batch.append(target)
        batch_bytes += target_size
    if batch:
        batches.append(batch)
    return batches


def _files_not_fully_checked(errors: Sequence[SemgrepError]) -> Set[str]:
    """
    The paths of the files that semgrep-core could not fully scan (see
    `SemgrepCoreError.is_scan_failure`), as opposed to, say, parse errors.
    """
    return {
        error.core.location.path.value
        for error in errors
        if isinstance(error, SemgrepCoreError)
        and error.is_scan_failure()
        and error.core.location is not None
    }


def _skip_sca_reachability_in_unchanged_code(
    target_manager: TargetManager, step: str, error: Exception
) -> None:
    """
    Fail open: on any error while checking reachability in unchanged code,
    go on as diff scans did before that check existed, rather than fail the
    scan. Clearing the targets also leaves the matches alone in
    `drop_unselected_sca_reachability_matches`, at head and at base.
    """
    target_manager.sca_reachability_targets = {}
    span = telemetry.get_current_span()
    span.set_attribute("sca_reachability.failed_step", step)
    span.set_attribute("sca_reachability.error_type", type(error).__name__)
    logger.warning(
        "Could not check supply chain reachability in unchanged code, so findings"
        " for dependencies changed by this diff may be reported as unreachable."
    )
    log.warning(
        "supply chain reachability check in unchanged code failed",
        **{
            "sca_reachability.failed_step": step,
            "sca_reachability.error_type": type(error).__name__,
        },
    )
    logger.debug(f"Reachability check in unchanged code failed while {step}: {error}")


# This runs semgrep-core (and also handles SCA and join rules)
@telemetry.trace()
@simple_profiling
@log_phase("analysis")
def run_rules(
    filtered_rules: List[Rule],
    target_manager: TargetManager,
    target_mode_config: TargetModeConfig,
    core_runner: CoreRunner,
    output_handler: OutputHandler,
    dump_command_for_core: bool,
    time_flag: bool,
    matching_explanations: bool,
    engine_type: EngineType,
    strict: bool,
    # TODO: Use an array of semgrep_output_v1.Product instead of booleans flags
    # for secrets, code, and supply chain
    dependency_resolution_config: DependencyResolutionConfig,
    run_secrets: bool = False,
    disable_secrets_validation: bool = False,
    *,
    with_code_rules: bool = True,
    with_supply_chain: bool = False,
    code_enabled: Optional[bool] = None,
    write_to_tr_cache: bool = True,
    fips_mode: bool,
    enable_transitive_reachability: Optional[bool] = None,
    x_dependency_paths: bool = False,
    x_parmap: bool = False,
    run_symbol_analysis: bool = False,
    rpc_session: Optional[RpcSession] = None,
) -> Tuple[
    RuleMatchMap,
    List[SemgrepError],
    OutputExtra,
    Dict[str, List[out.FoundDependency]],
    List[DependencyParserError],
    int,
    List[Union[out.UnresolvedSubproject, out.ResolvedSubproject]],
    Optional[Sequence[SubprojectSymbolAnalysis]],
]:
    # ---------------------------------------
    # Step1: split the rules (Join, SCA, rest)
    # ---------------------------------------
    join_rules, rest_of_the_rules = partition(
        filtered_rules, lambda rule: rule.mode == JOIN_MODE
    )

    # Get rules that rely on dependencies from the project's lockfile
    dependency_aware_rules: List[Rule] = [
        r for r in rest_of_the_rules if r.project_depends_on
    ]

    (
        filtered_dependency_aware_rules,
        dependency_resolution_errors,
        sca_dependency_targets,
        all_subprojects,
        resolved_subprojects,
    ) = resolve_dependencies(
        dependency_resolution_config=dependency_resolution_config,
        dependency_aware_rules=dependency_aware_rules,
        target_manager=target_manager,
        rpc_session=rpc_session,
    )
    dependency_parser_errors = [
        e.value.value
        for e in dependency_resolution_errors
        if isinstance(e.value.value, out.DependencyParserError)
    ]

    # On a diff scan, supply chain rules must also see the unchanged code of
    # subprojects whose dependencies changed, to judge reachability honestly.
    # They do in `run_sca_reachability_scan`, after the main semgrep-core run.
    # The baseline run sets them itself, from the head run.
    if target_manager.baseline_handler is not None:
        try:
            target_manager.sca_reachability_targets = compute_sca_reachability_targets(
                target_manager,
                filtered_dependency_aware_rules,
                all_subprojects,
                dependency_resolution_config,
                rpc_session=rpc_session,
            )
        except Exception as e:
            _skip_sca_reachability_in_unchanged_code(
                target_manager, "selecting rules and files", e
            )

    # compute a set first to avoid O(n^2) complexity
    dependency_aware_rule_ids = set(r.id for r in dependency_aware_rules)
    rest_of_the_rules = [
        r for r in rest_of_the_rules if r.id not in dependency_aware_rule_ids
    ] + filtered_dependency_aware_rules

    # ---------------------------------------
    # Step3: reporting the plan
    # ---------------------------------------

    # for phase data
    target_accumulator = TargetAccumulator()
    cli_ux = get_state().get_cli_ux_flavor()
    executed_rule_count = scan_report.print_scan_status(
        filtered_rules,
        target_manager,
        target_mode_config,
        all_subprojects,
        dependency_resolution_errors,
        cli_ux=cli_ux,
        with_code_rules=with_code_rules,
        with_supply_chain=with_supply_chain,
        code_enabled=code_enabled,
        target_accumulator=target_accumulator,
    )

    telemetry.record_phase_data(
        telemetry.get_current_span(),
        fpaths_of_targets(target_accumulator.targets),
        filtered_rules,
    )

    # ---------------------------------------
    # Step4: Dispatching to semgrep-core!
    # ---------------------------------------

    if target_mode_config.is_historical_scan and not rest_of_the_rules:
        logger.debug("Skipping historical core scan because no secrets rules remain")
        return (
            {},
            [],
            OutputExtra(
                core=out.CoreOutput(
                    version=out.Version(__VERSION__),
                    results=[],
                    errors=[],
                    paths=out.ScannedAndSkipped(scanned=[], skipped=[]),
                    engine_requested=engine_type.to_engine_kind(),
                ),
                all_targets=TargetInfoAccumulator(),
                parsing_data=ParsingData(),
            ),
            {},
            [],
            executed_rule_count,
            [],
            None,
        )

    (
        rule_matches_by_rule,
        semgrep_errors,
        output_extra,
    ) = core_runner.invoke_semgrep_core(
        target_manager,
        rest_of_the_rules,
        dump_command_for_core,
        time_flag,
        matching_explanations,
        engine_type,
        strict,
        run_secrets,
        disable_secrets_validation,
        target_mode_config,
        all_subprojects,
        x_parmap,
    )
    if (
        target_manager.baseline_handler is not None
        and target_manager.sca_reachability_targets
    ):
        try:
            run_sca_reachability_scan(
                filtered_dependency_aware_rules,
                target_manager,
                core_runner,
                engine_type,
                strict,
                disable_secrets_validation,
                target_mode_config,
                all_subprojects,
                x_parmap,
                rule_matches_by_rule,
                output_extra,
            )
        except Exception as e:
            _skip_sca_reachability_in_unchanged_code(
                target_manager, "scanning unchanged code", e
            )
    drop_unselected_sca_reachability_matches(
        rule_matches_by_rule, target_manager.sca_reachability_targets
    )

    # ---------------------------------------
    # Step5: Adjusting rule_matches_by_rule
    # ---------------------------------------
    if join_rules:
        adjust_matches_for_join_rules(
            rule_matches_by_rule,
            join_rules,
            target_manager,
            dependency_resolution_config.allow_local_builds,
            dependency_resolution_config.ptt_enabled,
            output_handler,
            fips_mode,
        )

    running_sca_scan = len(dependency_aware_rules) > 0

    sca_symbol_analysis = None
    if running_sca_scan:
        adjust_matches_for_sca_rules(
            rule_matches_by_rule=rule_matches_by_rule,
            dependency_aware_rules=dependency_aware_rules,
            resolved_subprojects=resolved_subprojects,
            sca_dependency_targets=sca_dependency_targets,
            output_handler=output_handler,
            output_extra=output_extra,
            write_to_tr_cache=write_to_tr_cache,
            enable_transitive_reachability=enable_transitive_reachability,
            x_dependency_paths=x_dependency_paths,
            gradle_module_attribution=dependency_resolution_config.gradle_module_attribution,
            fips_mode=fips_mode,
            rpc_session=rpc_session,
        )

        if run_symbol_analysis:
            try:
                total_subprojects = count_subprojects_for_symbol_analysis(
                    resolved_subprojects
                )
                logger.debug(
                    f"Running subproject symbol analysis for {total_subprojects} subprojects..."
                )

                with Progress(
                    SpinnerColumn(style="green"),
                    TextColumn("{task.description}"),
                    MofNCompleteColumn(),
                    console=console,
                    disable=(not sys.stderr.isatty() or total_subprojects == 0),
                ) as progress:
                    task_id = progress.add_task(
                        "Running symbol analysis",
                        total=total_subprojects,
                    )
                    sca_symbol_analysis = list(
                        run_subproject_symbol_analysis(
                            target_manager=target_manager,
                            subprojects_by_ecosystem=resolved_subprojects,
                            progress=progress,
                            task_id=task_id,
                        )
                    )
                logger.debug("Subproject symbol analysis completed")
            except Exception as e:
                logger.error(f"Error running subproject symbol analysis: {e}")
        else:
            sca_symbol_analysis = []

        deps_by_lockfile = build_dependencies_by_lockfile(resolved_subprojects)

    else:
        logger.verbose("SCA findings adjustment: No SCA rules to adjust")
        deps_by_lockfile = {}

    return (
        rule_matches_by_rule,
        semgrep_errors,
        output_extra,
        deps_by_lockfile,
        dependency_parser_errors,
        executed_rule_count,
        all_subprojects,
        sca_symbol_analysis,
    )


class AutofixBehavior(enum.Enum):
    # Don't do anything with rules' specified autofixes.
    IGNORE = enum.auto()
    # Generate rules' specified autofixes and report the fixed lines in the
    # results, but don't actually apply them on disk.
    REPORT = enum.auto()
    # Generate rules' specified autofixes and apply them on disk, but don't
    # report them in the results.
    APPLY = enum.auto()


##############################################################################
# Entry points
##############################################################################


# semgrep(entrypoint.py) -> main.py -> cli.py -> commands/scan.py -> run_scan()
# old: this used to be called semgrep.semgrep_main.main
@telemetry.trace()
@simple_profiling
@log_phase("scan")
def run_scan(
    *,
    dump_command_for_core: bool = False,
    time_flag: bool = False,
    matching_explanations: bool = False,
    engine_type: EngineType = EngineType.OSS,
    run_secrets: bool = False,
    disable_secrets_validation: bool = False,
    compute_secret_hash: bool = False,
    output_handler: OutputHandler,
    scanning_roots: Sequence[str],
    historical_secrets: bool = False,
    pattern: Optional[str],
    lang: Optional[str],
    # NOTE: Since the `ci` command reuses this function, we intentionally do
    # not set a default at this level.
    config_strs: Optional[Sequence[str]],
    rules_string: Optional[str] = None,
    validation_mode: RuleValidationMode = RuleValidationMode.FULL,
    no_rewrite_rule_ids: bool = False,
    rewrite_rule_ids_relative_to_config: bool = False,
    jobs: Optional[int] = None,
    include: Optional[Sequence[str]] = None,
    exclude: Optional[Mapping[Product, Sequence[str]]] = None,
    exclude_rule: Optional[Sequence[str]] = None,
    exclude_binary_files: bool = True,
    strict: bool = False,
    autofix: AutofixBehavior = AutofixBehavior.IGNORE,
    replacement: Optional[str] = None,
    # Whether to write to the transitive reachability cache
    # (/tr_cache endpoint in the app).
    write_to_tr_cache: bool = True,
    disable_nosem: bool = False,
    no_git_ignore: bool = False,
    force_novcs_project: bool = False,
    force_project_root: Optional[str] = None,
    respect_rule_paths: bool = True,
    respect_semgrepignore: bool = True,
    semgrepignore_filename: Optional[str] = None,
    timeout: int = DEFAULT_TIMEOUT,
    max_memory: int = 0,
    interfile_timeout: int = 0,
    trace: bool = False,
    trace_endpoint: Optional[str] = None,
    profile: bool = False,
    max_target_bytes: int = 0,
    timeout_threshold: int = 0,
    skip_unknown_extensions: bool = False,
    allow_untrusted_validators: bool = False,
    secrets_timeout: Optional[int] = None,
    severity: Optional[Sequence[str]] = None,
    optimizations: str = "none",
    baseline_commit: Optional[str] = None,
    baseline_commit_is_mergebase: bool = False,
    x_ls: bool = False,
    x_ls_long: bool = False,
    enable_transitive_reachability: Optional[bool] = None,
    x_dependency_paths: bool = False,
    x_parmap: bool = False,
    x_pro_naming: bool = False,
    x_run_taint_once: bool = True,
    path_sensitive: bool = False,
    capture_core_stderr: bool = True,
    allow_local_builds: bool = False,
    dump_rule_partitions_params: Optional[out.DumpRulePartitionsParams] = None,
    ptt_enabled: bool = False,
    gradle_module_attribution: bool = False,
    resolve_all_deps_in_diff_scan: bool = False,
    run_symbol_analysis: bool = False,
    fips_mode: bool = False,
    x_group_taint_rules: bool = False,
    x_dump_symbol_analysis: bool = False,
    x_mem_policy: Optional[MemoryPolicy] = None,
    x_dump_subprojects_and_exit: Path | None = None,
    x_computed_dependencies_dir: Path | None = None,
    code_enabled: Optional[bool] = None,
    # Internal scans (such as join-rule scans) must not replace the outer
    # invocation's product attributes with their temporary rule selection.
    record_scan_product_attrs: bool = True,
    # Secondary passes (such as historical Secrets in `ci`) must not overwrite
    # the outer invocation's metrics payload.
    record_metrics: bool = True,
    # True when only a restricted set of rules is being run
    # (see --x-partial-scan-rule-id): dependency resolution is then limited to
    # the ecosystems those rules evaluate.
    is_partial_scan: bool = False,
) -> Tuple[
    FilteredMatches,
    List[SemgrepError],
    Set[Path],
    FileTargetingLog,
    List[Rule],
    ProfileManager,
    OutputExtra,
    Collection[out.MatchSeverity],
    Dict[str, List[out.FoundDependency]],
    List[DependencyParserError],
    int,  # Executed Rule Count
    int,  # Missed Rule Count
    List[Union[out.UnresolvedSubproject, out.ResolvedSubproject]],
    Optional[Sequence[SubprojectSymbolAnalysis]],
    Optional[List[out.Fpath]],
]:
    logger.debug(f"semgrep version {__VERSION__}")

    adjust_python_recursion_limit()
    need_project_url = record_metrics or (
        not pattern and rules_string is None and config_strs is not None
    )
    project_url = get_project_url() if need_project_url else None
    profiler = ProfileManager()

    # ----------------------------
    # Step1: loading the rules
    # ----------------------------
    rule_start_time = time.time()
    includes_remote_config = ConfigLoader.includes_remote_config(config_strs)
    progress_msg = (
        "Loading rules from registry..."
        if includes_remote_config
        else "Loading rules..."
    )
    with profiling(progress_msg):
        with Progress(
            SpinnerColumn(style="green"),
            TextColumn("[bold]{task.description}[/bold]"),
            transient=True,
            console=console,
            disable=(not sys.stderr.isatty()),
        ) as progress:
            task_id = progress.add_task(f"{progress_msg}", total=1)
            if pattern:
                if not lang:
                    raise SemgrepError(
                        "language must be specified when a pattern is passed"
                    )
                configs_obj, config_errors = Config.from_pattern_lang(
                    pattern, lang, replacement
                )
            elif rules_string is not None:
                configs_obj, config_errors = Config.from_rules_string(
                    rules_string,
                    validation_mode=validation_mode,
                )
            elif config_strs is not None:
                if replacement:
                    raise SemgrepError(
                        "command-line replacement flag can only be used with command-line pattern; when using a config file add the fix: key instead"
                    )
                configs_obj, config_errors = Config.from_config_list(
                    config_strs or [],
                    project_url,
                    validation_mode=validation_mode,
                    rewrite_rule_ids_relative_to_config=(
                        rewrite_rule_ids_relative_to_config
                    ),
                )

        progress.remove_task(task_id)
    all_rules = configs_obj.get_rules(no_rewrite_rule_ids)
    profiler.save("config_time", rule_start_time)

    state = get_state()
    # Logged-out `semgrep ci --config` has no App scan handler, so its products
    # must be inferred from the resolved rules just like `semgrep scan`.
    # App-backed CI scans have code_enabled set and retain the App's values.
    if record_scan_product_attrs and (
        state.is_scan_invocation() or code_enabled is None
    ):
        rule_products = {rule.product.to_json() for rule in all_rules}
        state.telemetry.add_resource_attrs(
            telemetry.scan_product_attrs(
                code=bool(SemgrepState.cli_arg("code"))
                or "sast" in rule_products
                or "code" in (config_strs or ()),
                supply_chain=bool(SemgrepState.cli_arg("supply_chain"))
                or "sca" in rule_products
                or configs_obj.with_supply_chain,
                secrets=run_secrets
                or "secrets" in rule_products
                or configs_obj.with_secrets,
            )
        )

    # Metrics send part 1: add environment information
    # Must happen after configs are resolved because it is determined
    # then whether metrics are sent or not
    metrics = state.metrics
    if record_metrics:
        add_metrics_part1(
            metrics,
            project_url,
            engine_type,
            config_strs or [],
            configs_obj,
            baseline_commit,
            run_secrets,
            allow_untrusted_validators,
            disable_secrets_validation,
        )

    # ----------------------------
    # Step1 bis: adjust the rules
    # ----------------------------
    if exclude_rule is None:
        exclude_rule = []

    # TODO: handle de-duplication for pro-rules
    missed_rule_count = configs_obj.missed_rule_count

    if not severity:
        shown_severities = DEFAULT_SHOWN_SEVERITIES
        filtered_rules = all_rules
    else:
        shown_severities = {out.MatchSeverity.from_json(s) for s in severity}
        filtered_rules = [
            rule for rule in all_rules if rule.severity in shown_severities
        ]
    filtered_rules = filter_exclude_rule(filtered_rules, exclude_rule)

    if historical_secrets:
        filtered_rules = [
            rule
            for rule in filtered_rules
            if isinstance(rule.product.value, out.Secrets)
        ]

    if dump_rule_partitions_params:
        dump_partitions_and_exit(filtered_rules, dump_rule_partitions_params)

    # TODO? should we move this above closer to config_errors or put
    # down so that at least dump_partitions_and_exit is run?
    output_handler.handle_semgrep_errors(config_errors)
    real_config_errors = select_real_errors(config_errors)

    if not pattern:
        log_running_rules(configs_obj, config_errors, filtered_rules)
        sanity_check_resolved_config(real_config_errors, configs_obj)

    # This is after the `not pattern` block, because this error message is less
    # helpful.
    if real_config_errors and strict:
        raise SemgrepError(
            f"Ran with --strict and got {unit_str(len(config_errors), 'error')} while loading configs",
            code=MISSING_CONFIG_EXIT_CODE,
        )

    # ----------------------------
    # Step2: Computing the targets
    # ----------------------------
    # Initialize baseline here to fail early on bad args
    baseline_handler = baseline_handler_opt(
        baseline_commit, baseline_commit_is_mergebase
    )

    respect_git_ignore = not no_git_ignore
    # One of the several properties of the --no-git-ignore option is that
    # it disables the use of git.
    force_novcs_project = force_novcs_project or no_git_ignore
    scanning_root_strings = frozenset(Path(t) for t in scanning_roots)
    too_many_entries = output_handler.settings.max_log_list_entries

    if include is None:
        include = []
    if exclude is None:
        exclude = {}

    try:
        target_manager = TargetManager(
            scanning_root_strings=scanning_root_strings,
            includes=include,
            excludes=exclude,
            exclude_binary_files=exclude_binary_files,
            force_novcs_project=force_novcs_project,
            force_project_root=force_project_root,
            max_target_bytes=max_target_bytes,
            respect_git_ignore=respect_git_ignore,
            respect_rule_paths=respect_rule_paths,
            baseline_handler=baseline_handler,
            allow_unknown_extensions=not skip_unknown_extensions,
            respect_semgrepignore=respect_semgrepignore,
            semgrepignore_filename=semgrepignore_filename,
        )
        # Debugging option --x-ls
        if x_ls or x_ls_long:
            list_targets_and_exit(target_manager, SAST_PRODUCT, long_format=x_ls_long)
    except InvalidScanningRootError as e:
        raise SemgrepError(e)

    target_mode_config = target_mode_conf(
        historical_secrets, baseline_handler, engine_type, target_manager
    )

    if x_dump_symbol_analysis:
        dump_symbol_analysis_and_exit(target_manager)
    restrict_resolution_to_rule_ecosystems = is_partial_scan and not historical_secrets
    if x_dump_subprojects_and_exit:
        # note: rules are currently required here in order to determine the subprojects that
        # are relevant to changed code files
        dump_subprojects_and_exit(
            target_manager,
            filtered_rules,
            x_dump_subprojects_and_exit,
            resolve_untargeted_subprojects=resolve_all_deps_in_diff_scan,
            restrict_resolution_to_rule_ecosystems=restrict_resolution_to_rule_ecosystems,
        )

    # Set up supply chain settings
    local_build_env: Dict[str, str] = {}
    local_build_env_str = environ.get("SEMGREP_LOCAL_BUILD_ENV")
    if local_build_env_str:
        try:
            parsed = json.loads(local_build_env_str)
            if isinstance(parsed, dict) and all(
                isinstance(k, str) and isinstance(v, str) for k, v in parsed.items()
            ):
                local_build_env = parsed
            else:
                logger.warning(
                    "SEMGREP_LOCAL_BUILD_ENV must be a JSON object with string keys and values, ignoring"
                )
        except json.JSONDecodeError:
            logger.warning("Invalid JSON in SEMGREP_LOCAL_BUILD_ENV, ignoring")

    dependency_resolution_config = DependencyResolutionConfig(
        allow_local_builds=allow_local_builds,
        ptt_enabled=ptt_enabled,
        gradle_module_attribution=gradle_module_attribution,
        resolve_untargeted_subprojects=resolve_all_deps_in_diff_scan,
        download_dependency_source_code=enable_transitive_reachability
        if enable_transitive_reachability is not None
        else False,
        local_build_env=local_build_env,
        precomputed_dependencies_dir=x_computed_dependencies_dir,
        is_baseline_scan=False,
        use_experimental_ocaml_parsers=False,
        # a partial scan cannot produce a finding outside the ecosystems its
        # restricted rule set evaluates; in historical mode dependency-aware
        # rules are filtered out and subprojects are unused, so keep this False
        # to let resolve_dependencies skip subproject discovery
        restrict_resolution_to_rule_ecosystems=restrict_resolution_to_rule_ecosystems,
    )

    # ----------------------------
    # Step3: running the core engine
    # ----------------------------
    with RpcSession.start() as rpc_session:
        core_start_time = time.time()
        core_runner = CoreRunner(
            jobs=jobs,
            engine_type=engine_type,
            timeout=timeout,
            max_memory=max_memory,
            interfile_timeout=interfile_timeout,
            timeout_threshold=timeout_threshold,
            trace=trace,
            trace_endpoint=trace_endpoint,
            profile=profile,
            capture_stderr=capture_core_stderr,
            optimizations=optimizations,
            allow_untrusted_validators=allow_untrusted_validators,
            secrets_timeout=secrets_timeout,
            compute_secret_hash=compute_secret_hash,
            respect_rule_paths=respect_rule_paths,
            path_sensitive=path_sensitive,
            fips_mode=fips_mode,
            use_pro_naming_for_intrafile=x_pro_naming,
            run_taint_just_once=x_run_taint_once,
            group_taint_rules=x_group_taint_rules,
            mem_policy=x_mem_policy,
        )
        # TODO? why displayed here? why not closer to log_running_rules?
        log_rules(filtered_rules, too_many_entries)

        (
            rule_matches_by_rule,
            scan_errors,
            output_extra,
            dependencies,
            dependency_parser_errors,
            executed_rule_count,
            all_subprojects,
            sca_symbol_analysis,
        ) = run_rules(
            filtered_rules,
            target_manager,
            target_mode_config,
            core_runner,
            output_handler,
            dump_command_for_core,
            time_flag,
            matching_explanations,
            engine_type,
            strict,
            dependency_resolution_config,
            run_secrets,
            disable_secrets_validation,
            with_code_rules=configs_obj.with_code_rules,
            with_supply_chain=configs_obj.with_supply_chain,
            code_enabled=code_enabled,
            fips_mode=fips_mode,
            write_to_tr_cache=write_to_tr_cache,
            enable_transitive_reachability=enable_transitive_reachability,
            x_dependency_paths=x_dependency_paths,
            x_parmap=x_parmap,
            run_symbol_analysis=run_symbol_analysis,
            rpc_session=rpc_session,
        )
        profiler.save("core_time", core_start_time)
        semgrep_errors: List[SemgrepError] = config_errors + scan_errors
        _raise_skipped_rule_validation_errors(
            scan_errors,
            validation_mode,
        )
        output_handler.handle_semgrep_errors(semgrep_errors)

        # ---------------------------------
        # Step3 bis: optional baseline run
        # ---------------------------------

        changed_dependency_sources: Optional[List[out.Fpath]] = None

        # Run baseline if needed
        if baseline_handler:
            # Value only gets populated on a diff scan (where there is a base to
            # compare against). Uses the warm cache value for
            # get_files_for_language() which was already computed by
            # filter_changed_subprojects() during the run_rules() call above.
            all_dependency_source_targets = (
                target_manager.get_all_dependency_source_files(
                    ignore_baseline_handler=False
                )
            )
            all_dependency_source_fpaths = fpaths_of_targets(
                all_dependency_source_targets
            )
            changed_dependency_sources = [
                out.Fpath(str(fpath)) for fpath in sorted(all_dependency_source_fpaths)
            ]

            rule_matches_by_rule = baseline_run(
                baseline_handler=baseline_handler,
                baseline_commit=baseline_commit,
                rule_matches_by_rule=rule_matches_by_rule,
                all_subprojects=all_subprojects,
                scanning_root_strings=scanning_root_strings,
                target_mode_config=target_mode_config,
                output_extra=output_extra,
                include=include,
                exclude=exclude,
                exclude_binary_files=exclude_binary_files,
                max_target_bytes=max_target_bytes,
                respect_git_ignore=respect_git_ignore,
                skip_unknown_extensions=skip_unknown_extensions,
                too_many_entries=too_many_entries,
                respect_semgrepignore=respect_semgrepignore,
                semgrepignore_filename=semgrepignore_filename,
                core_runner=core_runner,
                output_handler=output_handler,
                dump_command_for_core=dump_command_for_core,
                time_flag=time_flag,
                matching_explanations=matching_explanations,
                engine_type=engine_type,
                strict=strict,
                run_secrets=run_secrets,
                disable_secrets_validation=disable_secrets_validation,
                write_to_tr_cache=write_to_tr_cache,
                fips_mode=fips_mode,
                x_parmap=x_parmap,
                dependency_resolution_config=dependency_resolution_config,
                sca_reachability_targets=target_manager.sca_reachability_targets,
            )

    # ---------------------------------
    # Step4: Nosemgrep filtering
    # ---------------------------------
    # If there are multiple outputs and any request to keep_ignores
    # then all outputs keep the ignores. The only output format that
    # keep ignored matches currently is sarif.
    ignores_start_time = time.time()
    keep_ignored = disable_nosem or output_handler.keep_ignores()
    filtered_matches_by_rule = filter_ignored(
        rule_matches_by_rule, keep_ignored=keep_ignored
    )
    profiler.save("ignores_time", ignores_start_time)

    profiler.save("total_time", rule_start_time)

    # Metrics send part 2: send results
    if record_metrics:
        add_metrics_part2(
            metrics,
            filtered_rules,
            output_extra,
            filtered_matches_by_rule,
            semgrep_errors,
            profiler,
            engine_type,
        )

    # ---------------------------------
    # Step5: Autofix
    # ---------------------------------

    # semgrep doesn't like a match statement here
    if autofix == AutofixBehavior.APPLY:
        apply_fixes(filtered_matches_by_rule.kept, False)
    elif autofix == AutofixBehavior.REPORT:
        apply_fixes(filtered_matches_by_rule.kept, True)
    elif autofix == AutofixBehavior.IGNORE:
        pass
    else:
        raise ValueError(f"Unrecognized autofix behavior: {autofix}")

    renamed_targets = set(
        baseline_handler.status.renamed.values() if baseline_handler else []
    )

    log.info(
        "scan analysis completed",
        **{
            "scan.targets.count": len(output_extra.all_targets.targets),
            "scan.rules.executed.count": executed_rule_count,
            "scan.rules.missed.count": missed_rule_count,
            "scan.findings.count": sum(
                len(matches) for matches in filtered_matches_by_rule.kept.values()
            ),
            "scan.errors.count": len(semgrep_errors),
        },
    )

    return (
        filtered_matches_by_rule,
        semgrep_errors,
        renamed_targets,
        target_manager.ignore_log,
        filtered_rules,
        profiler,
        output_extra,
        shown_severities,
        dependencies,
        dependency_parser_errors,
        executed_rule_count,
        missed_rule_count,
        all_subprojects,
        sca_symbol_analysis,
        changed_dependency_sources,
    )


# This is called from join_rule.py and test.py (and maybe tools wrapping
# semgrep)
# old: this used to be called semgrep.semgrep_main.invoke_semgrep()
# and was part of an unofficial Python API but external users should
# instead wrap the CLI, not this internal Python function that will
# soon disappear.
def run_scan_and_return_json(
    *,
    config: Path,
    scanning_roots: List[Path],
    output_settings: Optional[OutputSettings] = None,
    **kwargs: Any,
) -> Union[Dict[str, Any], str]:
    """
    Return Semgrep results of 'config' on 'targets' as a dict|str
    Uses default arguments of 'run_scan.run_scan' unless overwritten with 'kwargs'
    """
    if output_settings is None:
        output_settings = OutputSettings(output_format=OutputFormat.JSON)

    StringIO()
    output_handler = OutputHandler(
        output_settings, disable_nosem=kwargs.get("disable_nosem", False)
    )
    (
        filtered_matches_by_rule,
        _,
        _,
        _,
        filtered_rules,
        profiler,
        output_extra,
        shown_severities,
        _,
        _,
        _,
        _,
        _all_subprojects,
        _,
        _,
    ) = run_scan(
        output_handler=output_handler,
        scanning_roots=[str(t) for t in scanning_roots],
        pattern="",
        lang="",
        config_strs=[str(config)],
        **kwargs,
    )

    output_handler.rules = frozenset(filtered_rules)
    output_handler.rule_matches = [
        m for ms in filtered_matches_by_rule.kept.values() for m in ms
    ]
    output_handler.profiler = profiler
    output_handler.severities = shown_severities
    output_handler.explanations = output_extra.core.explanations
    output_handler.extra = output_extra

    outputs = tuple(output_handler._build_outputs())
    if len(outputs) != 1:
        raise RuntimeError("run_scan_and_return_json: expects a single output")

    return json.loads(outputs[0][1])  # type: ignore
