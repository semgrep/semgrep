#
# Copyright (c) 2024-2025 Semgrep Inc.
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
import hashlib
from collections import defaultdict
from dataclasses import dataclass
from dataclasses import field
from pathlib import Path
from typing import Dict
from typing import Generator
from typing import Iterable
from typing import List
from typing import Optional
from typing import Tuple
from typing import Union

import semgrep.semgrep_interfaces.semgrep_output_v1 as out
from semgrep.simple_profiling import simple_profiling
from semgrep.types import Target


@dataclass(frozen=True)
class DependencyResolutionConfig:
    # Allow resolving dependencies by building projects, installing
    # dependencies, etc. This must be explicitly enabled because it introduces
    # a security risk since it may cause arbitrary code to be executed.
    allow_local_builds: bool

    # Use resolvers that have been updated to parse dependency paths from
    # lockfiles and other dependency sources.
    ptt_enabled: bool

    # If true, resolve all found subprojects, even if they are not explicitly
    # targeted. This is used because one customer requires that all subprojects
    # are resolved even for diff scans.
    resolve_untargeted_subprojects: bool

    # download source code for each subproject's dependencies.
    download_dependency_source_code: bool

    # Report Gradle dependencies separately for each module build file.
    gradle_module_attribution: bool = False

    # Use only the experimental ocaml parsers. This may
    # produce different results from the python parsers. Note that ocaml parsers
    # may be used even when False when necessary for feature support or when
    # they have been validated.
    use_experimental_ocaml_parsers: bool = False

    # Extra environment variables to pass to package manager subprocesses.
    # Parsed from SEMGREP_LOCAL_BUILD_ENV JSON object.
    local_build_env: Dict[str, str] = field(default_factory=dict)

    # directory containing precomputed dependencies for subprojects
    # in CycloneDX SBOM JSON format.
    precomputed_dependencies_dir: Path | None = None

    # Note: is_baseline_scan is scan-phase state rather than resolution config,
    # but it's here because attach_auxillary_sboms needs it when selecting
    # the head/ vs base/ SBOM directory during resolution.
    is_baseline_scan: bool = False

    # If true, resolve only the subprojects whose ecosystem is evaluated by at
    # least one of the rules being run, and skip the rest. Set for partial scans
    # (see --x-partial-scan-rule-id), which run a restricted set of rules and so
    # cannot produce a finding for any other ecosystem.
    restrict_resolution_to_rule_ecosystems: bool = False


# A classification of subprojects we use to deterine support for various features.
# Not a perfect classification (doesn't handle multi-lockfile sources), but works
# well enough for current purposes.
SubprojectKind = Union[
    Tuple[out.ManifestKind, None],
    Tuple[None, out.LockfileKind],
    Tuple[out.ManifestKind, out.LockfileKind],
]


def from_resolved_dependencies(
    deps: List[out.ResolvedDependency],
) -> Dict[out.DependencyChild, List[out.ResolvedDependency]]:
    mapping: Dict[out.DependencyChild, List[out.ResolvedDependency]] = {}
    for x in deps:
        (dep, downloaded_dep) = x.value
        k = out.DependencyChild(dep.package, dep.version)
        if k not in mapping:
            mapping[k] = []
        mapping[k].append(out.ResolvedDependency((dep, downloaded_dep)))
    return mapping


def iter_dependencies(
    d: Dict[out.DependencyChild, List[out.ResolvedDependency]],
) -> Generator[out.ResolvedDependency, None, None]:
    for dep_group in d.values():
        for dep in dep_group:
            yield dep


def iter_found_dependencies(
    d: Dict[out.DependencyChild, List[out.ResolvedDependency]],
) -> Generator[out.FoundDependency, None, None]:
    for x in iter_dependencies(d):
        (found_dep, _) = x.value
        yield found_dep


def count_resolved_dependencies(
    d: Dict[out.DependencyChild, List[out.ResolvedDependency]],
) -> int:
    """
    Count the number of dependencies
    """
    return sum(1 for _ in iter_dependencies(d))


def make_dependencies_by_source_path(
    d: Dict[out.DependencyChild, List[out.ResolvedDependency]],
) -> Tuple[Dict[str, List[out.FoundDependency]], List[out.FoundDependency]]:
    """
    Returns a mapping of lockfile paths to dependencies found in that lockfile.

    Also returns a list of FoundDependencies that did not have a lockfile
    available.
    """
    lockfile_to_deps: Dict[str, List[out.FoundDependency]] = defaultdict(list)
    unknown_lockfile: List[out.FoundDependency] = []

    for dep in iter_found_dependencies(d):
        if dep.lockfile_path is not None:
            lockfile_to_deps[str(dep.lockfile_path.value)].append(dep)
        else:
            unknown_lockfile.append(dep)

    return dict(lockfile_to_deps), unknown_lockfile


def get_display_paths(dep: out.DependencySource) -> List[Path]:
    ds = dep.value
    if isinstance(ds, out.ManifestOnly):
        return [Path(ds.value.path.value)]
    elif isinstance(ds, out.LockfileOnly):
        return [Path(ds.value.path.value)]
    elif isinstance(ds, out.ManifestLockfile):
        # Original implementation shows only the lockfile's display path.
        return [Path(ds.value[1].path.value)]
    elif isinstance(ds, out.MultiLockfile):
        # ds.sources is a list of lockfile_dependency_source variants.
        return [path for src in ds.value for path in get_display_paths(src)]
    elif isinstance(ds, out.AuxillarySBOM):
        # we only include permanent SBOMs here, not ephemeral ones
        sbom, rest = ds.value
        return (
            [Path(sbom.path.value)] if not sbom.is_ephemeral else []
        ) + get_display_paths(rest)
    else:
        raise TypeError(f"Unexpected dependency_source variant: {type(ds)}")


def get_all_source_files(dep: out.DependencySource) -> List[Path]:
    ds = dep.value
    if isinstance(ds, out.ManifestOnly):
        return [Path(ds.value.path.value)]
    elif isinstance(ds, out.LockfileOnly):
        return [Path(ds.value.path.value)]
    elif isinstance(ds, out.ManifestLockfile):
        return [Path(ds.value[0].path.value), Path(ds.value[1].path.value)]
    elif isinstance(ds, out.MultiLockfile):
        return [path for src in ds.value for path in get_all_source_files(src)]
    elif isinstance(ds, out.AuxillarySBOM):
        return [Path(ds.value[0].path.value)] + get_all_source_files(ds.value[1])
    else:
        raise TypeError(f"Unexpected dependency_source variant: {type(ds)}")


def to_stats_output(dep: out.DependencySource) -> List[out.DependencySourceFile]:
    ds = dep.value
    if isinstance(ds, out.ManifestOnly):
        manifest = ds.value
        return [
            out.DependencySourceFile(
                kind=out.DependencySourceFileKind(out.Manifest_(manifest.kind)),
                path=manifest.path,
            )
        ]
    elif isinstance(ds, out.LockfileOnly):
        lockfile = ds.value
        return [
            out.DependencySourceFile(
                kind=out.DependencySourceFileKind(out.Lockfile_(lockfile.kind)),
                path=lockfile.path,
            )
        ]
    elif isinstance(ds, out.ManifestLockfile):
        lockfile_entry = out.DependencySourceFile(
            kind=out.DependencySourceFileKind(
                value=out.Lockfile_(value=ds.value[1].kind)
            ),
            path=ds.value[1].path,
        )
        manifest_entry = out.DependencySourceFile(
            kind=out.DependencySourceFileKind(
                value=out.Manifest_(value=ds.value[0].kind)
            ),
            path=ds.value[0].path,
        )
        return [lockfile_entry, manifest_entry]
    elif isinstance(ds, out.AuxillarySBOM):
        # we just refer to the underlying subproject for this
        # ensure no more recursion
        assert not isinstance(ds.value[1].value, out.AuxillarySBOM)
        return to_stats_output(ds.value[1])
    elif isinstance(ds, out.MultiLockfile):
        return [item for src in ds.value for item in to_stats_output(src)]
    else:
        raise TypeError(f"Unexpected dependency_source variant: {type(ds)}")


def generate_dependency_source_id(ds: out.DependencySource) -> str:
    """
    Generate an opaque string ID for the given dependency source.

    Ephemeral files are not considered when computing the ID. That is,
    the ID for a dependency source with or without an ephemeral SBOM
    will be the same.
    """
    # get_display_paths skips ephemeral sboms, so we don't need special handling here
    normalized_paths = sorted(str(path).strip() for path in get_display_paths(ds))
    return hashlib.sha256("".join(normalized_paths).encode("utf-8")).hexdigest()


def _unresolved_subproject_to_stats(
    sub: out.UnresolvedSubproject,
) -> out.SubprojectStats:
    """Convert an unresolved subproject to subproject stats."""
    return out.SubprojectStats(
        subproject_id=generate_dependency_source_id(sub.info.dependency_source),
        dependency_sources=to_stats_output(sub.info.dependency_source),
        resolved_stats=None,
        unresolved_reason=sub.reason,
        errors=sub.errors,
    )


def _resolved_subproject_to_stats(sub: out.ResolvedSubproject) -> out.SubprojectStats:
    """Convert a resolved subproject to subproject stats."""
    return out.SubprojectStats(
        subproject_id=generate_dependency_source_id(sub.info.dependency_source),
        dependency_sources=to_stats_output(sub.info.dependency_source),
        resolved_stats=out.DependencyResolutionStats(
            ecosystem=sub.ecosystem,
            resolution_method=sub.resolution_method,
            dependency_count=count_resolved_dependencies(sub.resolved_dependencies),
        ),
        unresolved_reason=None,
        errors=sub.errors,
    )


def subproject_to_stats(
    sub: Union[out.ResolvedSubproject, out.UnresolvedSubproject],
) -> out.SubprojectStats:
    """Convert a subproject to subproject stats."""
    if isinstance(sub, out.UnresolvedSubproject):
        return _unresolved_subproject_to_stats(sub)
    elif isinstance(sub, out.ResolvedSubproject):
        return _resolved_subproject_to_stats(sub)
    else:
        raise ValueError(f"Unexpected subproject type: {type(sub)}")


def collect_skipped_subprojects(
    subprojects: Iterable[Union[out.ResolvedSubproject, out.UnresolvedSubproject]],
) -> List[out.SkippedSubproject]:
    """
    Select the subprojects that were deliberately left unresolved and describe
    them for the app.

    Only subprojects with the `skipped` unresolved reason are included: the app
    uses this list to know which dependencies are missing from the reported set
    by design (so it must not treat them as removed), which does not apply to
    subprojects whose resolution was attempted and failed, or whose ecosystem we
    do not support at all.
    """
    return [
        out.SkippedSubproject(
            root_dir=sub.info.root_dir,
            dependency_sources=to_stats_output(sub.info.dependency_source),
        )
        for sub in subprojects
        if isinstance(sub, out.UnresolvedSubproject)
        and isinstance(sub.reason.value, out.UnresolvedSkipped)
    ]


# Resolution errors produced by the resolvers that run a package manager (or
# that cannot run one, e.g. `MissingRequirement`). A subproject that was
# resolved but carries one of these is known to have an incomplete dependency
# list (e.g. a registry refused a request, or the package manager itself
# reported unresolved dependencies). `ParseDependenciesFailed` is not included
# because lockfile parsers report it too.
_BUILD_SIDE_RESOLUTION_ERRORS = (
    out.ResolutionCmdFailed_,
    out.MissingRequirement,
    out.ResourceInaccessible_,
    out.IncompleteDependencyResolution_,
)

_RESOLUTION_ERROR_LABELS = {
    out.UnsupportedManifest: "Unsupported Manifest",
    out.MissingRequirement: "Missing Requirement",
    out.ResolutionCmdFailed_: "Resolution Command Failed",
    out.ParseDependenciesFailed: "Parsing Dependencies Failed",
    out.ScaParseError: "Lockfile Parse Error",
    out.IncompleteDependencyResolution_: "Incomplete Dependency Resolution",
    out.ResourceInaccessible_: "Resource Inaccessible",
}


@dataclass(frozen=True)
class ResolutionFailure:
    """A subproject whose dependency resolution failed, or came back known to
    be incomplete. See `find_resolution_failures`."""

    dependency_sources: Tuple[Path, ...]
    # Human-readable error kinds, in the order reported. Empty if resolution
    # failed without reporting any error.
    reasons: Tuple[str, ...]
    # The resolution errors the resolver reported for the subproject, with
    # their details (e.g. the failed command and its output).
    errors: Tuple[out.ScaResolutionError, ...] = ()
    # The lockfile parse errors reported for the subproject, e.g. when a
    # lockfile could not be parsed at all.
    parse_errors: Tuple[out.DependencyParserError, ...] = ()

    def describe(self) -> str:
        sources = ", ".join(str(p) for p in self.dependency_sources)
        reasons = ", ".join(self.reasons) or "no error details were reported"
        return f"{sources or '(unknown dependency source)'}: {reasons}"


def _resolution_error_kind(error: out.ScaError) -> Optional[object]:
    """The resolution error variant, or None for lockfile parser errors."""
    if isinstance(error.value, out.SCAResol):
        return error.value.value.type_.value
    return None


def _resolution_error_label(error: out.ScaError) -> str:
    kind = _resolution_error_kind(error)
    if kind is None:
        return "Lockfile Parse Error"
    return _RESOLUTION_ERROR_LABELS.get(type(kind), type(kind).__name__.rstrip("_"))


# Lockfile kinds (pip, pipenv) whose failed dynamic resolution falls back to
# parsing the lockfile, keeping the resolver's error on the subproject. See
# resolve_dependency_source.py.
FALLBACK_LOCKFILE_KINDS = (out.PipRequirementsTxt, out.PipfileLock)


def _only_fallback_lockfiles(source: out.DependencySource) -> bool:
    """Whether every lockfile of the source (there is at least one) is of a
    kind whose failed dynamic resolution falls back to the lockfile."""
    kinds: List[object] = []

    def collect(src: out.DependencySource) -> bool:
        value = src.value
        if isinstance(value, out.MultiLockfile):
            return all(collect(x) for x in value.value)
        if isinstance(value, out.LockfileOnly):
            kinds.append(value.value.kind.value)
            return True
        if isinstance(value, out.ManifestLockfile):
            kinds.append(value.value[1].kind.value)
            return True
        return False

    return (
        collect(source)
        and bool(kinds)
        and all(isinstance(k, FALLBACK_LOCKFILE_KINDS) for k in kinds)
    )


def find_resolution_failures(
    subprojects: Iterable[Union[out.ResolvedSubproject, out.UnresolvedSubproject]],
) -> List[ResolutionFailure]:
    """
    Select the subprojects whose dependency resolution was attempted and
    either failed or is known to be incomplete.

    - An unresolved subproject counts if its reason is `failed`, even if no
      error was reported (e.g. the RPC to the resolver crashed), unless every
      reported error is `UnsupportedManifest`: that is a limitation of Semgrep,
      not something the user can fix.
    - A resolved subproject counts if it carries a build-side error (see
      `_BUILD_SIDE_RESOLUTION_ERRORS`). Lockfile parse errors on a resolved
      subproject (some dependencies were found) do not count, and neither
      does a subproject resolved by parsing its lockfile, or one whose
      lockfiles are all pip requirements files or Pipfile.lock files (also
      several, some resolved dynamically): their build-side errors say why
      dynamic resolution of a lockfile failed before the CLI fell back to
      parsing it in full (see `FALLBACK_LOCKFILE_KINDS`). A resolved
      pip or pipenv lockfile reports no build-side error otherwise.
    - Subprojects that were never attempted (`skipped`, `unsupported`,
      `disabled`) never count.
    """
    failures: List[ResolutionFailure] = []
    for sub in subprojects:
        if isinstance(sub, out.UnresolvedSubproject):
            if not isinstance(sub.reason.value, out.UnresolvedFailed):
                continue
            kinds = [_resolution_error_kind(e) for e in sub.errors]
            if kinds and all(isinstance(k, out.UnsupportedManifest) for k in kinds):
                continue
            reported = sub.errors
        else:
            if isinstance(
                sub.resolution_method.value, out.LockfileParsing
            ) or _only_fallback_lockfiles(sub.info.dependency_source):
                continue
            reported = [
                e
                for e in sub.errors
                if isinstance(_resolution_error_kind(e), _BUILD_SIDE_RESOLUTION_ERRORS)
            ]
            if not reported:
                continue
        failures.append(
            ResolutionFailure(
                dependency_sources=tuple(get_display_paths(sub.info.dependency_source)),
                reasons=tuple(
                    dict.fromkeys(_resolution_error_label(e) for e in reported)
                ),
                errors=tuple(
                    e.value.value for e in reported if isinstance(e.value, out.SCAResol)
                ),
                parse_errors=tuple(
                    e.value.value for e in reported if isinstance(e.value, out.SCAParse)
                ),
            )
        )
    return failures


def subproject_to_cli_output_info(
    sub: Union[out.ResolvedSubproject, out.UnresolvedSubproject],
) -> out.CliOutputSubprojectInfo:
    """Convert a subproject to cli output subproject info."""
    stats = subproject_to_stats(sub)
    return out.CliOutputSubprojectInfo(
        dependency_sources=[
            out.Fpath(str(path))
            for path in get_display_paths(sub.info.dependency_source)
        ],
        resolved=isinstance(sub, out.ResolvedSubproject),
        resolved_stats=stats.resolved_stats,
        unresolved_reason=stats.unresolved_reason,
    )


def subproject_to_plan_output(
    sub: out.Subproject, resolution_planned: bool
) -> out.SingleSubprojectPlan:
    return out.SingleSubprojectPlan(
        root_dir=sub.root_dir,
        subproject_id=generate_dependency_source_id(sub.dependency_source),
        resolution_planned=resolution_planned,
    )


class ClosestSubprojectFinder:
    def __init__(self, subprojects: List[out.Subproject]):
        """
        Build an instance of ClosestSubprojectFinder, which includes some precomputation
        to allow calling find_closest_subproject many times without excessive work.
        """
        # holds (subproject, root_dir Path) pairs to avoid unnecessary work
        # in find_closest_subproject
        self.subproject_index: dict[
            out.Ecosystem | None, list[tuple[out.Subproject, Path]]
        ] = defaultdict(list)
        for subproject in subprojects:
            self.subproject_index[subproject.ecosystem].append(
                (subproject, Path(subproject.root_dir.value))
            )
        for ecosystem in self.subproject_index:
            # sort each ecosystem's subprojects in order of decreasing root_dir length
            self.subproject_index[ecosystem].sort(
                key=lambda x: len(x[1].parts), reverse=True
            )

    @simple_profiling
    def find_closest_subproject(
        self, path: Target, ecosystem: out.Ecosystem
    ) -> Optional[out.Subproject]:
        """
        Attempt to find the best SCA project for the given match by looking at the
        parent path of the match and comparing it to the root directories of the
        provided candidates. The best subproject is the one that matches the given
        `ecosystem` and whose root directory is the longest prefix of the given
        `path`.

        Note that this function finds the closest subproject, which is likely to be
        but not necessarily the relevant subproject. Many package managers will
        allow a subproject to be associated with a code file in an arbitrary
        location; potentially entirely outside the subproject's root directory.
        We cannot handle that case without extensive per-package-manager logic, so
        we assume that each code file is associated with the closest subproject up
        the directory tree

        Args:
            path (Target): The path to search for the closest subproject.
            ecosystem (Ecosystem): The ecosystem to consider subprojects for
        """
        sorted_candidates = self.subproject_index[ecosystem]

        path_parents = set([path, *path.fpath.parents])
        for candidate, candidate_root_path in sorted_candidates:
            # we iterate in order of decreasing specificity, so the first match is the closest
            if candidate_root_path in path_parents:
                return candidate

        return None


def find_closest_resolved_subproject(
    path: Path, ecosystem: out.Ecosystem, candidates: List[out.ResolvedSubproject]
) -> Optional[out.ResolvedSubproject]:
    """ """
    sorted_candidates = sorted(
        candidates, key=lambda x: len(Path(x.info.root_dir.value).parts), reverse=True
    )

    for candidate in sorted_candidates:
        for parent in [path, *path.parents]:
            if (
                Path(candidate.info.root_dir.value) == parent
                and candidate.ecosystem == ecosystem
            ):
                return candidate

    return None


def subproject_sort_key(
    subproject: Union[out.ResolvedSubproject, out.UnresolvedSubproject],
) -> Tuple[Tuple[int, int], str]:
    """
    Used to sort subprojects in the table.
    """

    # We want descending order for dependency counts.
    # ResolvedSubprojects should come before UnresolvedSubprojects.
    # So, (0, -count) for resolved, (1, 0) for unresolved.
    if isinstance(subproject, out.ResolvedSubproject):
        dep_count = count_resolved_dependencies(subproject.resolved_dependencies)
        # primary_dep_key: 0 to sort these before unresolved
        # secondary_dep_key: -dep_count for descending numeric sort
        dependency_sort_tuple = (0, -dep_count)
    else:
        # primary_dep_key: 1 to sort these after resolved
        # secondary_dep_key: 0 (doesn't matter as much)
        dependency_sort_tuple = (1, 0)

    # Ascending order for display paths.
    paths = get_display_paths(subproject.info.dependency_source)
    path_key_str = ", ".join(sorted(str(p).lower() for p in paths))

    return (dependency_sort_tuple, path_key_str)


def dep_source_to_subproject_kind(dep_source: out.DependencySource) -> SubprojectKind:
    """
    Determine the "kind" of subproject based on the dependency source.
    """
    ds = dep_source.value
    if isinstance(ds, out.ManifestOnly):
        return (ds.value.kind, None)
    elif isinstance(ds, out.LockfileOnly):
        return (None, ds.value.kind)
    elif isinstance(ds, out.ManifestLockfile):
        return (ds.value[0].kind, ds.value[1].kind)
    elif isinstance(ds, out.AuxillarySBOM):
        # we just refer to the underlying subproject for this
        # ensure no more recursion
        assert not isinstance(ds.value[1].value, out.AuxillarySBOM)
        return dep_source_to_subproject_kind(ds.value[1])
    elif isinstance(ds, out.MultiLockfile):
        # the SubprojectKind type doesn't really capture all the details
        # of multi-lockfile sources. We just take the first source in the list,
        # which should capture the kind of all of them.
        if len(ds.value) == 0:
            raise ValueError("MultiLockfile with no sources not allowed")
        first_dep_source = ds.value[0]
        if isinstance(first_dep_source, out.MultiLockfile):
            raise ValueError("MultiLockfile inside MultiLockfile not allowed")
        return dep_source_to_subproject_kind(first_dep_source)
    raise ValueError(f"Unexpected dependency_source variant: {type(ds)}")
