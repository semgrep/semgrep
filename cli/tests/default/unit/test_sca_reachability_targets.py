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
Which subprojects a diff scan checks for reachability in unchanged code.

The end-to-end behaviour is covered by e2e/test_sca_diff_scan_reachability.py;
subprojects without a lockfile need a build to resolve, so they are covered
here with hand-built subprojects.
"""
import logging
import subprocess
from collections import defaultdict
from pathlib import Path
from typing import Set
from typing import Union

import pytest

import semgrep.semgrep_interfaces.semgrep_output_v1 as out
from semgrep.git import BaselineHandler
from semgrep.resolve_subprojects import compute_sca_reachability_targets
from semgrep.rule import Rule
from semgrep.subproject import DependencyResolutionConfig
from semgrep.subproject import from_resolved_dependencies
from semgrep.target_manager import TargetManager
from semgrep.types import fpaths_of_targets
from semgrep.verbose_logging import VerboseLogging

RULE = Rule(
    {
        "id": "vulnerable-requests-get",
        "r2c-internal-project-depends-on": {
            "namespace": "pypi",
            "package": "requests",
            "version": "< 2.32.0",
        },
        "languages": ["python"],
        "patterns": ["pattern"],
    }
)

# Matches no version the tests use.
OLD_REQUESTS_RULE = Rule(
    {
        "id": "vulnerable-old-requests-get",
        "r2c-internal-project-depends-on": {
            "namespace": "pypi",
            "package": "requests",
            "version": "< 2.0.0",
        },
        "languages": ["python"],
        "patterns": ["pattern"],
    }
)

PYPI = out.Ecosystem(out.Pypi())

LOCKFILE = out.DependencySource(
    out.LockfileOnly(
        out.Lockfile(
            out.LockfileKind(out.PipRequirementsTxt()), out.Fpath("requirements.txt")
        )
    )
)
MANIFEST_ONLY = out.DependencySource(
    out.ManifestOnly(
        out.Manifest(out.ManifestKind(out.PyprojectToml()), out.Fpath("pyproject.toml"))
    )
)
SBOM = out.DependencySource(
    out.AuxillarySBOM(
        (
            out.Sbom(
                kind=out.SbomKind(out.CycloneDXJson()),
                is_ephemeral=False,
                path=out.Fpath("bom.json"),
            ),
            LOCKFILE,
        )
    )
)


LONE_PIPFILE = out.DependencySource(
    out.ManifestOnly(
        out.Manifest(out.ManifestKind(out.Pipfile()), out.Fpath("service/Pipfile"))
    )
)


def _subproject_with_requests(
    dependency_source: out.DependencySource,
    root_dir: str = ".",
) -> out.ResolvedSubproject:
    """A subproject that depends on requests 2.31.0."""
    requests = out.FoundDependency(
        package="requests",
        version="2.31.0",
        ecosystem=PYPI,
        allowed_hashes=defaultdict(list),
        transitivity=out.DependencyKind(out.Direct()),
        resolved_url=None,
        children=None,
        git_ref=None,
        lockfile_path=out.Fpath("requirements.txt"),
        line_number=1,
    )
    return out.ResolvedSubproject(
        info=out.Subproject(
            root_dir=out.Fpath(root_dir),
            dependency_source=dependency_source,
            ecosystem=PYPI,
        ),
        errors=[],
        resolution_method=out.ResolutionMethod(out.LockfileParsing()),
        resolved_dependencies=from_resolved_dependencies(
            [out.ResolvedDependency((requests, None))]
        ),
        ecosystem=PYPI,
    )


@pytest.mark.kinda_slow
@pytest.mark.parametrize(
    "dependency_source,rule,expected,skipped_with_matching_rule",
    [
        (LOCKFILE, RULE, {Path("caller.py")}, False),
        (MANIFEST_ONLY, RULE, set(), True),
        (SBOM, RULE, set(), True),
        # Nothing vulnerable, so nothing would have been checked.
        (MANIFEST_ONLY, OLD_REQUESTS_RULE, set(), False),
    ],
    ids=["lockfile", "manifest-only", "sbom", "manifest-only-not-vulnerable"],
)
def test_only_subprojects_with_a_lockfile_check_unchanged_code(
    git_tmp_path: Path,
    caplog: pytest.LogCaptureFixture,
    dependency_source: out.DependencySource,
    rule: Rule,
    expected: Set[Path],
    skipped_with_matching_rule: bool,
):
    # The diff adds a vulnerable requests to every dependency source and
    # leaves the caller alone. With a lockfile, the base dependencies are read
    # from it, so the rule also scans the caller. Without one they cannot be
    # read without a build, and the subproject is judged as before, against
    # the changed files only.
    sources = ["requirements.txt", "pyproject.toml", "bom.json"]
    Path("caller.py").write_text("import requests\n\nrequests.get('')\n")
    for source in sources:
        Path(source).write_text("")
    subprocess.run(["git", "add", "."], check=True, capture_output=True)
    subprocess.run(["git", "commit", "-m", "base"], check=True, capture_output=True)
    base_commit = subprocess.check_output(
        ["git", "rev-parse", "HEAD"], encoding="utf-8"
    ).strip()
    for source in sources:
        Path(source).write_text("requests==2.31.0\n")
    subprocess.run(["git", "add", "."], check=True, capture_output=True)
    subprocess.run(
        ["git", "commit", "-m", "add requests"], check=True, capture_output=True
    )
    target_manager = TargetManager(
        scanning_root_strings=frozenset([Path(".")]),
        baseline_handler=BaselineHandler(base_commit, True),
    )

    with caplog.at_level(
        VerboseLogging.VERBOSE_LOG_LEVEL, logger="semgrep.resolve_subprojects"
    ):
        targets = compute_sca_reachability_targets(
            target_manager,
            [rule],
            [_subproject_with_requests(dependency_source)],
            DependencyResolutionConfig(
                allow_local_builds=True,
                ptt_enabled=False,
                resolve_untargeted_subprojects=False,
                download_dependency_source_code=False,
            ),
        )

    assert (
        fpaths_of_targets(target for files in targets.values() for target in files)
        == expected
    )
    # Having no lockfile is a property of the project, so skipping one is
    # never a warning: it would repeat on most diffs that change a manifest.
    # Those with vulnerable dependencies are reported at verbose level.
    assert [
        r.getMessage() for r in caplog.records if r.levelno >= logging.WARNING
    ] == []
    skipped = [
        r.getMessage()
        for r in caplog.records
        if "with vulnerable dependencies but no lockfile" in r.getMessage()
    ]
    assert len(skipped) == (1 if skipped_with_matching_rule else 0), caplog.text


@pytest.mark.kinda_slow
@pytest.mark.parametrize(
    "allow_local_builds,expected",
    [
        (False, {Path("caller.py"), Path("service/caller.py")}),
        (True, {Path("caller.py")}),
    ],
    ids=["pipfile-not-resolved", "pipfile-resolved"],
)
def test_code_next_to_an_unresolved_lone_pipfile_belongs_to_the_enclosing_project(
    git_tmp_path: Path,
    allow_local_builds: bool,
    expected: Set[Path],
):
    # The diff adds a vulnerable requests to the root requirements.txt. The
    # service directory has a Pipfile with no Pipfile.lock, which only a build
    # can resolve. When this scan does not resolve it, findings in the code
    # next to it are attributed to the root project, so that code is checked
    # too. When this scan resolves it, that code is its own project's.
    Path("service").mkdir()
    Path("caller.py").write_text("import requests\n\nrequests.get('')\n")
    Path("service/caller.py").write_text("import requests\n\nrequests.get('')\n")
    Path("service/Pipfile").write_text("[packages]\n")
    Path("requirements.txt").write_text("")
    subprocess.run(["git", "add", "."], check=True, capture_output=True)
    subprocess.run(["git", "commit", "-m", "base"], check=True, capture_output=True)
    base_commit = subprocess.check_output(
        ["git", "rev-parse", "HEAD"], encoding="utf-8"
    ).strip()
    Path("requirements.txt").write_text("requests==2.31.0\n")
    subprocess.run(["git", "add", "."], check=True, capture_output=True)
    subprocess.run(
        ["git", "commit", "-m", "add requests"], check=True, capture_output=True
    )
    target_manager = TargetManager(
        scanning_root_strings=frozenset([Path(".")]),
        baseline_handler=BaselineHandler(base_commit, True),
    )
    service: Union[out.ResolvedSubproject, out.UnresolvedSubproject]
    if allow_local_builds:
        service = _subproject_with_requests(LONE_PIPFILE, root_dir="service")
    else:
        service = out.UnresolvedSubproject(
            info=out.Subproject(
                root_dir=out.Fpath("service"),
                dependency_source=LONE_PIPFILE,
                ecosystem=PYPI,
            ),
            reason=out.UnresolvedReason(out.UnresolvedDisabled()),
            errors=[],
        )

    targets = compute_sca_reachability_targets(
        target_manager,
        [RULE],
        [_subproject_with_requests(LOCKFILE), service],
        DependencyResolutionConfig(
            allow_local_builds=allow_local_builds,
            ptt_enabled=True,
            resolve_untargeted_subprojects=False,
            download_dependency_source_code=False,
        ),
    )

    assert (
        fpaths_of_targets(target for files in targets.values() for target in files)
        == expected
    )
