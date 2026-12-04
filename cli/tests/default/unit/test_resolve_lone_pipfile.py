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
"""A Pipfile with no Pipfile.lock.

It pins nothing, so only pipenv can resolve it. It goes through the same gate
as a Pipfile with its lock: local builds allowed and path-to-transitivity on.
"""
from pathlib import Path
from pathlib import PosixPath

import pytest

import semgrep.semgrep_interfaces.semgrep_output_v1 as out
from semdep.matchers.base import ExactLockfileManifestMatcher
from semdep.subproject_matchers import MATCHERS
from semgrep.resolve_dependency_source import resolve_dependency_source
from semgrep.resolve_subprojects import match_subprojects
from semgrep.subproject import DependencyResolutionConfig
from semgrep.types import fake_targets_of_paths


PIPFILE = out.Manifest(out.ManifestKind(out.Pipfile()), out.Fpath("app/Pipfile"))

LONE_PIPFILE = out.DependencySource(out.ManifestOnly(PIPFILE))

INFLECT = out.FoundDependency(
    package="inflect",
    version="7.5.0",
    ecosystem=out.Ecosystem(out.Pypi()),
    allowed_hashes={},
    transitivity=out.DependencyKind(out.Direct()),
    lockfile_path=out.Fpath("app/Pipfile"),
)

PIPENV_FAILED = out.ResolutionErrorKind(
    out.ResolutionCmdFailed_(
        out.ResolutionCmdFailed(command="pipenv lock", message="no matching dist")
    )
)


def _pipenv_matcher() -> ExactLockfileManifestMatcher:
    for matcher in MATCHERS:
        if isinstance(
            matcher, ExactLockfileManifestMatcher
        ) and matcher.manifest_kind == out.ManifestKind(out.Pipfile()):
            return matcher
    raise AssertionError("no Pipfile matcher")


def _config(*, allow_local_builds: bool, ptt_enabled: bool):
    return DependencyResolutionConfig(
        allow_local_builds=allow_local_builds,
        ptt_enabled=ptt_enabled,
        resolve_untargeted_subprojects=False,
        download_dependency_source_code=False,
    )


@pytest.mark.quick
def test_lone_pipfile_is_a_subproject() -> None:
    subprojects, used = _pipenv_matcher().make_subprojects(
        fake_targets_of_paths([Path("app/Pipfile")])
    )

    assert used == frozenset([Path("app/Pipfile")])
    assert subprojects == [
        out.Subproject(
            root_dir=out.Fpath("app"),
            dependency_source=LONE_PIPFILE,
            ecosystem=out.Ecosystem(out.Pypi()),
        )
    ]


@pytest.mark.quick
def test_pipfile_with_lock_is_unchanged() -> None:
    subprojects, _ = _pipenv_matcher().make_subprojects(
        fake_targets_of_paths([Path("app/Pipfile"), Path("app/Pipfile.lock")])
    )

    assert [s.dependency_source for s in subprojects] == [
        out.DependencySource(
            out.ManifestLockfile(
                (
                    PIPFILE,
                    out.Lockfile(
                        out.LockfileKind(out.PipfileLock()),
                        out.Fpath("app/Pipfile.lock"),
                    ),
                )
            )
        )
    ]


@pytest.mark.quick
def test_resolved_with_pipenv(mocker) -> None:
    rpc = mocker.patch("semgrep.resolve_dependency_source.resolve_dependencies")
    resolved = out.ResolvedDependency((INFLECT, None))
    rpc.return_value = [
        (LONE_PIPFILE, out.ResolutionResult(out.ResolutionOk(([resolved], []))))
    ]

    result = resolve_dependency_source(
        LONE_PIPFILE, _config(allow_local_builds=True, ptt_enabled=True)
    )

    rpc.assert_called_once()
    assert rpc.call_args.args[0] == [LONE_PIPFILE]
    assert rpc.call_args.args[2] is True  # allow_local_builds
    assert result.deps == (out.ResolutionMethod(out.DynamicResolution()), [resolved])
    assert result.errors == []
    assert result.targets == [PosixPath("app/Pipfile")]


@pytest.mark.quick
def test_disabled_without_local_builds(mocker) -> None:
    """Like a lone setup.py, it is listed as disabled, not dropped."""
    rpc = mocker.patch("semgrep.resolve_dependency_source.resolve_dependencies")

    result = resolve_dependency_source(
        LONE_PIPFILE, _config(allow_local_builds=False, ptt_enabled=True)
    )

    rpc.assert_not_called()
    assert result.deps == out.UnresolvedReason(out.UnresolvedDisabled())
    assert result.errors == []


@pytest.mark.quick
@pytest.mark.parametrize("allow_local_builds", [False, True])
def test_not_resolved_without_ptt(mocker, allow_local_builds) -> None:
    """Same gate as a Pipfile with its lock: no pipenv without path-to-transitivity."""
    rpc = mocker.patch("semgrep.resolve_dependency_source.resolve_dependencies")

    result = resolve_dependency_source(
        LONE_PIPFILE,
        _config(allow_local_builds=allow_local_builds, ptt_enabled=False),
    )

    rpc.assert_not_called()
    assert result.deps == out.UnresolvedReason(out.UnresolvedUnsupported())
    assert result.errors == []


@pytest.mark.quick
def test_pipenv_failure_is_reported(mocker) -> None:
    """There is no lock to fall back to, so pipenv's error is reported."""
    rpc = mocker.patch("semgrep.resolve_dependency_source.resolve_dependencies")
    rpc.return_value = [
        (LONE_PIPFILE, out.ResolutionResult(out.ResolutionError([PIPENV_FAILED])))
    ]

    result = resolve_dependency_source(
        LONE_PIPFILE, _config(allow_local_builds=True, ptt_enabled=True)
    )

    assert result.deps == out.UnresolvedReason(out.UnresolvedFailed())
    assert result.errors == [
        out.ScaResolutionError(
            type_=PIPENV_FAILED,
            dependency_source_file=out.Fpath("app/Pipfile"),
        )
    ]


@pytest.mark.quick
def test_lone_pipfile_next_to_requirements_txt_is_dropped() -> None:
    """The requirements.txt already lists the packages; resolving the Pipfile
    again would report each one twice, maybe at other versions."""
    subprojects = match_subprojects(
        fake_targets_of_paths([Path("app/Pipfile"), Path("app/requirements.txt")]),
        MATCHERS,
    )

    assert [s.dependency_source for s in subprojects] == [
        out.DependencySource(
            out.LockfileOnly(
                out.Lockfile(
                    out.LockfileKind(out.PipRequirementsTxt()),
                    out.Fpath("app/requirements.txt"),
                )
            )
        )
    ]


@pytest.mark.quick
def test_lone_pipfile_kept_next_to_other_root() -> None:
    subprojects = match_subprojects(
        fake_targets_of_paths([Path("app/Pipfile"), Path("lib/requirements.txt")]),
        MATCHERS,
    )

    assert LONE_PIPFILE in [s.dependency_source for s in subprojects]
    assert len(subprojects) == 2


@pytest.mark.quick
def test_lone_pipfile_next_to_lone_requirements_in_is_dropped() -> None:
    """One Python project per root: pip resolves the requirements.in."""
    subprojects = match_subprojects(
        fake_targets_of_paths([Path("app/Pipfile"), Path("app/requirements.in")]),
        MATCHERS,
    )

    assert [s.dependency_source for s in subprojects] == [
        out.DependencySource(
            out.ManifestOnly(
                out.Manifest(
                    out.ManifestKind(out.RequirementsIn()),
                    out.Fpath("app/requirements.in"),
                )
            )
        )
    ]
