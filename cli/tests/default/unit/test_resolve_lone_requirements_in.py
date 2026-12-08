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
"""A requirements.in with no compiled requirements file.

It pins nothing, so only pip can resolve it. It goes through the same gate as
pip for a requirements.txt: local builds allowed and path-to-transitivity on.
"""
from pathlib import Path
from pathlib import PosixPath

import pytest

import semgrep.semgrep_interfaces.semgrep_output_v1 as out
from semdep.subproject_matchers import MATCHERS
from semgrep.resolve_dependency_source import resolve_dependency_source
from semgrep.resolve_subprojects import match_subprojects
from semgrep.subproject import DependencyResolutionConfig
from semgrep.types import fake_targets_of_paths


LONE_REQUIREMENTS_IN = out.DependencySource(
    out.ManifestOnly(
        out.Manifest(
            out.ManifestKind(out.RequirementsIn()), out.Fpath("requirements.in")
        )
    )
)

HTTPX = out.FoundDependency(
    package="httpx",
    version="0.28.1",
    ecosystem=out.Ecosystem(out.Pypi()),
    allowed_hashes={},
    transitivity=out.DependencyKind(out.Direct()),
    lockfile_path=out.Fpath("requirements.in"),
)

PIP_FAILED = out.ResolutionErrorKind(
    out.ResolutionCmdFailed_(
        out.ResolutionCmdFailed(command="pip install", message="no matching dist")
    )
)


def _config(*, allow_local_builds: bool, ptt_enabled: bool):
    return DependencyResolutionConfig(
        allow_local_builds=allow_local_builds,
        ptt_enabled=ptt_enabled,
        resolve_untargeted_subprojects=False,
        download_dependency_source_code=False,
    )


@pytest.mark.quick
def test_resolved_with_pip(mocker) -> None:
    rpc = mocker.patch("semgrep.resolve_dependency_source.resolve_dependencies")
    resolved = out.ResolvedDependency((HTTPX, None))
    rpc.return_value = [
        (
            LONE_REQUIREMENTS_IN,
            out.ResolutionResult(out.ResolutionOk(([resolved], []))),
        )
    ]

    result = resolve_dependency_source(
        LONE_REQUIREMENTS_IN, _config(allow_local_builds=True, ptt_enabled=True)
    )

    rpc.assert_called_once()
    assert rpc.call_args.args[0] == [LONE_REQUIREMENTS_IN]
    assert rpc.call_args.args[2] is True  # allow_local_builds
    assert result.deps == (out.ResolutionMethod(out.DynamicResolution()), [resolved])
    assert result.errors == []
    assert result.targets == [PosixPath("requirements.in")]


@pytest.mark.quick
def test_disabled_without_local_builds(mocker) -> None:
    """Like a lone setup.py, it is listed as disabled, not dropped."""
    rpc = mocker.patch("semgrep.resolve_dependency_source.resolve_dependencies")

    result = resolve_dependency_source(
        LONE_REQUIREMENTS_IN, _config(allow_local_builds=False, ptt_enabled=True)
    )

    rpc.assert_not_called()
    assert result.deps == out.UnresolvedReason(out.UnresolvedDisabled())
    assert result.errors == []


@pytest.mark.quick
@pytest.mark.parametrize("allow_local_builds", [False, True])
def test_not_resolved_without_ptt(mocker, allow_local_builds) -> None:
    """Same gate as a requirements.txt: no pip without path-to-transitivity."""
    rpc = mocker.patch("semgrep.resolve_dependency_source.resolve_dependencies")

    result = resolve_dependency_source(
        LONE_REQUIREMENTS_IN,
        _config(allow_local_builds=allow_local_builds, ptt_enabled=False),
    )

    rpc.assert_not_called()
    assert result.deps == out.UnresolvedReason(out.UnresolvedUnsupported())
    assert result.errors == []


@pytest.mark.quick
def test_pip_failure_is_reported(mocker) -> None:
    """There is no file to fall back to, so pip's error is reported."""
    rpc = mocker.patch("semgrep.resolve_dependency_source.resolve_dependencies")
    rpc.return_value = [
        (LONE_REQUIREMENTS_IN, out.ResolutionResult(out.ResolutionError([PIP_FAILED])))
    ]

    result = resolve_dependency_source(
        LONE_REQUIREMENTS_IN, _config(allow_local_builds=True, ptt_enabled=True)
    )

    assert result.deps == out.UnresolvedReason(out.UnresolvedFailed())
    assert result.errors == [
        out.ScaResolutionError(
            type_=PIP_FAILED,
            dependency_source_file=out.Fpath("requirements.in"),
        )
    ]


@pytest.mark.quick
def test_lone_requirements_in_next_to_setup_py_is_dropped() -> None:
    """The setup.py subproject already lists the packages; resolving the .in
    again would report each one twice, maybe at other versions."""
    subprojects = match_subprojects(
        fake_targets_of_paths([Path("requirements.in"), Path("setup.py")]),
        MATCHERS,
    )

    assert [s.dependency_source for s in subprojects] == [
        out.DependencySource(
            out.ManifestOnly(
                out.Manifest(out.ManifestKind(out.SetupPy()), out.Fpath("setup.py"))
            )
        )
    ]


@pytest.mark.quick
def test_lone_requirements_in_alone_is_kept() -> None:
    subprojects = match_subprojects(
        fake_targets_of_paths([Path("requirements.in")]), MATCHERS
    )

    assert [s.dependency_source for s in subprojects] == [LONE_REQUIREMENTS_IN]


@pytest.mark.quick
def test_requirements_in_paired_only_by_name_is_kept() -> None:
    """requirements-dev.txt does not say it was compiled from requirements.in,
    so the .in is also resolved on its own: a pip requirements subproject in
    the same root does not hide it."""
    subprojects = match_subprojects(
        fake_targets_of_paths([Path("requirements.in"), Path("requirements-dev.txt")]),
        MATCHERS,
    )

    assert LONE_REQUIREMENTS_IN in [s.dependency_source for s in subprojects]
    assert len(subprojects) == 2
