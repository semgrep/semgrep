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
from dataclasses import replace
from pathlib import PosixPath
from unittest.mock import patch

import pytest

import semgrep.semgrep_interfaces.semgrep_output_v1 as out
from semdep.parsers.util import DependencyParser
from semdep.parsers.util import LockfileParseFailure
from semgrep.resolve_dependency_source import _handle_lockfile_source
from semgrep.resolve_dependency_source import _handle_manifest_only_source
from semgrep.resolve_dependency_source import resolve_dependency_source
from semgrep.subproject import DependencyResolutionConfig
from semgrep.subproject import find_resolution_failures
from semgrep.subproject import from_resolved_dependencies


@pytest.mark.quick
@patch("semgrep.resolve_dependency_source.PARSERS_BY_LOCKFILE_KIND")
def test_handle_missing_parser_for_lockfile(mock_parsers_dict) -> None:
    """
    Test that _handle_lockfile_source returns the correct values when a parser is missing for the lockfile kind.
    """

    # Pretend a parser is missing for the lockfile kind
    mock_parsers_dict.__getitem__.return_value = None
    mock_parsers_dict.get.return_value = None

    dep_source = out.ManifestLockfile(
        (
            out.Manifest(
                out.ManifestKind(value=out.PyprojectToml()),
                out.Fpath("pyproject.toml"),
            ),
            out.Lockfile(
                out.LockfileKind(value=out.GradleLockfile()),
                out.Fpath("uv.lock"),
            ),
        ),
    )

    result = _handle_lockfile_source(
        dep_source, DependencyResolutionConfig(False, False, False, False)
    )

    assert isinstance(result.deps, out.UnresolvedReason)
    assert result.deps.value == out.UnresolvedUnsupported()
    assert result.errors == []
    assert result.targets == []


@pytest.mark.quick
@patch("semgrep.resolve_dependency_source.PARSERS_BY_LOCKFILE_KIND")
def test_dependency_parser_exception(mock_parsers_dict) -> None:
    """
    Test that _handle_lockfile_source returns the correct values when a parser is raises an exception
    """

    def bad_parse(lockfile, manfiest):
        raise KeyError("Oh No")

    # Pretend a parser is missing for the lockfile kind
    mock_parsers_dict.__getitem__.return_value = DependencyParser(bad_parse)
    mock_parsers_dict.get.return_value = DependencyParser(bad_parse)

    dep_source = out.ManifestLockfile(
        (
            out.Manifest(
                out.ManifestKind(value=out.PyprojectToml()),
                out.Fpath("pyproject.toml"),
            ),
            out.Lockfile(
                out.LockfileKind(value=out.PoetryLock()),
                out.Fpath("poetry.lock"),
            ),
        ),
    )

    result = _handle_lockfile_source(
        dep_source, DependencyResolutionConfig(False, False, False, False)
    )

    assert isinstance(result.deps, out.UnresolvedReason)
    assert result.deps.value == out.UnresolvedFailed()
    assert len(result.errors) == 1
    assert str(result.errors[0]) == str(
        out.ScaResolutionError(
            type_=out.ResolutionErrorKind(
                value=out.ParseDependenciesFailed(value=str(KeyError("Oh No")))
            ),
            dependency_source_file=out.Fpath("poetry.lock"),
        )
    )
    assert result.targets == []


POETRY_SOURCE = out.ManifestLockfile(
    (
        out.Manifest(
            out.ManifestKind(value=out.PyprojectToml()),
            out.Fpath("pyproject.toml"),
        ),
        out.Lockfile(
            out.LockfileKind(value=out.PoetryLock()),
            out.Fpath("poetry.lock"),
        ),
    ),
)


def _poetry_error(cls, path, reason):
    return cls(
        path=out.Fpath(path),
        parser=out.ScaParserName(out.PPoetryLock()),
        reason=reason,
    )


@pytest.mark.quick
@pytest.mark.parametrize(
    "error",
    [
        _poetry_error(out.DependencyParserError, "pyproject.toml", "bad manifest"),
        _poetry_error(
            out.DependencyParserError,
            "poetry.lock",
            "poetry.lock is unexpectedly empty.",
        ),
        _poetry_error(out.DependencyParserError, "poetry.lock", "skipping entry"),
    ],
    ids=["manifest-error", "empty-lockfile", "skipped-entry"],
)
@patch("semgrep.resolve_dependency_source.PARSERS_BY_LOCKFILE_KIND")
def test_non_fatal_error_keeps_subproject_resolved(mock_parsers_dict, error) -> None:
    parser = DependencyParser(lambda lockfile_path, manifest_path: ([], [error]))
    mock_parsers_dict.get.return_value = parser

    result = _handle_lockfile_source(
        POETRY_SOURCE, DependencyResolutionConfig(False, False, False, False)
    )

    assert result.deps == (out.ResolutionMethod(out.LockfileParsing()), [])
    assert result.errors == [error]
    assert result.targets == [PosixPath("poetry.lock")]


@pytest.mark.quick
@patch("semgrep.resolve_dependency_source.PARSERS_BY_LOCKFILE_KIND")
def test_lockfile_parse_failure_marks_subproject_unresolved(mock_parsers_dict) -> None:
    error = _poetry_error(LockfileParseFailure, "poetry.lock", "invalid TOML")
    parser = DependencyParser(lambda lockfile_path, manifest_path: ([], [error]))
    mock_parsers_dict.get.return_value = parser

    result = _handle_lockfile_source(
        POETRY_SOURCE, DependencyResolutionConfig(False, False, False, False)
    )

    assert result.deps == out.UnresolvedReason(out.UnresolvedFailed())
    assert result.errors == [error]
    assert result.targets == []


@pytest.mark.quick
@pytest.mark.parametrize("enabled", [None, False, True])
@pytest.mark.parametrize("persistent", [False, True])
def test_gradle_module_attribution_rpc_transport(mocker, enabled, persistent):
    """The rollout setting reaches either RPC transport, including baseline scans."""
    config = DependencyResolutionConfig(False, False, False, False)
    if enabled is not None:
        config = replace(config, gradle_module_attribution=enabled)
    config = replace(config, is_baseline_scan=True)
    source = out.ManifestOnly(
        out.Manifest(out.ManifestKind(out.BuildGradle()), out.Fpath("build.gradle"))
    )
    session = mocker.Mock() if persistent else None
    call = session.call if session else mocker.patch("semgrep.rpc_call.rpc_call")
    call.return_value = None

    _handle_manifest_only_source(source, config, rpc_session=session)

    call.assert_called_once()
    params = call.call_args.args[0].value.value
    assert params.to_json().get("gradle_module_attribution", False) is bool(enabled)
    assert params.dependency_sources == [out.DependencySource(source)]


REQUIREMENTS_TXT_SOURCE = out.LockfileOnly(
    out.Lockfile(
        out.LockfileKind(out.PipRequirementsTxt()),
        out.Fpath("requirements.txt"),
    )
)

PIPFILE_SOURCE = out.ManifestLockfile(
    (
        out.Manifest(out.ManifestKind(out.Pipfile()), out.Fpath("Pipfile")),
        out.Lockfile(out.LockfileKind(out.PipfileLock()), out.Fpath("Pipfile.lock")),
    )
)


def _config(*, allow_local_builds: bool, ptt_enabled: bool):
    return DependencyResolutionConfig(
        allow_local_builds=allow_local_builds,
        ptt_enabled=ptt_enabled,
        resolve_untargeted_subprojects=False,
        download_dependency_source_code=False,
    )


def _static_parser(mocker):
    """A Python parser stub, so we can tell when the static parse ran."""
    parser = mocker.Mock(return_value=([], []))
    mocker.patch.dict(
        "semgrep.resolve_dependency_source.PARSERS_BY_LOCKFILE_KIND",
        {
            out.LockfileKind(out.PipRequirementsTxt()): parser,
            out.LockfileKind(out.PipfileLock()): parser,
        },
    )
    return parser


# How the CLI handles the resolver RPC's result for requirements.txt and
# Pipfile sources (--allow-local-builds and dependency paths on). The RPC is
# mocked: the CLI uses the RPC result on success and falls back to the static
# parser on error.
BUILD_FAILED = out.ResolutionErrorKind(
    out.ResolutionCmdFailed_(
        out.ResolutionCmdFailed(
            command="pip install -r requirements.txt",
            message="ModuleNotFoundError: No module named 'pkg_resources'",
        )
    )
)

CHAINER = out.FoundDependency(
    package="chainer",
    version="7.8.1",
    ecosystem=out.Ecosystem(out.Pypi()),
    allowed_hashes={},
    transitivity=out.DependencyKind(out.Direct()),
    lockfile_path=out.Fpath("requirements.txt"),
)


def _manifest_path(source) -> str:
    if isinstance(source, out.ManifestLockfile):
        return str(source.value[0].path.value)
    return str(source.value.path.value)


RPC_SOURCES = [
    pytest.param(REQUIREMENTS_TXT_SOURCE, id="requirements.txt"),
    pytest.param(PIPFILE_SOURCE, id="pipfile"),
]


@pytest.mark.quick
@pytest.mark.parametrize("source", RPC_SOURCES)
def test_resolver_rpc_result_is_used(mocker, source) -> None:
    parser = _static_parser(mocker)
    rpc = mocker.patch("semgrep.resolve_dependency_source.resolve_dependencies")
    resolved = out.ResolvedDependency((CHAINER, None))
    rpc.return_value = [
        (
            out.DependencySource(source),
            out.ResolutionResult(out.ResolutionOk(([resolved], []))),
        )
    ]

    result = _handle_lockfile_source(
        source, _config(allow_local_builds=True, ptt_enabled=True)
    )

    parser.assert_not_called()
    assert result.deps == (out.ResolutionMethod(out.DynamicResolution()), [resolved])
    assert result.errors == []


@pytest.mark.quick
@pytest.mark.parametrize("source", RPC_SOURCES)
def test_resolver_rpc_error_falls_back_to_parse(mocker, source) -> None:
    parser = _static_parser(mocker)
    parser.return_value = ([CHAINER], [])
    rpc = mocker.patch("semgrep.resolve_dependency_source.resolve_dependencies")
    rpc.return_value = [
        (
            out.DependencySource(source),
            out.ResolutionResult(out.ResolutionError([BUILD_FAILED])),
        )
    ]

    result = _handle_lockfile_source(
        source, _config(allow_local_builds=True, ptt_enabled=True)
    )

    rpc.assert_called_once()
    parser.assert_called_once()
    assert result.deps == (
        out.ResolutionMethod(out.LockfileParsing()),
        [out.ResolvedDependency((CHAINER, None))],
    )
    # the resolver's error stays on the subproject, so the scan says why
    # dynamic resolution was not used
    assert result.errors == [
        out.ScaResolutionError(
            type_=BUILD_FAILED, dependency_source_file=out.Fpath(_manifest_path(source))
        )
    ]


@pytest.mark.quick
@pytest.mark.parametrize("source", RPC_SOURCES)
def test_resolver_rpc_error_with_empty_parse_stays_resolved(mocker, source) -> None:
    # A lockfile with no plain requirement parses to nothing; the resolver's
    # error is reported, but the subproject is not marked failed for it.
    _static_parser(mocker)
    rpc = mocker.patch("semgrep.resolve_dependency_source.resolve_dependencies")
    rpc.return_value = [
        (
            out.DependencySource(source),
            out.ResolutionResult(out.ResolutionError([BUILD_FAILED])),
        )
    ]

    result = _handle_lockfile_source(
        source, _config(allow_local_builds=True, ptt_enabled=True)
    )

    assert result.deps == (out.ResolutionMethod(out.LockfileParsing()), [])
    assert result.errors == [
        out.ScaResolutionError(
            type_=BUILD_FAILED, dependency_source_file=out.Fpath(_manifest_path(source))
        )
    ]


@pytest.mark.quick
def test_multi_lockfile_fallback_does_not_fail_the_scan(mocker) -> None:
    """requirements.txt resolves, requirements-dev.txt falls back to the
    lockfile: the subproject is resolved dynamically and keeps the fallback's
    error, but it is not a resolution failure (the exit code is unchanged)."""
    parser = _static_parser(mocker)
    parser.return_value = ([CHAINER], [])
    dev = out.Lockfile(
        out.LockfileKind(out.PipRequirementsTxt()), out.Fpath("requirements-dev.txt")
    )
    multi = out.MultiLockfile(
        [
            out.DependencySource(REQUIREMENTS_TXT_SOURCE),
            out.DependencySource(out.LockfileOnly(dev)),
        ]
    )
    resolved = out.ResolvedDependency((CHAINER, None))

    def rpc_result(sources, *args, **kwargs):
        (source,) = sources
        if source.value == REQUIREMENTS_TXT_SOURCE:
            result = out.ResolutionResult(out.ResolutionOk(([resolved], [])))
        else:
            result = out.ResolutionResult(out.ResolutionError([BUILD_FAILED]))
        return [(source, result)]

    mocker.patch(
        "semgrep.resolve_dependency_source.resolve_dependencies",
        side_effect=rpc_result,
    )

    result = resolve_dependency_source(
        out.DependencySource(multi),
        _config(allow_local_builds=True, ptt_enabled=True),
    )

    assert not isinstance(result.deps, out.UnresolvedReason)
    method, deps = result.deps
    assert method == out.ResolutionMethod(out.DynamicResolution())
    assert result.errors == [
        out.ScaResolutionError(
            type_=BUILD_FAILED, dependency_source_file=out.Fpath("requirements-dev.txt")
        )
    ]
    subproject = out.ResolvedSubproject(
        info=out.Subproject(
            root_dir=out.Fpath("."),
            dependency_source=out.DependencySource(multi),
            ecosystem=out.Ecosystem(out.Pypi()),
        ),
        resolution_method=method,
        ecosystem=out.Ecosystem(out.Pypi()),
        resolved_dependencies=from_resolved_dependencies(deps),
        errors=[
            out.ScaError(out.SCAResol(e))
            for e in result.errors
            if isinstance(e, out.ScaResolutionError)
        ],
    )
    assert find_resolution_failures([subproject]) == []
