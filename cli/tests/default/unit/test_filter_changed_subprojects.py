#
# Copyright (c) 2025 Semgrep Inc.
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
import subprocess
from pathlib import Path
from typing import Dict
from typing import List
from typing import Optional

import pytest

import semgrep.semgrep_interfaces.semgrep_output_v1 as out
from semgrep.git import BaselineHandler
from semgrep.resolve_subprojects import filter_changed_subprojects
from semgrep.rule import Rule
from semgrep.subproject import DependencyResolutionConfig
from semgrep.subproject import get_all_source_files
from semgrep.target_manager import TargetManager

EXAMPLE_RULES = [
    Rule(
        {
            "id": "rules.ssc-58d96261-a0dd-47e9-bad6-110669fa8c14",
            "r2c-internal-project-depends-on": {
                "namespace": "pypi",
                "package": "protobuf",
                "version": ">=3.0.0",
            },
            "languages": ["python"],
            "patterns": ["pattern"],
        }
    ),
]


def make_subproject(
    manifest: Path, lockfile: Path, ecosystem: out.Ecosystem
) -> out.Subproject:
    return out.Subproject(
        root_dir=out.Fpath(str(manifest.parent)),
        # manifest and lockfile kind don't matter for this test
        dependency_source=out.DependencySource(
            out.ManifestLockfile(
                (
                    out.Manifest(
                        out.ManifestKind(out.PyprojectToml()), out.Fpath(str(manifest))
                    ),
                    out.Lockfile(
                        out.LockfileKind(out.PoetryLock()), out.Fpath(str(lockfile))
                    ),
                ),
            )
        ),
        ecosystem=ecosystem,
    )


@pytest.mark.kinda_slow
def test_without_baseline(monkeypatch: pytest.MonkeyPatch, tmp_path: Path):
    """
    Verify that all subprojects are marked as changed for a full scan

    If both change_filenames and create_filenames are None, no
    """
    monkeypatch.chdir(tmp_path)

    # Initialize git repo
    subprocess.check_call(["git", "init"])
    subprocess.check_call(["git", "config", "user.email", "baselinetest@semgrep.com"])
    subprocess.check_call(["git", "config", "user.name", "Baseline Test"])
    subprocess.check_call(["git", "checkout", "-B", "main"])

    # create baseline files for a python subproject
    foo = Path("foo")
    foo.mkdir()
    foo_a = foo / "pyproject.toml"
    foo_a.touch()
    foo_b = foo / "poetry.lock"
    foo_b.touch()

    # Add and commit
    subprocess.check_call(["git", "add", "."])
    subprocess.check_call(["git", "commit", "-m", "first"])

    # Set up TargetManager
    target_manager = TargetManager(
        scanning_root_strings=frozenset([Path(".")]),
    )

    subprojects = [make_subproject(foo_a, foo_b, out.Ecosystem(out.Pypi()))]

    relevant, irrelevant = filter_changed_subprojects(
        target_manager, EXAMPLE_RULES, subprojects
    )

    # expect the relevant to be exactly the same as all the subprojects
    assert len(irrelevant) == 0
    assert len(relevant) == len(subprojects)
    assert set(subprojects) == set(relevant)


@pytest.mark.kinda_slow
@pytest.mark.parametrize(
    ["baseline_subprojects", "new_filenames", "expected_changed_subprojects"],
    [
        (
            {
                "foo": make_subproject(
                    Path("foo/pyproject.toml"),
                    Path("foo/poetry.lock"),
                    out.Ecosystem(out.Pypi()),
                ),
                "bar": make_subproject(
                    Path("bar/pyproject.toml"),
                    Path("bar/poetry.lock"),
                    out.Ecosystem(out.Pypi()),
                ),
            },
            [Path("foo/example.py")],
            ["foo"],
        ),
        (
            {
                "foo": make_subproject(
                    Path("foo/pyproject.toml"),
                    Path("foo/poetry.lock"),
                    out.Ecosystem(out.Pypi()),
                ),
                "bar": make_subproject(
                    Path("bar/pyproject.toml"),
                    Path("bar/poetry.lock"),
                    out.Ecosystem(out.Pypi()),
                ),
            },
            [Path("foo/example.py"), Path("bar/example.py")],
            ["foo", "bar"],
        ),
        (
            {
                "foo": make_subproject(
                    Path("foo/pyproject.toml"),
                    Path("foo/poetry.lock"),
                    out.Ecosystem(out.Pypi()),
                ),
                "bar": make_subproject(
                    Path("bar/pyproject.toml"),
                    Path("bar/poetry.lock"),
                    out.Ecosystem(out.Pypi()),
                ),
            },
            [],
            [],
        ),
    ],
)
def test_with_baseline__new_code_files(
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
    baseline_subprojects: Dict[str, out.Subproject],
    new_filenames: List[Path],
    expected_changed_subprojects: List[str],
):
    """
    Verify that the correct subprojects are marked as changed for a diff scan when new code files are added.

    `baseline_subprojects` is a map from some name to a subproject. This name should be used to refer back to the subproject
    in `expected_changed_subprojects`.

    `baseline_subprojects` lists subprojects that should exist in the baseline scan. The dependency source files
    in these subprojects will be created in the baseline commit.

    `new_filenames` lists filenames that should be created on the branch that the diff scan is run on.
    """
    monkeypatch.chdir(tmp_path)

    # Initialize git repo
    subprocess.check_call(["git", "init"])
    subprocess.check_call(["git", "config", "user.email", "baselinetest@semgrep.com"])
    subprocess.check_call(["git", "config", "user.name", "Baseline Test"])
    subprocess.check_call(["git", "checkout", "-B", "main"])

    # create dependency source files for all baseline subprojects
    for _key, subproject in baseline_subprojects.items():
        for source_file in get_all_source_files(subproject.dependency_source):
            source_file.parent.mkdir(parents=True, exist_ok=True)
            source_file.touch()

    # Add and commit baseline dependency source files
    subprocess.check_call(["git", "add", "."])
    subprocess.check_call(["git", "commit", "-m", "first"])
    base_commit = subprocess.check_output(
        ["git", "rev-parse", "HEAD"], encoding="utf-8"
    ).strip()

    # create any new dependency source files in the diff commit
    for new_filename in new_filenames:
        new_filename.parent.mkdir(parents=True, exist_ok=True)
        new_filename.touch()

    # Add and commit all changes
    subprocess.check_call(["git", "add", "."])
    # baseline_handler works on pending changes
    baseline_handler = BaselineHandler(base_commit)

    # Set up TargetManager
    baseline_handler = BaselineHandler(base_commit, True)
    target_manager = TargetManager(
        scanning_root_strings=frozenset([Path(".")]),
        baseline_handler=baseline_handler,
    )

    relevant, irrelevant = filter_changed_subprojects(
        target_manager, EXAMPLE_RULES, list(baseline_subprojects.values())
    )

    # expect the set of subprojects deemed relevant to match the keys given in expected_changed_subprojects
    expected_subprojects = [
        baseline_subprojects[key] for key in expected_changed_subprojects
    ]
    assert len(relevant) == len(expected_subprojects)
    assert set(relevant) == set(expected_subprojects)
    assert len(relevant) + len(irrelevant) == len(baseline_subprojects)


@pytest.mark.kinda_slow
@pytest.mark.parametrize(
    ["baseline_subprojects", "changed_filenames", "expected_changed_subprojects"],
    [
        (
            {
                "foo": make_subproject(
                    Path("foo/pyproject.toml"),
                    Path("foo/poetry.lock"),
                    out.Ecosystem(out.Pypi()),
                ),
                "bar": make_subproject(
                    Path("bar/pyproject.toml"),
                    Path("bar/poetry.lock"),
                    out.Ecosystem(out.Pypi()),
                ),
            },
            [Path("foo/pyproject.toml")],
            ["foo"],
        ),
        (
            {
                "foo": make_subproject(
                    Path("foo/pyproject.toml"),
                    Path("foo/poetry.lock"),
                    out.Ecosystem(out.Pypi()),
                ),
                "bar": make_subproject(
                    Path("bar/pyproject.toml"),
                    Path("bar/poetry.lock"),
                    out.Ecosystem(out.Pypi()),
                ),
            },
            [Path("foo/poetry.lock")],
            ["foo"],
        ),
        (
            {
                "foo": make_subproject(
                    Path("foo/pyproject.toml"),
                    Path("foo/poetry.lock"),
                    out.Ecosystem(out.Pypi()),
                ),
                "bar": make_subproject(
                    Path("bar/pyproject.toml"),
                    Path("bar/poetry.lock"),
                    out.Ecosystem(out.Pypi()),
                ),
            },
            [Path("foo/pyproject.toml"), Path("bar/poetry.lock")],
            ["foo", "bar"],
        ),
        (
            {
                "foo": make_subproject(
                    Path("foo/pyproject.toml"),
                    Path("foo/poetry.lock"),
                    out.Ecosystem(out.Pypi()),
                ),
                "bar": make_subproject(
                    Path("bar/pyproject.toml"),
                    Path("bar/poetry.lock"),
                    out.Ecosystem(out.Pypi()),
                ),
            },
            [],
            [],
        ),
    ],
)
def test_with_baseline__changed_source_files(
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
    baseline_subprojects: Dict[str, out.Subproject],
    changed_filenames: List[Path],
    expected_changed_subprojects: List[str],
):
    """
    Verify that the correct subprojects are marked as changed for a diff scan when new code files are added.

    `baseline_subprojects` is a map from some name to a subproject. This name should be used to refer back to the subproject
    in `expected_changed_subprojects`.

    `baseline_subprojects` lists subprojects that should exist in the baseline scan. The dependency source files
    in these subprojects will be created in the baseline commit.

    `new_filenames` lists filenames that should be created on the branch that the diff scan is run on.
    """
    monkeypatch.chdir(tmp_path)

    # Initialize git repo
    subprocess.check_call(["git", "init"])
    subprocess.check_call(["git", "config", "user.email", "baselinetest@semgrep.com"])
    subprocess.check_call(["git", "config", "user.name", "Baseline Test"])
    subprocess.check_call(["git", "checkout", "-B", "main"])

    # create dependency source files for all baseline subprojects
    for _key, subproject in baseline_subprojects.items():
        for source_file in get_all_source_files(subproject.dependency_source):
            source_file.parent.mkdir(parents=True, exist_ok=True)
            source_file.touch()

    # Add and commit baseline dependency source files
    subprocess.check_call(["git", "add", "."])
    subprocess.check_call(["git", "commit", "-m", "first"])
    base_commit = subprocess.check_output(
        ["git", "rev-parse", "HEAD"], encoding="utf-8"
    ).strip()

    # create any new dependency source files in the diff commit
    for change_filename in changed_filenames:
        with open(change_filename, "w") as f:
            f.write("blahblah")

    # Add and commit all changes
    subprocess.check_call(["git", "add", "."])
    # baseline_handler works on pending changes
    baseline_handler = BaselineHandler(base_commit)

    # Set up TargetManager
    baseline_handler = BaselineHandler(base_commit, True)
    target_manager = TargetManager(
        scanning_root_strings=frozenset([Path(".")]),
        baseline_handler=baseline_handler,
    )

    relevant, irrelevant = filter_changed_subprojects(
        target_manager, EXAMPLE_RULES, list(baseline_subprojects.values())
    )
    print("relevant subprojects", relevant)
    print("irrelevant subprojects", irrelevant)

    # expect the set of subprojects deemed relevant to match the keys given in expected_changed_subprojects
    expected_subprojects = [
        baseline_subprojects[key] for key in expected_changed_subprojects
    ]
    assert len(relevant) == len(expected_subprojects)
    assert set(relevant) == set(expected_subprojects)
    assert len(relevant) + len(irrelevant) == len(baseline_subprojects)


def _lone_manifest(path: Path, kind: out.ManifestKind) -> out.Subproject:
    return out.Subproject(
        root_dir=out.Fpath(str(path.parent)),
        dependency_source=out.DependencySource(
            out.ManifestOnly(out.Manifest(kind, out.Fpath(str(path))))
        ),
        ecosystem=out.Ecosystem(out.Pypi()),
    )


def _config(mode: str, tmp_path: Path) -> Optional[DependencyResolutionConfig]:
    """The config of a scan in this mode; None for the subproject dump."""
    if mode == "dump":
        return None
    return DependencyResolutionConfig(
        allow_local_builds=mode == "lockfileless",
        ptt_enabled=True,
        resolve_untargeted_subprojects=False,
        download_dependency_source_code=False,
        precomputed_dependencies_dir=(
            tmp_path / "computed" if mode == "computed" else None
        ),
    )


@pytest.mark.kinda_slow
@pytest.mark.parametrize(
    ["lone_path", "lone_kind"],
    [
        (Path("app/Pipfile"), out.ManifestKind(out.Pipfile())),
        (Path("app/requirements.in"), out.ManifestKind(out.RequirementsIn())),
    ],
)
@pytest.mark.parametrize(
    ["mode", "changed", "expected"],
    [
        # a regular diff scan does not resolve the lone manifest: the code next
        # to it keeps the root project relevant
        ("regular", Path("app/x.py"), "root"),
        # a lockfileless scan resolves it, so it is the closest project
        ("lockfileless", Path("app/x.py"), "lone"),
        # the subproject dump plans it for an outside resolver, and the scan
        # that reads that resolver's results (no local builds) agrees
        ("dump", Path("app/x.py"), "lone"),
        ("computed", Path("app/x.py"), "lone"),
        # its own file changed: relevant either way
        ("regular", "lone", "lone"),
    ],
)
def test_unresolved_lone_manifest_does_not_hide_root(
    monkeypatch: pytest.MonkeyPatch,
    tmp_path: Path,
    lone_path: Path,
    lone_kind: out.ManifestKind,
    mode: str,
    changed: object,
    expected: str,
):
    repo = tmp_path / "repo"
    repo.mkdir()
    monkeypatch.chdir(repo)
    subprocess.check_call(["git", "init"])
    subprocess.check_call(["git", "config", "user.email", "baselinetest@semgrep.com"])
    subprocess.check_call(["git", "config", "user.name", "Baseline Test"])
    subprocess.check_call(["git", "checkout", "-B", "main"])

    root = out.Subproject(
        root_dir=out.Fpath("."),
        dependency_source=out.DependencySource(
            out.LockfileOnly(
                out.Lockfile(
                    out.LockfileKind(out.PipRequirementsTxt()),
                    out.Fpath("requirements.txt"),
                )
            )
        ),
        ecosystem=out.Ecosystem(out.Pypi()),
    )
    lone = _lone_manifest(lone_path, lone_kind)
    lone_path.parent.mkdir(parents=True)
    lone_path.write_text("six\n")
    Path("requirements.txt").write_text("six==1.16.0\n")
    subprocess.check_call(["git", "add", "."])
    subprocess.check_call(["git", "commit", "-m", "first"])
    base_commit = subprocess.check_output(
        ["git", "rev-parse", "HEAD"], encoding="utf-8"
    ).strip()

    changed_path = lone_path if changed == "lone" else changed
    assert isinstance(changed_path, Path)
    with changed_path.open("a") as f:
        f.write("# changed\n")
    subprocess.check_call(["git", "add", "."])

    target_manager = TargetManager(
        scanning_root_strings=frozenset([Path(".")]),
        baseline_handler=BaselineHandler(base_commit, True),
    )
    relevant, irrelevant = filter_changed_subprojects(
        target_manager, EXAMPLE_RULES, [root, lone], _config(mode, tmp_path)
    )

    assert relevant == [root if expected == "root" else lone]
    assert [u.info for u in irrelevant] == [lone if expected == "root" else root]
