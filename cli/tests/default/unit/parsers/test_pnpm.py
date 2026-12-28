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
import json

import pytest

from semdep.parsers.pnpm import extract_base_version
from semdep.parsers.pnpm import parse_pnpm
from semgrep.rule_lang import YamlMap
from semgrep.semgrep_interfaces.semgrep_output_v1 import DependencyKind
from semgrep.semgrep_interfaces.semgrep_output_v1 import Direct
from semgrep.semgrep_interfaces.semgrep_output_v1 import Transitive


@pytest.mark.quick
@pytest.mark.parametrize(
    "input_version, expected_base_version",
    [
        # Basic semantic versions
        ("1.0.0", "1.0.0"),
        ("8.2.0", "8.2.0"),
        # Semantic versions with build metadata
        ("1.0.0+build", "1.0.0+build"),
        ("8.2.0+meta", "8.2.0+meta"),
        # Semantic versions with contexts
        ("8.2.0(eslint@9.9.1)", "8.2.0"),
        ("8.2.0+build(eslint@9.9.1)", "8.2.0+build"),
        ("1.0.0+meta(context@1.2.3)", "1.0.0+meta"),
        ("8.2.0(eslint@9.9.1)(typescript@5.5.4)", "8.2.0"),
        ("8.2.0+build(eslint@9.9.1)(typescript@5.5.4)", "8.2.0+build"),
        (
            "2.8.3(@sveltejs/vite-plugin-svelte@4.0.0-next.6(svelte@packages+svelte)(vite@5.4.6(@types/node@20.12.7)(lightningcss@1.23.0)(sass@1.70.0)(terser@5.27.0)))(svelte@packages+svelte)(vite@5.4.6(@types/node@20.12.7)(lightningcss@1.23.0)(sass@1.70.0)(terser@5.27.0))",
            "2.8.3",
        ),
        ("/@pnpm/node-fetch@1.0.0", "1.0.0"),
        ("/random-path/other-package@5.0.0", "5.0.0"),
        # Edge cases
        ("", ""),  # Empty string
        ("8.2.0(", "8.2.0"),  # Malformed version with an unclosed parenthesis
        (
            "8.2.0+build(",
            "8.2.0+build",
        ),  # Malformed version with build metadata and unclosed parenthesis
        ("8.2.0()", "8.2.0"),  # Empty context
    ],
)
def test_extract_base_version(input_version, expected_base_version):
    assert extract_base_version(input_version) == expected_base_version


# pnpm 11+ may prepend an env document with the same keys as the project
# document, so the parser must pick the project document by position (last).
PROJECT_DOCUMENT = """\
lockfileVersion: '9.0'

settings:
  autoInstallPeers: true
  excludeLinksFromLockfile: false

importers:

  .:
    dependencies:
      debug:
        specifier: ^4.3.4
        version: 4.3.4

packages:

  debug@4.3.4:
    resolution: {integrity: sha512-PRWFHuSU3eDtQJPvnNY7Jcket1j0t5OuOsFzPPzsekD52Zl8qUfFIPEiswXqIvHWGVHOgX+7G/vCNNhehwxfkQ==}

  ms@2.1.2:
    resolution: {integrity: sha512-sGkPx+VjMtmA6MX27oA4FBFELFCZZ4S4XqeGOXCv68tT+jb3vk/RyaKWP0PTKyWtmLSM0b+adUTEvbs1PEaH2w==}

snapshots:

  debug@4.3.4:
    dependencies:
      ms: 2.1.2

  ms@2.1.2: {}
"""

ENV_DOCUMENT = """\
---
lockfileVersion: '9.0'

importers:

  .:
    configDependencies:
      '@pnpm/plugin-better-defaults':
        specifier: ^0.2.0
        version: 0.2.0
    packageManagerDependencies:
      pnpm:
        specifier: 12.3.4
        version: 12.3.4

packages:

  '@pnpm/plugin-better-defaults@0.2.0':
    resolution: {integrity: sha512-dGhpcyBpcyBhIHRlc3QgZml4dHVyZSBpbnRlZ3JpdHkgdmFsdWUgb25seQ==}

snapshots:

  '@pnpm/plugin-better-defaults@0.2.0': {}

---
"""

MULTIDOC_LOCKFILE = ENV_DOCUMENT + "\n" + PROJECT_DOCUMENT


def _parse_lockfile_text(tmp_path, text):
    lockfile_path = tmp_path / "pnpm-lock.yaml"
    lockfile_path.write_text(text)
    return parse_pnpm(lockfile_path, None)


@pytest.mark.quick
def test_parse_multidoc_lockfile(tmp_path):
    deps, errors = _parse_lockfile_text(tmp_path, MULTIDOC_LOCKFILE)
    assert errors == []
    assert {(d.package, d.version) for d in deps} == {
        ("debug", "4.3.4"),
        ("ms", "2.1.2"),
    }
    transitivity_by_package = {d.package: d.transitivity for d in deps}
    assert transitivity_by_package["debug"] == DependencyKind(Direct())
    assert transitivity_by_package["ms"] == DependencyKind(Transitive())


@pytest.mark.quick
def test_parse_single_document_lockfile(tmp_path):
    deps, errors = _parse_lockfile_text(tmp_path, PROJECT_DOCUMENT)
    assert errors == []
    assert {(d.package, d.version) for d in deps} == {
        ("debug", "4.3.4"),
        ("ms", "2.1.2"),
    }


@pytest.mark.quick
def test_parse_single_document_lockfile_with_trailing_separator(tmp_path):
    # The empty document after a trailing `---` must be ignored.
    deps, errors = _parse_lockfile_text(tmp_path, PROJECT_DOCUMENT + "\n---\n")
    assert errors == []
    assert {(d.package, d.version) for d in deps} == {
        ("debug", "4.3.4"),
        ("ms", "2.1.2"),
    }


@pytest.mark.quick
def test_parse_lockfile_with_non_mapping_final_document(tmp_path):
    # Must fail rather than fall back to the env document.
    deps, errors = _parse_lockfile_text(tmp_path, ENV_DOCUMENT + "\nnot a lockfile\n")
    assert deps == []
    assert len(errors) == 1
    assert "no project document" in errors[0].reason


@pytest.mark.quick
def test_parse_lockfile_with_only_empty_documents(tmp_path):
    # Treated like an empty file.
    deps, errors = _parse_lockfile_text(tmp_path, "---\n")
    assert deps == []
    assert errors == []


@pytest.mark.quick
def test_parse_lockfile_without_lockfile_version(tmp_path):
    deps, errors = _parse_lockfile_text(tmp_path, "packages: {}\n")
    assert deps == []
    assert len(errors) == 1
    assert "no lockfileVersion" in errors[0].reason


def _lockfile(lockfile_version, declared_name, version, packages):
    if lockfile_version < 6:
        # <=5.4 stores the resolved version directly; requested ranges live in specifiers.
        importer = {
            "specifiers": {declared_name: "*"},
            "dependencies": {declared_name: version},
        }
    else:
        importer = {
            "dependencies": {declared_name: {"specifier": "*", "version": version}}
        }
    return json.dumps(
        {"lockfileVersion": lockfile_version, **importer, "packages": packages}
    )


TARBALL = "@registry.npmjs.org/is-positive/-/is-positive-1.0.0.tgz"
GIT = "github.com/kevva/is-negative/219c424611ff4a2af15f7deeff4f93c62558c43d"
GIT_V9 = "https://codeload.github.com/kevva/is-negative/tar.gz/219c424611ff4a2af15f7deeff4f93c62558c43d"


# Direct values whose packages key isn't simply <name> + <version>, in the shapes pnpm writes.
# Sources: pnpm v7.33.7 (lockfile 5.4) and v8.15.9 (lockfile 6.0) fixtures and tests, e.g.
# __fixtures__/with-aliased-dep, __fixtures__/with-peer, __fixtures__/with-git-protocol-dep,
# pkg-manager/headless/test/fixtures/has-local-dep/pkg and pkg-manager/core/test/lockfile.ts.
REFERENCE_SHAPES = [
    # Before v9, peer suffixes stay in the key; v9 keys drop them. Either way the direct
    # identity matches the packages-section identity exactly.
    (
        5.4,
        "ajv-keywords",
        "ajv-keywords",
        "3.4.1_ajv@6.10.2",
        "/ajv-keywords/3.4.1_ajv@6.10.2",
        {},
    ),
    (
        6.0,
        "pkg",
        "pkg",
        "1.0.0(@types/react@18.0.0)",
        "/pkg@1.0.0(@types/react@18.0.0)",
        {},
    ),
    (9.0, "pkg", "pkg", "1.0.0(@types/react@18.0.0)", "pkg@1.0.0", {}),
    # Alias: the value names the real package, not the declared one.
    (
        5.4,
        "is-positive",
        "positive",
        "/is-positive/1.0.0",
        "/is-positive/1.0.0",
        {},
    ),
    (
        6.0,
        "@scope/pkg",
        "alias",
        "/@scope/pkg@1.0.0(peer@2.0.0)",
        "/@scope/pkg@1.0.0(peer@2.0.0)",
        {},
    ),
    (
        9.0,
        "@scope/pkg",
        "alias",
        "@scope/pkg@1.0.0(peer@2.0.0)",
        "@scope/pkg@1.0.0",
        {},
    ),
    # file: without a "/" must not be mistaken for a plain version.
    (
        5.4,
        "tar-pkg",
        "tar-pkg",
        "file:tar-pkg-1.0.0.tgz",
        "file:tar-pkg-1.0.0.tgz",
        {"name": "tar-pkg", "version": "1.0.0"},
    ),
    (
        6.0,
        "tar-pkg",
        "tar-pkg",
        "file:tar-pkg-1.0.0.tgz",
        "file:tar-pkg-1.0.0.tgz",
        {"name": "tar-pkg", "version": "1.0.0"},
    ),
    (
        9.0,
        "tar-pkg",
        "tar-pkg",
        "file:tar-pkg-1.0.0.tgz",
        "tar-pkg@file:tar-pkg-1.0.0.tgz",
        {},
    ),
    # Tarball: starts with "@" like a scoped name, but is the key itself.
    (
        5.4,
        "is-positive",
        "is-positive",
        TARBALL,
        TARBALL,
        {"name": "is-positive", "version": "1.0.0"},
    ),
    (
        6.0,
        "is-positive",
        "is-positive",
        TARBALL,
        TARBALL,
        {"name": "is-positive", "version": "1.0.0"},
    ),
    # Git and non-default registry: the value is the key and the entry holds the identity.
    (
        6.0,
        "is-negative",
        "is-negative",
        GIT,
        GIT,
        {"name": "is-negative", "version": "2.0.0"},
    ),
    (
        5.4,
        "is-positive",
        "is-positive",
        "registry.npmjs.org/is-positive/3.1.0",
        "registry.npmjs.org/is-positive/3.1.0",
        {"name": "is-positive", "version": "3.1.0"},
    ),
    # Aliases of names containing "_": the name must not be cut at the "_".
    (5.4, "foo_bar", "alias", "/foo_bar/1.2.3", "/foo_bar/1.2.3", {}),
    (9.0, "foo_bar", "alias", "foo_bar@1.2.3", "foo_bar@1.2.3", {}),
    # v9 git dependency: <name>@<url>. The entry has only "version", so the identity comes
    # from the key (SC-4638); either way it is the same for references and the package.
    (
        9.0,
        "is-negative",
        "is-negative",
        GIT_V9,
        f"is-negative@{GIT_V9}",
        {"version": "2.0.0"},
    ),
]


@pytest.mark.quick
@pytest.mark.parametrize(
    "lockfile_version, package, declared_name, version, key, metadata",
    REFERENCE_SHAPES,
)
def test_direct_dependency_reference_shapes(
    tmp_path, lockfile_version, package, declared_name, version, key, metadata
):
    # A second copy of the same package at another version must stay transitive.
    if lockfile_version < 6:
        other_key = f"/{package}/9.9.9"
    elif lockfile_version < 9:
        other_key = f"/{package}@9.9.9"
    else:
        other_key = f"{package}@9.9.9"
    packages = {key: metadata, other_key: {}}

    deps, errors = _parse_lockfile_text(
        tmp_path, _lockfile(lockfile_version, declared_name, version, packages)
    )

    assert errors == []
    kinds = {(d.package, d.version): d.transitivity for d in deps}
    assert kinds.pop((package, "9.9.9")) == DependencyKind(Transitive())
    assert list(kinds.values()) == [DependencyKind(Direct())]


# A package's own dependencies use the same reference shapes as an importer's (SC-4736).
@pytest.mark.quick
@pytest.mark.parametrize(
    "lockfile_version, package, declared_name, version, key, metadata",
    REFERENCE_SHAPES,
)
def test_child_reference_shapes(
    tmp_path, lockfile_version, package, declared_name, version, key, metadata
):
    # The importer declares only "parent"; parent depends on [declared_name: version].
    if lockfile_version < 6:
        parent_key, other_key = "/parent/1.0.0", f"/{package}/9.9.9"
    elif lockfile_version < 9:
        parent_key, other_key = "/parent@1.0.0", f"/{package}@9.9.9"
    else:
        parent_key, other_key = "parent@1.0.0", f"{package}@9.9.9"
    dependencies = {"dependencies": {declared_name: version}}
    if lockfile_version < 9:
        # <9: a package's dependencies are under its own "packages" entry.
        packages = {parent_key: dependencies, key: metadata, other_key: {}}
        snapshots = {}
    else:
        # v9: they are under its "snapshots" entry.
        packages = {parent_key: {}, key: metadata, other_key: {}}
        snapshots = {"snapshots": {parent_key: dependencies, key: {}, other_key: {}}}
    lockfile = json.loads(_lockfile(lockfile_version, "parent", "1.0.0", packages))

    deps, errors = _parse_lockfile_text(tmp_path, json.dumps({**lockfile, **snapshots}))

    assert errors == []
    nodes = {(d.package, d.version): d for d in deps}
    parent = nodes.pop(("parent", "1.0.0"))
    nodes.pop((package, "9.9.9"))
    # The only other node is the one [key] identifies; the edge must point at exactly it,
    # not at the second version of the same package.
    assert [(c.package, c.version) for c in parent.children] == list(nodes)


@pytest.mark.quick
@pytest.mark.parametrize("lockfile_version", [5.4, 6.0, 9.0])
def test_link_dependency_is_not_direct(tmp_path, lockfile_version):
    # A workspace link has no packages entry, so a registry copy of the same name stays transitive.
    key = {5.4: "/pkg/1.0.0", 6.0: "/pkg@1.0.0", 9.0: "pkg@1.0.0"}[lockfile_version]
    other_key = {5.4: "/other/2.0.0", 6.0: "/other@2.0.0", 9.0: "other@2.0.0"}[
        lockfile_version
    ]
    lockfile = json.loads(
        _lockfile(lockfile_version, "pkg", "link:../pkg", {key: {}, other_key: {}})
    )
    # Declare a registry dependency alongside the link, as a real importer would.
    if lockfile_version < 6:
        lockfile["specifiers"]["other"] = "*"
        lockfile["dependencies"]["other"] = "2.0.0"
    else:
        lockfile["dependencies"]["other"] = {"specifier": "*", "version": "2.0.0"}
    deps, errors = _parse_lockfile_text(tmp_path, json.dumps(lockfile))

    assert errors == []
    assert {d.package: d.transitivity for d in deps} == {
        "pkg": DependencyKind(Transitive()),
        "other": DependencyKind(Direct()),
    }


@pytest.mark.quick
@pytest.mark.parametrize("lockfile_version", [5.4, 6.0, 9.0])
def test_optional_dependency_is_direct(tmp_path, lockfile_version):
    # The importer declares only an optional dependency. Before it was read, the direct set was
    # empty and every package came out Unknown.
    key = {5.4: "/fsevents/2.3.3", 6.0: "/fsevents@2.3.3", 9.0: "fsevents@2.3.3"}[
        lockfile_version
    ]
    other_key = {5.4: "/other/2.0.0", 6.0: "/other@2.0.0", 9.0: "other@2.0.0"}[
        lockfile_version
    ]
    importer: dict[str, object]
    if lockfile_version < 6:
        importer = {
            "specifiers": {"fsevents": "^2.3.2"},
            "optionalDependencies": {"fsevents": "2.3.3"},
        }
    else:
        importer = {
            "optionalDependencies": {
                "fsevents": {"specifier": "^2.3.2", "version": "2.3.3"}
            }
        }
    lockfile = {
        "lockfileVersion": lockfile_version,
        **importer,
        "packages": {key: {"optional": True}, other_key: {}},
    }
    deps, errors = _parse_lockfile_text(tmp_path, json.dumps(lockfile))

    assert errors == []
    assert {d.package: d.transitivity for d in deps} == {
        "fsevents": DependencyKind(Direct()),
        "other": DependencyKind(Transitive()),
    }


@pytest.mark.quick
@pytest.mark.parametrize("lockfile_version", ["5.4", "6.0", "9.0"])
@pytest.mark.parametrize("packages", [None, []], ids=["null", "list"])
def test_parse_lockfile_with_non_mapping_packages(tmp_path, lockfile_version, packages):
    # A direct dependency is looked up in "packages", which must not crash when
    # that section is null or not a mapping: the lockfile has no dependencies.
    importer: dict[str, object]
    if lockfile_version == "5.4":
        importer = {"specifiers": {"foo": "^1.0.0"}, "dependencies": {"foo": "1.0.0"}}
    else:
        importer = {
            "dependencies": {"foo": {"specifier": "^1.0.0", "version": "1.0.0"}}
        }
    if lockfile_version == "9.0":
        importer = {"importers": {".": importer}}
    lockfile = {"lockfileVersion": lockfile_version, **importer, "packages": packages}

    assert _parse_lockfile_text(tmp_path, json.dumps(lockfile)) == ([], [])


@pytest.mark.quick
def test_snapshot_lookup_preserves_last_peer_context(tmp_path, mocker):
    lockfile = {
        "lockfileVersion": "9.0",
        "packages": {"parent@1.0.0": {}, "child@1.0.0": {}, "child@2.0.0": {}},
        "snapshots": {
            "parent@1.0.0(peer@1.0.0)": {"dependencies": {"child": "1.0.0"}},
            "parent@1.0.0(peer@2.0.0)": {"dependencies": {"child": "2.0.0"}},
        },
    }
    get = mocker.spy(YamlMap, "get")
    deps, errors = _parse_lockfile_text(tmp_path, json.dumps(lockfile))

    assert errors == []
    parent = next(d for d in deps if d.package == "parent")
    assert [(c.package, c.version) for c in parent.children] == [("child", "2.0.0")]
    # Fetch the snapshots section once, even for packages with no snapshot.
    assert sum(call.args[1] == "snapshots" for call in get.call_args_list) == 1
