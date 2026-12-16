#
# Copyright (c) 2023-2025 Semgrep Inc.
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
Parsers for pnpm-lock.yaml files
Based on https://github.com/pnpm/spec/blob/master/lockfile/5.2.md
"""
import re
from pathlib import Path
from typing import Callable
from typing import Iterator
from typing import List
from typing import Mapping
from typing import Optional
from typing import Tuple

import semgrep.semgrep_interfaces.semgrep_output_v1 as out
from semdep.parsers.util import DependencyFileToParse
from semdep.parsers.util import DependencyParserError
from semdep.parsers.util import LockfileParseFailure
from semdep.parsers.util import safe_parse_lockfile_and_manifest
from semdep.parsers.util import transitivity
from semgrep import telemetry
from semgrep.rule_lang import parse_yamls_preserve_spans
from semgrep.rule_lang import YamlMap
from semgrep.rule_lang import YamlTree
from semgrep.semgrep_interfaces.semgrep_output_v1 import DependencyChild
from semgrep.semgrep_interfaces.semgrep_output_v1 import Ecosystem
from semgrep.semgrep_interfaces.semgrep_output_v1 import FoundDependency
from semgrep.semgrep_interfaces.semgrep_output_v1 import Fpath
from semgrep.semgrep_interfaces.semgrep_output_v1 import Npm
from semgrep.semgrep_interfaces.semgrep_output_v1 import ScaParserName

# Pre-compiled regex patterns for better performance since they are used multiple times
PACKAGE_KEY_PATTERN_PRE_V6 = re.compile(r"/(.+)/([^/]+)")
PACKAGE_KEY_PATTERN_POST_V6 = re.compile(r"/?(.+?)@([^(@]+)")
PACKAGE_KEY_PATTERN_POST_V9 = re.compile(r"(.+?)@([^(@]+)")
SNAPSHOT_KEY_PATTERN = re.compile(
    r"^(?P<package>.+?)@(?P<version>[^\(]+)(?P<contexts>(\(.+?\))*)$"
)
BASE_VERSION_PATTERN_SIMPLE = re.compile(r"(?P<version>^[^\(]+)")
BASE_VERSION_PATTERN = re.compile(r"^(?P<version>[^\(\+]+(?:\+[^\(]+)?)\(")
BASE_VERSION_PATTERN_LESS_SIMPLE = re.compile(
    r"(?:/[@]?[^@]+@)?(?P<version>[^\(\+]+(?:\+[^\(]+)?)"
)
PACKAGE_ALIAS_PATTERN = re.compile(r"^(?P<package>[^\(\)@]+)@(?P<version>[^\(\)]+)")


# Helpers
def get_key_values(yaml: YamlTree[YamlMap], field: str) -> List[str]:
    """
    Extracts all keys from a specified field in a YamlMap.

    Args:
        yaml: A YamlTree[YamlMap] representing a section of the YAML file.
        field: The key whose values need to be extracted.

    Returns:
        A list of strings representing the keys in the specified field.
    """
    try:
        map = yaml.value[field].value
        return [k.value for k in map.keys()] if map else []
    except KeyError:
        return []


def validate_lockfile_dependencies_completeness(
    adjacency_map: dict[Tuple[str, str], list[DependencyChild]],
    all_deps_set: set[Tuple[str, str]],
    lockfile_path: Path,
) -> list[DependencyParserError]:
    """
    Validates the completeness of the lockfile by ensuring that all dependencies in the adjacency map
    are resolved in the lockfile.

    Args:
        adjacency_map: A map of packages to their dependency children.
        all_deps_set: A set of all resolved packages in the lockfile.
        lockfile_path: Path to the lockfile.

    Returns:
        A list of DependencyParserError objects if any dependencies are unresolved.
    """
    all_children = {
        (child.package, child.version)
        for children in adjacency_map.values()
        for child in children
    }
    missing_packages = all_children - all_deps_set

    if not missing_packages:
        return []

    error_str = "The following packages are referenced as dependencies of other packages but are not resolved in the lockfile:"

    for package, version in missing_packages:
        error_str += f"\n- {package}@{version}"

    return [
        DependencyParserError(
            path=out.Fpath(str(lockfile_path)),
            parser=ScaParserName(out.PPnpmLock()),
            reason=error_str,
        )
    ]


def build_package_key_mapping_post_v9(
    parsed_lockfile: YamlTree[YamlMap],
) -> dict[str, str]:
    """
    Builds a mapping of canonical package keys to their raw keys from a parsed pnpm-lock.yaml for versions post 9.
    This function processes the 'snapshots' section of the lockfile to handle peer dependencies and context-specific resolutions.
    This necessary to match the package key under "packages" to the correct package key under "snapshots".

    Args:
        parsed_lockfile (YamlTree[YamlMap]): The parsed PNPM lockfile.
    Returns:
        dict[Tuple[str, str], List[DependencyChild]]: A dictionary where the keys are canonical package keys (e.g., '@vitest/coverage-v8@2.0.5')
        and the values are the corresponding raw keys from the "snapshots" section of the lockfile.

    Example key/value pair:
        key: '@vitest/coverage-v8@2.0.5'
        value: '@vitest/coverage-v8@2.0.5(vitest@2.0.5(@types/node@20.12.7)(jsdom@25.0.1)(lightningcss@1.23.0)(sass@1.70.0)(terser@5.27.0))'
    """

    snapshots: YamlTree[YamlMap] | None = parsed_lockfile.value.get("snapshots")
    if not snapshots or not isinstance(snapshots.value, YamlMap):
        return {}

    package_key_mapping: dict[str, str] = {}

    for key, _value in snapshots.value.items():
        package_key_match = SNAPSHOT_KEY_PATTERN.match(key.value)
        if not package_key_match:
            continue

        canonical_package_key = (
            f"{package_key_match.group('package')}@{package_key_match.group('version')}"
        )

        package_key_mapping[canonical_package_key] = key.value

    return package_key_mapping


def extract_base_version(version_string: str) -> str:
    """
    Extracts the base version from a version string, ignoring any additional context.

    Args:
        version_string: A string like '8.2.0(eslint@9.9.1)(typescript@5.5.4)'.

    Returns:
        The base version string, e.g., '8.2.0' or '8.2.0+build'.
    """
    match = BASE_VERSION_PATTERN_LESS_SIMPLE.match(version_string)
    return match.group("version") if match else version_string


# Direct dependencies
def extract_dependency_names_and_versions(
    yaml: YamlTree[YamlMap], field: str, *, nested_version: bool
) -> Iterator[Tuple[str, str]]:
    """Helper to extract the name and version fields from a dependency section.

    Pre-v6 entries store the version directly; v6+ entries nest it under
    "version". Skip missing or malformed entries.
    """
    dependencies = yaml.value.get(field)
    if not dependencies or not isinstance(dependencies.value, YamlMap):
        return
    for name, entry in dependencies.value.items():
        if nested_version:
            # v6/v9: pkg: {specifier: ^1.0.0, version: 1.2.0}
            if not isinstance(entry.value, YamlMap):
                continue
            resolution = entry.value.get("version")
        else:
            # Pre-v6: pkg: 1.2.0 (requested ranges live in specifiers).
            resolution = entry
        if resolution and isinstance(resolution.value, str):
            yield name.value, resolution.value


def strip_peer_and_patch_suffixes(key: str) -> str:
    """
    Remove patch hash and peer suffixes from the key of the form
    <name>@<version>[(patch_hash=<hash>)][(<peer>)...] -> <name>@<version>

    Scan backwards from the final ')' instead of cutting at the first '(' in a file path or URL since
    parenthesis are allowed in file paths and URLs.
    """
    if not key.endswith(")"):
        return key

    depth = 0
    for index in range(len(key) - 1, -1, -1):
        char = key[index]
        if char == ")":
            depth += 1
        elif char == "(":
            depth -= 1
        elif depth == 0:
            return key[: index + 1]

    return key


# References
#
# A reference is the value of a "name: reference" pair under "dependencies"
# (in an importer, in a "packages" entry before v9, or in a "snapshots" entry
# from v9). The key_of_reference_* functions turn a reference to the package
# declared as [name] into the key of its "packages" entry, as specified here:
# https://pnpm.io/lockfile-format


def is_plain_version(reference: str) -> bool:
    """
    Shared by <=5.4 and v6 (v9 uses is_alias_v9 instead).
    (Ordinary) version: no "/" before the first "(", e.g. 1.2.0, 1.2.0_peer@2.0.0 (<=5.4)
    or 1.2.0(@scope/peer@3.0.0) (v6).
    file:<path> can also lack a "/" (file:pkg.tgz), so rule it out first.
    """
    return not reference.startswith("file:") and "/" not in reference.split("(", 1)[0]


def is_alias_v9(reference: str) -> bool:
    """
    v9 only: replaces the "/" check, since v9 aliases have no leading "/".
    <name>@<version> aliased dependency: a package name comes before the version, so
    it starts with @, or it contains an @ before any ( or :.
    """
    at_index = reference.find("@")
    colon_index = reference.find(":")
    paren_index = reference.find("(")
    return reference.startswith("@") or (
        at_index != -1
        and (colon_index == -1 or at_index < colon_index)
        and (paren_index == -1 or at_index < paren_index)
    )


def key_of_reference_pre_v6(name: str, reference: str) -> str:
    """
    <=5.4: the key separates name and version with "/".
    (Ordinary) version: /<name>/<version>, e.g. 1.2.0 -> /pkg/1.2.0.
    Like v6, the key keeps the peer suffix (1.2.0_peer@2.0.0 -> /pkg/1.2.0_peer@2.0.0).
    Alias, tarball, git, non-default registry, or file:<path>: already the key.
    """
    return f"/{name}/{reference}" if is_plain_version(reference) else reference


def key_of_reference_post_v6(name: str, reference: str) -> str:
    """
    v6: the key separates name and version with "@".
    (Ordinary) version: /<name>@<version>, e.g. 1.2.0 -> /pkg@1.2.0.
    Unlike v9, v6 does not strip peer and patch suffixes: the key keeps them
    (1.2.0(@scope/peer@3.0.0) -> /pkg@1.2.0(@scope/peer@3.0.0)).
    Alias, tarball, git, non-default registry, or file:<path>: already the key.
    """
    return f"/{name}@{reference}" if is_plain_version(reference) else reference


def key_of_reference_post_v9(name: str, reference: str) -> str:
    """
    v9: the key is <name>@<version> with no leading "/".
    <name>@<version> aliased dependency: already the key, minus suffixes.
    file:<path>, URL, or (ordinary) version: <name>@<reference>, e.g. 1.2.0 -> pkg@1.2.0,
    file:pkg.tgz -> pkg@file:pkg.tgz.
    v9 keys have no peer or patch suffixes (those live in "snapshots"), so strip them:
    1.2.0(@types/react@18.0.0) -> pkg@1.2.0.
    """
    key = reference if is_alias_v9(reference) else f"{name}@{reference}"
    return strip_peer_and_patch_suffixes(key)


def resolve_reference(
    name: str,
    reference: str,
    packages: Mapping[str, YamlTree],
    key_of_reference: Callable[[str, str], str],
    parse_key: Callable[[str], Optional[Tuple[str, str]]],
) -> Optional[Tuple[str, str]]:
    """
    Identify the package that [name: reference] resolves to, exactly as its "packages"
    entry is identified (parse_package_identity), so the two compare as-is.
    link:<path>: No version to parse. The linked project doesn't appear in the packages section
    and is not proposed as a dependency anyways, we can skip here.
    """
    if reference.startswith("link:"):
        return None
    key = key_of_reference(name, reference)
    return parse_package_identity(key, packages.get(key), parse_key)


def _parse_direct(
    yaml: YamlTree[YamlMap],
    packages: Mapping[str, YamlTree],
    *,
    nested_version: bool,
    key_of_reference: Callable[[str, str], str],
    parse_key: Callable[[str], Optional[Tuple[str, str]]],
) -> set[Tuple[str, str]]:
    direct = set()
    for field in ("dependencies", "devDependencies", "optionalDependencies"):
        for name, reference in extract_dependency_names_and_versions(
            yaml, field, nested_version=nested_version
        ):
            identity = resolve_reference(
                name, reference, packages, key_of_reference, parse_key
            )
            if identity is not None:
                direct.add(identity)
    return direct


def parse_direct_pre_v6(
    yaml: YamlTree[YamlMap],
    packages: Mapping[str, YamlTree],
) -> set[Tuple[str, str]]:
    """
    Collect (dependency, version) pairs from the "dependencies", "devDependencies" and "optionalDependencies" sections of a <=5.4 lockfile.
    Expects to parse the following structure: pkg: 1.2.0 (requested ranges live in the separate specifiers section)
    The version keeps its peer suffix (1.2.0_peer@2.0.0), exactly as the packages section reports it.
    """
    return _parse_direct(
        yaml,
        packages,
        nested_version=False,
        key_of_reference=key_of_reference_pre_v6,
        parse_key=parse_package_key_pre_v6,
    )


def parse_direct_post_v6(
    yaml: YamlTree[YamlMap],
    packages: Mapping[str, YamlTree],
) -> set[Tuple[str, str]]:
    """
    Collect (dependency, version) pairs from the "dependencies", "devDependencies" and "optionalDependencies" sections of a v6 lockfile.
    Expects to parse the following structure: pkg: {specifier: ^1.0.0, version: 1.2.0}
    """
    return _parse_direct(
        yaml,
        packages,
        nested_version=True,
        key_of_reference=key_of_reference_post_v6,
        parse_key=parse_package_key_post_v6,
    )


def parse_direct_post_v9(
    yaml: YamlTree[YamlMap],
    packages: Mapping[str, YamlTree],
) -> set[Tuple[str, str]]:
    """
    Collect (dependency, version) pairs from the "dependencies", "devDependencies" and "optionalDependencies" sections of a v9 lockfile.
    Expects to parse the following structure: pkg: {specifier: ^1.0.0, version: 1.2.0}
    Parses five different version formats, as specified here: https://pnpm.io/lockfile-format
    """
    return _parse_direct(
        yaml,
        packages,
        nested_version=True,
        key_of_reference=key_of_reference_post_v9,
        parse_key=parse_package_key_post_v9,
    )


# Package key
def parse_package_key_pre_v6(key: str) -> Optional[Tuple[str, str]]:
    """
    Parses the package key for pnpm-lock.yaml version <=5.4.

    Args:
        key: The raw package key as a string (`/package/version` `/@babel/helper-string-parser/7.19.4:`)

    Returns:
        A tuple of (package_name, version) or None if parsing fails.
    """
    match = PACKAGE_KEY_PATTERN_PRE_V6.match(key)
    return match.groups() if match else None  # type: ignore


def parse_package_key_post_v6(key: str) -> Optional[Tuple[str, str]]:
    """
    Extracts the package name and version from a package key for pnpm-lock.yaml version >5.4 <9.0.

    Args:
        key: The raw package key as a string (/package@version or /@scope/package@version)
            (starting / seems optional https://github.com/pnpm/pnpm/pull/7752/files)

    Returns:
        A tuple of (package_name, version) or None if parsing fails.
    """
    match = PACKAGE_KEY_PATTERN_POST_V6.match(key)
    return match.groups() if match else None  # type: ignore


def parse_package_key_post_v9(key: str) -> Optional[Tuple[str, str]]:
    """
    Parses the package key for pnpm-lock.yaml version >=9.0.

    Args:
        key: The raw package key as a string. (package@version or '@scope/package@version')

    Returns:
        A tuple of (package_name, version) or None if parsing fails.
    """
    match = PACKAGE_KEY_PATTERN_POST_V9.match(key)
    return match.groups() if match else None  # type: ignore


def parse_package_identity(
    key: str,
    metadata: Optional[YamlTree[YamlMap]],
    parse_key: Callable[[str], Optional[Tuple[str, str]]],
) -> Optional[Tuple[str, str]]:
    """Use both metadata identity fields when present, otherwise parse the key.

    The caller supplies the key parser for its lockfile version. Keeping this
    precedence shared makes direct identities agree with FoundDependency.
    """
    if (
        metadata
        and isinstance(metadata.value, YamlMap)
        and "name" in metadata.value
        and "version" in metadata.value
    ):
        return (metadata.value["name"].value, metadata.value["version"].value)
    return parse_key(key)


# Dependency children
def parse_peer_dependencies(package_info: YamlTree[YamlMap]) -> List[str]:
    """
    Parses the peer dependencies of a package from a pnpm-lock.yaml file.
    The peer dependencies are stored in the "peerDependencies" key of the package, under the "packages" key.

    Example section:
    ```
        '@typescript-eslint/eslint-plugin@8.2.0':
            resolution: {integrity: sha512-02tJIs655em7fvt9gps/+4k4OsKULYGtLBPJfOsmOq1+3cdClYiF0+d6mHu6qDnTcg88wJBkcPLpQhq7FyDz0A==}
            engines: {node: ^18.18.0 || ^20.9.0 || >=21.1.0}
            peerDependencies:
                '@typescript-eslint/parser': ^8.0.0 || ^8.0.0-alpha.0
                eslint: ^8.57.0 || ^9.0.0
                typescript: '*'
            peerDependenciesMeta:
            typescript:
                optional: true
    ```
    Should return: ['@typescript-eslint/parser', 'eslint', 'typescript']
    """
    if not package_info.value or "peerDependencies" not in package_info.value:
        return []

    return get_key_values(package_info, "peerDependencies")


ResolveReference = Callable[[str, str], Optional[Tuple[str, str]]]


def _resolve_children(
    section: YamlTree[YamlMap], resolve: ResolveReference
) -> List[DependencyChild]:
    """
    Resolve each "name: reference" under [section]'s "dependencies" exactly like a direct
    dependency (resolve_reference), so every child is identified as its "packages" entry is
    and its edge points at that package. A reference that resolves to nothing (link:) adds no
    child.
    """
    children = []
    for name, reference in extract_dependency_names_and_versions(
        section, "dependencies", nested_version=False
    ):
        identity = resolve(name, reference)
        if identity is not None:
            package, version = identity
            children.append(DependencyChild(package=package, version=version))
    return children


def parse_dep_children_pre_v9(
    package_info: YamlTree[YamlMap],
    full_file: YamlTree[YamlMap],
    package_key: str,
    resolve: ResolveReference,
) -> List[DependencyChild]:
    """
    Parses the dependencies of a package from a pnpm-lock.yaml file (version <9.0), which are
    stored under the package's own entry in "packages".

    Example package_info:
        dependencies:
          string-width-cjs: /string-width@4.2.3
          node-fetch: /@pnpm/node-fetch@1.0.0
          core-loggers: 10.0.4(@pnpm/logger@5.2.0)
    """
    if not package_info.value or not isinstance(package_info.value, YamlMap):
        return []
    return _resolve_children(package_info, resolve)


def parse_dep_children_post_v9(
    package_info: YamlTree[YamlMap],
    full_file: YamlTree[YamlMap],
    package_key: str,
    resolve: ResolveReference,
) -> List[DependencyChild]:
    """
    Parses the dependencies of a package in a pnpm-lock.yaml file (version >=9.0).

    In v9, dependency relationships are not stored under the package's "packages" entry but
    in "snapshots", keyed by the raw package key with its peer suffixes
    (e.g. `@babel/core@7.21.0(eslint@8.57.0)`); package_key is that raw key.

    Example snapshot:
        '@babel/core@7.21.0(eslint@8.57.0)':
            dependencies:
                '@babel/runtime': 7.21.0(eslint@8.57.0)
                chalk: 4.1.0
    """
    all_snapshots: YamlTree[YamlMap] | None = full_file.value.get("snapshots")
    if not all_snapshots or not isinstance(all_snapshots.value, YamlMap):
        return []

    snapshot = all_snapshots.value.get(package_key)
    if not snapshot or not isinstance(snapshot.value, YamlMap):
        return []
    return _resolve_children(snapshot, resolve)


def parse_pnpm_lockfile_yaml(text: str, lockfile_path: Path) -> Optional[YamlTree]:
    """
    Return the project document of a pnpm-lock.yaml: always the last one, as
    pnpm 11+ may prepend an "env" document.
    """
    documents = parse_yamls_preserve_spans(text, str(lockfile_path), allow_null=True)
    return documents[-1] if documents else None


def _lockfile_structure_error(lockfile_path: Path, reason: str) -> LockfileParseFailure:
    return LockfileParseFailure(
        Fpath(str(lockfile_path)), ScaParserName(out.PPnpmLock()), reason
    )


# Main Course
@telemetry.trace(telemetry.TraceOwner.SSC)
def parse_pnpm(
    lockfile_path: Path, manifest_path: Optional[Path]
) -> Tuple[List[FoundDependency], List[DependencyParserError]]:
    parsed_lockfile, _, errors = safe_parse_lockfile_and_manifest(
        DependencyFileToParse(
            lockfile_path,
            lambda text: parse_pnpm_lockfile_yaml(text, lockfile_path),
            ScaParserName(out.PPnpmLock()),
        ),
        None,
    )

    if parsed_lockfile is None:
        return [], errors
    if not isinstance(parsed_lockfile.value, YamlMap):
        return [], [
            *errors,
            _lockfile_structure_error(
                lockfile_path,
                "no project document (YAML mapping) found in lockfile",
            ),
        ]
    try:
        lockfile_version = float(parsed_lockfile.value["lockfileVersion"].value)
    except KeyError:
        return [], [
            *errors,
            _lockfile_structure_error(
                lockfile_path, "no lockfileVersion found in lockfile"
            ),
        ]

    # This will be important later
    canonical_package_key_mapping: dict[str, str] = {}

    # Select the appropriate parsing functions based on the lockfile version
    if lockfile_version <= 5.4:
        parse_direct, parse_package_key, parse_dep_children, key_of_reference = (
            parse_direct_pre_v6,
            parse_package_key_pre_v6,
            parse_dep_children_pre_v9,
            key_of_reference_pre_v6,
        )
    elif lockfile_version < 7.0:
        parse_direct, parse_package_key, parse_dep_children, key_of_reference = (
            parse_direct_post_v6,
            parse_package_key_post_v6,
            parse_dep_children_pre_v9,
            key_of_reference_post_v6,
        )
    # Treat lockfileVersion 7.0 as 9.0. 7.0 was experimental (only written by
    # pnpm 9 pre-releases) and already uses the 9.0 layout; 9.0 is the next
    # official format after 6.0.
    else:
        parse_direct, parse_package_key, parse_dep_children, key_of_reference = (
            parse_direct_post_v9,
            parse_package_key_post_v9,
            parse_dep_children_post_v9,
            key_of_reference_post_v9,
        )
        # Build a mapping of canonical package keys to their raw keys for lockfile versions >=9.0
        canonical_package_key_mapping = build_package_key_mapping_post_v9(
            parsed_lockfile
        )

    # Extract direct dependencies as (package, version) identities, parsed the
    # same way as the packages section below so transitivity is an exact lookup.
    # Index the packages section once: YamlMap.get is a linear scan, and an
    # empty or malformed section (e.g. "packages:" or "packages: []") is
    # treated as having no entries.
    package_map = parsed_lockfile.value.get("packages")
    package_section: Optional[YamlMap] = (
        package_map.value
        if package_map is not None and isinstance(package_map.value, YamlMap)
        else None
    )
    package_lookup: dict[str, YamlTree] = (
        {k.value: v for k, v in package_section.items()}
        if package_section is not None
        else {}
    )

    # Each package's own dependencies are resolved exactly like direct dependencies, so
    # every edge points at the (package, version) of the "packages" entry it refers to.
    def resolve_child(name: str, reference: str) -> Optional[Tuple[str, str]]:
        return resolve_reference(
            name, reference, package_lookup, key_of_reference, parse_package_key
        )

    if "importers" in parsed_lockfile.value:
        direct_deps = {
            x
            for _, v in parsed_lockfile.value["importers"].value.items()
            for x in parse_direct(v, package_lookup)
        }
    else:
        direct_deps = parse_direct(parsed_lockfile, package_lookup)

    # Extract all dependencies
    try:
        if package_section is None or not package_lookup:
            return [], errors

        all_deps_list: List[Tuple[int, Tuple[str, str]]] = []
        all_deps_set: set[Tuple[str, str]] = set()
        adjacency_map: dict[Tuple[str, str], List[DependencyChild]] = {}

        for key, map in package_section.items():
            line: int = key.span.start.line
            data = parse_package_identity(key.value, map, parse_package_key)
            if data is not None:
                all_deps_list.append((line, data))
                all_deps_set.add(data)
            else:
                errors.append(
                    DependencyParserError(
                        path=out.Fpath(str(lockfile_path)),
                        parser=ScaParserName(out.PPnpmLock()),
                        reason=f"Could not parse package key {key.value}",
                        line=line,
                    )
                )
            if data:
                adjacency_map[data] = parse_dep_children(
                    map,
                    parsed_lockfile,
                    canonical_package_key_mapping.get(key.value, key.value),
                    resolve_child,
                )
    except KeyError:
        return [], errors

    # TODO: SC-2021 - Validate the completeness of the lockfile for dependency graph construction purposes
    # if has_path_to_transitivity_enabled:
    #     errors.extend(
    #         validate_lockfile_dependencies_completeness(
    #             adjacency_map, all_deps_set, lockfile_path
    #         )
    #     )

    output = []
    for line_number, (package_str, version_str) in all_deps_list:
        if not package_str or not version_str:
            continue

        output.append(
            FoundDependency(
                package=package_str,
                version=version_str,
                ecosystem=Ecosystem(Npm()),
                transitivity=transitivity(direct_deps, [(package_str, version_str)]),
                children=adjacency_map.get((package_str, version_str), []),
                line_number=line_number,
                allowed_hashes={},
                lockfile_path=Fpath(str(lockfile_path)),
                manifest_path=Fpath(str(manifest_path)) if manifest_path else None,
            )
        )
    return output, errors
