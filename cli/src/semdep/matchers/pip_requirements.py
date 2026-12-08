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
import functools
import glob
import os
import re
from dataclasses import dataclass
from dataclasses import field
from fnmatch import fnmatch
from pathlib import Path
from pathlib import PurePosixPath
from pathlib import PureWindowsPath
from typing import Dict
from typing import FrozenSet
from typing import List
from typing import Optional
from typing import Set
from typing import Tuple
from typing import Union

import semgrep.semgrep_interfaces.semgrep_output_v1 as out
from semdep.matchers.base import SubprojectMatcher
from semgrep.types import Target
from semgrep.verbose_logging import getLogger

logger = getLogger(__name__)


def _read_lines(path: Path) -> List[str]:
    """Lines split on "\n" only, each without one trailing "\r", as the OCaml
    matcher reads them (str.splitlines would also split on form feeds and
    other separators)."""
    try:
        text = path.read_bytes().decode("utf-8", errors="replace")
    except OSError:
        return []
    lines = text.split("\n")
    if lines[-1] == "":
        lines.pop()
    return [line[:-1] if line.endswith("\r") else line for line in lines]


def _mentions_in_comments(requirements_path: Path, manifest_path: Path) -> bool:
    """Whether a comment line of the requirements file names the manifest's
    file as a word: "#    pip-compile requirements.in", "# via -r
    requirements.in"."""
    word = re.compile(r"(^|[ \t/=])" + re.escape(manifest_path.name) + r"([ \t,)]|$)")
    return any(
        line.strip().startswith("#") and word.search(line.strip())
        for line in _read_lines(requirements_path)
    )


_INCLUDE_LINE = re.compile(r"^[ \t]*(-r|--requirement)([ \t]+|=)([^ \t#]+)")


def _norm(path: Path) -> Path:
    return Path(os.path.normpath(path))


def _is_within(path: Path, root: Path) -> bool:
    """Whether path, with symbolic links resolved, is root or inside it."""
    try:
        real = os.path.realpath(path)
        real_root = os.path.realpath(root)
        return os.path.commonpath([real, real_root]) == real_root
    except ValueError:  # different drives on Windows
        return False


def _included_files(manifest: Path, root: Optional[Path] = None) -> List[Path]:
    """The files that the manifest includes with -r or --requirement, relative
    to its folder. A -c or --constraint line only constrains versions: pip
    installs nothing from that file, so it is not an include.

    Only scanned manifests are looked up in the result, so an include that
    could not name one is dropped: an absolute path, and (when root, the
    folder holding all the scanned manifests, is given) a path that leaves
    root with ".." or through a symbolic link. Such includes are never read."""
    included: List[Path] = []
    skipped = 0
    for line in _read_lines(manifest):
        m = _INCLUDE_LINE.match(line)
        if m is None:
            continue
        target = m.group(3)
        if (
            os.path.isabs(target)
            or PurePosixPath(target).is_absolute()
            or PureWindowsPath(target).is_absolute()
            or target.startswith(("/", "\\"))
        ):
            skipped += 1
            continue
        path = _norm(manifest.parent / target)
        if root is not None and not _is_within(path, root):
            skipped += 1
            continue
        if path != _norm(manifest):
            included.append(path)
    if skipped:
        # a fixed message: nothing from the manifest is echoed
        logger.debug(
            "Ignored %d requirements include(s) outside the scanned folders", skipped
        )
    return included


def _lone_manifests(paired: Set[Path], manifests: Set[Path]) -> Set[Path]:
    """The unpaired manifests that are subprojects of their own (normalized).
    A manifest is resolved with a manifest that includes it (-r, directly or
    not) when that one is resolved: paired with a requirements file, or kept
    here. So the kept manifests are, in turn, those that no remaining
    manifest includes; when only manifests that include each other remain,
    the first of them (by string) is kept."""
    all_manifests = sorted({_norm(m) for m in manifests}, key=str)
    try:
        root: Optional[Path] = (
            Path(os.path.commonpath([os.path.abspath(m.parent) for m in all_manifests]))
            if all_manifests
            else None
        )
    except ValueError:  # manifests on different drives on Windows
        root = None
    includes = {m: _included_files(m, root) for m in all_manifests}
    paired_norm = {_norm(m) for m in paired}

    def cover(covered: Set[Path], roots: List[Path]) -> Set[Path]:
        covered = set(covered)
        todo = list(roots)
        while todo:
            m = todo.pop()
            for p in includes.get(m, []):
                if p in includes and p not in covered:
                    covered.add(p)
                    todo.append(p)
        return covered

    covered = cover(set(), sorted(paired_norm, key=str))
    kept: Set[Path] = set()
    while True:
        remaining = [
            m
            for m in all_manifests
            if m not in paired_norm and m not in covered and m not in kept
        ]
        if not remaining:
            return kept
        roots = [
            m
            for m in remaining
            if not any(n != m and m in includes[n] for n in remaining)
        ]
        picked = roots or remaining[:1]
        kept.update(picked)
        covered = cover(covered, picked)


@dataclass(frozen=True)
class PipRequirementsMatcher(SubprojectMatcher):
    """
    Matcher for requirements lockfiles specifically, which may be nested inside
    a folder called "requirements" instead of being directly at the subproject
    root.

    Also supports multiple lockfiles in a single root directory.

    A manifest (e.g. requirements.in) that no requirements file is paired with
    becomes a manifest-only subproject.
    """

    ECOSYSTEM = out.Ecosystem(out.Pypi())

    # base file pattern is everything except for the last extension. Applies to both
    # requirements and manifests
    base_file_pattern: str  # without extension

    requirements_file_extensions: List[str]
    manifest_file_extension: str

    default_manifest_file_base: str  # without extension
    manifest_kind: out.ManifestKind = field(
        default_factory=lambda: out.ManifestKind(value=out.RequirementsIn())
    )
    lockfile_kind: out.LockfileKind = field(
        default_factory=lambda: out.LockfileKind(value=out.PipRequirementsTxt())
    )

    def _is_requirements_match(self, path: Path) -> bool:
        for ext in self.requirements_file_extensions:
            if fnmatch(str(path), f"{self.base_file_pattern}.{ext}"):
                return True
        return False

    def _is_manifest_match(self, path: Path) -> bool:
        return (
            fnmatch(
                str(path), f"{self.base_file_pattern}.{self.manifest_file_extension}"
            )
            or str(path)
            == f"{self.default_manifest_file_base}.{self.manifest_file_extension}"
        )

    @functools.cached_property
    def subproject_identifying_glob_filters(self) -> FrozenSet[str]:
        # lockfile patterns based on '_is_requirements_match' above
        lockfile_patterns = frozenset(
            f"{self.base_file_pattern}.{ext}"
            for ext in self.requirements_file_extensions
        )
        # manifest patterns based on '_is_manifest_match' above
        manifest_patterns = [
            f"{self.base_file_pattern}.{self.manifest_file_extension}",
            f"{glob.escape(self.default_manifest_file_base)}.{self.manifest_file_extension}",
        ]
        return lockfile_patterns.union(manifest_patterns)

    def is_match(self, path: Path) -> bool:
        return self._is_manifest_match(path) or self._is_requirements_match(path)

    def _lockfile_to_manifest(
        self, requirements_path: Path, candidates: FrozenSet[Path]
    ) -> Optional[Path]:
        """
        Finds the corresponding manifest for the given lockfile_path, if it exists.

        To be recognized, manifests must either names must either:
        - be exactly the default_manifest_file_name and be located in the root
            directory of the subproject
        - match the _stem_ of the requirements path and be located alongside the
            requirements file
        """
        # First check for a manifest with the same stem as the lockfile
        # e.g. requirements-dev.txt -> requirements-dev.in
        requirements_stem = requirements_path.stem
        manifest_name = f"{requirements_stem}.{self.manifest_file_extension}"
        manifest_path = requirements_path.with_name(manifest_name)
        if manifest_path in candidates:
            return manifest_path

        # If that didn't find anything, look in the subproject root directory
        manifest_path = (
            self._get_requirements_root(requirements_path)
            / f"{self.default_manifest_file_base}.{self.manifest_file_extension}"
        )
        if manifest_path in candidates:
            return manifest_path
        else:
            return None

    def _get_requirements_root(self, requirements_path: Path) -> Path:
        # We need to handle the case where the lockfile is in a subdirectory that we recognize.
        # E.g. for requirements/base.txt, the subproject root directory should be the directory including the
        # requirements directory. For requirements.txt, the subproject root should be the directory
        # containing the lockfile.

        # Check if the lockfile is in a 'requirements' directory
        if "requirements" in requirements_path.parts:
            # Find the index of 'requirements' in the path
            req_index = requirements_path.parts.index("requirements")
            # Return the parent of the 'requirements' directory
            return Path(*requirements_path.parts[:req_index])
        else:
            # If not in a 'requirements' directory, return the immediate parent
            return requirements_path.parent

    def _filter_manifest_requirements(
        self, dep_source_files: FrozenSet[Target]
    ) -> Tuple[Set[Path], Set[Path]]:
        """
        Classifies the provided source files as requirements files, manifests, or neither.

        Returns a tuple of (manifest_paths, requirements_paths)
        """
        requirements_files: Set[Path] = set()
        manifests: Set[Path] = set()
        for target in dep_source_files:
            path = target.fpath
            if self._is_requirements_match(path):
                requirements_files.add(path)
            if self._is_manifest_match(path):
                manifests.add(path)
        return (manifests, requirements_files)

    def make_subprojects(
        self, dep_source_files: FrozenSet[Target]
    ) -> Tuple[List[out.Subproject], FrozenSet[Path]]:
        # find all manifests and requirements files that we will use to build subprojects
        manifests, requirements_files = self._filter_manifest_requirements(
            dep_source_files
        )

        subprojects: List[out.Subproject] = []

        # tracks manifests that were accounted for in the first (requirements-based) phase.
        # These manifests should not be used in the second (manifest-only) phase.
        paired_manifests: Set[Path] = set()

        # Because multiple lockfiles can exist in a single subproject, we first need to group the
        # requirements files by root directory
        requirements_files_by_root_dir: Dict[Path, List[Path]] = {}
        for requirements_path in requirements_files:
            root_dir = self._get_requirements_root(requirements_path)
            if root_dir not in requirements_files_by_root_dir:
                requirements_files_by_root_dir[root_dir] = []
            requirements_files_by_root_dir[root_dir].append(requirements_path)

        # Create a subproject from each group of requirements files and the corresponding manifest
        # for each, if it exists.
        for (
            root_dir,
            local_requirements_paths,
        ) in requirements_files_by_root_dir.items():
            lockfile_sources: List[
                Union[
                    out.LockfileOnly,
                    out.ManifestLockfile,
                ]
            ] = []
            for req_path in sorted(
                local_requirements_paths
            ):  # sorting so that there is a deterministic order in tests
                candidates = frozenset(target.fpath for target in dep_source_files)
                matching_manifest_path = self._lockfile_to_manifest(
                    req_path, candidates
                )
                if matching_manifest_path is not None and (
                    matching_manifest_path
                    == req_path.with_name(
                        f"{req_path.stem}.{self.manifest_file_extension}"
                    )
                    # a requirements/ folder below the default manifest
                    or matching_manifest_path.parent != req_path.parent
                    or _mentions_in_comments(req_path, matching_manifest_path)
                ):
                    paired_manifests.add(matching_manifest_path)
                if matching_manifest_path is not None:
                    manifest = out.Manifest(
                        kind=self.manifest_kind,
                        path=out.Fpath(str(matching_manifest_path)),
                    )
                else:
                    manifest = None

                lockfile = out.Lockfile(
                    kind=self.lockfile_kind, path=out.Fpath(str(req_path))
                )

                if manifest is not None:
                    lockfile_sources.append(out.ManifestLockfile((manifest, lockfile)))
                else:
                    lockfile_sources.append(out.LockfileOnly(lockfile))

            # use the correct dependency source type depending on the number
            # of lockfiles
            dep_source: out.DependencySource
            if len(lockfile_sources) == 1:
                dep_source = out.DependencySource(lockfile_sources[0])
            else:
                dep_source = out.DependencySource(
                    out.MultiLockfile(
                        [out.DependencySource(x) for x in lockfile_sources]
                    )
                )

            subprojects.append(
                out.Subproject(
                    root_dir=out.Fpath(str(root_dir)),
                    dependency_source=dep_source,
                    ecosystem=self.ECOSYSTEM,
                )
            )

        # A manifest with no requirements file is a subproject of its own. It
        # pins nothing, so it can only be resolved by running pip. These come
        # after the subprojects above so that, in a directory that has both,
        # the one with a requirements file stays the closest subproject.
        # Sorted by string, as the OCaml matcher does (Fpath.compare), so both
        # sides list lone manifests in the same order.
        #
        # A manifest counts as compiled into a requirements file when it has
        # the same stem, or when it is the default manifest of the file's root
        # and the file says it was compiled from it (pip-compile writes "-r
        # requirements.in" in its comments), or the file is in a requirements/
        # folder below it (the layout the default-manifest rule is for). A
        # default manifest paired only by name with a file in its own folder
        # (requirements.in next to a lone requirements-dev.txt) is also a
        # subproject of its own: its packages are pinned nowhere. A manifest
        # that a resolved manifest includes (-r) is resolved with that one
        # (see _lone_manifests).
        #
        # coupling: the OCaml pip requirements matcher; change both together.
        lone = _lone_manifests(paired_manifests, manifests)
        lone_manifests = {m for m in manifests if _norm(m) in lone}
        for manifest_path in sorted(lone_manifests, key=str):
            subprojects.append(
                out.Subproject(
                    root_dir=out.Fpath(str(self._get_requirements_root(manifest_path))),
                    dependency_source=out.DependencySource(
                        out.ManifestOnly(
                            out.Manifest(
                                kind=self.manifest_kind,
                                path=out.Fpath(str(manifest_path)),
                            )
                        )
                    ),
                    ecosystem=self.ECOSYSTEM,
                )
            )

        return subprojects, frozenset(manifests | requirements_files)
