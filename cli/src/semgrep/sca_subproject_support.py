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
from typing import List

import semgrep.semgrep_interfaces.semgrep_output_v1 as out
from semgrep.subproject import SubprojectKind
from semgrep.verbose_logging import getLogger

logger = getLogger(__name__)

PTT_OCAML_PARSER_SUBPROJECT_KINDS: List[SubprojectKind] = [
    (out.ManifestKind(out.Csproj()), out.LockfileKind(out.NugetPackagesLockJson())),
    (out.ManifestKind(out.BuildGradle()), out.LockfileKind(out.GradleLockfile())),
    (out.ManifestKind(out.BuildGradleKts()), out.LockfileKind(out.GradleLockfile())),
    # TODO: (out.ManifestKind(out.PackageJson()), out.LockfileKind(out.YarnLock())),
]

# subproject kinds that can only be resolved via dynamic resolution. Generally
# these are subprojects where we have no lockfile available.
ALWAYS_DYNAMIC_RESOLUTION_SUBPROJECT_KINDS: List[SubprojectKind] = [
    (out.ManifestKind(out.PomXml()), None),
    (out.ManifestKind(out.BuildGradle()), None),
    (out.ManifestKind(out.BuildGradleKts()), None),
    (out.ManifestKind(out.SettingsGradle()), None),
    (
        out.ManifestKind(out.SetupPy()),
        None,
    ),
    (out.ManifestKind(out.Csproj()), None),
    (out.ManifestKind(out.BuildSbt()), None),
]

# Subproject kinds that we use ocaml parsers for only when dependency paths are
# enabled.
PTT_DYNAMIC_RESOLUTION_SUBPROJECT_KINDS: List[SubprojectKind] = [
    (
        out.ManifestKind(out.RequirementsIn()),
        out.LockfileKind(out.PipRequirementsTxt()),
    ),
    (
        None,
        out.LockfileKind(out.PipRequirementsTxt()),
    ),
    (
        out.ManifestKind(out.Pipfile()),
        out.LockfileKind(out.PipfileLock()),
    ),
    (
        out.ManifestKind(out.GoModManifest()),
        out.LockfileKind(out.GoModLock()),
    ),
    # A requirements.in with no compiled requirements file. It is in pip's
    # requirements format, so pip resolves it under the same gate as a
    # requirements.txt.
    (out.ManifestKind(out.RequirementsIn()), None),
    # A Pipfile with no Pipfile.lock. pipenv locks it in a temporary copy, so
    # it is resolved under the same gate as a Pipfile with its lock.
    (out.ManifestKind(out.Pipfile()), None),
]

# Subproject kinds that we use ocaml parsers for only when transitive reachability is
# enabled.
TR_OCAML_RESOLVER_SUBPROJECT_KINDS: List[SubprojectKind] = [
    (out.ManifestKind(out.PackageJson()), out.LockfileKind(out.NpmPackageLockJson())),
    (out.ManifestKind(out.PyprojectToml()), out.LockfileKind(out.UvLock())),
    (out.ManifestKind(out.PyprojectToml()), out.LockfileKind(out.PoetryLock())),
    (None, out.LockfileKind(out.PipRequirementsTxt())),
    (out.ManifestKind(out.Pipfile()), out.LockfileKind(out.PipfileLock())),
    (out.ManifestKind(out.PackageJson()), out.LockfileKind(out.PnpmLock())),
    (out.ManifestKind(out.PackageJson()), out.LockfileKind(out.YarnLock())),
]

# Subproject kinds that we use ocaml parsers for always.
ALWAYS_OCAML_PARSER_SUBPROJECT_KINDS: List[SubprojectKind] = [
    # NOTE: Allow no manifest for npm package-lock in tests.
    (None, out.LockfileKind(out.NpmPackageLockJson())),
    (out.ManifestKind(out.PackageJson()), out.LockfileKind(out.NpmPackageLockJson())),
    (out.ManifestKind(out.PyprojectToml()), out.LockfileKind(out.UvLock())),
    (out.ManifestKind(out.PyprojectToml()), out.LockfileKind(out.PoetryLock())),
    (out.ManifestKind(out.PackageJson()), out.LockfileKind(out.BunLock())),
]

# Gradle builds resolved from their build files without a lockfile. With
# gradle_module_attribution on, the resolve_dependencies RPC reports one
# dependency entry per module build file for these; every other kind, including
# Gradle builds resolved from an SBOM or a lockfile, keeps one entry per package.
GRADLE_MODULE_ATTRIBUTION_SUBPROJECT_KINDS: List[SubprojectKind] = [
    (out.ManifestKind(out.BuildGradle()), None),
    (out.ManifestKind(out.BuildGradleKts()), None),
    (out.ManifestKind(out.SettingsGradle()), None),
]

# All subproject kinds that are supported for transitive reachability, regardless
# of how they are parsed. In practice this is probably identical to TR_OCAML_RESOLVER_SUBPROJECT_KINDS,
# but doesn't necessarily have to be.
# TODO: When TR is optimized enough to just attempt the TR RPC for every subproject,
# remove this list and just try TR all the time.
TRANSITIVE_REACHABILITY_SUBPROJECT_KINDS: List[SubprojectKind] = [
    (out.ManifestKind(out.PackageJson()), out.LockfileKind(out.NpmPackageLockJson())),
    (out.ManifestKind(out.PyprojectToml()), out.LockfileKind(out.UvLock())),
    (out.ManifestKind(out.PyprojectToml()), out.LockfileKind(out.PoetryLock())),
    (None, out.LockfileKind(out.PipRequirementsTxt())),
    (out.ManifestKind(out.Pipfile()), out.LockfileKind(out.PipfileLock())),
    (out.ManifestKind(out.PackageJson()), out.LockfileKind(out.PnpmLock())),
    (out.ManifestKind(out.PackageJson()), out.LockfileKind(out.YarnLock())),
]
