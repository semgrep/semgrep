#
# Copyright (c) 2022-2025 Semgrep Inc.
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
import logging
import os
import subprocess
import tempfile
import urllib
from contextlib import contextmanager
from pathlib import Path
from textwrap import dedent
from textwrap import indent
from typing import Dict
from typing import Iterator
from typing import List
from typing import NamedTuple
from typing import Optional
from typing import Sequence

from semgrep import telemetry
from semgrep.executable_lookup import resolve_executable
from semgrep.state import get_state
from semgrep.structured_logging import log
from semgrep.util import manually_search_file
from semgrep.util import redact_credentials
from semgrep.verbose_logging import getLogger


logger = getLogger(__name__)


# Environment variables that describe the parent repo's local state. When git
# invokes a hook (e.g., pre-commit), it exports these to the hook process so
# the hook can inspect the in-flight commit. Subprocesses that chdir into a
# different worktree must not inherit them: the values describe the wrong
# repo, and at least one (GIT_INDEX_FILE) is often a path relative to the
# original cwd, which re-resolves to a broken path after chdir.
#
# Authoritative list: `git rev-parse --local-env-vars`.
GIT_LOCAL_ENV_VARS = (
    "GIT_ALTERNATE_OBJECT_DIRECTORIES",
    "GIT_CONFIG",
    "GIT_CONFIG_PARAMETERS",
    "GIT_CONFIG_COUNT",
    "GIT_OBJECT_DIRECTORY",
    "GIT_DIR",
    "GIT_WORK_TREE",
    "GIT_IMPLICIT_WORK_TREE",
    "GIT_GRAFT_FILE",
    "GIT_INDEX_FILE",
    "GIT_NO_REPLACE_OBJECTS",
    "GIT_REPLACE_REF_BASE",
    "GIT_PREFIX",
    "GIT_SHALLOW_FILE",
    "GIT_COMMON_DIR",
)


@contextmanager
def _scrubbed_git_local_env() -> Iterator[None]:
    """Remove GIT_LOCAL_ENV_VARS from os.environ for the duration of the block.

    Use this around any code that chdirs out of the parent repo into a
    different worktree and then spawns git subprocesses. Without scrubbing,
    inherited GIT_INDEX_FILE=.git/index (a relative path that git commit
    exports to hooks) re-resolves against the new cwd and breaks index
    locking with ENOTDIR.

    See https://lore.kernel.org/git/CAJFQqN+Z9eX6onaj8vVSqpvf-nOC7-Y0Un4NLUie6x6bGfmvZA@mail.gmail.com/
    """
    to_restore: Dict[str, str] = {}
    for var in GIT_LOCAL_ENV_VARS:
        if var in os.environ:
            to_restore[var] = os.environ[var]
            del os.environ[var]
    try:
        yield
    finally:
        os.environ.update(to_restore)


def zsplit(s: str) -> List[str]:
    """Split a string on null characters."""
    s = s.strip("\0")
    if s:
        return s.split("\0")
    else:
        return []


def git_check_output(
    command: Sequence[str],
    cwd: Optional[str] = None,
    env: Optional[Dict[str, str]] = None,
) -> str:
    """
    Helper function to run a GIT command that prints out helpful debugging information
    """
    # Avoiding circular imports
    from semgrep.error import SemgrepError
    from semgrep.state import get_state

    if env is not None:
        cmd_env = dict(os.environ)
        cmd_env.update(env)
    else:
        cmd_env = None  # will just inherit

    state_env = get_state().env

    cwd = cwd if cwd is not None else os.getcwd()
    try:
        # nosemgrep: python.lang.security.audit.dangerous-subprocess-use.dangerous-subprocess-use
        return subprocess.check_output(
            command,
            executable=resolve_executable(command),
            stderr=subprocess.PIPE,
            encoding="utf-8",
            timeout=state_env.git_command_timeout,
            cwd=cwd,
            env=cmd_env,
        ).strip()
    except subprocess.CalledProcessError as e:
        # `from None` below: suppress __context__ so traceback.format_exc
        # can't walk to the original CalledProcessError (whose str() carries
        # the un-redacted argv).
        command_str = redact_credentials(" ".join(command))
        stderr = redact_credentials(e.stderr) if e.stderr else e.stderr
        raise SemgrepError(
            dedent(
                f"""
                Command failed with exit code: {e.returncode}
                -----
                Command failed with output:
                {stderr}

                Failed to run '{command_str}'. Possible reasons:

                - the git binary is not available
                - the current working directory is not a git repository
                - the baseline commit is not a parent of the current commit
                    (if you are running through semgrep-app, check if you are setting `SEMGREP_BRANCH` or `SEMGREP_BASELINE_COMMIT` properly)
                - the current working directory is not marked as safe
                    (fix with `git config --global --add safe.directory $(pwd)`)

                Try running the command yourself to debug the issue.
                """
            ).strip()
        ) from None


def get_project_url() -> Optional[str]:
    """
    Returns the current git project's default remote URL, or None if not a git project / no remote.
    NOTE: We need to ensure that we clean the URL to remove any credentials as Gitlab includes
    a token in the URL (e.g.`https://gitlab-ci-token):${CI_JOB_TOKEN}@gitlab.example.com/<namespace>/<project>`)
    which is sensitive information that we should not expose.
    """
    project_url = None
    try:
        project_url = git_check_output(["git", "ls-remote", "--get-url"])
    except Exception as e:
        logger.debug(f"Failed to get project url from 'git ls-remote': {e}")
        try:
            # add \n to match urls from git ls-remote (backwards compatibility)
            project_url = manually_search_file(".git/config", ".com", "\n")
        except Exception as e:
            logger.debug(f"Failed to get project url from .git/config: {e}")
            return None
    return clean_project_url(project_url) if project_url else None


def clean_project_url(url: str) -> str:
    """
    Returns a clean version of a git project's URL, removing credentials if present
    """
    parts = urllib.parse.urlsplit(url)
    if "@" in parts.netloc:
        # Strip all userinfo (username, password, or token) up to the last
        # '@'. The previous colon-based pattern (`^.*:.*@`) never matched
        # token-only userinfo such as 'https://token@host/repo', leaking the
        # token into telemetry (#12024).
        parts = parts._replace(netloc=parts.netloc.rsplit("@", 1)[-1])
    return urllib.parse.urlunsplit(parts)


def get_git_root_path() -> Path:
    git_output = git_check_output(["git", "rev-parse", "--show-toplevel"])
    root_path = Path(git_output)
    logger.debug(f"Git root path: {root_path}")
    return root_path


def is_git_repo_root_approx() -> bool:
    """
    Sanity check if the current directory is the root of a git repo.
    Will not raise an exception, though it may give false positives.
    This function is meant to help provide better warning messages
    (e.g. for `semgrep ci`).
    """
    # TODO: remove the trailing slash to make this work in a secondary
    #  git worktree where '.git' is a regular file.
    #  Test plan: create a worktree then run 'semgrep ci'
    #  from the root of the new worktree.
    #  It should not print the warning "is meant to be run from the root".
    return os.path.exists(".git/")


def is_git_repo_empty() -> bool:
    """
    Checks if the repo is empty.
    """
    # Run git status to cover most common edge cases i.e that the
    # - Git binary is available
    # - cwd is a git repository
    # - cwd is marked safe
    git_check_output(["git", "status"])
    try:
        # This command should only fail in the case that HEAD is empty
        git_check_output(["git", "rev-parse", "HEAD"])
        return False
    except Exception:
        return True


class GitStatus(NamedTuple):
    added: List[Path]
    modified: List[Path]
    removed: List[Path]
    unmerged: List[Path]
    renamed: Dict[str, Path]  # keys are new names, values are old paths


class StatusCode:
    Added = "A"
    Deleted = "D"
    Renamed = "R"
    Modified = "M"
    Unmerged = "U"
    TypeChanged = "T"  # changed between file / symlink / submodule
    Ignored = "!"
    Untracked = "?"
    Unstaged = " "  # but changed
    Unknown = "X"
    Broken = "B"


class BaselineHandler:
    """
    base_commit: Git ref to compare against

    is_mergebase: Is it safe to assume that the given commit is the merge base?
    If not, we have to compute the merge base ourselves, which can be impossible
    on shallow checkouts. A merge base is the most recent common ancestor
    between two commits.
    """

    def __init__(self, base_commit: str, is_mergebase: bool = False) -> None:
        """
        Raises Exception if
        - cwd is not in git repo
        - base_commit is not valid git hash
        """
        self._base_commit = base_commit
        self._is_mergebase = is_mergebase

        try:
            # Check commit hash exists
            git_check_output(["git", "cat-file", "-e", base_commit])

            self.status = self._get_git_status()
        except subprocess.CalledProcessError as e:
            raise Exception(
                f"Error initializing baseline. While running command {e.cmd} received non-zero exit status of {e.returncode}.\n(stdout)->{e.stdout}\n(strerr)->{e.stderr}"
            )

    def base_commit(self) -> str:
        return self._base_commit

    def read_file_at_base(self, path: Path) -> str:
        """
        The contents of PATH (absolute, or relative to the current directory)
        in the commit that baseline_context checks out, without checking it
        out. Raises when PATH does not exist there.
        """
        repo_path = path.resolve().relative_to(get_git_root_path())
        spec = f"{self._get_git_merge_base()}:{repo_path.as_posix()}"
        # git_check_output strips the output; restore the final newline.
        return git_check_output(["git", "show", spec]) + "\n"

    def _is_repo_clean(self) -> bool:
        """
        Returns true when the repo does not have
        1. untracked files
        2. uncommited changes
        3. staged changes
        """
        status = git_check_output(["git", "status", "--porcelain"]).strip()
        logger.debug(
            f"----- git status --porcelain output -----\n{status}\n----- end of output -----"
        )
        is_clean = len(status) == 0
        logger.debug(f"Repo is {'' if is_clean else 'not'} clean")
        return is_clean

    def _get_git_status(self) -> GitStatus:
        """
        Read and parse git diff output to keep track of all status types
        in GitStatus object

        Paths in GitStatus object are absolute paths

        Ignores files that are symlinks to directories

        Raises CalledProcessError if there are any problems running `git diff` command
        """
        env = get_state().env
        logger.debug("Initializing git status")

        # Output of git command will be relative to git project root not cwd
        logger.debug("Running git diff")
        status_cmd = [
            "git",
            "diff",
            "--cached",
            "--name-status",
            "--no-ext-diff",
            "-z",
            "--diff-filter=ACDMRTUXB",
            "--ignore-submodules",
            "--relative",
            self._base_commit,
        ]
        try:
            if self._is_mergebase:
                cmd = status_cmd
            else:
                cmd = [*status_cmd, "--merge-base"]
            # -- is a sentinel to avoid ambiguity between branch and file names
            cmd += ["--"]
            # nosemgrep: python.lang.security.audit.dangerous-subprocess-use.dangerous-subprocess-use
            raw_output = subprocess.run(
                cmd,
                executable=resolve_executable(cmd),
                timeout=env.git_command_timeout,
                capture_output=True,
                encoding="utf-8",
                check=True,
            ).stdout

        except subprocess.CalledProcessError as exc:
            if exc.stderr.strip() == "fatal: multiple merge bases found":
                logger.warning(
                    "git could not find a single branch-off point, so we will compare the baseline commit directly"
                )
                # -- is a sentinel to avoid ambiguity between branch and file names
                status_cmd += ["--"]
                # nosemgrep: python.lang.security.audit.dangerous-subprocess-use.dangerous-subprocess-use
                raw_output = subprocess.run(
                    status_cmd,
                    executable=resolve_executable(status_cmd),
                    timeout=env.git_command_timeout,
                    capture_output=True,
                    encoding="utf-8",
                    check=True,
                ).stdout
            else:
                raise exc
        status_output = zsplit(raw_output)
        logger.debug("Finished git diff. Parsing git status output")
        logger.debug(status_output)
        added = []
        modified = []
        removed = []
        unmerged = []
        renamed = {}  # maps new names for renamed files to their old file paths
        while status_output:
            code = status_output.pop(0)
            fname = status_output.pop(0)
            new_fname = None

            # code is RXXX, where XXX is percent similarity
            if code[0] == StatusCode.Renamed:
                new_fname = status_output.pop(0)

            if not code.strip():
                continue
            if code == StatusCode.Untracked or code == StatusCode.Ignored:
                continue

            path = Path(fname)

            # Skip the file if it's a broken symlink.
            # Hypothesis: paths to files that don't exist are possible if the file was renamed,
            # and they're needed to track semgrep findings in spite of file renames.
            if path.is_symlink() and not os.access(path, os.R_OK):
                logger.verbose(
                    f"| Skipping broken symlink: {path}",
                )
                continue
            # TODO: shouldn't we skip all symlinks?
            if path.is_symlink() and path.is_dir():
                logger.verbose(
                    f"| Skipping {path} since it is a symlink to a directory: {path.resolve()}",
                )
                continue
            # The following detection for unmerged codes comes from `man git-status`
            if code == StatusCode.Unmerged:
                unmerged.append(path)
            # code is RXXX, where XXX is percent similarity
            if code[0] == StatusCode.Renamed and new_fname:
                removed.append(path)
                added.append(Path(new_fname))
                renamed[new_fname] = path
            if code == StatusCode.Added:
                added.append(path)
            if code == StatusCode.Modified:
                modified.append(path)
            if code == StatusCode.TypeChanged and not path.is_symlink():
                modified.append(path)
            if code == StatusCode.Deleted:
                removed.append(path)

        logger.debug(
            f"Git status:\nadded: {added}\nmodified: {modified}\nremoved: {removed}\nrenamed: {renamed}\nunmerged: {unmerged}"
        )

        return GitStatus(added, modified, removed, unmerged, renamed)

    def _get_git_merge_base(self) -> str:
        # If we already know that the base commit is the merge base, just return
        # the base commit. This allows us to operate on shallow checkouts where
        # we might not have the information locally to compute the merge base.
        # In this case, calling `git merge-base` may fail.
        if self._is_mergebase:
            return self._base_commit
        else:
            return git_check_output(["git", "merge-base", self._base_commit, "HEAD"])

    def _remove_worktree_with_check(self, worktree_dir: str) -> None:
        # To help clean up a worktree in a `finally` clause
        # In most cases, if `git worktree add` fails, we should get
        # an error anyway, but there's no point in cleaning up a
        # worktree that we know doesn't exist and this prevents us
        # from failing if we get an unusual error
        logger.debug("Checking that the worktree exists")
        list_cmd = ["git", "worktree", "list"]
        # nosemgrep: use-git-check-output-helper - we should continue when this fails
        res = subprocess.run(
            list_cmd, executable=resolve_executable(list_cmd), capture_output=True
        )
        list_stdout = res.stdout.decode() if res.stdout else "<No stdout>"
        list_stderr = res.stderr.decode() if res.stderr else "<No stderr>"
        if res.returncode != 0:
            logger.debug(
                f"Error running `git worktree list`:\n----stdout----\n{list_stdout}\n----stderr:----\n{list_stderr}\n`git worktree list` is invoked via a subprocess, this should not be possible"
            )
        else:
            # git worktree displays the paths to worktrees in POSIX format
            # but the path to the worktree may be a Windows path, which causes
            # this conditional to fail on windows. Ensuring the worktree_dir is
            # always converted to POSIX enables crossplatfrom correctness here.
            if Path(worktree_dir).as_posix() in list_stdout.strip():
                logger.debug("Removing the worktree")
                remove_cmd = ["git", "worktree", "remove", worktree_dir]
                # nosemgrep: use-git-check-output-helper - we should continue when this fails
                res = subprocess.run(
                    remove_cmd, executable=resolve_executable(remove_cmd)
                )
                remove_stdout = res.stdout.decode() if res.stdout else "<No stdout>"
                remove_stderr = res.stderr.decode() if res.stderr else "<No stdout>"
                if res.returncode != 0:
                    logger.debug(
                        f"Error cleaning up the git worktree via `git worktree remove`:\n----stdout:---\n{remove_stdout}\n----stderr:----\n{remove_stderr}\n-----git worktree list output\n{list_stdout}"
                    )

    @telemetry.trace()
    @contextmanager
    def baseline_context(self) -> Iterator[None]:
        """
        Yields context where pwd is modified to be self.commit_hash
        upon exiting the context returns pwd to what it was initially

        Usage:

        bh = BaselineHandler(commit_hash)
        with baseline_context():
            # Do stuff here
            # pwd will be on commit_hash
        # pwd will be back to what it was


        Raises CalledProcessError if any calls to git return non-zero exit code
        """
        # Reabort in case for some reason aborting in __init__ did not cause
        # semgrep to exit

        cwd = Path.cwd()
        git_root = get_git_root_path()
        relative_path = cwd.relative_to(git_root)

        # We have two strategies for checking out the baseline.
        #
        # ==============================
        # Strategy 1: use `git worktree`
        # ==============================
        #
        # This strategy is used when SEMGREP_DIFF_SCAN_USES_GIT_RESET
        # is unset or set to anything other than "true".
        #
        # Pros: works even if there are changes in tracked files or
        # staged changes. Suitable for pre-commits.
        #
        # Cons: for large repositories, it may be slow
        #
        # Docs: https://git-scm.com/docs/git-worktree
        #
        # In short, git allows you to have multiple working trees checked out at
        # the same time. This means you can essentially have X different
        # branches/commits checked out from the same repo, in different locations
        #
        # Different worktrees share the same .git directory, so this is a lot
        # faster/cheaper than cloning the repo multiple times
        #
        # This also allows us to not worry about git state, since
        # unstaged/staged files are not shared between worktrees. This means we
        # don't need to git stash anything, or expect a clean working tree.
        #
        # ==================================
        # Strategy 2: use `git reset --hard`
        # ==================================
        #
        # This strategy is used when SEMGREP_DIFF_SCAN_USES_GIT_RESET
        # is set to "true".
        #
        # Pros: faster for large repositories.
        #
        # Cons: uncommitted and staged changes will be discarded.
        #
        # Useful for large repositories in an environment where we
        # don't expect to have uncommitted or staged changes, such as
        # CI.
        merge_base_sha = self._get_git_merge_base()

        is_safe_to_git_reset = self._is_repo_clean()
        if is_safe_to_git_reset:
            head_commit_sha = git_check_output(["git", "rev-parse", "HEAD"])

            try:
                logger.debug("Running git reset for baseline context")
                git_check_output(["git", "reset", "--hard", merge_base_sha])
                logger.debug("Finished git reset for baseline context")
                yield
            finally:
                logger.debug("Restoring head commit")
                git_check_output(["git", "reset", "--hard", head_commit_sha])
                logger.debug("Finished restoring head commit")

        else:
            with tempfile.TemporaryDirectory() as tmpdir, _scrubbed_git_local_env():
                try:
                    logger.debug("Running git worktree for baseline context")
                    # Add a new working tree at the temporary directory
                    git_check_output(
                        [
                            "git",
                            "worktree",
                            "add",
                            "--no-checkout",
                            tmpdir,
                            merge_base_sha,
                        ]
                    )
                    # Change the working directory to the new working tree
                    os.chdir(Path(tmpdir) / relative_path)
                    git_check_output(
                        ["git", "checkout", merge_base_sha],
                        env={"GIT_LFS_SKIP_SMUDGE": "1"},
                    )
                    # We are now in the temporary working tree, and scans should be
                    # identical to as if we had checked out the baseline commit
                    logger.debug("Finished git worktree for baseline context")

                    yield
                finally:
                    os.chdir(cwd)
                    logger.debug(tmpdir)
                    self._remove_worktree_with_check(tmpdir)
                    logger.debug("Finished cleaning up git worktree")

    def _log_commits(self, revision_range: str, *, missing: bool) -> None:
        if not log.is_enabled_for(logging.INFO):
            return
        try:
            commits = git_check_output(
                ["git", "log", "--format=%H%x09%s", revision_range]
            )
        except Exception:
            # Optional metadata collection must not interrupt the scan.
            return
        log.info(
            "baseline commits missing" if missing else "scan commits selected",
            **{
                "git.revision.range": revision_range,
                "git.commits": [
                    {"commit.id": sha, "commit.subject": subject}
                    for line in commits.splitlines()
                    for sha, _, subject in [line.partition("\t")]
                ],
                "git.history.may.be.shallow": True,
            },
        )

    @telemetry.trace()
    def print_git_log(self) -> None:
        base_commit_sha = git_check_output(["git", "rev-parse", self._base_commit])
        head_commit_sha = git_check_output(["git", "rev-parse", "HEAD"])
        merge_base_sha = self._get_git_merge_base()
        if head_commit_sha != merge_base_sha:
            logger.info(
                "  Will report findings introduced by these commits (may be incomplete for shallow checkouts):"
            )
            log = git_check_output(
                ["git", "log", "--oneline", "--graph", f"{merge_base_sha}..HEAD"]
            )
            logger.info(indent(log, "    "))
            self._log_commits(f"{merge_base_sha}..HEAD", missing=False)

        if merge_base_sha != base_commit_sha:
            logger.warning(
                "  The current branch is missing these commits from the baseline branch:"
            )
            log = git_check_output(
                [
                    "git",
                    "log",
                    "--oneline",
                    "--graph",
                    f"{merge_base_sha}..{base_commit_sha}",
                ]
            )
            logger.info(indent(log, "    ").rstrip())
            self._log_commits(f"{merge_base_sha}..{base_commit_sha}", missing=True)

            logger.info(
                "  Any finding these commits fixed will look like a new finding in the current branch."
            )
            logger.info(
                "  To avoid reporting such findings, compare to the branch-off point with:\n"
                f"    --baseline-commit=$(git merge-base {self._base_commit} HEAD)"
            )
