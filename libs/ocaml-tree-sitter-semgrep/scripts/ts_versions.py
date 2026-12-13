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
"""Tree-sitter version resolution from upstream-grammars.json."""
from __future__ import annotations

import json
import re
from pathlib import Path

from grammar_registry import load
from grammar_registry import resolve
from grammar_registry import UnknownGrammarError
from grammar_registry import wrapper_name_from_path

JSON_NAME_RE = re.compile(r'"name"\s*:\s*"([^"]+)"')


class TsVersionError(LookupError):
    """A language or grammar directory has no unique tree-sitter version pin."""


def default_lang_dir() -> Path:
    return Path(__file__).resolve().parent.parent / "lang"


def version_sort_key(version: str) -> tuple[int, ...]:
    return tuple(int(part) for part in version.split("."))


def version_at_least(version: str, minimum: str) -> bool:
    return version_sort_key(version) >= version_sort_key(minimum)


def list_pinned_versions(lang_dir: Path | None = None) -> list[str]:
    reg = load(lang_dir)
    versions = {entry["tree_sitter"] for entry in reg.values()}
    return sorted(versions, key=version_sort_key)


def _tree_sitter_for_key(key: str, lang_dir: Path | None) -> str:
    return str(load(lang_dir)[key]["tree_sitter"])


def version_for_lang(name: str, lang_dir: Path | None = None) -> str:
    root = lang_dir or default_lang_dir()
    try:
        key = resolve(name, root)
        return _tree_sitter_for_key(key, root)
    except UnknownGrammarError as exc:
        raise TsVersionError(
            f"Error: '{name}' is not in upstream-grammars.json.\n"
            "Add a registry entry or alias for the dialect name."
        ) from exc


def _name_from_tree_sitter_json(json_file: Path) -> str | None:
    try:
        data = json.loads(json_file.read_text())
    except (OSError, ValueError):
        return None
    if not isinstance(data, dict):
        return None
    grammars = data.get("grammars")
    if not isinstance(grammars, list):
        return None
    # Prefer the grammar rooted at "." so extra test-only sub-grammar entries
    # in tree-sitter.json do not shadow the wrapper's own grammar name.
    for entry in grammars:
        if isinstance(entry, dict) and entry.get("path") in (".", "./"):
            name = entry.get("name")
            if isinstance(name, str) and name:
                return name
    for entry in grammars:
        if isinstance(entry, dict):
            name = entry.get("name")
            if isinstance(name, str) and name:
                return name
    return None


def extract_grammar_name(grammar_dir: Path) -> str:
    resolved = grammar_dir.resolve()
    ts_json = resolved / "tree-sitter.json"
    name = _name_from_tree_sitter_json(ts_json) if ts_json.is_file() else None
    if name is None:
        grammar_json = resolved / "src/grammar.json"
        if grammar_json.is_file():
            match = JSON_NAME_RE.search(grammar_json.read_text())
            if match:
                name = match.group(1)
    if name is None:
        name = resolved.name
        for prefix in ("tree-sitter-", "semgrep-"):
            if name.startswith(prefix):
                name = name[len(prefix) :]
    return name.replace("_", "-")


def version_for_grammar_dir(
    grammar_dir: Path | str, lang_dir: Path | None = None
) -> str:
    """Return the tree-sitter version pinned for a grammar directory.

    Resolves the grammar's own name first. If that name is not listed
    (nested co-built grammars such as soql under semgrep-sfapex), fall
    back to the enclosing wrapper package pin.
    """
    path = Path(grammar_dir)
    name = extract_grammar_name(path)
    try:
        return version_for_lang(name, lang_dir)
    except TsVersionError as leaf_err:
        wrapper = wrapper_name_from_path(path, lang_dir)
        if wrapper is None or wrapper == name:
            raise leaf_err
        try:
            return version_for_lang(wrapper, lang_dir)
        except TsVersionError:
            raise leaf_err from None
