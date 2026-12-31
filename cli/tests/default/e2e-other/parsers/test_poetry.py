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
import textwrap
from pathlib import Path

import pytest

import semgrep.semgrep_interfaces.semgrep_output_v1 as out
from semdep.parsers import poetry


@pytest.mark.quick
@pytest.mark.parametrize(
    "original, expected",
    [
        ("[foo, bar]", ""),
        (
            "[\nfoo,\nbar\n]",
            "",
        ),
    ],
)
def test_poetry_list_value_parser(original: str, expected: str) -> None:
    assert poetry.list_value.parse(original) == expected


@pytest.mark.quick
def test_poetry_object_value_parser() -> None:
    original = """{version = "*", optional = true, markers = "python_full_version <= \"3.11.0a6\" and extra == \"toml\""}"""
    expected = ""
    assert poetry.object_value.parse(original) == expected


@pytest.mark.quick
@pytest.mark.parametrize(
    "original, expected",
    [
        ('"foo"\n', ("foo", "\n")),
        ('"foo[bar]"\n', ("foo[bar]", "\n")),
    ],
)
def test_quoted_value_parser(original, expected) -> None:
    assert poetry.quoted_value.parse_partial(original) == expected


@pytest.mark.quick
def test_multi_line_quoted_value_parser() -> None:
    original = '''"""
        foobar
    """\n'''
    expected = ""
    assert poetry.multi_line_quoted_value.parse(original) == expected


@pytest.mark.quick
@pytest.mark.parametrize(
    "original, expected",
    [
        ("foo = bar\n", (("foo", "bar"), "\n")),
        ("foo = [bar, baz]\n", (("foo", ""), "\n")),
    ],
)
def test_key_value_parser(original, expected) -> None:
    assert poetry.key_value.parse_partial(original) == expected


@pytest.mark.quick
def test_poetry_dep_extra_parser() -> None:
    original = textwrap.dedent(
        """        [package.extras]
        dev = ["coverage", "django", "flake8", "isort", "pillow", "sqlalchemy", "mongoengine", "wheel (>=0.32.0)", "tox", "zest.releaser"]
        doc = ["sphinx", "sphinx-rtd-theme", "sphinxcontrib-spelling"]
    """
    )
    expected = (None, "\n")
    assert poetry.poetry_dep_extra.parse_partial(original) == expected


@pytest.mark.quick
def test_poetry_source_extra_parser() -> None:
    original = textwrap.dedent(
        """        [[tool.poetry.source]]
        name = "semgrep"
        url = "https://artifact.semgrep.com/"
        secondary = False
    """
    )
    expected = (None, "\n")
    assert poetry.poetry_source_extra.parse_partial(original) == expected


@pytest.mark.quick
def test_manifest_parser() -> None:
    original = textwrap.dedent(
        """        [tool.poetry.dependencies]
        python = "^3.9"
        toml = "^0.10.2"
        requests = "^2.26.0"

        [tool.poetry.dev-dependencies]
        pytest = "^6.2.4"
        pytest-cov = "^2.12.1"
        pytest-mock = "^3.6.1"
        pytest-xdist = "^2.3.0"

        [tool.black]
        line-length = 120
        include = '\.pyi?$'
        exclude = '''
        (
        /(\.eggs|\.git|\.hg|\.mypy_cache|\.nox|\.tox|\.venv|_build|buck-out|build|dist)/
        | .*/pippy/.*
        | .*_pb2.py
        | .*_pb2_grpc.py
        )
        '''

        [package.extras]
        dev = ["coverage", "django", "flake8", "isort", "pillow", "sqlalchemy", "mongoengine", "wheel (>=0.32.0)", "tox", "zest.releaser"]
        doc = ["sphinx", "sphinx-rtd-theme", "sphinxcontrib-spelling"]
    """
    )

    assert poetry.parse_pyproject_toml(original) == {"toml", "python", "requests"}


@pytest.mark.quick
@pytest.mark.parametrize(
    "requirement, expected",
    [
        ("requests", "requests"),
        ("requests (>=2.23.0,<3.0.0)", "requests"),
        ("requests>=2.23.0", "requests"),
        ("requests~=2.23", "requests"),
        ("uvicorn[standard]>=0.30", "uvicorn"),
        ("zope.interface==6.0", "zope.interface"),
        ("typing_extensions ; python_version < '3.11'", "typing_extensions"),
        ("mylib @ git+https://github.com/org/mylib.git@v1", "mylib"),
    ],
)
def test_manifest_parser_pep_621_requirement_forms(
    requirement: str, expected: str
) -> None:
    original = f"""[project]\nname = "demo"\ndependencies = ["{requirement}"]\n"""
    assert poetry.parse_pyproject_toml(original) == {expected}


@pytest.mark.quick
def test_manifest_parser_pep_621_optional_dependencies() -> None:
    original = textwrap.dedent(
        """\
        [project]
        name = "demo"
        dependencies = ["flask (>=2.2.2,<3.0.0)"]

        [project.optional-dependencies]
        postgres = ["psycopg2 (>=2.9)"]
        cache = ["redis (>=5.0)", "hiredis"]
    """
    )
    assert poetry.parse_pyproject_toml(original) == {
        "flask",
        "psycopg2",
        "redis",
        "hiredis",
    }


@pytest.mark.quick
def test_manifest_parser_merges_pep_621_and_poetry_dependencies() -> None:
    # Poetry 2 allows [project] to leave its dependencies to [tool.poetry]
    # while still declaring the extras itself
    original = textwrap.dedent(
        """\
        [project]
        name = "demo"
        dynamic = ["dependencies"]

        [project.optional-dependencies]
        cache = ["redis (>=5.0)"]

        [tool.poetry.dependencies]
        python = "^3.9"
        flask = "^2.2.2"
    """
    )
    assert poetry.parse_pyproject_toml(original) == {"python", "flask", "redis"}


@pytest.mark.quick
def test_manifest_parser_without_dependencies() -> None:
    assert poetry.parse_pyproject_toml('[project]\nname = "demo"\n') == set()


POETRY_2_LOCKFILE = """\
[[package]]
name = "flask"
version = "2.2.2"
description = "A simple framework for building complex web applications."
optional = false
python-versions = ">=3.7"
groups = ["main"]
files = []

[package.dependencies]
Werkzeug = ">=2.2.2"

[[package]]
name = "typing-extensions"
version = "4.12.2"
description = "Backported and Experimental Type Hints"
optional = false
python-versions = ">=3.8"
groups = ["main"]
files = []

[[package]]
name = "werkzeug"
version = "2.2.2"
description = "The comprehensive WSGI web application library."
optional = false
python-versions = ">=3.7"
groups = ["main"]
files = []

[metadata]
lock-version = "2.1"
python-versions = ">=3.9"
content-hash = "0000"
"""


@pytest.mark.quick
@pytest.mark.parametrize(
    "manifest",
    [
        pytest.param(
            """\
[tool.poetry.dependencies]
python = "^3.9"
Flask = "^2.2.2"
typing_extensions = "^4.12"
""",
            id="poetry-table",
        ),
        pytest.param(
            """\
[project]
name = "demo"
requires-python = ">=3.9"
dependencies = ["Flask (>=2.2.2,<3.0.0)", "typing_extensions>=4.12"]
""",
            id="pep-621-project-table",
        ),
    ],
)
def test_parse_poetry_transitivity(tmp_path: Path, manifest: str) -> None:
    lockfile_path = tmp_path / "poetry.lock"
    manifest_path = tmp_path / "pyproject.toml"
    lockfile_path.write_text(POETRY_2_LOCKFILE)
    manifest_path.write_text(manifest)

    dependencies, errors = poetry.parse_poetry(lockfile_path, manifest_path)

    assert errors == []
    assert {dep.package: dep.transitivity for dep in dependencies} == {
        "flask": out.DependencyKind(out.Direct()),
        "typing-extensions": out.DependencyKind(out.Direct()),
        "werkzeug": out.DependencyKind(out.Transitive()),
    }


@pytest.mark.quick
def test_dependencies_parser() -> None:
    original = textwrap.dedent(
        """\n\n    [package.dependencies]
    aiosignal = ">=1.1.2"
    async-timeout = {version = ">=4.0,<5.0", markers = "python_version < \"3.11\""}
    attrs = ">=17.3.0"
    frozenlist = ">=1.1.1"
    multidict = ">=4.5,<7.0"
    yarl = ">=1.0,<2.0"
    """
    )
    expected = (
        {
            "children": [
                "aiosignal",
                "async-timeout",
                "attrs",
                "frozenlist",
                "multidict",
                "yarl",
            ]
        },
        "\n",
    )
    assert poetry.dependencies_parser.parse_partial(original) == expected


@pytest.mark.quick
def test_poetry_dep_parser() -> None:
    original = textwrap.dedent(
        """    [[package]]
    name = "factory-boy"
    version = "3.2.1"
    description = "A versatile test fixtures replacement based on thoughtbot's factory_bot for Ruby."
    """
    )
    expected = (
        (
            1,
            {
                "name": poetry.ValueLineWrapper(line_number=2, value="factory-boy"),
                "version": poetry.ValueLineWrapper(line_number=3, value="3.2.1"),
                "description": poetry.ValueLineWrapper(
                    line_number=4,
                    value="A versatile test fixtures replacement based on thoughtbot's factory_bot for Ruby.",
                ),
            },
        ),
        "\n",
    )
    assert poetry.poetry_dep.parse_partial(original) == expected


@pytest.mark.quick
def test_poetry_dep_ptt_parser() -> None:
    original = textwrap.dedent(
        """    [[package]]
    name = "factory-boy"
    version = "3.2.1"
    description = "A versatile test fixtures replacement based on thoughtbot's factory_bot for Ruby."

    [package.dependencies]
    aiosignal = ">=1.1.2"
    async-timeout = {version = ">=4.0,<5.0", markers = "python_version < \"3.11\""}
    attrs = ">=17.3.0"
    frozenlist = ">=1.1.1"
    multidict = ">=4.5,<7.0"
    yarl = ">=1.0,<2.0"
    """
    )
    expected = (
        (
            1,
            {
                "children": [
                    "aiosignal",
                    "async-timeout",
                    "attrs",
                    "frozenlist",
                    "multidict",
                    "yarl",
                ],
                "name": poetry.ValueLineWrapper(line_number=2, value="factory-boy"),
                "version": poetry.ValueLineWrapper(line_number=3, value="3.2.1"),
                "description": poetry.ValueLineWrapper(
                    line_number=4,
                    value="A versatile test fixtures replacement based on thoughtbot's factory_bot for Ruby.",
                ),
            },
        ),
        "\n",
    )
    assert poetry.poetry_dep_ptt_parser.parse_partial(original) == expected


@pytest.mark.quick
def test_poetry_dep_ptt_parser_defaults_no_children() -> None:
    original = textwrap.dedent(
        """    [[package]]
    name = "factory-boy"
    version = "3.2.1"
    description = "A versatile test fixtures replacement based on thoughtbot's factory_bot for Ruby."
    """
    )
    expected = (
        (
            1,
            {
                "children": [],
                "name": poetry.ValueLineWrapper(line_number=2, value="factory-boy"),
                "version": poetry.ValueLineWrapper(line_number=3, value="3.2.1"),
                "description": poetry.ValueLineWrapper(
                    line_number=4,
                    value="A versatile test fixtures replacement based on thoughtbot's factory_bot for Ruby.",
                ),
            },
        ),
        "",
    )
    assert poetry.poetry_dep_ptt_parser.parse_partial(original) == expected


@pytest.mark.quick
def test_poetry_parser_correctly_calculates_ptt() -> None:
    original = textwrap.dedent(
        """    [[package]]
    name = "factory-orphan"
    version = "3.2.1"
    description = "A versatile test fixtures replacement based on thoughtbot's factory_bot for Ruby."

    [[package]]
    name = "factory-boy"
    version = "3.2.1"
    description = "A versatile test fixtures replacement based on thoughtbot's factory_bot for Ruby."

    [package.dependencies]
    aiosignal = ">=1.1.2"
    async-timeout = {version = ">=4.0,<5.0", markers = "python_version < \"3.11\""}
    attrs = ">=17.3.0"
    frozenlist = ">=1.1.1"
    multidict = ">=4.5,<7.0"
    yarl = ">=1.0,<2.0"

    [[package]]
    name = "factory-girl"
    version = "3.2.1"
    description = "A versatile test fixtures replacement based on thoughtbot's factory_bot for Ruby."

    [package.dependencies]
    aiosignal = ">=1.1.2"
    async-timeout = {version = ">=4.0,<5.0", markers = "python_version < \"3.11\""}
    attrs = ">=17.3.0"
    frozenlist = ">=1.1.1"
    multidict = ">=4.5,<7.0"
    yarl = ">=1.0,<2.0
    """
    )
    expected = (
        [
            (
                1,
                {
                    "children": [],
                    "name": poetry.ValueLineWrapper(
                        line_number=2, value="factory-orphan"
                    ),
                    "version": poetry.ValueLineWrapper(line_number=3, value="3.2.1"),
                    "description": poetry.ValueLineWrapper(
                        line_number=4,
                        value="A versatile test fixtures replacement based on thoughtbot's factory_bot for Ruby.",
                    ),
                },
            ),
            (
                6,
                {
                    "children": [
                        "aiosignal",
                        "async-timeout",
                        "attrs",
                        "frozenlist",
                        "multidict",
                        "yarl",
                    ],
                    "name": poetry.ValueLineWrapper(line_number=7, value="factory-boy"),
                    "version": poetry.ValueLineWrapper(line_number=8, value="3.2.1"),
                    "description": poetry.ValueLineWrapper(
                        line_number=9,
                        value="A versatile test fixtures replacement based on thoughtbot's factory_bot for Ruby.",
                    ),
                },
            ),
            (
                19,
                {
                    "children": [
                        "aiosignal",
                        "async-timeout",
                        "attrs",
                        "frozenlist",
                        "multidict",
                        "yarl",
                    ],
                    "name": poetry.ValueLineWrapper(
                        line_number=20, value="factory-girl"
                    ),
                    "version": poetry.ValueLineWrapper(line_number=21, value="3.2.1"),
                    "description": poetry.ValueLineWrapper(
                        line_number=22,
                        value="A versatile test fixtures replacement based on thoughtbot's factory_bot for Ruby.",
                    ),
                },
            ),
        ],
        "",
    )
    assert poetry.poetry.parse_partial(original) == expected
