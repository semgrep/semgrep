#
# Copyright (c) 2021-2024 Semgrep Inc.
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
import pytest

from semgrep.bytesize import parse_size


TESTS = [
    # test format
    ("42", 42),
    ("1.4", 1),
    ("7.9e6", 7900000),
    ("  99  ", 99),
    ("456.7  MB", 456700000),
    ("456.7MB", 456700000),
    # test decimal units
    ("1234b", 1234),
    ("1512 KB", 1512000),
    ("6 mb", 6000000),
    ("7 GB", 7 * 1000 * 1000 * 1000),
    ("8 TB", 8 * 1000 * 1000 * 1000 * 1000),
    # test binary units
    ("1512 KiB", 1512 * 1024),
    ("7 GiB", 7 * 1024 * 1024 * 1024),
    ("8 TiB", 8 * 1024 * 1024 * 1024 * 1024),
]


@pytest.mark.quick
def test_parse_size() -> None:
    for input, expected_output in TESTS:
        assert parse_size(input) == expected_output


@pytest.mark.quick
@pytest.mark.parametrize(
    "input", ["inf", "inf MB", "-inf", "nan", "1e999", "1e308 TB", "-5", "-5 MB"]
)
def test_parse_size_rejects_non_finite_and_negative(input: str) -> None:
    with pytest.raises(ValueError):
        parse_size(input)
