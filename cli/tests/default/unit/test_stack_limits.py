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
import pytest

from semgrep import core_runner

pytestmark = pytest.mark.skipif(
    core_runner.IS_WINDOWS, reason="stack limits are not set on Windows"
)

MiB = 1024 * 1024

# How resource.RLIM_INFINITY reads before and from Python 3.15 on.
UNLIMITED = pytest.mark.parametrize(
    "unlimited", [-1, 2**64 - 1], ids=["python<=3.14", "python>=3.15"]
)


def run_preexec(monkeypatch, soft, hard, unlimited, refuse=None):
    """
    Run setrlimits_preexec_fn against fake stack limits and return the
    (soft, hard) pairs it tried to set, in order. Like the kernel, a soft
    limit above a finite hard limit is refused, as is any soft limit for
    which refuse(soft) is true.
    """
    tried = []

    def setrlimit(_resource, limits):
        tried.append(limits)
        new_soft, new_hard = limits
        if new_hard != unlimited and (new_soft == unlimited or new_soft > new_hard):
            raise ValueError("current limit exceeds maximum limit")
        if refuse is not None and refuse(new_soft):
            raise ValueError("refused")

    resource = core_runner.resource
    monkeypatch.setattr(resource, "RLIM_INFINITY", unlimited)
    monkeypatch.setattr(resource, "getrlimit", lambda _resource: (soft, hard))
    monkeypatch.setattr(resource, "setrlimit", setrlimit)
    core_runner.setrlimits_preexec_fn()
    return tried


@pytest.mark.quick
@UNLIMITED
def test_unlimited_hard_limit_gets_1gb(monkeypatch, unlimited):
    tried = run_preexec(monkeypatch, 8 * MiB, unlimited, unlimited)
    assert tried == [(1000000000, unlimited)]


@pytest.mark.quick
@UNLIMITED
def test_finite_hard_limit_tries_a_third_of_it_first(monkeypatch, unlimited):
    hard = 30000 * MiB
    tried = run_preexec(monkeypatch, 8 * MiB, hard, unlimited)
    assert tried == [(int(hard / 3), hard)]


@pytest.mark.quick
@UNLIMITED
def test_small_hard_limit_keeps_the_current_soft_limit(monkeypatch, unlimited):
    tried = run_preexec(monkeypatch, 8 * MiB, 8 * MiB, unlimited)
    assert tried[-1] == (8 * MiB, 8 * MiB)


@pytest.mark.quick
@UNLIMITED
def test_unlimited_soft_limit_gets_1gb(monkeypatch, unlimited):
    tried = run_preexec(monkeypatch, unlimited, unlimited, unlimited)
    assert tried == [(1000000000, unlimited)]


@pytest.mark.quick
@UNLIMITED
def test_unlimited_soft_limit_is_the_last_resort(monkeypatch, unlimited):
    tried = run_preexec(
        monkeypatch,
        unlimited,
        unlimited,
        unlimited,
        refuse=lambda soft: soft != unlimited,
    )
    assert [soft for soft, _ in tried] == [
        1000000000,
        512000000,
        51200000,
        5120000,
        unlimited,
    ]
