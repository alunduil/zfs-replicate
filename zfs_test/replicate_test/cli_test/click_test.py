"""zfs.replicate.cli.click tests."""

import click
import pytest
from hypothesis import example, given
from hypothesis.strategies import from_regex, text

import zfs.replicate.cli.click as sut

VALID_KEYS = from_regex(r"[A-Za-z][A-Za-z0-9]*", fullmatch=True)
VALID_VALUES = text(min_size=1).filter(lambda value: bool(value.strip()))


class TestSSHOption:
    """Valid ``Key=value`` tokens split on the first ``=`` and invalid ones raise ``BadParameter``."""

    @given(VALID_KEYS, VALID_VALUES)
    @example("ConnectTimeout", "30")
    @example("SetEnv", "FOO=bar=baz")
    @example("SetEnv", "FOO=")
    @example("ProxyCommand", "ssh -W %h:%p bastion -o StrictHostKeyChecking=no")
    def test_converts_valid_token_to_pair(self, key: str, value: str) -> None:
        """Any valid key and non-blank value round-trip through ``Key=value``."""
        assert sut.SSHOption().convert(f"{key}={value}", None, None) == (key, value)

    def test_accepts_already_converted_pair(self) -> None:
        """Pass an already-parsed valid ``(key, value)`` pair through unchanged."""
        assert sut.SSHOption().convert(("SetEnv", "FOO=bar"), None, None) == ("SetEnv", "FOO=bar")

    @pytest.mark.parametrize(
        "raw",
        [
            "ConnectTimeout",
            "",
            "=30",
            "   =30",
            "Connect Timeout=30",
            " ConnectTimeout=30",
            "ConnectTimeout =30",
            "-o=yes",
            "123=30",
            "ConnectTimeout=",
            "ConnectTimeout=   ",
            "=",
            ("Bad Key", "30"),
            ("ConnectTimeout", ""),
            ("ConnectTimeout", "   "),
        ],
    )
    def test_rejects_invalid_values(self, raw: str | tuple[str, str]) -> None:
        """Malformed tokens and invalid pairs fail with ``click.BadParameter``."""
        with pytest.raises(click.BadParameter, match="Key=value"):
            sut.SSHOption().convert(raw, None, None)
