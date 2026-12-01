"""Test compress command generation."""

import pytest

from zfs.replicate.compress.command import LZ4_PROGRAM_ENV, command
from zfs.replicate.compress.type import Compression


class TestCommand:
    """Every compression maps to a command, and packagers can name the local lz4."""

    @pytest.mark.parametrize("compression", list(Compression))
    def test_total(self, compression: Compression) -> None:
        """Ensure command is a total function."""
        command(compression)

    @pytest.mark.parametrize("value", [None, ""])
    def test_lz4_default(self, monkeypatch: pytest.MonkeyPatch, value: str | None) -> None:
        """Unset or empty keeps the plain ``lz4`` lookup on both sides."""
        if value is None:
            monkeypatch.delenv(LZ4_PROGRAM_ENV, raising=False)
        else:
            monkeypatch.setenv(LZ4_PROGRAM_ENV, value)

        commands = command(Compression.LZ4)

        assert commands is not None
        assert commands.compress.argv == ["/usr/bin/env", "-", "lz4"]
        assert commands.decompress.argv == ["/usr/bin/env", "-", "lz4", "-d"]

    def test_lz4_program(self, monkeypatch: pytest.MonkeyPatch) -> None:
        """A set program replaces ``lz4`` in the local stage only."""
        monkeypatch.setenv(LZ4_PROGRAM_ENV, "/nix/store/abc-lz4-1.10.0/bin/lz4")

        commands = command(Compression.LZ4)

        assert commands is not None
        assert commands.compress.argv == ["/usr/bin/env", "-", "/nix/store/abc-lz4-1.10.0/bin/lz4"]
        assert commands.decompress.argv == ["/usr/bin/env", "-", "lz4", "-d"]
