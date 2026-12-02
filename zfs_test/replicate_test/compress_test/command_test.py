"""Test compress command generation."""

import pytest

from zfs.replicate.compress.command import command
from zfs.replicate.compress.type import Compression, Options


class TestCommand:
    """Every compression maps to a command, and the local lz4 is configurable."""

    @pytest.mark.parametrize("compression", list(Compression))
    def test_total(self, compression: Compression) -> None:
        """Ensure command is a total function."""
        command(Options(compression=compression))

    def test_lz4_default(self) -> None:
        """The default options run plain ``lz4`` on both sides."""
        commands = command(Options())

        assert commands is not None
        assert commands.compress.argv == ["/usr/bin/env", "-", "lz4"]
        assert commands.decompress.argv == ["/usr/bin/env", "-", "lz4", "-d"]

    def test_lz4_program(self) -> None:
        """A named program replaces ``lz4`` in the local stage only."""
        commands = command(Options(lz4="/nix/store/abc-lz4-1.10.0/bin/lz4"))

        assert commands is not None
        assert commands.compress.argv == ["/usr/bin/env", "-", "/nix/store/abc-lz4-1.10.0/bin/lz4"]
        assert commands.decompress.argv == ["/usr/bin/env", "-", "lz4", "-d"]
