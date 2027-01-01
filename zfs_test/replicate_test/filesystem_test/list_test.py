"""zfs.replicate.filesystem.list tests."""

import string
from collections.abc import Callable

import pytest
from hypothesis import example, given
from hypothesis.strategies import booleans, builds, lists, text

import zfs.replicate.filesystem.list as sut
from zfs.replicate.command import Command
from zfs.replicate.error import ZFSReplicateError
from zfs.replicate.filesystem.type import FileSystem, filesystem

# zfs list -H separates fields with a tab and records with a newline, so every
# other printable character round-trips, spaces in dataset names included.
_ROUND_TRIP_SAFE = [character for character in string.printable if character not in string.whitespace]


def _non_empty_name(suffix: str) -> str:
    return f"a{suffix}"


FILESYSTEMS = builds(
    filesystem,
    name=text(_ROUND_TRIP_SAFE).map(_non_empty_name),
    readonly=booleans(),
)


class TestListFilesystems:
    """Every dataset parses back, and a failed list raises with the remote's reason."""

    @given(lists(FILESYSTEMS))
    @example([filesystem("pool/my dataset", readonly=True)])
    def test_filesystems(self, filesystems: list[FileSystem]) -> None:
        """Tab-delimited zfs list output parses back; dataset names may hold spaces, see #1138."""
        output = b"\n".join(
            f"{filesystem.name}\t{'on' if filesystem.readonly else 'off'}".encode() for filesystem in filesystems
        )

        assert sut._filesystems(output) == filesystems  # noqa: SLF001 -- the parser is under test

    def test_reports_stderr_without_line_endings(
        self,
        fails_with: Callable[[bytes], None],
        ssh_command: Command,
    ) -> None:
        """A failed list names the filesystem it could not read and the remote's reason."""
        fails_with(b"cannot open 'pool/data': dataset does not exist\r\n")

        with pytest.raises(ZFSReplicateError) as raised:
            sut.list_filesystems(filesystem("pool/data"), ssh_command)

        assert "pool/data" in raised.value.message
        assert "dataset does not exist" in raised.value.message
        assert "\\r" not in raised.value.message
        assert "\\n" not in raised.value.message
