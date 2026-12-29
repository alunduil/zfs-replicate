"""ZFS Snapshot listing."""

from dataclasses import replace

from .. import process
from ..command import Command, over_ssh
from ..filesystem import FileSystem, filesystem
from .type import Snapshot


def list_snapshots(
    filesystem: FileSystem,
    recursive: bool,
    ssh_command: Command | None = None,
) -> list[Snapshot]:
    """List ZFS snapshots, each chained to its predecessor in the same filesystem.

    The ``previous`` link is what a later send turns into ``zfs send -i``.
    """
    command = _list(filesystem, recursive)
    if ssh_command is not None:
        command = over_ssh(ssh_command, command)

    output = process.check_output(
        command,
        failure=f"error encountered while listing snapshots of '{filesystem.name}'",
    )

    return _snapshots(output)


def _list(filesystem: FileSystem, recursive: bool) -> Command:
    """ZFS List Snapshot command."""
    options = ["-H", "-t", "snapshot", "-p", "-o", "name,creation", "-r"]

    if not recursive:
        options.extend(["-d", "1"])

    return Command.with_empty_env("zfs", "list", *options, filesystem.name)


def _snapshots(zfs_list_output: bytes) -> list[Snapshot]:
    snapshots = [_snapshot(x) for x in zfs_list_output.split(b"\n") if x != b""]
    predecessors: list[Snapshot | None] = [None, *snapshots]

    # predecessors is one longer, because the last snapshot precedes nothing.
    return [_add_previous(s, p) for s, p in zip(snapshots, predecessors, strict=False)]


def _snapshot(zfs_list_line: bytes) -> Snapshot:
    full_name, timestamp = zfs_list_line.split(b"\t")
    filesystem_name, name = full_name.split(b"@")

    return Snapshot(
        filesystem=filesystem(name=filesystem_name.decode("utf-8")),
        previous=None,
        name=name.decode("utf-8"),
        timestamp=int(timestamp),
    )


def _add_previous(snapshot: Snapshot, previous: Snapshot | None) -> Snapshot:
    if previous is not None and snapshot.filesystem != previous.filesystem:
        previous = None

    return replace(snapshot, previous=previous)
