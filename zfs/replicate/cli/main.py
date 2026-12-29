"""Main function zfs-replicate."""

import itertools

import click

from .. import filesystem, receive, send, snapshot, ssh, task
from ..compress import Compression
from ..context import RunContext
from ..filesystem import FileSystem
from ..filesystem import filesystem as filesystem_t
from ..ssh import Cipher
from . import log, options
from .click import EnumChoice, SSHOption

log.configure()


@click.command()
@log.option
@click.option(
    "--dry-run",
    is_flag=True,
    help="Generate replication tasks but do not execute them.",
)
@click.option(
    "--follow-delete",
    is_flag=True,
    help="Delete snapshots on REMOTE_FS that have been deleted from LOCAL_FS.",
)
@click.option("--recursive", is_flag=True, help="Recursively replicate snapshots.")
@click.option(
    "--port",
    "-p",
    type=click.IntRange(1, 65535),
    metavar="PORT",
    default=22,
    help="Connect to SSH on PORT.",
)
@click.option(
    "--login",
    "-l",
    "--user",
    "-u",
    "user",
    metavar="USER",
    help="Connect to SSH as USER.",
)
@click.option(
    "-i",
    "--identity-file",
    type=click.Path(exists=True, dir_okay=False),
    required=True,
    help="SSH identity file to use.",
)
@click.option(
    "--cipher",
    type=EnumChoice(Cipher),
    default=Cipher.STANDARD,
    help="One of: disabled (no ciphers), fast (only fast ciphers), or standard (default ciphers).",
)
@click.option(
    "--compression",
    type=EnumChoice(Compression),
    default=Compression.LZ4,
    help="One of: off (no compression) or lz4 (fastest).",
)
@click.option(
    "--ssh-option",
    "ssh_options",
    type=SSHOption(),
    multiple=True,
    metavar="Key=value",
    help="Pass an option to ssh as -o Key=value; operator values override built-in SSH defaults. Repeatable.",
)
@options.send_group
@options.receive_group
@click.argument("host", required=True)
@click.argument("remote_fs", type=filesystem_t, required=True, metavar="REMOTE_FS")
@click.argument("local_fs", type=filesystem_t, required=True, metavar="LOCAL_FS")
def main(  # noqa: PLR0913 -- CLI entry point; each argument is a distinct command-line option
    *,
    dry_run: bool,
    follow_delete: bool,
    recursive: bool,
    port: int,
    user: str,
    identity_file: str,
    cipher: Cipher,
    compression: Compression,
    ssh_options: tuple[tuple[str, str], ...],
    send_options: send.Options,
    receive_options: receive.Options,
    host: str,
    remote_fs: FileSystem,
    local_fs: FileSystem,
) -> None:
    """Replicate LOCAL_FS to REMOTE_FS on HOST."""
    ssh_command = ssh.command(cipher, user, identity_file, port, host, overrides=ssh_options)

    log.logger.info("checking filesystem %s", local_fs.name)

    local_snapshots = snapshot.list(local_fs, recursive=recursive)
    # Improvement: exclusions from snapshots to replicate.

    log.logger.info("found %d snapshots on %s", len(local_snapshots), local_fs.name)

    remote_dataset = filesystem.remote_dataset(remote_fs, local_fs)
    filesystem.create(remote_dataset, ssh_command=ssh_command)

    log.logger.info("checking filesystem %s/%s", host, remote_dataset.name)

    remote_snapshots = snapshot.list(remote_dataset, recursive=recursive, ssh_command=ssh_command)

    log.logger.info("found %d snapshots on %s", len(remote_snapshots), remote_dataset.name)

    tasks = task.generate(
        remote_fs,
        _by_filesystem(local_snapshots),
        _by_filesystem(remote_snapshots),
        follow_delete=follow_delete,
    )

    # The plan is the point of --dry-run, so print it to stdout on the user's
    # explicit request. Operational progress is on the logger instead.
    if dry_run:
        click.echo(task.report(tasks))
        return

    task.execute(
        tasks,
        RunContext(
            remote=remote_fs,
            ssh_command=ssh_command,
            compression=compression,
            send_options=send_options,
            receive_options=receive_options,
        ),
    )


def _by_filesystem(snapshots: list[snapshot.Snapshot]) -> dict[FileSystem, list[snapshot.Snapshot]]:
    """Snapshots keyed by filesystem.

    ``zfs list -r`` lists each filesystem's snapshots together, so grouping
    adjacent snapshots gives each filesystem one group.
    """
    return {fs: list(group) for fs, group in itertools.groupby(snapshots, key=lambda s: s.filesystem)}
