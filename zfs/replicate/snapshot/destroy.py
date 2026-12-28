"""ZFS Snapshot destruction."""

from .. import process
from ..command import Command, over_ssh
from .type import Snapshot


def destroy(snapshot: Snapshot, ssh_command: Command) -> None:
    """Destroy a remote snapshot."""
    process.check_output(
        over_ssh(ssh_command, _destroy(snapshot)),
        failure=f"unable to destroy snapshot: '{snapshot}'",
    )


def _destroy(snapshot: Snapshot) -> Command:
    return Command.with_empty_env("zfs", "destroy", str(snapshot))
