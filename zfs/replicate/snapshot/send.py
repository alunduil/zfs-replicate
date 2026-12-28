"""ZFS Snapshot Send."""

from dataclasses import dataclass

from .. import compress, filesystem, process
from ..command import Command, over_ssh
from ..context import RunContext
from ..error import ZFSReplicateError
from ..receive.command import command as receive_command
from ..send import Options as SendOptions
from .type import Snapshot

_MOUNTPOINT_FAILURE = b"failed to create mountpoint"


@dataclass(frozen=True)
class Pipeline:
    """The stages of ``send [ | compress ] | ssh "[decompress | ] receive"``.

    ``receive`` covers the whole remote side, ssh included; ``compress`` is
    ``None`` when compression is off.
    """

    send: Command
    compress: Command | None
    receive: Command

    @property
    def stages(self) -> list[Command]:
        """The commands to run, in pipeline order."""
        return [stage for stage in (self.send, self.compress, self.receive) if stage is not None]


def send(snapshot: Snapshot, context: RunContext) -> None:
    """Send ``snapshot``, incremental from its predecessor when it has one."""
    proc = process.pipeline(*_pipeline(snapshot, context).stages)

    _, error = proc.communicate()

    _raise_for_failure(snapshot, proc.returncode, error)


def _pipeline(snapshot: Snapshot, context: RunContext) -> Pipeline:
    """Assemble the pipeline that replicates ``snapshot``, spawning nothing."""
    send_command = _send(snapshot, context.send_options)
    destination = filesystem.remote_dataset(context.remote, snapshot.filesystem)
    receive = receive_command(destination, context.receive_options)

    commands = compress.command(context.compression)

    if commands is None:
        return Pipeline(send=send_command, compress=None, receive=over_ssh(context.ssh_command, receive))

    return Pipeline(
        send=send_command,
        compress=commands.compress,
        receive=over_ssh(context.ssh_command, commands.decompress, receive),
    )


def _raise_for_failure(snapshot: Snapshot, returncode: int, error: bytes) -> None:
    """Raise unless the pipeline succeeded or failed only to create the mountpoint."""
    if not returncode or _MOUNTPOINT_FAILURE in error:
        return

    msg = f"failed to create snapshot: '{snapshot}': {error!r}"
    raise ZFSReplicateError(msg)


def _send(snapshot: Snapshot, options: SendOptions) -> Command:
    flags = options.to_flags()

    if snapshot.previous is not None:
        flags.extend(["-i", str(snapshot.previous)])

    return Command.with_empty_env("zfs", "send", *flags, str(snapshot))
