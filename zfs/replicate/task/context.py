"""Task Run Context."""

from dataclasses import dataclass

from .. import compress, receive, send
from ..command import Command
from ..filesystem import FileSystem


@dataclass(frozen=True)
class RunContext:
    """Configuration for one replication, shared by every task."""

    remote: FileSystem
    ssh_command: Command
    compress_options: compress.Options
    send_options: send.Options
    receive_options: receive.Options
