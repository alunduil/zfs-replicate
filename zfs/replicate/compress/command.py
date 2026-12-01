"""ZFS Replication Compression Command Mapping."""

import os
from dataclasses import dataclass
from typing import assert_never

from ..command import Command
from .type import Compression

# Environment variable naming the local ``lz4`` program. It is read before the
# ``/usr/bin/env -`` prefix empties the environment, so a packager can point the
# local compress stage at an ``lz4`` outside env's default search path (a Nix
# store path, for example). Unset or empty means ``lz4``. The remote decompress
# stage keeps running the remote host's ``lz4``.
LZ4_PROGRAM_ENV = "ZFS_REPLICATE_LZ4"


@dataclass(frozen=True)
class Commands:
    """The two halves of a compression stage, one per side of the ssh boundary.

    ``compress`` runs locally on the sending side; ``decompress`` runs remotely,
    ahead of ``zfs receive``. Compression is on or off, never one-sided, so a
    stage always carries both.
    """

    compress: Command
    decompress: Command


def command(compression: Compression) -> Commands | None:
    """Map a compression to its local compress and remote decompress commands.

    ``OFF`` yields ``None`` -- no compression stage. The local ``lz4`` program
    comes from :data:`LZ4_PROGRAM_ENV` when it is set.
    """
    match compression:
        case Compression.LZ4:
            return Commands(
                compress=Command.with_empty_env(os.environ.get(LZ4_PROGRAM_ENV) or "lz4"),
                decompress=Command.with_empty_env("lz4", "-d"),
            )
        case Compression.OFF:
            return None
        case _:
            assert_never(compression)
