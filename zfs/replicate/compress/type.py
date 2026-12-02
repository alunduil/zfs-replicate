"""ZFS Replication Stream Compression."""

from dataclasses import dataclass
from enum import Enum, auto


class Compression(Enum):
    """Stream Compression Choices."""

    LZ4 = auto()
    OFF = auto()


@dataclass(frozen=True)
class Options:
    """Operator-tunable compression stage settings.

    The CLI's compression group builds this and ``compress.command`` reads it
    to assemble the stage; construct one directly only in tests.

    - ``compression``: which compression the stage uses, if any.
    - ``lz4``: the local ``lz4`` program. ``/usr/bin/env -`` empties the
      environment, ``PATH`` included, so a packager names an ``lz4`` outside
      env's default search path (a Nix store path, for example) here. The
      remote decompress stage always runs the remote host's ``lz4``.
    """

    compression: Compression = Compression.LZ4
    lz4: str = "lz4"
