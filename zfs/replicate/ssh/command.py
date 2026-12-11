"""SSH Command Generator."""

from ..command import Command
from .cipher import Cipher


def command(  # noqa: PLR0913 -- each argument maps to a distinct ssh setting
    cipher: Cipher,
    user: str,
    key_file: str,
    port: int,
    host: str,
    *,
    overrides: tuple[str, ...] = (),
) -> Command:
    """Generate ssh commandline invocation.

    Each entry in ``overrides`` becomes an ``-o`` option placed before the
    built-in defaults.  OpenSSH keeps the first value it sees for a setting,
    so an override wins and omitted settings retain their defaults.
    """
    options: list[str] = []

    for override in overrides:
        options.extend(["-o", override])

    if cipher == Cipher.FAST:
        options.extend(
            [
                "-c",
                "arcfour256,arcfour128,blowfish-cbc,aes128-ctr,aes192-ctr,aes256-ctr",
            ]
        )
    elif cipher == Cipher.DISABLED:
        options.extend(["-o", "noneenabled=yes", "-o", "noneswitch=yes"])

    options.extend(
        [
            "-i",
            key_file,
            "-o",
            "BatchMode=yes",
            "-o",
            "StrictHostKeyChecking=yes",
            "-o",
            "ConnectTimeout=7",
        ]
    )

    if user:
        options.extend(["-l", user])

    options.extend(["-p", str(port), host])

    return Command.with_empty_env("ssh", *options)
