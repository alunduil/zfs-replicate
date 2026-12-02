"""Command-line option groups."""

import functools
from collections.abc import Callable

import click

from .. import compress, receive, send
from ..compress import Compression
from .click import EnumChoice


# Click applies both flag groups while ``zfs.replicate.cli.main`` imports this
# module, before mutmut can switch a mutant in, so every mutant here survives
# whatever the tests assert. ``_parse_properties`` below stays mutated.
def send_group(command: Callable[..., None]) -> Callable[..., None]:  # pragma: no mutate block
    """Add the ``--send-*`` flag group to a Click command.

    The decorated command must take a single ``send_options: send.Options``
    parameter and must not declare the ``--send-*`` flags itself -- this owns
    them and collapses them into that argument. Reach for this instead of
    listing the flags inline, so they stay grouped and the ``--send-`` prefix
    mirrors ``--receive-`` and keeps them from clashing with the global and
    transport options.
    """
    command = click.option(
        "--send-props",
        "send_props",
        is_flag=True,
        help="Pass -p to zfs send so the stream carries data set properties such as compression and recordsize.",
    )(command)
    command = click.option(
        "--send-compressed",
        "send_compressed",
        is_flag=True,
        help=(
            "Pass -c to zfs send so already-compressed blocks replicate without being decompressed and recompressed."
        ),
    )(command)
    command = click.option(
        "--send-embed",
        "send_embed",
        is_flag=True,
        help=(
            "Pass -e to zfs send so embedded-data blocks (embedded_data"
            " feature) replicate without being re-read from disk."
        ),
    )(command)
    command = click.option(
        "--send-large-block",
        "send_large_block",
        is_flag=True,
        help=(
            "Pass -L to zfs send so blocks larger than 128 KiB replicate"
            " whole (requires the large_blocks feature on the destination)."
        ),
    )(command)
    command = click.option(
        "--send-raw/--send-no-raw",
        "send_raw",
        default=True,
        help=(
            "Pass -w (--raw) to zfs send so encrypted data sets replicate"
            " without decryption (default). Use --send-no-raw to send"
            " decrypted data, for example when the destination cannot"
            " preserve encryption."
        ),
    )(command)

    # Forwards every command parameter plus the five send flags, so the
    # argument count is inherent to collapsing them into one kwarg.
    @functools.wraps(command)
    def wrapper(
        *args: object,
        send_large_block: bool,
        send_raw: bool,
        send_embed: bool,
        send_compressed: bool,
        send_props: bool,
        **kwargs: object,
    ) -> None:
        return command(
            *args,
            send_options=send.Options(
                large_block=send_large_block,
                raw=send_raw,
                embed=send_embed,
                compressed=send_compressed,
                props=send_props,
            ),
            **kwargs,
        )

    return wrapper


# Excluded from mutation for the reason above ``send_group``.
def compress_group(command: Callable[..., None]) -> Callable[..., None]:  # pragma: no mutate block
    """Add the compression options to a Click command.

    The decorated command must take a single ``compress_options:
    compress.Options`` parameter and must not declare ``--compression`` or
    ``--lz4`` itself -- this owns them and collapses them into that argument.
    ``--lz4`` also reads ``ZFS_REPLICATE_LZ4``, so a packager's wrapper can
    name the local ``lz4`` without an operator-facing flag.
    """
    command = click.option(
        "--lz4",
        "lz4",
        envvar="ZFS_REPLICATE_LZ4",
        show_envvar=True,
        default="lz4",
        show_default=True,
        metavar="PROGRAM",
        help=(
            "Run PROGRAM as the local lz4. Set a full path for an lz4 outside"
            " the default search path, which /usr/bin/env - leaves bare. The"
            " remote host always runs its own lz4."
        ),
    )(command)
    command = click.option(
        "--compression",
        type=EnumChoice(Compression),
        default=Compression.LZ4,
        help="One of: off (no compression) or lz4 (fastest).",
    )(command)

    @functools.wraps(command)
    def wrapper(*args: object, compression: Compression, lz4: str, **kwargs: object) -> None:
        return command(*args, compress_options=compress.Options(compression=compression, lz4=lz4), **kwargs)

    return wrapper


# Excluded from mutation for the reason above ``send_group``.
def receive_group(command: Callable[..., None]) -> Callable[..., None]:  # pragma: no mutate block
    """Add the ``--receive-*`` flag group to a Click command.

    The decorated command must take a single ``receive_options:
    receive.Options`` parameter and must not declare the ``--receive-*``
    flags itself -- this owns them and collapses them into that argument.
    Reach for this instead of listing the flags inline, so they stay
    grouped and the ``--receive-`` prefix keeps them from clashing with the
    global and transport options.
    """
    command = click.option(
        "--receive-set",
        "receive_set",
        multiple=True,
        metavar="KEY=VALUE",
        help=(
            "Set a property on the received data set (maps to -o KEY=VALUE on"
            " zfs receive). Repeatable, for example --receive-set readonly=on"
            " --receive-set canmount=noauto."
        ),
    )(command)
    command = click.option(
        "--receive-resume-token-capable",
        "receive_resume",
        is_flag=True,
        help="Pass -s to zfs receive so an interrupted transfer saves a resume token on the destination.",
    )(command)
    command = click.option(
        "--receive-mount/--receive-no-mount",
        "receive_mount",
        default=True,
        help="Mount received data sets (default). Use --receive-no-mount to pass -u so they are left unmounted.",
    )(command)
    command = click.option(
        "--receive-force/--receive-no-force",
        "receive_force",
        default=True,
        help=(
            "Pass -F to zfs receive so the destination rolls back to match the"
            " stream (default). Use --receive-no-force to fail instead of"
            " discarding divergent destination snapshots."
        ),
    )(command)

    # Forwards every command parameter plus the four receive flags, so the
    # argument count is inherent to collapsing them into one kwarg.
    @functools.wraps(command)
    def wrapper(
        *args: object,
        receive_force: bool,
        receive_mount: bool,
        receive_resume: bool,
        receive_set: tuple[str, ...],
        **kwargs: object,
    ) -> None:
        return command(
            *args,
            receive_options=receive.Options(
                force=receive_force,
                no_mount=not receive_mount,
                resume=receive_resume,
                properties=_parse_properties(receive_set),
            ),
            **kwargs,
        )

    return wrapper


def _parse_properties(properties: tuple[str, ...]) -> dict[str, str]:
    parsed: dict[str, str] = {}

    for item in properties:
        key, separator, value = item.partition("=")
        if not separator or not key:
            msg = f"expected KEY=VALUE, got {item!r}"
            raise click.BadParameter(msg, param_hint="--receive-set")
        parsed[key] = value

    return parsed
