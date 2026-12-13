"""ZFS Replication Options."""

import re
from enum import Enum
from typing import Any

import click

# OpenSSH ssh_config(5) keywords are ASCII letters and digits starting with a letter.
_SSH_OPTION_KEY = re.compile(r"[A-Za-z][A-Za-z0-9]*")


class EnumChoice(click.Choice[str]):
    """Choice made from Enum."""

    def __init__(self, enum: type[Enum]) -> None:
        """Construct EnumChoice from Enum."""
        self.__enum = enum

        choices = [x.lower() for x in enum._member_names_]

        super().__init__(sorted(set(choices)))

    def convert(self, value: Any, param: Any, ctx: Any) -> Any:
        """Convert string value to Enum value."""
        if isinstance(value, Enum):
            value = super().convert(value.name.lower(), param, ctx)
        else:
            value = super().convert(value.lower(), param, ctx)

        return next(x for x in self.__enum if x.name.lower() == value.lower())


class SSHOption(click.ParamType[tuple[str, str]]):
    """Parse an SSH ``Key=value`` option into a ``(key, value)`` pair."""

    name = "Key=value"

    def convert(
        self,
        value: str | tuple[str, str],
        param: click.Parameter | None,
        ctx: click.Context | None,
    ) -> tuple[str, str]:
        """Convert one ``Key=value`` token into a validated ``(key, value)`` pair."""
        if isinstance(value, tuple):
            key, option_value = value
        else:
            key, separator, option_value = value.partition("=")
            if not separator:
                self.fail(f"expected Key=value, got {value!r}", param, ctx)

        if _SSH_OPTION_KEY.fullmatch(key) is None:
            self.fail(f"invalid SSH option key {key!r}; expected Key=value", param, ctx)

        if not option_value.strip():
            self.fail(f"empty value for SSH option {key!r}; expected Key=value", param, ctx)

        return (key, option_value)
