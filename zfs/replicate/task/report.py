"""Task Reporting Functions."""

import itertools
from collections.abc import Callable
from dataclasses import dataclass
from enum import StrEnum, auto
from typing import Any, Generic, TypeVar, assert_never

from ..filesystem import FileSystem
from ..snapshot import Snapshot
from .type import (
    CreateFilesystem,
    DestroyFilesystem,
    DestroySnapshot,
    SendSnapshot,
    Task,
)

Key = TypeVar("Key")


class Action(StrEnum):
    """What a task does, coarse enough to group the two destroys together.

    The plan prints each member as its value, so the values are the plain
    words a reader sees: ``create``, ``destroy`` and ``send``.
    """

    CREATE = auto()
    DESTROY = auto()
    SEND = auto()


def _action(task: Task) -> Action:
    match task:
        case CreateFilesystem():
            return Action.CREATE
        case SendSnapshot():
            return Action.SEND
        case DestroyFilesystem() | DestroySnapshot():
            return Action.DESTROY
        case _:
            assert_never(task)


def _snapshot(task: Task) -> Snapshot | None:
    match task:
        case SendSnapshot() | DestroySnapshot():
            return task.snapshot
        case _:
            return None


@dataclass(frozen=True)
class _Level(Generic[Key]):
    """One grouping level of the report.

    ``limit`` is how many buckets this level spells out before falling back
    to counts.  ``after`` is the level those counts descend into.
    """

    name: str
    limit: int
    key: Callable[[Task], Key]
    after: "_Level[Any] | None" = None

    def runs(self, tasks: list[Task]) -> list[tuple[Key, list[Task]]]:
        """Split ``tasks`` into runs of adjacent tasks with the same key, each paired with that key."""
        return [(key, list(run)) for key, run in itertools.groupby(tasks, key=self.key)]


_SNAPSHOTS = _Level(name="snapshot", limit=13, key=_snapshot)
_ACTIONS = _Level(name="action", limit=4, key=_action, after=_SNAPSHOTS)
_FILESYSTEMS = _Level(name="filesystem", limit=6, key=lambda task: task.filesystem, after=_ACTIONS)


def report(tasks: list[Task]) -> str:
    """Pretty printed report on given Tasks."""
    filesystems = _FILESYSTEMS.runs(tasks)

    if len(filesystems) > _FILESYSTEMS.limit:
        return _counts(_FILESYSTEMS, tasks)

    return _report_filesystem(filesystems)


def _report_filesystem(filesystems: list[tuple[FileSystem, list[Task]]]) -> str:
    output = ""

    for filesystem, tasks in filesystems:
        output += f"\nfilesystem: {filesystem.name}\n"

        actions = _ACTIONS.runs(tasks)

        if len(actions) > _ACTIONS.limit:
            output += _counts(_ACTIONS, tasks, indentation="    ")
        else:
            output += _report_action(actions)

    return output


def _report_action(actions: list[tuple[Action, list[Task]]]) -> str:
    output = ""

    for action, tasks in actions:
        output += f" - action: {action}\n"

        snapshots = [snapshot for snapshot, _ in _SNAPSHOTS.runs(tasks) if snapshot is not None]

        if len(snapshots) > _SNAPSHOTS.limit:
            output += _counts(_SNAPSHOTS, tasks, indentation="    - ")
        else:
            output += _report_snapshot(snapshots)

    return output


def _report_snapshot(snapshots: list[Snapshot]) -> str:
    return "".join(f"    - snapshot: {snapshot}\n" for snapshot in snapshots)


def _counts(level: _Level[Any], tasks: list[Task], indentation: str = "") -> str:
    keys = {level.key(task) for task in tasks}

    output = f"{indentation}{level.name}:{len(keys)}\n"

    if level.after is not None:
        output += _counts(level.after, tasks, indentation=indentation)

    return output
