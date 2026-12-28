"""Task Execution."""

from ..context import RunContext
from .type import Task


def execute(tasks: list[Task], context: RunContext) -> None:
    """Execute all tasks."""
    for task in _deepest_first(tasks):
        task.run(context)


def _deepest_first(tasks: list[Task]) -> list[Task]:
    """Tasks reordered so deeper filesystems run first.

    zfs destroy is recursive, so taking a parent first would remove children
    whose own tasks are still queued.  The sort is stable, so each filesystem's
    tasks keep the order generate() produced them in.
    """
    return sorted(tasks, key=lambda task: task.filesystem.depth, reverse=True)
