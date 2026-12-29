"""zfs.replicate.task.type tests."""

from pytest_mock import MockerFixture

import zfs.replicate.task.type as sut
from zfs.replicate import filesystem, snapshot
from zfs.replicate.snapshot.type import Snapshot
from zfs_test.replicate_test.task_test.context import CONTEXT

_FILESYSTEM = filesystem.filesystem("tank/data")
_PREVIOUS = Snapshot(filesystem=_FILESYSTEM, name="snap0", previous=None, timestamp=0)


class TestCreateFilesystem:
    """The task reaches the remote through filesystem.create."""

    def test_run_creates_its_own_filesystem(self, mocker: MockerFixture) -> None:
        """run() passes the task's filesystem and the context's ssh command."""
        create = mocker.patch.object(filesystem, "create")

        sut.CreateFilesystem(filesystem=_FILESYSTEM).run(CONTEXT)

        create.assert_called_once_with(_FILESYSTEM, ssh_command=CONTEXT.ssh_command)


class TestDestroyFilesystem:
    """The task reaches the remote through filesystem.destroy."""

    def test_run_destroys_its_own_filesystem(self, mocker: MockerFixture) -> None:
        """run() passes the task's filesystem and the context's ssh command."""
        destroy = mocker.patch.object(filesystem, "destroy")

        sut.DestroyFilesystem(filesystem=_FILESYSTEM).run(CONTEXT)

        destroy.assert_called_once_with(_FILESYSTEM, ssh_command=CONTEXT.ssh_command)


class TestDestroySnapshot:
    """The task destroys the snapshot, leaving the filesystem alone."""

    def test_run_destroys_the_snapshot_not_the_filesystem(self, mocker: MockerFixture) -> None:
        """run() calls snapshot.destroy and never filesystem.destroy."""
        destroy_snapshot = mocker.patch.object(snapshot, "destroy")
        destroy_filesystem = mocker.patch.object(filesystem, "destroy")

        sut.DestroySnapshot(filesystem=_FILESYSTEM, snapshot=_PREVIOUS).run(CONTEXT)

        destroy_snapshot.assert_called_once_with(_PREVIOUS, ssh_command=CONTEXT.ssh_command)
        destroy_filesystem.assert_not_called()


class TestSendSnapshot:
    """The task reaches the remote through snapshot.send."""

    def test_run_sends_its_own_snapshot(self, mocker: MockerFixture) -> None:
        """run() passes the task's snapshot and the whole context."""
        send_snapshot = mocker.patch.object(snapshot, "send")
        current = Snapshot(filesystem=_FILESYSTEM, name="snap1", previous=_PREVIOUS, timestamp=1)

        sut.SendSnapshot(filesystem=_FILESYSTEM, snapshot=current).run(CONTEXT)

        send_snapshot.assert_called_once_with(current, CONTEXT)
