"""zfs.replicate.snapshot.send tests."""

from collections.abc import Callable

import pytest
from pytest_mock import MockerFixture

from zfs.replicate import process
from zfs.replicate.command import Command
from zfs.replicate.compress.type import Compression
from zfs.replicate.compress.type import Options as CompressOptions
from zfs.replicate.error import ZFSReplicateError
from zfs.replicate.filesystem.type import FileSystem, filesystem
from zfs.replicate.receive.type import Options as ReceiveOptions
from zfs.replicate.send.type import Options
from zfs.replicate.snapshot.send import Pipeline, _pipeline, _send, send
from zfs.replicate.snapshot.type import Snapshot

RECEIVE_DEFAULTS = ReceiveOptions()


def _snapshot(name: str = "pool/data", snapshot: str = "snap") -> Snapshot:
    return Snapshot(
        filesystem=filesystem(name),
        name=snapshot,
        previous=None,
        timestamp=0,
    )


class _FakeStream:
    """Stand-in for a piped stdout, recording whether the parent closed it."""

    def __init__(self) -> None:
        self.closed = False

    def close(self) -> None:
        """Close the stream, as the real ``IO[bytes]`` would."""
        self.closed = True


class _FakeProcess:
    """Stand-in for the processes the replication pipeline spawns."""

    def __init__(self, command: Command, returncode: int, error: bytes) -> None:
        self.command = command
        self.returncode = returncode
        self.stdout = _FakeStream()
        self._error = error

    def communicate(self) -> tuple[bytes, bytes]:
        """Return the captured streams the real ``Popen`` would."""
        return (b"", self._error)


class TestSend:
    """``send`` assembles the replication stages, then runs them.

    ``_pipeline`` and ``_send`` render those stages without running them, so
    the tests below reach for them directly.
    """

    @pytest.fixture
    def remote(self) -> FileSystem:
        """Name the remote filesystem replication sends to."""
        return filesystem("backup")

    @pytest.fixture
    def snapshot(self) -> Snapshot:
        """Name the snapshot replication sends."""
        return _snapshot()

    @pytest.fixture
    def assemble(
        self,
        remote: FileSystem,
        snapshot: Snapshot,
        ssh_command: Command,
    ) -> Callable[..., Pipeline]:
        """Assemble a replication pipeline, varying one input at a time."""

        def _assemble(
            *,
            compression: Compression = Compression.OFF,
            receive_options: ReceiveOptions = RECEIVE_DEFAULTS,
            previous: Snapshot | None = None,
        ) -> Pipeline:
            return _pipeline(
                remote,
                snapshot,
                ssh_command=ssh_command,
                compress_options=CompressOptions(compression=compression),
                send_options=Options(),
                receive_options=receive_options,
                previous=previous,
            )

        return _assemble

    @pytest.fixture
    def replicate(
        self,
        remote: FileSystem,
        snapshot: Snapshot,
        ssh_command: Command,
    ) -> Callable[..., None]:
        """Run a replication, varying one input at a time."""

        def _replicate(compression: Compression = Compression.OFF) -> None:
            send(
                remote,
                snapshot,
                ssh_command=ssh_command,
                compress_options=CompressOptions(compression=compression),
                send_options=Options(),
                receive_options=RECEIVE_DEFAULTS,
            )

        return _replicate

    @pytest.fixture
    def capture_spawns(self, mocker: MockerFixture) -> Callable[..., list[_FakeProcess]]:
        """Replace the process boundary and collect the processes it hands back."""

        def _capture_spawns(returncode: int = 0, error: bytes = b"") -> list[_FakeProcess]:
            spawned: list[_FakeProcess] = []

            def fake_open(command: Command, **_kwargs: object) -> _FakeProcess:
                spawned.append(_FakeProcess(command, returncode, error))

                return spawned[-1]

            mocker.patch.object(process, "open", fake_open)

            return spawned

        return _capture_spawns

    def test_send_renders_enabled_flags(self, snapshot: Snapshot) -> None:
        """_send embeds the -X flag for each enabled send option."""
        command = _send(snapshot, options=Options(large_block=True, props=True))

        assert "-L" in command.args
        assert "-p" in command.args

    def test_send_omits_disabled_flags(self, snapshot: Snapshot) -> None:
        """_send leaves out the -X flag for each disabled send option."""
        command = _send(snapshot, options=Options(raw=False))

        assert "-w" not in command.args
        assert "-L" not in command.args

    def test_send_keeps_hostile_snapshot_as_one_token(self) -> None:
        """A snapshot name with shell metacharacters stays a single argv token."""
        command = _send(_snapshot("pool/data a$b"), options=Options())

        assert command.args[-1] == "pool/data a$b@snap"
        assert "'pool/data a$b@snap'" in command.render()

    def test_pipeline_drops_both_compression_stages_when_off(self, assemble: Callable[..., Pipeline]) -> None:
        """OFF leaves no local compressor and no remote decompress prefix."""
        pipeline = assemble(compression=Compression.OFF)

        assert pipeline.send.args[-1] == "pool/data@snap"
        assert pipeline.compress is None
        assert pipeline.receive.args[-1] == "/usr/bin/env - zfs receive -F -d backup/pool"

    def test_pipeline_pairs_the_compressor_with_a_remote_decompress(self, assemble: Callable[..., Pipeline]) -> None:
        """lz4 compresses locally and decompresses ahead of the remote receive."""
        pipeline = assemble(compression=Compression.LZ4)

        assert pipeline.compress is not None
        assert pipeline.compress.argv == ["/usr/bin/env", "-", "lz4"]
        assert pipeline.receive.args[-1] == "/usr/bin/env - lz4 -d | /usr/bin/env - zfs receive -F -d backup/pool"

    def test_pipeline_hands_the_remote_side_to_ssh(self, assemble: Callable[..., Pipeline]) -> None:
        """The remote pipeline rides as a single argument to the configured ssh command."""
        pipeline = assemble()

        assert pipeline.receive.argv[:4] == ["/usr/bin/env", "-", "ssh", "host"]
        assert len(pipeline.receive.argv) == 5

    def test_pipeline_marks_an_incremental_send_with_its_previous_snapshot(
        self,
        assemble: Callable[..., Pipeline],
    ) -> None:
        """A previous snapshot becomes the -i source of the send stage."""
        pipeline = assemble(previous=_snapshot(snapshot="older"))

        assert pipeline.send.args[-3:] == ["-i", "pool/data@older", "pool/data@snap"]

    def test_pipeline_omits_the_incremental_flag_for_a_full_send(self, assemble: Callable[..., Pipeline]) -> None:
        """Without a previous snapshot the send stage carries no -i source."""
        pipeline = assemble()

        assert "-i" not in pipeline.send.args

    def test_pipeline_threads_receive_options_into_the_remote_side(self, assemble: Callable[..., Pipeline]) -> None:
        """Non-default receive settings reach the remote zfs receive invocation."""
        pipeline = assemble(
            receive_options=ReceiveOptions(force=False, no_mount=True, resume=True, properties={"readonly": "on"}),
        )

        assert pipeline.receive.args[-1] == "/usr/bin/env - zfs receive -u -s -o readonly=on -d backup/pool"

    def test_send_spawns_each_assembled_stage(
        self,
        capture_spawns: Callable[..., list[_FakeProcess]],
        replicate: Callable[..., None],
    ) -> None:
        """Each assembled stage runs as a process, in pipeline order."""
        spawned = capture_spawns()

        replicate(compression=Compression.LZ4)

        assert [proc.command.args[1] for proc in spawned] == ["zfs", "lz4", "ssh"]

    def test_send_detaches_the_parent_from_every_upstream_stage(
        self,
        capture_spawns: Callable[..., list[_FakeProcess]],
        replicate: Callable[..., None],
    ) -> None:
        """The parent closes every piped stdout but the last, whose output it reads."""
        spawned = capture_spawns()

        replicate(compression=Compression.LZ4)

        assert [proc.stdout.closed for proc in spawned] == [True, True, False]

    def test_send_ignores_a_missing_mountpoint(
        self,
        capture_spawns: Callable[..., list[_FakeProcess]],
        replicate: Callable[..., None],
    ) -> None:
        """Replication tolerates a failure to create the destination mountpoint."""
        capture_spawns(returncode=1, error=b"cannot mount 'backup/pool': failed to create mountpoint")

        replicate()

    def test_send_raises_on_any_other_failure(
        self,
        capture_spawns: Callable[..., list[_FakeProcess]],
        replicate: Callable[..., None],
    ) -> None:
        """A failed pipeline surfaces its stderr as a ZFSReplicateError."""
        capture_spawns(returncode=1, error=b"cannot receive: dataset does not exist")

        with pytest.raises(ZFSReplicateError, match="pool/data@snap"):
            replicate()
