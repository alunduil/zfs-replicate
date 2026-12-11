"""zfs.replicate.cli.main tests."""

from collections.abc import Callable

import pytest
from click.testing import CliRunner, Result
from pytest_mock import MockerFixture, MockType

import zfs.replicate.cli.main as sut
from zfs.replicate import receive, send
from zfs.replicate.command import Command

# Every invocation needs a destination and a key file.
CONNECTION = ["-l", "alunduil", "-i", "pyproject.toml", "example.com", "bogus", "bogus"]


class TestMain:
    """Parsed options reach ``task.execute`` intact, and bad ones stop the run."""

    @pytest.fixture
    def invoke(self) -> Callable[..., Result]:
        """Invoke the command line with the connection arguments every run needs."""

        def _invoke(*options: str) -> Result:
            return CliRunner().invoke(sut.main, [*options, *CONNECTION])

        return _invoke

    @pytest.fixture
    def execute(self, mocker: MockerFixture) -> MockType:
        """Stand in for the collaborators a run dispatches to."""
        mocker.patch("zfs.replicate.cli.main.snapshot.list", return_value=[])
        mocker.patch("zfs.replicate.cli.main.filesystem.create")

        return mocker.patch("zfs.replicate.cli.main.task.execute")

    def test_invokes_without_stacktrace(self, invoke: Callable[..., Result]) -> None:
        """Invoke without stacktrace.

        .. code:: bash

            zfs-replicate -l alunduil -i pyproject.toml example.com bogus bogus
        """
        result = invoke()

        assert isinstance(result.exception, SystemExit) or (
            isinstance(result.exception, FileNotFoundError) and result.exception.filename == "/usr/bin/env"
        ), "Expected SystemExit or FileNotFoundError."

    def test_send_options_thread_to_execute(self, invoke: Callable[..., Result], execute: MockType) -> None:
        """Send flags reach task.execute as the expected send.Options.

        .. code:: bash

            zfs-replicate --send-no-raw --send-large-block --send-embed --send-compressed --send-props ...
        """
        result = invoke(
            "--send-no-raw",
            "--send-large-block",
            "--send-embed",
            "--send-compressed",
            "--send-props",
        )
        assert result.exit_code == 0, result.output

        assert execute.call_args.args[1].send_options == send.Options(
            large_block=True, raw=False, embed=True, compressed=True, props=True
        )

    def test_receive_options_thread_to_execute(self, invoke: Callable[..., Result], execute: MockType) -> None:
        """Receive flags reach task.execute and shape the receive command.

        .. code:: bash

            zfs-replicate --receive-no-force --receive-no-mount
                --receive-resume-token-capable --receive-set readonly=on ...
        """
        result = invoke(
            "--receive-no-force",
            "--receive-no-mount",
            "--receive-resume-token-capable",
            "--receive-set",
            "readonly=on",
        )
        assert result.exit_code == 0, result.output

        assert execute.call_args.args[1].receive_options == receive.Options(
            force=False, no_mount=True, resume=True, properties={"readonly": "on"}
        )

    @pytest.fixture
    def remote(self, mocker: MockerFixture) -> dict[str, MockType]:
        """Stand in for every remote operation and expose the mocks."""
        return {
            "list": mocker.patch("zfs.replicate.cli.main.snapshot.list", return_value=[]),
            "create": mocker.patch("zfs.replicate.cli.main.filesystem.create"),
            "execute": mocker.patch("zfs.replicate.cli.main.task.execute"),
        }

    @staticmethod
    def _ssh_commands(remote: dict[str, MockType]) -> list[Command]:
        """Collect the ssh command each remote operation received."""
        return [
            remote["create"].call_args.kwargs["ssh_command"],
            remote["list"].call_args_list[-1].kwargs["ssh_command"],
            remote["execute"].call_args.args[1].ssh_command,
        ]

    def test_ssh_options_lead_ssh_arguments(self, invoke: Callable[..., Result], remote: dict[str, MockType]) -> None:
        """`--ssh-option` values precede the built-in ssh defaults, in order.

        .. code:: bash

            zfs-replicate --ssh-option ConnectTimeout=30 --ssh-option ServerAliveInterval=90 ...
        """
        result = invoke()
        assert result.exit_code == 0, result.output
        baseline = self._ssh_commands(remote)

        result = invoke("--ssh-option", "ConnectTimeout=30", "--ssh-option", "ServerAliveInterval=90")
        assert result.exit_code == 0, result.output
        overridden = self._ssh_commands(remote)

        overrides = ["-o", "ConnectTimeout=30", "-o", "ServerAliveInterval=90"]
        for before, after in zip(baseline, overridden, strict=True):
            # with_empty_env prefixes ["-", "ssh"] ahead of the ssh arguments.
            prefix, ssh_args = after.args[:2], after.args[2:]
            assert prefix == ["-", "ssh"]
            assert ssh_args[: len(overrides)] == overrides
            assert ssh_args.index("ConnectTimeout=30") < ssh_args.index("ConnectTimeout=7")
            assert [*prefix, *ssh_args[len(overrides) :]] == before.args

    def test_ssh_option_help_mentions_override(self) -> None:
        """`--help` documents that operator values override the built-in defaults."""
        result = CliRunner().invoke(sut.main, ["--help"])

        assert result.exit_code == 0, result.output
        assert "--ssh-option Key=value" in result.output
        assert "override built-in SSH defaults" in " ".join(result.output.split())

    def test_set_rejects_malformed_property(self, invoke: Callable[..., Result]) -> None:
        """`--receive-set` without an equals sign is rejected before execution.

        .. code:: bash

            zfs-replicate --receive-set readonly -l alunduil -i pyproject.toml example.com bogus bogus
        """
        result = invoke("--receive-set", "readonly")

        assert result.exit_code != 0
        assert "KEY=VALUE" in result.output
