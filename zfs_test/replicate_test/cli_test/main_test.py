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

    def test_ssh_defaults_without_overrides(self, invoke: Callable[..., Result], remote: dict[str, MockType]) -> None:
        """Without ``--ssh-option``, every remote operation receives the built-in SSH defaults.

        .. code:: bash

            zfs-replicate -l alunduil -i pyproject.toml example.com bogus bogus
        """
        result = invoke()
        assert result.exit_code == 0, result.output

        expected = [
            "/usr/bin/env",
            "-",
            "ssh",
            "-i",
            "pyproject.toml",
            "-o",
            "BatchMode=yes",
            "-o",
            "StrictHostKeyChecking=yes",
            "-o",
            "ConnectTimeout=7",
            "-l",
            "alunduil",
            "-p",
            "22",
            "example.com",
        ]
        for ssh_command in self._ssh_commands(remote):
            assert ssh_command.argv == expected

    def test_ssh_options_lead_ssh_arguments(self, invoke: Callable[..., Result], remote: dict[str, MockType]) -> None:
        """Repeated ``--ssh-option`` values precede the built-in ssh defaults, in order.

        .. code:: bash

            zfs-replicate --ssh-option ConnectTimeout=30 --ssh-option ConnectTimeout=60
                --ssh-option ServerAliveInterval=90 ...
        """
        result = invoke()
        assert result.exit_code == 0, result.output
        baseline = self._ssh_commands(remote)

        result = invoke(
            "--ssh-option",
            "ConnectTimeout=30",
            "--ssh-option",
            "ConnectTimeout=60",
            "--ssh-option",
            "ServerAliveInterval=90",
        )
        assert result.exit_code == 0, result.output
        overridden = self._ssh_commands(remote)

        overrides = ["-o", "ConnectTimeout=30", "-o", "ConnectTimeout=60", "-o", "ServerAliveInterval=90"]
        for before, after in zip(baseline, overridden, strict=True):
            # with_empty_env prefixes ["-", "ssh"] ahead of the ssh arguments.
            prefix, ssh_args = after.args[:2], after.args[2:]
            assert prefix == ["-", "ssh"]
            assert ssh_args[: len(overrides)] == overrides
            assert ssh_args.index("ConnectTimeout=30") < ssh_args.index("ConnectTimeout=60")
            assert ssh_args.index("ConnectTimeout=60") < ssh_args.index("ConnectTimeout=7")
            assert [*prefix, *ssh_args[len(overrides) :]] == before.args

    def test_ssh_option_preserves_embedded_equals(
        self, invoke: Callable[..., Result], remote: dict[str, MockType]
    ) -> None:
        """Values containing ``=`` split only on the first ``=`` and stay a single argv entry.

        .. code:: bash

            zfs-replicate --ssh-option SetEnv=FOO=bar=baz
                --ssh-option "ProxyCommand=ssh -W %h:%p bastion -o StrictHostKeyChecking=no" ...
        """
        proxy = "ProxyCommand=ssh -W %h:%p bastion -o StrictHostKeyChecking=no"
        result = invoke("--ssh-option", "SetEnv=FOO=bar=baz", "--ssh-option", proxy)
        assert result.exit_code == 0, result.output

        expected_prefix = ["-o", "SetEnv=FOO=bar=baz", "-o", proxy]
        for ssh_command in self._ssh_commands(remote):
            ssh_args = ssh_command.args[2:]
            assert ssh_args[: len(expected_prefix)] == expected_prefix

    @pytest.mark.parametrize(
        "raw",
        [
            "ConnectTimeout",
            "",
            "=30",
            "   =30",
            "Connect Timeout=30",
            " ConnectTimeout=30",
            "ConnectTimeout =30",
            "-o=yes",
            "123=30",
            "ConnectTimeout=",
            "ConnectTimeout=   ",
            "=",
        ],
    )
    def test_ssh_option_rejects_invalid_input(
        self, invoke: Callable[..., Result], remote: dict[str, MockType], raw: str
    ) -> None:
        """Malformed ``--ssh-option`` tokens fail as usage errors before any side effects."""
        result = invoke("--ssh-option", raw)

        assert result.exit_code == 2
        assert "Key=value" in result.output
        remote["list"].assert_not_called()
        remote["create"].assert_not_called()
        remote["execute"].assert_not_called()

    def test_ssh_option_rejects_invalid_after_valid_without_side_effects(
        self, invoke: Callable[..., Result], remote: dict[str, MockType]
    ) -> None:
        """A later invalid ``--ssh-option`` stops execution before any remote operation runs."""
        result = invoke("--ssh-option", "ConnectTimeout=30", "--ssh-option", "BadOption")

        assert result.exit_code == 2
        assert "Key=value" in result.output
        remote["list"].assert_not_called()
        remote["create"].assert_not_called()
        remote["execute"].assert_not_called()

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
