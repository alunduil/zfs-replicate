"""Test SSH command generation."""

from zfs.replicate.ssh.cipher import Cipher
from zfs.replicate.ssh.command import command


class TestCommand:
    """Overrides render as single ``Key=value`` argv entries ahead of built-in defaults."""

    def test_defaults_without_overrides(self) -> None:
        """Without overrides, render the built-in SSH defaults."""
        result = command(Cipher.STANDARD, "alunduil", "id_ed25519", 22, "example.com")

        assert result.argv == [
            "/usr/bin/env",
            "-",
            "ssh",
            "-i",
            "id_ed25519",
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

    def test_overrides_precede_cipher_and_builtin_defaults(self) -> None:
        """Repeated override pairs precede cipher flags and built-in defaults in order."""
        result = command(
            Cipher.DISABLED,
            "alunduil",
            "id_ed25519",
            2222,
            "example.com",
            overrides=(
                ("ConnectTimeout", "30"),
                ("ConnectTimeout", "60"),
                ("ServerAliveInterval", "90"),
            ),
        )

        assert result.argv == [
            "/usr/bin/env",
            "-",
            "ssh",
            "-o",
            "ConnectTimeout=30",
            "-o",
            "ConnectTimeout=60",
            "-o",
            "ServerAliveInterval=90",
            "-o",
            "noneenabled=yes",
            "-o",
            "noneswitch=yes",
            "-i",
            "id_ed25519",
            "-o",
            "BatchMode=yes",
            "-o",
            "StrictHostKeyChecking=yes",
            "-o",
            "ConnectTimeout=7",
            "-l",
            "alunduil",
            "-p",
            "2222",
            "example.com",
        ]

    def test_reconstructs_embedded_equals_and_spaces_as_single_argv_entry(self) -> None:
        """Values with embedded ``=`` or spaces stay one argv entry after ``-o``."""
        result = command(
            Cipher.STANDARD,
            "",
            "id_ed25519",
            22,
            "example.com",
            overrides=(
                ("SetEnv", "FOO=bar=baz"),
                ("ProxyCommand", "ssh -W %h:%p bastion -o StrictHostKeyChecking=no"),
            ),
        )

        assert result.argv[3:7] == [
            "-o",
            "SetEnv=FOO=bar=baz",
            "-o",
            "ProxyCommand=ssh -W %h:%p bastion -o StrictHostKeyChecking=no",
        ]
