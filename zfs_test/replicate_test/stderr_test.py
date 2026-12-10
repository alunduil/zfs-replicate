"""zfs.replicate.stderr tests."""

from hypothesis import example, given
from hypothesis.strategies import binary, lists, one_of, sampled_from

import zfs.replicate.stderr as sut

_BANNER = b"WARNING: ENABLED NONE CIPHER"

# Pieces that meet in the ways ssh output can: banners, line endings, and
# halves of a banner that join once the banner between them goes.
_STDERR = one_of(
    binary(),
    lists(sampled_from([_BANNER, b"WARNING: ENABLED NONE CIP", b"HER", b"\r", b"\n", b"busy"])).map(b"".join),
)


class TestClean:
    """The shell's noise goes and the message it wrapped survives."""

    def test_keeps_a_plain_message_intact(self) -> None:
        """Stderr carrying no noise survives unchanged."""
        assert (
            sut.clean(b"cannot destroy 'pool/data': dataset is busy") == b"cannot destroy 'pool/data': dataset is busy"
        )

    def test_drops_trailing_line_endings(self) -> None:
        """The line ending a shell appends does not reach the error message."""
        assert sut.clean(b"cannot open 'pool/data'\r\n") == b"cannot open 'pool/data'"

    def test_drops_the_none_cipher_warning(self) -> None:
        """The banner an unencrypted ssh session prints is not an error."""
        assert sut.clean(b"WARNING: ENABLED NONE CIPHER\r\n") == b""

    def test_keeps_a_message_the_none_cipher_warning_precedes(self) -> None:
        """The failure reported after the banner survives its removal."""
        assert sut.clean(b"WARNING: ENABLED NONE CIPHERcannot open 'pool/data'\n") == b"cannot open 'pool/data'"

    def test_drops_the_line_ending_after_a_banner_on_its_own_line(self) -> None:
        """A banner on its own line leaves no line ending ahead of the message."""
        assert (
            sut.clean(b"WARNING: ENABLED NONE CIPHER\r\ncannot destroy 'pool/data': dataset is busy\r\n")
            == b"cannot destroy 'pool/data': dataset is busy"
        )

    def test_drops_line_endings_in_either_order_at_both_ends(self) -> None:
        """Carriage returns and newlines go from both ends, in either order."""
        assert sut.clean(b"\r\nfoo\r\n") == b"foo"

    @given(_STDERR)
    @example(b"WARNING: ENABLED NONE CIPWARNING: ENABLED NONE CIPHERHER")
    def test_leaves_no_banner_and_no_line_ending_at_either_end(self, stderr: bytes) -> None:
        """Whatever ssh prints, no banner and no outer line ending is left."""
        cleaned = sut.clean(stderr)
        assert _BANNER not in cleaned
        assert not cleaned.startswith((b"\r", b"\n"))
        assert not cleaned.endswith((b"\r", b"\n"))
