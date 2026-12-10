"""Cleanup for stderr captured from a zfs command.

Captured stderr carries noise that does not belong in a raised error message:
the line ending the shell appends, and the banner ssh prints when
:attr:`~zfs.replicate.ssh.Cipher.DISABLED` turns encryption off. Call sites
route stderr through :func:`clean` before reporting it.
"""

_NONE_CIPHER_WARNING = b"WARNING: ENABLED NONE CIPHER"


def clean(stderr: bytes) -> bytes:
    r"""Drop line-ending and none-cipher noise from captured stderr.

    >>> clean(b"cannot open 'pool/data': dataset does not exist\n")
    b"cannot open 'pool/data': dataset does not exist"

    >>> clean(b"WARNING: ENABLED NONE CIPHER\r\n")
    b''

    The banner goes before the line endings, so a banner on its own line
    leaves no ``\r\n`` ahead of the message after it. Removal repeats until
    none is left, because dropping one banner can join two halves of another.

    >>> clean(b"WARNING: ENABLED NONE CIPHER\r\ncannot destroy 'pool/data': dataset is busy\r\n")
    b"cannot destroy 'pool/data': dataset is busy"
    """
    while _NONE_CIPHER_WARNING in stderr:
        stderr = stderr.replace(_NONE_CIPHER_WARNING, b"")
    return stderr.strip(b"\r\n")
