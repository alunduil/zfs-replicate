"""ZFS Replication Errors."""

from click import ClickException


class ZFSReplicateError(ClickException):
    """Base ZFS Replication Error."""
