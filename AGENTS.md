# Repository guide for coding agents

zfs-replicate is a command-line tool that copies the snapshots of local
Zettabyte File System (ZFS) data sets to a remote host over SSH. It doesn't
create snapshots: another tool takes them. zfs-replicate sends the snapshots
the remote side lacks, and can destroy remote snapshots and filesystems that
no longer exist locally.

## Architecture

The `zfs-replicate` command enters at `zfs.replicate.cli.main:main`, a `click`
command. It lists the local snapshots, creates the destination filesystem on
the remote host if that filesystem is missing (even with `--dry-run`), then
lists the remote snapshots. `task.generate` compares the two lists and plans
`Task` objects: create a remote filesystem for each local one the remote host
lacks, send a snapshot, destroy a snapshot, or destroy a filesystem. With
`--dry-run`, `main` prints the plan that `task.report` formats. Otherwise
`task.execute` runs each task. Every `zfs` and `ssh` command, from `main` or
from a task, runs through `process.py`:

```text
cli/main.py --+-> task/generate.py
              +-> task/report.py    (--dry-run)
              +-> task/execute.py -> process.py
```

## Commands

```sh
uv sync                        # install dependencies into .venv
uv run pytest                  # run the tests in zfs_test/
pre-commit run --all-files     # lint, format, type-check, and lint prose
uv run zfs-replicate --help    # list the command's options
```

The dev container in `.devcontainer/` provides every tool these commands need.
Declare dependencies in `pyproject.toml`, and let `uv` regenerate `uv.lock`.
`.pre-commit-config.yaml` lists every check `pre-commit` runs.

## Rules

- Spawn processes only through
  [`zfs/replicate/process.py`](zfs/replicate/process.py). It's the one module
  in `zfs/` that imports `subprocess`.
- Build each command as a `Command` argument list. Never pass `shell=True` or
  build a shell string.
- Ship new behaviour with tests that follow
  [docs/reference/testing.md](docs/reference/testing.md).
- Leave `CHANGELOG.md` alone. `release-please` writes it from the commits on
  `main`.
- Follow [docs/reference/code-conventions.md](docs/reference/code-conventions.md)
  where `ruff` and `mypy` leave a choice open.
- Keep one concern per pull request. Revert incidental edits before
  requesting review.
- Confirm the pull request's scope doesn't overlap a linked or sibling issue.
- Work an issue whatever its milestone: `release-please` cuts releases from
  merged commits. Defer an issue only while a prerequisite is unreleased, and
  record that as a `blocked-by` link to the prerequisite's issue.
- Keep Nix packaging in the upstream `nixpkgs` derivation. A copy here would
  be a second definition to keep in sync.
- When in doubt about scope or approach, ask in the issue thread or open a
  draft pull request.

## Commit messages

Commits and pull request titles follow [Conventional Commits] in the dialect
that [CONTRIBUTING.md](CONTRIBUTING.md#commit-messages) defines. Write each
pull request title as its commit message: squash merge lands the title on
`main`, where `release-please` parses it for the version bump.

[Conventional Commits]: https://www.conventionalcommits.org/

## Module map

Each package or module under `zfs/replicate/` owns one subject. Put new code
in the one for its subject:

| Path | Holds |
| ---- | ----- |
| `cli/` | `click` options, logging setup, and the `main` entry point |
| `task/` | Planning, reporting, and running replication tasks |
| `snapshot/` | Listing, sending, and destroying snapshots |
| `filesystem/` | Listing, creating, and destroying filesystems |
| `send/` | Options for the `zfs send` side of the replication stream |
| `receive/` | Options and the `zfs receive` command for the receiving side |
| `ssh/` | The SSH transport and its ciphers |
| `compress/` | Stream compression |
| `command.py` | The `Command` type, and `over_ssh`, which wraps commands to run on the remote host |
| `process.py` | Process spawning |
| `context.py` | `RunContext`, the settings every task receives |
| `list.py` | Helpers over Python lists, such as `venn`, shared across packages |
| `stderr.py` | Cleaning a command's standard error for `ZFSReplicateError` messages |
| `error.py` | `ZFSReplicateError`, the error the operator sees |

Tests live under `zfs_test/`, which mirrors `zfs/` with `_test` appended to
each path segment.
