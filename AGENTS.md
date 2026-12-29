# Repository guide for coding agents

zfs-replicate is a command-line tool that copies the snapshots of local
Zettabyte File System (ZFS) data sets to a remote host over SSH. It doesn't
create snapshots: another tool takes them. zfs-replicate sends the snapshots
the remote side lacks, and can destroy remote snapshots and filesystems that
no longer exist locally.

## Architecture

The `zfs-replicate` command enters at `zfs.replicate.cli.main:main`, a `click`
command. It lists the local snapshots, creates the remote filesystem if it's
missing (even with `--dry-run`), then lists the remote snapshots.
`task.generate` compares
the two lists and plans `Task` objects: create a filesystem, send a snapshot,
destroy a snapshot, or destroy a filesystem. With `--dry-run`, `task.report`
prints the plan. Otherwise `task.execute` runs each task. Every `zfs` and `ssh`
command, from `main` or from a task, spawns through `process.py`:

```text
cli/main.py -+-> task/generate.py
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

Use these commands to set up, test, and check a change. `uv` resolves
`pyproject.toml` into `uv.lock`, and the dev container in `.devcontainer/`
provides every tool these commands need. `.pre-commit-config.yaml` lists
every check `pre-commit` runs.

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
- Confirm the scope doesn't overlap a linked or sibling issue.
- Milestones don't gate work. `release-please` cuts releases from merged
  commits, so a later milestone is no reason to defer an issue. An unreleased
  prerequisite is a reason to defer: record it as a `blocked-by` link between
  the issues.
- Keep Nix packaging in the upstream `nixpkgs` derivation. A copy here would
  be a second definition to keep in sync.
- When in doubt about scope or approach, ask in the issue thread or open a
  draft pull request.

## Commit messages

Commits and pull request titles follow [Conventional Commits] in the dialect
that [CONTRIBUTING.md](CONTRIBUTING.md#commit-messages) defines. Squash merge
lands the pull request title as the commit message, so the title is the
string `release-please` parses for the version bump.

[Conventional Commits]: https://www.conventionalcommits.org/

## Module map

Each package under `zfs/replicate/` owns one subject. Put new code in the
package for its subject:

| Path | Holds |
| ---- | ----- |
| `cli/` | `click` options, logging setup, and the `main` entry point |
| `task/` | Planning, reporting, and running replication tasks |
| `snapshot/` | Listing, sending, and destroying snapshots |
| `filesystem/` | Listing, creating, and destroying filesystems |
| `send/` | Options for the send side of the stream |
| `receive/` | Options and the `zfs receive` command for the receive side |
| `ssh/` | The SSH transport and its ciphers |
| `compress/` | Stream compression |
| `command.py` | The `Command` type and `over_ssh` |
| `process.py` | Process spawning |
| `context.py` | `RunContext`, the settings every task receives |
| `list.py` | List helpers shared across packages |
| `stderr.py` | Cleaning a command's standard error for messages |
| `error.py` | `ZFSReplicateError`, the error the operator sees |

Tests live under `zfs_test/`, which mirrors `zfs/` with `_test` appended to
each path segment.
