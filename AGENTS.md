# Repository guide for coding agents

zfs-replicate is a command-line tool that copies the snapshots of local
Zettabyte File System (ZFS) data sets to a remote host over SSH. It doesn't
create snapshots: another tool takes them, and zfs-replicate sends the ones
the remote side lacks.

## Architecture

The `zfs-replicate` command enters at `zfs.replicate.cli.main:main`, a `click`
command that lists the snapshots on both sides. `task.generate` compares the
two lists and plans `Task` objects: create a filesystem, send a snapshot,
destroy a snapshot, or destroy a filesystem. With `--dry-run`, `task.report`
prints the plan. Otherwise `task.execute` runs each task, and every task
spawns its `zfs` and `ssh` commands through `process.py`:

```text
cli/main.py -> task/generate.py -> task/execute.py -> process.py
```

## Commands

```sh
uv sync                        # install dependencies into .venv
uv run pytest                  # run the tests in zfs_test/
pre-commit run --all-files     # lint, format, type-check, and lint prose
uv run zfs-replicate --help    # list the command's options
```

The dev container in `.devcontainer/` provides every tool these need.
`.pre-commit-config.yaml` lists every check `pre-commit` runs, Vale on
Markdown included.

## Rules

- Spawn processes only through
  [`zfs/replicate/process.py`](zfs/replicate/process.py). It's the one module
  that imports `subprocess`.
- Build each command as a `Command` argument list. Never pass `shell=True` or
  build a shell string.
- Ship new behaviour with tests that follow
  [docs/reference/testing.md](docs/reference/testing.md).
- Leave `CHANGELOG.md` alone. `release-please` writes it from the titles of
  merged pull requests.
- Follow [docs/reference/code-conventions.md](docs/reference/code-conventions.md)
  where `ruff` and `mypy` leave a choice open.
- Keep one concern per pull request. Revert incidental edits before
  requesting review.
- Confirm the scope doesn't overlap a linked or sibling issue. If it might,
  ask in the issue thread.
- Milestones don't gate work. An unreleased prerequisite does, and belongs on
  a `blocked-by` edge.
- Add no `Nix` expressions. `nixpkgs` packages `zfs-replicate`, so a local
  derivation would be a second definition to keep in sync.
- When in doubt, ask in the issue or open a draft pull request.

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
| `send/`, `receive/` | Options for each side of the stream |
| `ssh/` | The SSH transport and its ciphers |
| `compress/` | Stream compression |
| `command.py` | The `Command` type and `over_ssh` |
| `process.py` | Process spawning |
| `error.py` | `ZFSReplicateError`, the error the operator sees |
| `zfs_test/` | Tests, mirroring the `zfs/` layout |
