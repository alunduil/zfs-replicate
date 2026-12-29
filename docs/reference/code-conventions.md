# Code conventions

The conventions the `zfs/` package follows where `ruff` and `mypy` leave the
choice open. Those two settle formatting, import order, and typing style from
[`pyproject.toml`](../../pyproject.toml), so this page skips them. Conventions
for the test suite live in [testing.md](testing.md).

## Package layout

- A package under `zfs/replicate/` owns one subject: a ZFS noun (`filesystem`,
  `snapshot`), a side of the stream (`send`, `receive`), or a concern that
  crosses both (`ssh`, `compress`, `task`).
- `type.py` holds the package's domain types and `command.py` its `Command`
  builders. Every other module is named for the operation it performs, matching
  the `zfs` subcommand where there is one.
- `__init__.py` re-exports the package's public surface. `mypy` runs strict, so
  an implicit re-export fails: a name is either aliased to itself
  (`from .create import create as create`) or listed in `__all__`.
- A name that would shadow a built-in inside its own module takes another name
  in the module and gets renamed at the re-export. `snapshot.list` is
  `list_snapshots` in
  [`snapshot/list.py`](../../zfs/replicate/snapshot/list.py).

## Domain types

- A type on a package's public surface is a frozen dataclass in that package's
  `type.py`. A helper type used by one module sits in that module, as
  `Pipeline` does in
  [`snapshot/send.py`](../../zfs/replicate/snapshot/send.py).
- A closed set of choices is an `Enum`.

## Commands and processes

- A command is a [`Command`](../../zfs/replicate/command.py), built through
  `Command.with_empty_env` and wrapped by `command.over_ssh` to run on the
  remote host. Nothing assembles a command as a shell string.
- [`process.py`](../../zfs/replicate/process.py) is the only module that spawns
  a process, and the only one that imports `subprocess`.

## Errors

A failure the operator has to see raises `ZFSReplicateError` from
[`error.py`](../../zfs/replicate/error.py). It inherits `click.ClickException`,
so `click` prints the message and exits nonzero with no traceback.

`process.check_output` runs a command and raises that error when the command
fails. Use `process.run` instead where a caller tolerates some failures, as
[`filesystem/create.py`](../../zfs/replicate/filesystem/create.py) does.

## Output

- Operational progress goes to the logger, which writes to standard error. A
  library module emits through `logging.getLogger(__name__)`, and
  [`cli/log.py`](../../zfs/replicate/cli/log.py) owns the `zfs.replicate`
  logger those propagate to.
- `click.echo` carries a command's result to standard output and nothing else.

## Command-line options

- A global option is a `click.option` decorator on `main` in
  [`cli/main.py`](../../zfs/replicate/cli/main.py).
- An option over a closed set of values takes `EnumChoice` from
  [`cli/click.py`](../../zfs/replicate/cli/click.py), so the enum stays the
  only list of accepted values.
- The `--send-*` and `--receive-*` flags belong to the `send_group` and
  `receive_group` decorators in
  [`cli/options.py`](../../zfs/replicate/cli/options.py), which collapse each
  group into a single `send.Options` or `receive.Options` argument.
- Configuration enters only through `click`, in `cli/`. An environment
  variable is the `envvar` of a `click.option`, never an `os.environ` read in a
  library module. `cli/` collapses related values into an options dataclass,
  and that object carries them down to the code that uses them, the way
  `send.Options` reaches `snapshot.send` inside a
  [`RunContext`](../../zfs/replicate/context.py).
