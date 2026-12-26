# Instructions for Claude

The rules shared by all Haskoin packages (build and test, documentation, line
length, scripts) are in the `CLAUDE.md` of
[jprupp/haskoin](https://github.com/jprupp/haskoin). Here is only what is
particular to this package.

## Tests

- The tests of groups need Podman or Docker (`TESTBED_ENGINE` chooses; Podman
  first) and are pending where `engineUsable` says it cannot run. The tests of
  plain processes (`Testbed.ProcessSpec`, `TestbedSpec`,
  `Testbed.Container.FlakeSpec`, the plain half of `Testbed.ToolSpec`) need only
  `python3` (and `cat`, `touch`, `sleep`), and run in the sandbox of `nix build`
  too, which leaves the groups pending.
- One group: `haskell-dev test --match "/Testbed.Container/endpoints/"`
- Each group at the top of `Testbed.ContainerSpec` is one thing with groups of its
  own, so that `haskell-dev` runs the groups in parallel processes. Put a new
  test in a group of that kind.
- A test leaves no group behind: check with
  `podman pod ps --filter label=testbed.run` (`docker ps -a --filter label=testbed.run`).
- CI builds the documentation too, with `stack haddock` on the libraries of the OS.
