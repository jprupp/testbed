# Instructions for agents

The rules shared by all Haskoin packages (build and test, documentation, line
length, scripts) are in the `AGENTS.md` of
[jprupp/haskoin](https://github.com/jprupp/haskoin). Here is only what is
particular to this package.

## The code

- `Testbed` is the whole interface. The modules under `Testbed.Internal` are
  exposed for our own tests, and may change in any release.
- `Fetch` finds or gets a program, `Workspace` runs it, `Helper` cleans up when the
  tests die, `Ports` reserves ports, `System` waits for processes.
- The helper is told of a group of processes or a container before anything in it
  runs, and a group's leader is reaped only after the helper has forgotten it.
  `Testbed.HelperModelSpec` checks every order of events in a model of this. Change
  the model first, then the code.
- The binary caches that a flake names are trusted, as the maintainer has decided, though what they send goes into
  the volume that all projects share. A flake's build runs as another user (`nixbld`), which cannot change what the
  volume holds. Keep both so.
- The code works in a program without the threaded runtime, so no call blocks in C.
- The digest of the Nix image, the revision of nixpkgs and its hash are together in
  `Testbed.Internal.Fetch`. A new image gives a new volume.
- Before each release, move nixpkgs to the commit of the flake in jprupp/haskoin,
  which moves to the newest stable NixOS first, and the image to the newest Nix.
  `scripts/check-nix-pins` there fails until nixpkgs agrees.

## Tests

- They need `sh`, `cat` and `sleep`. The tests of containers and of sources need
  Podman and the network too, and are pending without them, as in the Nix sandbox.
- Do not set `TESTBED_NO_SKIP` there: those tests are meant to be skipped.
- One group: `haskell-dev test Testbed --match "/Testbed/a server/"`. Each group
  runs in a process of its own, so put a slow test in the group it belongs to.
- `test/Victim.hs` is a run of tests that another test kills.
- A test leaves nothing behind. Check with `podman ps -a --filter name=testbed` and
  `ls -d /tmp/testbed-*`.
