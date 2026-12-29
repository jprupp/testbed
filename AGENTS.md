# testbed

The programs that tests need, for any Haskell developer.

## The code

- `Testbed` is the whole interface. The modules under `Testbed.Internal` are exposed for our own tests, and may
  change in any release.
- `Fetch` finds or gets a program, `Workspace` runs it, `Helper` cleans up when the tests die, `Ports` reserves
  ports, `System` waits for processes.
- The helper is told of a group of processes or a container before anything in it runs, and a group's leader is
  reaped only after the helper has forgotten it. `Testbed.HelperModelSpec` checks every order of events in a model
  of this.
- The binary caches that a flake names are trusted, as the maintainer has decided, though what they send goes into
  the volume that all projects share. A flake's build runs as another user (`nixbld`), which cannot change what the
  volume holds.
- The code works in a program without the threaded runtime.
- The digest of the Nix image, the revision of nixpkgs and its hash are together in `Testbed.Internal.Fetch`. A new
  image gives a new volume.
- At a release nixpkgs follows the commit of the flake in jprupp/haskoin, and the image the newest Nix.
  `scripts/check-nix-pins` there fails until nixpkgs agrees.

Work on it: the [testbed](.agents/skills/testbed/SKILL.md) skill.

The project's rules are in the
[AGENTS.md of jprupp/haskoin](https://github.com/jprupp/haskoin/blob/master/AGENTS.md)
(`../../AGENTS.md` in a checkout of it). Its [skills](https://github.com/jprupp/haskoin/tree/master/.agents/skills), in
`../../.agents/skills`, hold the workflows and their rules: `feature` for any change, `run-tests` for tests,
`merge-feature` for master, `release` for Hackage.
