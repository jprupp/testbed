---
name: testbed
description: Work on testbed. Use before any change, test, review or release of this package, including its cleanup helper, containers, C code, Nix pins and skipped tests.
---
# testbed

## Rules

- Change the helper's model before its code.
- Keep the `nixbld` separation.
- No call blocks in C.
- Move the Nix image pin together with the nixpkgs pin.
- Don't set `TESTBED_NO_SKIP` for the skipped container tests.

## Tests

- They need `sh`, `cat` and `sleep`. The tests of containers and of sources need
  Podman and the network too, and are pending without them, as in the Nix sandbox.
- One group: `haskell-dev test Testbed --match "/Testbed/a server/"`. Each group
  runs in a process of its own, so put a slow test in the group it belongs to.
- `test/Victim.hs` is a run of tests that another test kills.
- A test leaves nothing behind. Check with `podman ps -a --filter name=testbed` and
  `ls -d /tmp/testbed-*`.

The general workflows are the [skills of jprupp/haskoin](https://github.com/jprupp/haskoin/tree/master/.agents/skills): `feature`, `run-tests`,
`merge-feature` and `release`.
