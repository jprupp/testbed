# testbed

[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](https://github.com/jprupp/testbed/blob/master/LICENSE)

testbed runs the programs that a Haskell test needs: a database, a node, a
command-line tool. Whoever runs the tests has nothing to install or configure
but Podman, and under Nix not even that.

1. If the program is on the `PATH`, testbed runs it.
2. If not, testbed gets it with [Podman](https://podman.io), and runs it in a
   container.
3. If that cannot be done either, the test is skipped, with the reason.

The tests are the same under Stack, Cabal and Nix.

[Changelog](CHANGELOG.md) | [Report a bug](https://github.com/jprupp/testbed/issues)

## A first example

```haskell
{-# LANGUAGE OverloadedStrings #-}

import Test.Hspec
import Testbed

valkey :: String -> Program
valkey = nixpkgs "valkey"

main :: IO ()
main = hspec . around withWorkspace $
  it "stores a value" $ \w -> do
    port <- freePort w
    _ <- start w (valkey "valkey-server") ["--port", show port] (Prints "Ready to accept connections")
    let cli args = run w (valkey "valkey-cli") (["-p", show port] <> args) ""
    _ <- cli ["set", "colour", "blue"]
    (_, answer, _) <- cli ["get", "colour"]
    answer `shouldBe` "blue\n"
```

`nixpkgs "valkey" "valkey-server"` is the command `valkey-server` of the package
`valkey` of nixpkgs. If it is not installed, testbed downloads it with a Nix that
runs in a container. The first time takes about half a minute. Later runs find it
in a Podman volume.

With Stack, if your snapshot has no `testbed` or an older one, add it to
`extra-deps` in `stack.yaml`:

```yaml
extra-deps:
  - testbed-0.4.0
```

## Which program

| Where it comes from | How to name it |
|---|---|
| the `PATH` only | `command "psql"` |
| a package of [nixpkgs](https://search.nixos.org/packages) | `nixpkgs "valkey" "valkey-server"` |
| the same, of [another nixpkgs](#another-version-of-nixpkgs) | `nixpkgsAt "nixos-26.11" "valkey" "valkey-server"` |
| a flake | `flake "github:OWNER/REPO/COMMIT#my-server" "my-server"` |
| a Nix recipe of your own | `nixFile "nix/my-server.nix" "my-server"` |
| an image of a registry | `image "docker.io/library/postgres:17-alpine" "initdb"` |
| a recipe for an image | `containerfile "test/Containerfile" "my-server"` |

The last word is always the command, which testbed first looks for on the `PATH`.
Paths are relative to your package. Add the files to `extra-source-files`.

- **`command`** never gets anything. It is also for a program that your own
  project builds: with `build-tool-depends: my-package:my-server`, Stack, Cabal
  and Nix all put it on the `PATH` of the tests.
- **`nixpkgs`** has one version of nixpkgs for each release of testbed.
- **`flake`** takes an address as Nix writes it. Name a commit, so that your tests
  do not change by themselves. An address that starts with a dot is a folder of
  your package, `./nix/tools#my-tool`. Give it a small folder of its own, since
  Nix copies all of it. If a flake names a binary cache, it is used: to name a
  flake is to trust its caches as well as what it builds.
- **`nixFile`** takes a recipe in the form that nixpkgs uses for its packages,
  `{ stdenv, fetchurl, ... }: ...`. It sees the files of its own folder. A large
  program is better given as a flake with a binary cache, since a recipe is
  compiled on each computer.
- **`image`** and **`containerfile`** run the command in place of what the image runs
  by itself, so any set-up that the image does is left out.

### A certain version

The `PATH` may have another version than the one you want, or two programs of
one name. Then let a variable of your choice name the executable:

```haskell
postgres :: Program
postgres = inVariable "MY_POSTGRES" (nixpkgs "postgresql_17" "postgres")
```

testbed looks at `MY_POSTGRES` and not at the `PATH`. If it is not set, testbed gets
the program with Podman. If it is set and there is no such program, the test is
skipped.

### Another version of nixpkgs

Each release of testbed names one commit of nixpkgs, so that a program is the same
on every computer. `nixpkgs` takes its packages from there. `nixpkgsAt` takes them
from the nixpkgs that you name, by a branch, a tag or a commit:

```haskell
valkey :: Program
valkey = nixpkgsAt "nixos-26.11" "valkey" "valkey-server"
```

With a branch, the program changes when the branch does.

`nixFile` hands your recipe what its first line asks for, such as a compiler or a
library, and that comes from the nixpkgs of testbed too. A recipe that asks for
nothing can bring its own:

```nix
{ }:
let
  pkgs = import (fetchTarball "https://github.com/NixOS/nixpkgs/archive/COMMIT.tar.gz") { };
in
pkgs.valkey
```

### Under Nix

Podman does not work in a Nix build, so the package names the programs as
dependencies of its tests, as any other package does:

```nix
haskell.lib.overrideCabal my-package (old: {
  testToolDepends = (old.testToolDepends or [ ]) ++ [ pkgs.valkey ];
  # for a program with inVariable
  preCheck = ''export MY_POSTGRES=${pkgs.postgresql_17}/bin/postgres'';
})
```

This is the same in a flake, in nixpkgs and in a Nix shell.

## A program that cannot be had

Hspec shows the test as pending, and goes on with the others:

```
stores a value [‐]
  # PENDING: valkey-server cannot be had: not on the PATH, and there is no Podman
```

Your tests need no code for it. Only getting a program can skip a test: a program
that starts and then fails, fails the test.

In your own checks a skipped test may be worse than a failed one. With
`TESTBED_NO_SKIP=1` in the environment, a program that cannot be had fails the
test.

testbed does this with the exception that Hspec has for a pending test. In another
test framework it is an ordinary exception, which fails the test.

## Workspaces, commands and servers

- **`withWorkspace`** gives a test an empty folder, which is the working directory of
  its programs. In the end it kills the servers that were started in it and removes
  the folder, even if the tests are killed with `kill -9`. If the test fails, the
  last lines of each server are printed.
- **`folder`** is the path of that folder. It is short enough for Unix sockets.
- **`freePort`** gives a TCP port that is free, and keeps it from every other test
  that uses testbed until the workspace ends.
- **`run`** runs a command until it ends, and gives its exit code, output and errors.
- **`start`** starts a server and returns when it is ready: when it has printed a text
  (`Prints`), or when an action of yours no longer throws an exception (`Answers`).
  A server that ends before that fails the test at once, with what it printed.
- **`output`** is all that a server has printed so far.
- **`stop`** asks a server to end (SIGTERM), and **`kill`** forces it (SIGKILL). Both
  return when it has ended, so that it can start again with the same port and files.
- **`freeze`** halts a server with its connections open, and **`thaw`** lets it go on.

Here the server listens on a Unix socket, is killed, and starts again:

```haskell
keepsItsData :: Workspace -> IO ()
keepsItsData w = do
  let socket = folder w <> "/valkey"
      server = start w (valkey "valkey-server") ["--port", "0", "--unixsocket", socket, "--appendonly", "yes"]
      cli args = run w (valkey "valkey-cli") (["-s", socket] <> args) ""
      answers = Answers $ do
        (code, _, _) <- cli ["ping"]
        code `shouldBe` ExitSuccess
  first <- server answers
  _ <- cli ["set", "colour", "blue"]
  kill first
  _ <- server answers
  (_, answer, _) <- cli ["get", "colour"]
  answer `shouldBe` "blue\n"
```

## What to know

- **Only Linux**, with a kernel of 5.3 or later.
- **A server stays in the foreground.** One that goes into the background by itself
  counts as ended.
- **A program in a container** uses the network of the computer, your own user, and
  the folder of the workspace at the same path. So its ports, sockets and files are
  the same as without a container. But it sees no other folder and gets no
  environment variables of the tests, except `HOME`, which is the folder of the
  workspace for every program. Copy what it needs into the workspace first.
- **Five minutes** is the limit for a command to end, a server to be ready and a
  server to stop. It is there to end a test that hangs, and its expiry is a
  failure. To get a program has no limit.
- **Disk.** What Nix downloads and builds stays in one Podman volume for all
  projects, `testbed-nix-` and a number. To free the space: `podman volume rm`.
  The next run makes it again, and builds again what it had built.

## Development

Follow the [Haskoin development guide](https://github.com/jprupp/haskoin/blob/master/DEVELOPMENT.md).
In `repos/testbed`, run `haskell-dev test`.

How testbed works inside is
explained in the modules under `src/Testbed/Internal`. They are no part of the
interface, and may change in any release.

## License

testbed is free software under the [MIT license](LICENSE).
