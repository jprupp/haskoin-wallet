# Install

This page is part of the [manual of `hw`](README.md).

`hw` is built from its source, with [Stack]. The commands of this section are
for Debian and Ubuntu. Another system has the same things under other names.

## What the build needs

```console
sudo apt install git g++ gcc libc6-dev libffi-dev libgmp-dev make xz-utils \
  gnupg netbase zlib1g-dev pkg-config libsecp256k1-dev
```

| Package | What it is for |
|---|---|
| `git` | Downloads the source of `hw`, and the packages that `stack.yaml` takes from GitHub |
| `g++` `gcc` `libc6-dev` `libffi-dev` `libgmp-dev` `make` `xz-utils` `gnupg` `netbase` | What Stack and the Haskell compiler need, as the [Stack site][Stack install] lists them |
| `zlib1g-dev` | The zlib library, which reads and writes compressed data |
| `libsecp256k1-dev` | The secp256k1 library, which makes the keys and the signatures. `hw` needs its version 0.2.0 or later |
| `pkg-config` | Tells the build where these two libraries are |

`pkg-config --modversion libsecp256k1` prints the version of the secp256k1
library. On a system that has an older one, build the library from
[its source][libsecp256k1], with its recovery module:
`./configure --enable-module-recovery`.

## Stack

Stack builds `hw`: it gets the Haskell compiler and every Haskell package
that `hw` uses. Install it one of three ways.

**With GHCup.** [GHCup] is the main installer of the Haskell tools, and it
installs Stack with them. It needs a few more packages:

```console
sudo apt install build-essential curl libncurses-dev
curl --proto '=https' --tlsv1.2 -sSf https://get-ghcup.haskell.org | sh
```

Run the second command as yourself, without `sudo`: GHCup installs
everything in your home directory. Its installer asks a few questions, and
the answer it proposes for each one is right for `hw`. With these answers, it
adds its directory `~/.ghcup/bin` to the `PATH` of your shell, and it
installs Stack so that Stack takes its compiler from GHCup. Then open a new
terminal, and check that `stack --version` prints a version.

**With the installer of Stack.** The [Stack site][Stack install] has this
installer for most Linux systems:

```console
curl -sSL https://get.haskellstack.org/ | sh
```

The installer runs `sudo`: it installs the packages Stack needs, and puts
`stack` in `/usr/local/bin`. This Stack downloads the compiler itself.

**With the package of your system.** Debian and Ubuntu have a package of
Stack, which can be an old Stack:

```console
sudo apt install haskell-stack
```

## Build and install

```console
git clone https://github.com/jprupp/haskoin-wallet.git
cd haskoin-wallet
stack build
stack test
stack install
```

The first `stack build` downloads the compiler and compiles every package
that `hw` uses, so it takes much longer than the next ones.

`stack test` runs most tests against a fake haskoin-store server that the tests
provide, and needs nothing else. Some tests run `hw` against real nodes and
real haskoin-store servers, on regtest chains of Bitcoin and Bitcoin Cash.
They cover what a fake server cannot show: reorganizations,
replaced payments, and what the server answers about a transaction that every
node refuses. These tests run their programs in [podman]. The first run fetches their programs,
and may compile the server, which takes ten minutes or more. Without podman,
`stack test` skips them and reports them as pending, with the reason. See
[regtest/README.md](../regtest/README.md).

The tests run one after another, which can take an hour with the regtests. To run
twelve at once, which takes a few minutes, use `stack test --ta --jobs=12`.

## Put `hw` on your `PATH`

`stack install` copies `hw` to `~/.local/bin`. Open a new terminal, and ask
`hw` for its version:

```console
$ hw --version
Software version: 0.10.0
Database version: 5
```

A shell that does not find `hw` has no `~/.local/bin` on its `PATH`. On
Debian and Ubuntu, a login adds that directory to the `PATH` when the
directory exists. So if `stack install` created it, log out and log in again.
On another system, or if `hw` is still not found, add the directory for your
shell, then open a new terminal.

**bash.**

```console
echo 'export PATH="$HOME/.local/bin:$PATH"' >> ~/.bashrc
```

**zsh.**

```console
echo 'export PATH="$HOME/.local/bin:$PATH"' >> ~/.zshrc
```

**fish.**

```console
fish_add_path ~/.local/bin
```

The first time, run `hw` alone to [set it up](quick-start.md#set-up-hw). The Tab key can
complete what you type after `hw`, once you set up
[shell completion](shell-completion.md#shell-completion).

## What `hw` uses when it runs

| What | Package | What it is for |
|---|---|---|
| The secp256k1, zlib and GMP libraries | Installed with the packages of the build | `hw` loads them when it starts. For a computer that lacks them, see [An `hw` for another computer](#an-hw-for-another-computer) |
| `less` | `less` | The [pager](listings.md#listings) of a listing, of a help and of a tall transaction. Without it, `hw` says so and prints them as they are |
| The certificates of the system | `ca-certificates` | `hw` checks with them the certificate of a server whose address starts with `https://` |
| `bitcoind` of Bitcoin Core or of Bitcoin Cash Node | None needed | The node of the [indexer](indexer.md#the-indexer) that `hw` runs. `hw` takes the one of your `PATH`, and else downloads it |
| The systemd of your user | `systemd` | Runs the indexer in the background. Without it, you run [`runindexer`](indexer.md#hw-runindexer) yourself |

A desktop system has `less` and the certificates already. A container or a
minimal system may not:

```console
sudo apt install less ca-certificates
```

## An `hw` for another computer

The `hw` of `stack install` loads three C libraries when it starts:
secp256k1, zlib and GMP. A copy of that file does not start on a computer
that lacks one of them, or has another version of it. For an `hw` to carry to
another computer, such as the
[offline computer](quick-start.md#signing-on-an-offline-computer), build one that has the
three libraries inside:

```console
scripts/static-build.sh
```

The script needs the same packages as the build. On Debian and Ubuntu,
`libsecp256k1-dev`, `zlib1g-dev` and `libgmp-dev` hold the form of each
library that goes into `hw`.

The script writes `dist-static/hw`, and `scripts/static-build.sh DIRECTORY`
writes `DIRECTORY/hw`. Each run compiles all of `hw`, which takes a few
minutes. The script fails if the new `hw` still loads one of the libraries,
or if it does not bind its calls into glibc when it starts (`BIND_NOW`, which
`package.yaml` asks of the linker).
Its last line says where the file runs:

```console
Built /home/you/haskoin-wallet/dist-static/hw: it runs on Linux with glibc 2.43 or later, and needs no other library.
```

This `hw` still loads the C library of the system, glibc, which the usual
Linux distributions have. Alpine Linux has another one, and does not run it.
The file runs on a computer with the glibc of that line or a later one, and
the same kind of processor. `ldd --version` prints the glibc of a computer.
The version in that line depends on the system that built `hw`, so build on
a system as old as the oldest one that must run `hw`.

The system does not update a library that is inside `hw`. When secp256k1,
zlib or GMP gets a security fix, build `hw` again.

[podman]: https://podman.io
[Stack]: https://docs.haskellstack.org
[GHCup]: https://www.haskell.org/ghcup/
[Stack install]: https://docs.haskellstack.org/en/stable/install_and_upgrade/
[libsecp256k1]: https://github.com/bitcoin-core/secp256k1
