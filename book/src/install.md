# Installing Graphix

## Prebuilt Binaries

Tagged releases publish prebuilt `graphix` archives on
[GitHub Releases](https://github.com/graphix-lang/graphix/releases) for Linux
(`x86_64`) and macOS (`aarch64`). These can be extracted directly onto your
`PATH` or installed via tools such as `mise` without building from source.

## Building From Source

To install the Graphix shell from source you need a Rust build environment
([rustup](https://www.rust-lang.org/tools/install)) and the platform libraries
below. Once those are installed, run:

```bash
cargo install graphix-shell
```

That builds the `graphix` command and installs it in `~/.cargo/bin`.

### Linux Prerequisites

#### Debian/Ubuntu

- `clang`
- `libkrb5-dev`
- `libssl-dev`
- `pkg-config`

#### Fedora

- `clang-devel`
- `krb5-devel`
- `openssl-devel`
- `pkgconf-pkg-config`

### macOS Prerequisites

Install Kerberos, OpenSSL, and `pkgconf` with Homebrew and point `pkg-config`
at them:

```bash
brew install krb5 openssl@3 pkgconf
export OPENSSL_DIR="$(brew --prefix openssl@3)"
export PKG_CONFIG_PATH="$(brew --prefix openssl@3)/lib/pkgconfig:$(brew --prefix krb5)/lib/pkgconfig"
```

### Windows

Windows works out of the box once the standard Rust toolchain prerequisites
(Visual Studio Build Tools) are installed.

## Netidx

Graphix uses netidx to import and export data streams (`sys::net`). Without a
netidx configuration, `graphix` defaults to an in-process, internal-only mode.
To let separate local Graphix processes communicate with each other without
writing a config file, pass `--local-resolver` (see [The Graphix Shell](./shell.md#netidx-options)).

For multi-machine setups, authentication, or custom resolver configurations,
see the [netidx book](https://netidx.github.io/netidx-book).
