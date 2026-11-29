# united.scheme.rs

<div align="center">
 · Frontend for several Scheme implementations · One CLI, many schemes ·
</div>

<div align="center">
· The best ui/ux to build portable Scheme libraries ·
</div>

<br/>

<div align="center">
  <img src="hero.png" />
</div>

`united` installs Scheme implementations side by side and runs your
library's checks on each of them. It is a POSIX shell script for Linux,
the BSDs and macOS; it builds each Scheme from source (Larceny comes as
upstream's binaries) into one prefix, without root once the system
dependencies are installed.

It knows 14: chez, chibi, chicken, cyclone, gambit, gauche, gerbil,
guile, larceny, loko, mit, racket, sagittarius and stklos, each as the
latest stable release or from upstream git. Not every one runs on every
platform: see [docs/support.md](docs/support.md).

## Getting started

Install the system packages for the Schemes you want (here with apt;
`united deps` prints the list for your system), then build them:

```sh
git clone https://github.com/amirouche/united.scheme.rs.git
cd united.scheme.rs
sudo apt-get install $(./united deps chibi chez chicken)
./united install chibi chez chicken
./united chibi exec tests/passing/ tests/passing/hello.scm -- azul 2006
./united all check tests/passing/
```

`./united shell` starts your shell with `united` and the installed
Schemes on `PATH`.

If a build fails, `united` prints the end of the log, the system
packages to install, and where to report the problem.

## Usage

```
united shell [-- COMMAND ...]       start $SHELL (or COMMAND) with united on PATH
united available [--all | CHANNEL]  list the Schemes this machine supports
united installed                    list installed Schemes
united install [--force] SCHEME[@CHANNEL] ...
                                    build and install (CHANNEL: stable, git)
united prefix                       print the install prefix
united os                           print the detected OS family
united deps [SCHEME ...]            print the system packages to build them
united SCHEME[@CHANNEL] exec [DIRECTORY ...] PROGRAM [-- ARGUMENT ...]
united SCHEME[@CHANNEL] repl [DIRECTORY ...]
united SCHEME[@CHANNEL] check [DIRECTORY ...]
united SCHEME[@CHANNEL] version
united SCHEME[@CHANNEL] run [ARGUMENT ...]   run the raw implementation
united all check [DIRECTORY ...]
```

| Variable | Meaning |
|---|---|
| `UNITED_PREFIX` | install prefix (default `~/.local/opt/united`) |
| `UNITED_JOBS` | parallel build jobs (default: number of CPUs) |
| `UNITED_VERBOSE` | if set, show build output as well as logging it |
| `UNITED_KEEP_BUILD` | if set, keep build trees under the prefix |

Installs live in `PREFIX/SCHEME/CHANNEL/`, shared by all projects, with
commands `SCHEME` and `SCHEME-git` in `PREFIX/bin`. Generated and
compiled files go to `.united/` in the current directory. Installing
again replaces an install, and keeps the old one if the build fails.
There is no uninstall command: delete `PREFIX/SCHEME`.

`install` refuses a Scheme it does not support on your system, and says
why. `--force` tries anyway; it does not make the build work.

## Checks

`check` finds the `define-library` forms in the `.sld` files under the
directories, and runs every export whose name starts with `~check-`. A
check fails when it raises or returns `#f`, and so does a run that
finds no checks. `tests/passing/` is a small example.

### What a portable library needs

One `.sld` file is not enough for every implementation:

| Implementation | Requirement |
|---|---|
| chez | does not read `define-library`: add an R6RS `NAME.chezscheme.sls` beside `NAME.sld`, with the same name and exports |
| guile | `include` is resolved against the load path: use `include-from-path` with the path from the directory, under `cond-expand` |
| stklos 2.10 | the same: add a `NAME.stk` that includes the path from the directory |

`tests/passing/united/` shows all three around one `body.scm`. A library
without `include` needs only the Chez file.

Where `united` differs from the implementation you get elsewhere:

- **Guile is patched** to accept `(rename FROM TO)` in exports. A
  library that renames an export passes here and fails on an unpatched
  Guile.
- **Racket** libraries are loaded through generated `.rkt` files, and
  **Gerbil** ones through generated `.ss` files, in `.united/`.
- **Gerbil** `exec` cannot pass arguments to a program.
- **MIT** and **Gerbil**: `(command-line)` includes the implementation's
  own arguments.

## System dependencies

The packages are listed per system in [deps/](deps/): `deps/base` for
every build, plus `deps/SCHEME`. Each file says which of its lines have
been verified. `united deps SCHEME ...` prints the packages for the
system you are on:

| System (`united os`) | Install with |
|---|---|
| debian (and Ubuntu) | `apt-get install` |
| fedora | `dnf install` |
| alpine | `apk add` |
| arch | `pacman -S --needed` |
| suse | `zypper install` |
| macos | `brew install`, after `xcode-select --install` |
| freebsd | `pkg install` |
| openbsd | `pkg_add` |
| netbsd | `pkgin install` |

Downloads are checked against SHA-256 sums pinned in `lib/schemes/`.
Chicken's is the one its project publishes; Guile's was taken from a
tarball whose signature verified; the others were computed from a first
download, so they detect later changes only. Sources fetched with git
are pinned by tag, or not at all for the git channels.

## One file

`tools/bundle.sh` writes `dist/united.sh`, all of `united` in a single
file that needs nothing beside it:

```sh
tools/bundle.sh
sh dist/united.sh help
```

It is generated: change the sources, not that file.

## Container image

The image holds every stable Scheme that `united` supports on Debian
(amd64), a C compiler, and none of the other build dependencies. Build
it, then check the libraries in the current directory:

```sh
docker build -t united .
docker run --rm -v "$PWD:/work" united united all check .
```

The `container` workflow, run by hand, publishes it as
`ghcr.io/amirouche/united.scheme.rs`. Checks write `.united/` into the
mounted directory, owned by the container's user (root by default).
