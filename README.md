# united.scheme.rs

<div align="center">
 · Frontend for several Scheme implementations · One CLI, many schemes ·
</div>

<div align="center">
· The best ui/ux to build portable Scheme libraries ·
</div>

<div align="center">
 · All around finest competition in software engineering ·
</div>

<br/>

<div align="center">
  <img src="https://raw.githubusercontent.com/amirouche/united.scheme.rs/hello-schemer/logo.png" />
</div>

## Usage with container

With your favorite container CLI:

1. pull the image;
2. create a container from the image;
3. enter inside the container;

Inside the container a command called `united` can be used to achieve
what is described in the next section.

## Usage

To get united as one file, to copy elsewhere or fork, run
`tools/bundle.sh`: it writes `dist/united.sh`, which needs nothing
beside it (`sh united.sh help`). It is generated: change the sources,
not that file.

`united` is a POSIX shell script, meant to run with any `sh` on Linux,
the BSDs and macOS. CI builds and tests chibi, chez and chicken on
Debian and Ubuntu (dash), Fedora (bash), Alpine (busybox ash), macOS
arm64 and FreeBSD; see `.github/workflows/check.yaml` and
`tests/ci.sh`.

```
united shell [-- COMMAND ...]
united available
united installed
united install SCHEME[@CHANNEL] ...      # CHANNEL: stable (default) or git
united prefix
united SCHEME[@CHANNEL] exec [DIRECTORY ...] PROGRAM [-- ARGUMENT ...]
united SCHEME[@CHANNEL] repl [DIRECTORY ...]
united SCHEME[@CHANNEL] check [DIRECTORY ...]
united SCHEME[@CHANNEL] version
united all check [DIRECTORY ...]
```

Schemes are installed under `$UNITED_PREFIX` (default
`~/.local/opt/united`), shared by all projects, as
`PREFIX/SCHEME/CHANNEL/`. Inside `united shell`, each install is on
`PATH` as `SCHEME` or `SCHEME-git`. Generated and compiled files go to
`.united/` in the current directory.

`check` runs every exported procedure whose name starts with `~check-`
in the `define-library` forms found under the directories. A check
fails when it raises or returns `#f`.

## Getting started

```sh
git clone https://github.com/amirouche/united.scheme.rs.git
cd united.scheme.rs/
./united shell
united install chibi chez chicken
united chibi exec tests/passing/ tests/passing/hello.scm -- azul 2006
united all check tests/passing/
```

If a build fails, `united` prints the end of the log, the system
packages to install for your OS, and where to report the problem.
