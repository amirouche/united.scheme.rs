# Platform support

What has actually been run. "Pass" means: built from source (or
installed from upstream's binaries, for Larceny), then
`tests/selftest.sh`, which checks one library that must pass and two
checks that must fail.

## Stable channels

CI run [46185882731](https://github.com/amirouche/united.scheme.rs/actions/runs/46185882731),
commit `2f7a2a5`, 2026-11-28. Linux is x86-64, FreeBSD amd64. Images
named `latest` or `stable` move: the versions are those of that run
(Alpine's is the one its image had in a local check the same day:
3.24). `—` means united refuses to install it there, unless you pass
`install --force`.

| Scheme | Debian 13 | Ubuntu 24.04 | Fedora 45 | Alpine | macOS arm64 | FreeBSD 15.1 |
|---|---|---|---|---|---|---|
| chez | pass | pass | pass | pass | pass | pass |
| chibi | pass | pass | pass | pass | pass | pass |
| chicken | pass | pass | pass | pass | pass | pass |
| cyclone | pass | pass | pass | pass | pass | pass |
| gambit | pass | pass | pass | pass | pass | pass |
| gauche | pass | pass | pass | pass | pass | pass |
| gerbil | pass | pass | pass | pass | — | — |
| guile | pass | pass | pass | pass | pass | pass |
| larceny | pass | pass | pass | — | pass | — |
| loko | pass | pass | pass | — | — | — |
| mit | pass | pass | pass | pass | — | — |
| racket | pass | pass | pass | pass | pass | pass |
| sagittarius | pass | pass | pass | pass | pass | pass |
| stklos | pass | pass | pass | pass | pass | pass |

Why `—`:

| Scheme | Reason united gives |
|---|---|
| gerbil, not Linux | only recommended on Linux: elsewhere its build is very slow or does not finish |
| larceny | binaries exist for x86-64 Linux and Apple silicon macOS only, and the Linux ones need glibc |
| loko | runs on x86-64 Linux only, and the prebuilt Akku it needs requires glibc |
| mit | supported on Linux (x86-64, aarch64) and Intel macOS only |

Gerbil did build and pass on macOS arm64 in that run, in about 170
minutes; it was marked unsupported there afterwards, and CI no longer
builds it outside Linux. On FreeBSD it was still building after six
hours in an emulated VM.

The single file made by `tools/bundle.sh` is tested in the same run on
Debian and Alpine, with chibi and guile.

## Git channels

Checked by hand in Linux chroots on 2026-11-28, not by that CI run.
The weekly and manual CI runs build git channels only once the
workflow is on the default branch.

| Scheme | Debian 13 | Ubuntu, Fedora, Alpine | macOS, FreeBSD |
|---|---|---|---|
| chibi | pass | pass | not run |
| chez, chicken, cyclone, gambit, gauche, gerbil, guile, loko, mit, sagittarius, stklos | pass | not run | not run |
| larceny | — building from git is not supported yet | — | — |
| racket | — fails on an invalid entry in Racket's PLaneT package catalog | — | — |

The Gerbil, Loko and MIT restrictions above apply to their git channels
too.

## Allowed but never run

united will try these; nobody has:

- Linux on other than x86-64 (MIT's aarch64 download and its checksum
  have never been used);
- MIT on Intel macOS;
- Arch, openSUSE, OpenBSD and NetBSD: `deps/` has package lists for
  them, none verified, and none at all for Cyclone. Gerbil is refused
  on OpenBSD and NetBSD.
