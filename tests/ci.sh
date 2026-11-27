#!/bin/sh
# CI entry point, also usable locally:
#
#   tests/ci.sh [--deps] [SPEC ...]     (default SPEC: chibi chez chicken)
#
# --deps installs the system packages from deps/ first, without
# prompting: run it as root, or on macOS with Homebrew.
set -eu
cd "$(dirname "$0")/.."

deps=
if [ "${1:-}" = --deps ]; then
    deps=yes
    shift
fi
[ $# -gt 0 ] || set -- chibi chez chicken

if [ -n "$deps" ]; then
    schemes=
    for spec in "$@"; do
        schemes="$schemes ${spec%%@*}"
    done
    # shellcheck disable=SC2086
    packages=$(./united deps $schemes)
    os=$(./united os)
    echo "* Installing system packages for $os: $packages"
    # shellcheck disable=SC2086
    case $os in
        debian) apt-get update -q && apt-get install -qy --no-install-recommends $packages ;;
        fedora) dnf install -qy $packages ;;
        alpine) apk add --no-cache $packages ;;
        arch) pacman -Sy --needed --noconfirm $packages ;;
        suse) zypper --non-interactive install $packages ;;
        macos) brew install $packages ;;
        freebsd) pkg install -y $packages ;;
        openbsd) pkg_add -I $packages ;;
        netbsd) pkgin -y install $packages ;;
        *) echo "ci: no package manager known for $os" >&2; exit 1 ;;
    esac
fi

echo "* $(uname -srm), sh: $(readlink /bin/sh 2>/dev/null || echo /bin/sh)"
./united install "$@"
tests/selftest.sh
