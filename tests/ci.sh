#!/bin/sh
# CI entry point, also usable locally:
#
#   tests/ci.sh [--deps] [--git] [SCHEME[@CHANNEL] ...]
#
# Installs the given Schemes (default: every one), skipping those this
# machine does not support, then runs tests/selftest.sh. --git adds
# the git channel of each SCHEME given without one.
#
# --deps installs the system packages from deps/ first, without
# prompting: run it as root, or on macOS with Homebrew.
set -eu
cd "$(dirname "$0")/.."
# The united under test: UNITED may name a generated single file.
UNITED=${UNITED:-./united}
export UNITED

deps=
git=
while [ $# -gt 0 ]; do
    case $1 in
        --deps) deps=yes ;;
        --git) git=yes ;;
        *) break ;;
    esac
    shift
done
# shellcheck disable=SC2046
[ $# -gt 0 ] || set -- $("$UNITED" available --all)

# Keep the specs this machine supports.
supported() {
    "$UNITED" available "$2" | grep -x "$1" >/dev/null
}
specs=
schemes=
for spec in "$@"; do
    case $spec in
        *@*) scheme=${spec%%@*}; channels=${spec#*@} ;;
        *) scheme=$spec; channels="stable${git:+ git}" ;;
    esac
    for channel in $channels; do
        if supported "$scheme" "$channel"; then
            specs="$specs $scheme@$channel"
            schemes="$schemes $scheme"
        else
            echo "* skip $scheme@$channel: not supported on this machine"
        fi
    done
done
if [ -z "$specs" ]; then
    echo "* nothing to do on this machine"
    exit 0
fi

if [ -n "$deps" ]; then
    # shellcheck disable=SC2086
    packages=$("$UNITED" deps $schemes)
    os=$("$UNITED" os)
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
failed=
# shellcheck disable=SC2086
"$UNITED" install $specs || failed=yes
# Report on whatever did install, even if something failed.
tests/selftest.sh || failed=yes
[ -z "$failed" ]
