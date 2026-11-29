#!/bin/sh
# First stage of the image: install every stable Scheme this system
# supports into $UNITED_PREFIX, with `united` already on PATH.
set -eu

apt-get update -q
# shellcheck disable=SC2046
apt-get install -qy --no-install-recommends $(united deps $(united available))
# shellcheck disable=SC2046
united install $(united available) || {
    tail -n 50 "$UNITED_PREFIX"/log/*.log
    exit 1
}
rm -rf "$UNITED_PREFIX/log" "$UNITED_PREFIX/build"
sh "$(dirname "$0")/runtime-packages.sh" "$UNITED_PREFIX" >"$UNITED_PREFIX/runtime-packages"
