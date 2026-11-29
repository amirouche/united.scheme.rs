#!/bin/sh
# Second stage of the image: install what runtime-packages.sh listed.
set -eu

apt-get update -q
# shellcheck disable=SC2046
apt-get install -qy --no-install-recommends $(cat "$UNITED_PREFIX/runtime-packages")
rm -rf /var/lib/apt/lists/* /var/cache/apt/*
