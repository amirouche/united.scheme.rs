#!/bin/sh
# docker/test.sh IMAGE: every supported stable Scheme is installed in
# IMAGE and passes the self test there.
set -eu
cd "$(dirname "$0")/.."
docker run --rm -v "$PWD/tests:/src/tests:ro" -w /src -e UNITED=/usr/local/bin/united "$1" sh -c '
    [ "$(united installed | wc -l)" -eq "$(united available | wc -l)" ] \
        || { echo "missing from the image:"; united installed; exit 1; }
    sh tests/selftest.sh'
