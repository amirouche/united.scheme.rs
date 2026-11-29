#!/bin/sh
# runtime-packages.sh PREFIX: print the Debian packages the final image
# needs to run what is under PREFIX.
set -eu

{
    # Compiling programs: chicken, cyclone and gambit call the C
    # compiler, and cyclone links Concurrency Kit.
    printf '%s\n' gcc libc6-dev libck-dev
    # Loaded at run time, so ldd does not see it: Racket's TLS.
    printf '%s\n' libssl3t64 ca-certificates
    # Packages of the shared libraries every binary under PREFIX links.
    find "$1" -type f -exec sh -c '
        for file; do
            if head -c 4 "$file" | grep -q ELF; then ldd "$file" 2>/dev/null || true; fi
        done' sh {} + |
        sed -n "s/.* => \(\/[^ ]*\) .*/\1/p" | grep -v "^$1/" | sort -u |
        while IFS= read -r library; do
            # With a merged /usr, dpkg may know either path.
            dpkg -S "$(readlink -f "$library")" 2>/dev/null || dpkg -S "$library"
        done | sed 's/:.*//'
} | sort -u
