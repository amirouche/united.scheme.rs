# Larceny: https://larcenists.org/
#
# Stable installs the prebuilt native binaries, available for x86-64
# Linux and Apple silicon macOS. Building from source (larceny@git)
# is not supported yet.
larceny_stable=2.0
larceny_sha256_linux=be7335dad6ec487f804fc1107a2bced27a4867ac1c1de88e84df5c3e83754386
larceny_sha256_macos=5aec34b3aa949a4f592b006da2d1c681ff43b2af0d0e16e1ccb7ee2520392360
larceny_url=https://github.com/larcenists/larceny

larceny_unsupported() {
    if [ "$1" != stable ]; then
        echo "building Larceny from git is not supported yet"
        return 0
    fi
    if united_musl; then
        echo "the Linux binaries need glibc, this system uses musl"
        return 0
    fi
    case $(uname -s)-$(uname -m) in
        Linux-x86_64|Darwin-arm64) return 1 ;;
    esac
    echo "binaries exist for x86-64 Linux and Apple silicon macOS only"
}

larceny_install() {
    case $(uname -s)-$(uname -m) in
        Linux-x86_64)
            larceny_name=larceny-$larceny_stable-bin-native-x86-linux
            larceny_sum=$larceny_sha256_linux ;;
        Darwin-arm64)
            larceny_name=larceny-$larceny_stable-bin-native-ARM-macosx
            larceny_sum=$larceny_sha256_macos ;;
    esac
    united_tarball "$larceny_url/releases/download/v$larceny_stable/$larceny_name.tgz" "$larceny_sum"
    # -p: keep times, or the compiled .fasl files look stale.
    united_step "install" cp -Rp "$larceny_name/." "$UNITED_ROOT/"
    united_mark_installed "$larceny_stable"
}

larceny_run() { "$UNITED_ROOT/larceny" "$@"; }

larceny_exec() {
    if [ -n "$UNITED_DIRS" ]; then
        larceny_run --r7rs --path "$UNITED_DIRS" --program "$UNITED_PROGRAM" -- "$@"
    else
        larceny_run --r7rs --program "$UNITED_PROGRAM" -- "$@"
    fi
}

larceny_repl() {
    if [ -n "$UNITED_DIRS" ]; then
        larceny_run --r7rs --path "$UNITED_DIRS"
    else
        larceny_run --r7rs
    fi
}

larceny_version() { larceny_run --version; }
