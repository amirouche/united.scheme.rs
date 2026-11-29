# Larceny: https://larcenists.org/
#
# Stable installs the prebuilt native binaries, available for x86-64
# Linux and Apple silicon macOS. Building from source (larceny@git)
# is not supported yet.
united_scheme_larceny_stable=2.0
united_scheme_larceny_sha256_linux=be7335dad6ec487f804fc1107a2bced27a4867ac1c1de88e84df5c3e83754386
united_scheme_larceny_sha256_macos=5aec34b3aa949a4f592b006da2d1c681ff43b2af0d0e16e1ccb7ee2520392360
united_scheme_larceny_url=https://github.com/larcenists/larceny

united_scheme_larceny_explain_unsupported_channel() {
    if [ "$1" != stable ]; then
        echo "building Larceny from git is not supported yet"
        return 0
    fi
    if united_host_libc_check_musl; then
        echo "the Linux binaries need glibc, this system uses musl"
        return 0
    fi
    case $(uname -s)-$(uname -m) in
        Linux-x86_64|Darwin-arm64) return 1 ;;
    esac
    echo "binaries exist for x86-64 Linux and Apple silicon macOS only"
}

united_scheme_larceny_install() {
    # --force gets past the unsupported hook: there is still only the
    # stable release, as binaries for two platforms.
    if [ "$1" != stable ]; then
        united_ui_error_print "larceny: only stable can be installed"
        return 1
    fi
    case $(uname -s)-$(uname -m) in
        Linux-x86_64)
            united_scheme_larceny_name=larceny-$united_scheme_larceny_stable-bin-native-x86-linux
            united_scheme_larceny_sum=$united_scheme_larceny_sha256_linux ;;
        Darwin-arm64)
            united_scheme_larceny_name=larceny-$united_scheme_larceny_stable-bin-native-ARM-macosx
            united_scheme_larceny_sum=$united_scheme_larceny_sha256_macos ;;
        *)
            united_ui_error_print "larceny: no binaries for $(uname -s) $(uname -m)"
            return 1 ;;
    esac
    united_net_tarball_fetch_and_unpack "$united_scheme_larceny_url/releases/download/v$united_scheme_larceny_stable/$united_scheme_larceny_name.tgz" "$united_scheme_larceny_sum"
    # -p: keep times, or the compiled .fasl files look stale.
    united_build_step_run "install" cp -Rp "$united_scheme_larceny_name/." "$UNITED_ROOT/"
    united_install_scheme_mark "$united_scheme_larceny_stable"
}

united_scheme_larceny_run() { "$UNITED_ROOT/larceny" "$@"; }

united_scheme_larceny_exec() {
    if [ -n "$UNITED_DIRS" ]; then
        united_scheme_larceny_run --r7rs --path "$UNITED_DIRS" --program "$UNITED_PROGRAM" -- "$@"
    else
        united_scheme_larceny_run --r7rs --program "$UNITED_PROGRAM" -- "$@"
    fi
}

united_scheme_larceny_repl() {
    if [ -n "$UNITED_DIRS" ]; then
        united_scheme_larceny_run --r7rs --path "$UNITED_DIRS"
    else
        united_scheme_larceny_run --r7rs
    fi
}

united_scheme_larceny_version() { united_scheme_larceny_run --version; }
