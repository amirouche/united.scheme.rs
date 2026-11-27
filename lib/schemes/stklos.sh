# STklos: https://stklos.net/
stklos_stable=2.10
stklos_sha256=6dbf0345f92048fec6133ad6e55d71d0be3b776d58174b087ed08f7c4b2ea041
stklos_url=https://github.com/egallesio/STklos

stklos_install() {
    if [ "$1" = stable ]; then
        united_tarball "https://stklos.net/download/stklos-$stklos_stable.tar.gz" "$stklos_sha256"
        cd "stklos-$stklos_stable" || exit 1
    else
        united_step "clone" united_git_clone "$stklos_url" src
        cd src || exit 1
        united_step "autoreconf" autoreconf -vif
    fi
    # STklos's C predates C23, the default of GCC 15.
    united_step "configure" ./configure --prefix="$UNITED_ROOT" \
        CFLAGS="${CFLAGS:--g -O2} -std=gnu17"
    # Sub-makes call the system make, which on the BSDs rejects GNU
    # make's jobserver flags: build serially there.
    case $(uname -s) in
        *BSD|DragonFly) united_step "build" united_make ;;
        *) united_step "build" united_make -j"$(united_jobs)" ;;
    esac
    united_step "install" united_make install
    if [ "$1" = stable ]; then
        united_mark_installed "$stklos_stable"
    else
        united_mark_installed "$(united_git_version)"
    fi
}

stklos_run() { "$UNITED_ROOT/bin/stklos" "$@"; }

stklos_exec() {
    eval "set -- $(united_dir_words -I) -f \"\$UNITED_PROGRAM\" \"\$@\""
    stklos_run "$@"
}

stklos_repl() {
    eval "set -- $(united_dir_words -I)"
    stklos_run "$@"
}

stklos_version() { stklos_run --version; }
