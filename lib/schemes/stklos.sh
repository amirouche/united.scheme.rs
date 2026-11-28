# STklos: https://stklos.net/
united_scheme_stklos_stable=2.10
united_scheme_stklos_sha256=6dbf0345f92048fec6133ad6e55d71d0be3b776d58174b087ed08f7c4b2ea041
united_scheme_stklos_url=https://github.com/egallesio/STklos

united_scheme_stklos_install() {
    if [ "$1" = stable ]; then
        united_net_tarball_fetch_and_unpack "https://stklos.net/download/stklos-$united_scheme_stklos_stable.tar.gz" "$united_scheme_stklos_sha256"
        cd "stklos-$united_scheme_stklos_stable" || exit 1
    else
        united_build_step_run "clone" united_net_git_clone "$united_scheme_stklos_url" src
        cd src || exit 1
        united_build_step_run "autoreconf" autoreconf -vif
    fi
    # STklos's C predates C23, the default of GCC 15.
    united_build_step_run "configure" ./configure --prefix="$UNITED_ROOT" \
        CFLAGS="${CFLAGS:--g -O2} -std=gnu17"
    # Sub-makes call the system make, which on the BSDs rejects GNU
    # make's jobserver flags: build serially there.
    case $(uname -s) in
        *BSD|DragonFly) united_build_step_run "build" united_host_make_run ;;
        *) united_build_step_run "build" united_host_make_run -j"$(united_host_jobs_print)" ;;
    esac
    united_build_step_run "install" united_host_make_run install
    if [ "$1" = stable ]; then
        united_install_scheme_mark "$united_scheme_stklos_stable"
    else
        united_install_scheme_mark "$(united_build_git_print_version)"
    fi
}

united_scheme_stklos_run() { "$UNITED_ROOT/bin/stklos" "$@"; }

united_scheme_stklos_exec() {
    eval "set -- $(united_text_dirs_print_words -I) -f \"\$UNITED_PROGRAM\" \"\$@\""
    united_scheme_stklos_run "$@"
}

united_scheme_stklos_repl() {
    eval "set -- $(united_text_dirs_print_words -I)"
    united_scheme_stklos_run "$@"
}

united_scheme_stklos_version() { united_scheme_stklos_run --version; }
