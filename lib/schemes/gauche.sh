# Gauche: https://practical-scheme.net/gauche/
#
# Building from git needs an installed Gauche, so gauche@git
# bootstraps with gauche@stable.
united_scheme_gauche_stable=0.9.15
united_scheme_gauche_sha256=3643e27bc7c8822cfd6fb2892db185f658e8e364938bc2ccfcedb239e35af783
united_scheme_gauche_url=https://github.com/shirok/Gauche

united_scheme_gauche_install() {
    if [ "$1" = stable ]; then
        united_net_tarball_fetch_and_unpack "$united_scheme_gauche_url/releases/download/release$(echo "$united_scheme_gauche_stable" | tr . _)/Gauche-$united_scheme_gauche_stable.tgz" \
            "$united_scheme_gauche_sha256"
        cd "Gauche-$united_scheme_gauche_stable" || exit 1
    else
        united_build_step_run "install gauche@stable to bootstrap" united_install_spec_ensure gauche@stable
        PATH=$UNITED_PREFIX/gauche/stable/bin:$PATH
        export PATH
        united_build_step_run "clone" united_net_git_clone "$united_scheme_gauche_url" src
        cd src || exit 1
        united_build_step_run "generate" ./DIST gen
    fi
    united_build_step_run "configure" ./configure --prefix="$UNITED_ROOT"
    united_build_step_run "build" united_host_make_run -j"$(united_host_jobs_print)"
    united_build_step_run "install" united_host_make_run install
    if [ "$1" = stable ]; then
        united_install_scheme_mark "$united_scheme_gauche_stable"
    else
        united_install_scheme_mark "$(united_build_git_print_version)"
    fi
}

united_scheme_gauche_run() { "$UNITED_ROOT/bin/gosh" "$@"; }

united_scheme_gauche_exec() {
    eval "set -- $(united_text_dirs_print_words -I) \"\$UNITED_PROGRAM\" \"\$@\""
    united_scheme_gauche_run -r7 "$@"
}

united_scheme_gauche_repl() {
    eval "set -- $(united_text_dirs_print_words -I)"
    united_scheme_gauche_run -r7 "$@"
}

united_scheme_gauche_version() { united_scheme_gauche_run -V; }
