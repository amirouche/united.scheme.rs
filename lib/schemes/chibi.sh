# chibi-scheme: https://github.com/ashinn/chibi-scheme
united_scheme_chibi_stable=0.12
united_scheme_chibi_url=https://github.com/ashinn/chibi-scheme

united_scheme_chibi_install() {
    if [ "$1" = stable ]; then
        united_build_step_run "clone $united_scheme_chibi_stable" united_net_git_clone "$united_scheme_chibi_url" src "$united_scheme_chibi_stable"
    else
        united_build_step_run "clone" united_net_git_clone "$united_scheme_chibi_url" src
    fi
    cd src || exit 1
    united_build_step_run "build" united_host_make_run -j"$(united_host_jobs_print)" PREFIX="$UNITED_ROOT"
    united_build_step_run "install" united_host_make_run PREFIX="$UNITED_ROOT" install
    if [ "$1" = stable ]; then
        united_install_scheme_mark "$united_scheme_chibi_stable"
    else
        united_install_scheme_mark "git-$(git rev-parse --short HEAD)"
    fi
}

united_scheme_chibi_run() {
    LD_LIBRARY_PATH=$UNITED_ROOT/lib${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH} \
    DYLD_LIBRARY_PATH=$UNITED_ROOT/lib${DYLD_LIBRARY_PATH:+:$DYLD_LIBRARY_PATH} \
        "$UNITED_ROOT/bin/chibi-scheme" "$@"
}

united_scheme_chibi_exec() {
    eval "set -- $(united_text_dirs_print_words -I) \"\$UNITED_PROGRAM\" \"\$@\""
    united_scheme_chibi_run "$@"
}

united_scheme_chibi_repl() {
    eval "set -- $(united_text_dirs_print_words -I)"
    united_scheme_chibi_run "$@"
}

united_scheme_chibi_version() { united_scheme_chibi_run -V; }
