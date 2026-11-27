# chibi-scheme: https://github.com/ashinn/chibi-scheme
chibi_stable=0.12
chibi_url=https://github.com/ashinn/chibi-scheme

chibi_install() {
    if [ "$1" = stable ]; then
        united_step "clone $chibi_stable" united_git_clone "$chibi_url" src "$chibi_stable"
    else
        united_step "clone" united_git_clone "$chibi_url" src
    fi
    cd src || exit 1
    united_step "build" united_make -j"$(united_jobs)" PREFIX="$UNITED_ROOT"
    united_step "install" united_make PREFIX="$UNITED_ROOT" install
    if [ "$1" = stable ]; then
        united_mark_installed "$chibi_stable"
    else
        united_mark_installed "git-$(git rev-parse --short HEAD)"
    fi
}

chibi_run() {
    LD_LIBRARY_PATH=$UNITED_ROOT/lib${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH} \
    DYLD_LIBRARY_PATH=$UNITED_ROOT/lib${DYLD_LIBRARY_PATH:+:$DYLD_LIBRARY_PATH} \
        "$UNITED_ROOT/bin/chibi-scheme" "$@"
}

chibi_exec() {
    eval "set -- $(united_dir_words -I) \"\$UNITED_PROGRAM\" \"\$@\""
    chibi_run "$@"
}

chibi_repl() {
    eval "set -- $(united_dir_words -I)"
    chibi_run "$@"
}

chibi_version() { chibi_run -V; }
