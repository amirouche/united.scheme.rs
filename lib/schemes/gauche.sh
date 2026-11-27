# Gauche: https://practical-scheme.net/gauche/
#
# Building from git needs an installed Gauche, so gauche@git
# bootstraps with gauche@stable.
gauche_stable=0.9.15
gauche_sha256=3643e27bc7c8822cfd6fb2892db185f658e8e364938bc2ccfcedb239e35af783
gauche_url=https://github.com/shirok/Gauche

gauche_install() {
    if [ "$1" = stable ]; then
        united_tarball "$gauche_url/releases/download/release$(echo "$gauche_stable" | tr . _)/Gauche-$gauche_stable.tgz" \
            "$gauche_sha256"
        cd "Gauche-$gauche_stable" || exit 1
    else
        united_step "install gauche@stable to bootstrap" united_require gauche@stable
        PATH=$UNITED_PREFIX/gauche/stable/bin:$PATH
        export PATH
        united_step "clone" united_git_clone "$gauche_url" src
        cd src || exit 1
        united_step "generate" ./DIST gen
    fi
    united_step "configure" ./configure --prefix="$UNITED_ROOT"
    united_step "build" united_make -j"$(united_jobs)"
    united_step "install" united_make install
    if [ "$1" = stable ]; then
        united_mark_installed "$gauche_stable"
    else
        united_mark_installed "$(united_git_version)"
    fi
}

gauche_run() { "$UNITED_ROOT/bin/gosh" "$@"; }

gauche_exec() {
    eval "set -- $(united_dir_words -I) \"\$UNITED_PROGRAM\" \"\$@\""
    gauche_run -r7 "$@"
}

gauche_repl() {
    eval "set -- $(united_dir_words -I)"
    gauche_run -r7 "$@"
}

gauche_version() { gauche_run -V; }
