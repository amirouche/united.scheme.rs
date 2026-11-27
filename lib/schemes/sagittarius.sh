# Sagittarius: https://github.com/ktakashi/sagittarius-scheme
#
# Building from git needs an installed Sagittarius, so sagittarius@git
# bootstraps with sagittarius@stable.
sagittarius_stable=0.9.15
sagittarius_sha256=945f1cf4b4bba4973e996f460e3ade9844314772ce9dc0b29ca51abc5bdaa1b1
sagittarius_url=https://github.com/ktakashi/sagittarius-scheme
sagittarius_requires=cmake

sagittarius_install() {
    if [ "$1" = stable ]; then
        united_tarball "$sagittarius_url/releases/download/v$sagittarius_stable/sagittarius-$sagittarius_stable.tar.gz" \
            "$sagittarius_sha256"
        cd "sagittarius-$sagittarius_stable" || exit 1
    else
        united_step "install sagittarius@stable to bootstrap" united_require sagittarius@stable
        PATH=$UNITED_PREFIX/sagittarius/stable/bin:$PATH
        export PATH
        united_step "clone" united_git_clone "$sagittarius_url" src
        cd src || exit 1
        united_step "generate" sh dist.sh gen
    fi
    # Sagittarius defines its own roundeven, which C23, the default of
    # GCC 15, declares in math.h.
    united_step "configure" env CFLAGS="${CFLAGS:-} -std=gnu17" \
        cmake . -DCMAKE_INSTALL_PREFIX="$UNITED_ROOT"
    united_step "build" united_make -j"$(united_jobs)"
    united_step "install" united_make install
    if [ "$1" = stable ]; then
        united_mark_installed "$sagittarius_stable"
    else
        united_mark_installed "$(united_git_version)"
    fi
}

# Sagittarius caches compiled libraries; keep the cache per project.
sagittarius_run() {
    LD_LIBRARY_PATH=$UNITED_ROOT/lib${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH} \
    SAGITTARIUS_CACHE_DIR=${UNITED_WORK:-$HOME/.sagittarius}/cache \
        "$UNITED_ROOT/bin/sagittarius" "$@"
}

sagittarius_exec() {
    eval "set -- $(united_dir_words -L) \"\$UNITED_PROGRAM\" \"\$@\""
    sagittarius_run -r7 "$@"
}

sagittarius_repl() {
    eval "set -- $(united_dir_words -L)"
    sagittarius_run -r7 "$@"
}

sagittarius_version() { sagittarius_run -v; }
