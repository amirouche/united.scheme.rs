# Sagittarius: https://github.com/ktakashi/sagittarius-scheme
#
# Building from git needs an installed Sagittarius, so sagittarius@git
# bootstraps with sagittarius@stable.
united_scheme_sagittarius_stable=0.9.15
united_scheme_sagittarius_sha256=945f1cf4b4bba4973e996f460e3ade9844314772ce9dc0b29ca51abc5bdaa1b1
united_scheme_sagittarius_url=https://github.com/ktakashi/sagittarius-scheme
united_scheme_sagittarius_requires=cmake

united_scheme_sagittarius_install() {
    if [ "$1" = stable ]; then
        united_net_tarball_fetch_and_unpack "$united_scheme_sagittarius_url/releases/download/v$united_scheme_sagittarius_stable/sagittarius-$united_scheme_sagittarius_stable.tar.gz" \
            "$united_scheme_sagittarius_sha256"
        cd "sagittarius-$united_scheme_sagittarius_stable" || exit 1
    else
        united_build_step_run "install sagittarius@stable to bootstrap" united_install_spec_ensure sagittarius@stable
        PATH=$UNITED_PREFIX/sagittarius/stable/bin:$PATH
        export PATH
        united_build_step_run "clone" united_net_git_clone "$united_scheme_sagittarius_url" src
        cd src || exit 1
        united_build_step_run "generate" sh dist.sh gen
    fi
    # 0.9.15 always defines its own roundeven, which clashes with the
    # one math.h declares under C23, the default of GCC 15. Git uses
    # libm's when there is one, and needs it declared before C23.
    if [ "$1" = stable ]; then
        united_scheme_sagittarius_cflags=-std=gnu17
    else
        united_scheme_sagittarius_cflags=-D_GNU_SOURCE
    fi
    united_build_step_run "configure" env CFLAGS="${CFLAGS:-} $united_scheme_sagittarius_cflags" \
        cmake . -DCMAKE_INSTALL_PREFIX="$UNITED_ROOT"
    united_build_step_run "build" united_host_make_run -j"$(united_host_jobs_print)"
    united_build_step_run "install" united_host_make_run install
    if [ "$1" = stable ]; then
        united_install_scheme_mark "$united_scheme_sagittarius_stable"
    else
        united_install_scheme_mark "$(united_build_git_print_version)"
    fi
}

# Sagittarius caches compiled libraries; keep the cache per project.
united_scheme_sagittarius_run() {
    LD_LIBRARY_PATH=$UNITED_ROOT/lib${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH} \
    SAGITTARIUS_CACHE_DIR=${UNITED_WORK:-$HOME/.sagittarius}/cache \
        "$UNITED_ROOT/bin/sagittarius" "$@"
}

united_scheme_sagittarius_exec() {
    eval "set -- $(united_text_dirs_print_words -L) \"\$UNITED_PROGRAM\" \"\$@\""
    united_scheme_sagittarius_run -r7 "$@"
}

united_scheme_sagittarius_repl() {
    eval "set -- $(united_text_dirs_print_words -L)"
    united_scheme_sagittarius_run -r7 "$@"
}

united_scheme_sagittarius_version() { united_scheme_sagittarius_run -v; }
