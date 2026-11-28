# GNU Guile: https://www.gnu.org/software/guile/
united_scheme_guile_stable=3.0.11
united_scheme_guile_sha256=3c9c16972a73bb792752f2e4f1cce7212d7638d5494b5f7e8e19f3819dbf3a19
united_scheme_guile_url=https://git.savannah.gnu.org/git/guile.git

united_scheme_guile_patch_apply() {
    united_home_file_print lib/patches/guile-r7rs-export-rename.patch | patch -p1
}

united_scheme_guile_install() {
    if [ "$1" = stable ]; then
        united_net_tarball_fetch_and_unpack "https://ftp.gnu.org/gnu/guile/guile-$united_scheme_guile_stable.tar.gz" "$united_scheme_guile_sha256"
        cd "guile-$united_scheme_guile_stable" || exit 1
    else
        united_build_step_run "clone" united_net_git_clone "$united_scheme_guile_url" src
        cd src || exit 1
        united_build_step_run "autogen" sh autogen.sh
    fi
    united_build_step_run "patch R7RS export renames" \
        united_scheme_guile_patch_apply
    # Guile needs a Boehm GC built with threads: FreeBSD has it apart.
    if pkg-config --exists bdw-gc-threaded 2>/dev/null; then
        BDW_GC_CFLAGS=$(pkg-config --cflags bdw-gc-threaded)
        BDW_GC_LIBS=$(pkg-config --libs bdw-gc-threaded)
        export BDW_GC_CFLAGS BDW_GC_LIBS
    fi
    # Guile's C predates C23, the default of GCC 15.
    united_build_step_run "configure" ./configure --prefix="$UNITED_ROOT" --disable-static \
        CFLAGS="${CFLAGS:--g -O2} -std=gnu17"
    united_build_step_run "build" united_host_make_run -j"$(united_host_jobs_print)"
    united_build_step_run "install" united_host_make_run install
    if [ "$1" = stable ]; then
        united_install_scheme_mark "$united_scheme_guile_stable"
    else
        united_install_scheme_mark "$(united_build_git_print_version)"
    fi
}

# Guile caches compiled files under XDG_CACHE_HOME: keep them per
# project, so they never go stale across united installs.
united_scheme_guile_run() {
    XDG_CACHE_HOME=${UNITED_WORK:-${XDG_CACHE_HOME:-$HOME/.cache}} \
        "$UNITED_ROOT/bin/guile" "$@"
}

united_scheme_guile_exec() {
    eval "set -- $(united_text_dirs_print_words -L) -s \"\$UNITED_PROGRAM\" \"\$@\""
    united_scheme_guile_run --r7rs -x .sld --no-auto-compile "$@"
}

united_scheme_guile_repl() {
    eval "set -- $(united_text_dirs_print_words -L)"
    united_scheme_guile_run --r7rs -x .sld "$@"
}

united_scheme_guile_version() { united_scheme_guile_run --version | sed 1q; }
