# GNU Guile: https://www.gnu.org/software/guile/
guile_stable=3.0.10
guile_sha256=2dbdbc97598b2faf31013564efb48e4fed44131d28e996c26abe8a5b23b56c2a
guile_url=https://git.savannah.gnu.org/git/guile.git

guile_install() {
    if [ "$1" = stable ]; then
        united_tarball "https://ftp.gnu.org/gnu/guile/guile-$guile_stable.tar.gz" "$guile_sha256"
        cd "guile-$guile_stable" || exit 1
    else
        united_step "clone" united_git_clone "$guile_url" src
        cd src || exit 1
        united_step "autogen" sh autogen.sh
    fi
    united_step "patch R7RS export renames" \
        patch -p1 -i "$UNITED_HOME/lib/patches/guile-r7rs-export-rename.patch"
    # Guile needs a Boehm GC built with threads: FreeBSD has it apart.
    if pkg-config --exists bdw-gc-threaded 2>/dev/null; then
        BDW_GC_CFLAGS=$(pkg-config --cflags bdw-gc-threaded)
        BDW_GC_LIBS=$(pkg-config --libs bdw-gc-threaded)
        export BDW_GC_CFLAGS BDW_GC_LIBS
    fi
    # Guile's C predates C23, the default of GCC 15.
    united_step "configure" ./configure --prefix="$UNITED_ROOT" --disable-static \
        CFLAGS="${CFLAGS:--g -O2} -std=gnu17"
    united_step "build" united_make -j"$(united_jobs)"
    united_step "install" united_make install
    if [ "$1" = stable ]; then
        united_mark_installed "$guile_stable"
    else
        united_mark_installed "$(united_git_version)"
    fi
}

# Guile caches compiled files under XDG_CACHE_HOME: keep them per
# project, so they never go stale across united installs.
guile_run() {
    XDG_CACHE_HOME=${UNITED_WORK:-${XDG_CACHE_HOME:-$HOME/.cache}} \
        "$UNITED_ROOT/bin/guile" "$@"
}

guile_exec() {
    eval "set -- $(united_dir_words -L) -s \"\$UNITED_PROGRAM\" \"\$@\""
    guile_run --r7rs -x .sld --no-auto-compile "$@"
}

guile_repl() {
    eval "set -- $(united_dir_words -L)"
    guile_run --r7rs -x .sld "$@"
}

guile_version() { guile_run --version | sed 1q; }
