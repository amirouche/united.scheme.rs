# Cyclone: https://github.com/justinethier/cyclone
#
# Stable builds from cyclone-bootstrap, which ships the generated C.
# Building from git needs an installed Cyclone, so cyclone@git
# bootstraps with cyclone@stable.
cyclone_stable=v0.36.0
cyclone_url=https://github.com/justinethier/cyclone
cyclone_bootstrap_url=https://github.com/justinethier/cyclone-bootstrap

cyclone_install() {
    if [ "$1" = stable ]; then
        united_step "clone $cyclone_stable" united_git_clone "$cyclone_bootstrap_url" src "$cyclone_stable"
    else
        united_step "install cyclone@stable to bootstrap" united_require cyclone@stable
        PATH=$UNITED_PREFIX/cyclone/stable/bin:$PATH
        export PATH
        united_step "clone" united_git_clone "$cyclone_url" src
    fi
    cd src || exit 1
    # The generated C predates C23, the default of GCC 15. These flags
    # are also baked in for compiling user programs.
    # Some systems keep Concurrency Kit's headers out of the default path.
    CYC_GCC_OPT_FLAGS="-O2 -std=gnu17 $(pkg-config --cflags ck 2>/dev/null || true)"
    # Clang's inlining breaks Cyclone's runtime: compiled programs fail
    # with "bad tag" errors (FreeBSD, macOS, Linux with CC=clang).
    # Remove -fno-inline once this is fixed upstream:
    # https://github.com/justinethier/cyclone/issues/569
    if "${CC:-cc}" --version 2>/dev/null | grep -i clang >/dev/null; then
        CYC_GCC_OPT_FLAGS="$CYC_GCC_OPT_FLAGS -fno-inline"
    fi
    export CYC_GCC_OPT_FLAGS
    united_step "build" united_make -j"$(united_jobs)" PREFIX="$UNITED_ROOT"
    united_step "install" united_make PREFIX="$UNITED_ROOT" install
    if [ "$1" = stable ]; then
        united_mark_installed "$cyclone_stable"
    else
        united_mark_installed "$(united_git_version)"
    fi
}

cyclone_run() { "$UNITED_ROOT/bin/icyc" "$@"; }

# Cyclone writes .c, .o, .so and .meta files next to each library it
# compiles: work on copies under .united/, never in the sources.
cyclone_exec() {
    united_copy_dirs
    mkdir -p "$UNITED_WORK/bin"
    cyclone_program=$UNITED_WORK/bin/${UNITED_PROGRAM##*/}
    cp "$UNITED_PROGRAM" "$cyclone_program"
    cyclone_flags=$(UNITED_DIRS=$UNITED_COPIES; united_dir_words -I)
    # Compile with the include flags only; the arguments are the program's.
    if ! (eval "set -- $cyclone_flags"; "$UNITED_ROOT/bin/cyclone" "$@" "$cyclone_program") \
            >"$UNITED_WORK/compile.log" 2>&1; then
        cat "$UNITED_WORK/compile.log" >&2
        return 1
    fi
    "${cyclone_program%.*}" "$@"
}

cyclone_repl() {
    united_copy_dirs
    eval "set -- $(UNITED_DIRS=$UNITED_COPIES; united_dir_words -I)"
    cyclone_run "$@"
}

cyclone_version() { "$UNITED_ROOT/bin/cyclone" -v; }
