# Cyclone: https://github.com/justinethier/cyclone
#
# Stable builds from cyclone-bootstrap, which ships the generated C.
# Building from git needs an installed Cyclone, so cyclone@git
# bootstraps with cyclone@stable.
united_scheme_cyclone_stable=v0.36.0
united_scheme_cyclone_url=https://github.com/justinethier/cyclone
united_scheme_cyclone_bootstrap_url=https://github.com/justinethier/cyclone-bootstrap

united_scheme_cyclone_install() {
    if [ "$1" = stable ]; then
        united_build_step_run "clone $united_scheme_cyclone_stable" united_net_git_clone "$united_scheme_cyclone_bootstrap_url" src "$united_scheme_cyclone_stable"
    else
        united_build_step_run "install cyclone@stable to bootstrap" united_install_spec_ensure cyclone@stable
        PATH=$UNITED_PREFIX/cyclone/stable/bin:$PATH
        export PATH
        united_build_step_run "clone" united_net_git_clone "$united_scheme_cyclone_url" src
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
    united_build_step_run "build" united_host_make_run -j"$(united_host_jobs_print)" PREFIX="$UNITED_ROOT"
    united_build_step_run "install" united_host_make_run PREFIX="$UNITED_ROOT" install
    if [ "$1" = stable ]; then
        united_install_scheme_mark "$united_scheme_cyclone_stable"
    else
        united_install_scheme_mark "$(united_build_git_print_version)"
    fi
}

united_scheme_cyclone_run() { "$UNITED_ROOT/bin/icyc" "$@"; }

# Cyclone writes .c, .o, .so and .meta files next to each library it
# compiles: work on copies under .united/, never in the sources.
united_scheme_cyclone_exec() {
    united_run_dirs_copy
    mkdir -p "$UNITED_WORK/bin"
    united_scheme_cyclone_program=$UNITED_WORK/bin/${UNITED_PROGRAM##*/}
    cp "$UNITED_PROGRAM" "$united_scheme_cyclone_program"
    united_scheme_cyclone_flags=$(UNITED_DIRS=$UNITED_COPIES; united_text_dirs_print_words -I)
    # Compile with the include flags only; the arguments are the program's.
    if ! (eval "set -- $united_scheme_cyclone_flags"; "$UNITED_ROOT/bin/cyclone" "$@" "$united_scheme_cyclone_program") \
            >"$UNITED_WORK/compile.log" 2>&1; then
        cat "$UNITED_WORK/compile.log" >&2
        return 1
    fi
    "${united_scheme_cyclone_program%.*}" "$@"
}

united_scheme_cyclone_repl() {
    united_run_dirs_copy
    eval "set -- $(UNITED_DIRS=$UNITED_COPIES; united_text_dirs_print_words -I)"
    united_scheme_cyclone_run "$@"
}

united_scheme_cyclone_version() { "$UNITED_ROOT/bin/cyclone" -v; }
