# Chez Scheme: https://github.com/cisco/ChezScheme
united_scheme_chez_stable=v10.4.1
united_scheme_chez_url=https://github.com/cisco/ChezScheme

united_scheme_chez_install() {
    if [ "$1" = stable ]; then
        united_build_step_run "clone $united_scheme_chez_stable" united_net_git_clone "$united_scheme_chez_url" src "$united_scheme_chez_stable"
    else
        united_build_step_run "clone" united_net_git_clone "$united_scheme_chez_url" src
    fi
    cd src || exit 1
    # configure defaults to gcc on some systems, e.g. FreeBSD where the
    # compiler is clang: use the system's cc unless CC says otherwise.
    united_build_step_run "configure" ./configure --threads --disable-x11 --disable-curses \
        --installprefix="$UNITED_ROOT" CC="${CC:-cc}"
    united_build_step_run "build" united_host_make_run -j"$(united_host_jobs_print)"
    united_build_step_run "install" united_host_make_run install
    if [ "$1" = stable ]; then
        united_install_scheme_mark "$united_scheme_chez_stable"
    else
        united_install_scheme_mark "git-$(git rev-parse --short HEAD)"
    fi
}

united_scheme_chez_run() { "$UNITED_ROOT/bin/scheme" "$@"; }

# --libdirs replaces the default search path, which is only ".".
united_scheme_chez_exec() {
    if [ -n "$UNITED_DIRS" ]; then
        united_scheme_chez_run --libdirs "$UNITED_DIRS" --program "$UNITED_PROGRAM" "$@"
    else
        united_scheme_chez_run --program "$UNITED_PROGRAM" "$@"
    fi
}

united_scheme_chez_repl() {
    if [ -n "$UNITED_DIRS" ]; then
        united_scheme_chez_run --libdirs "$UNITED_DIRS"
    else
        united_scheme_chez_run
    fi
}

united_scheme_chez_version() { united_scheme_chez_run --version; }
