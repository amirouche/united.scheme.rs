# Chez Scheme: https://github.com/cisco/ChezScheme
chez_stable=v10.4.1
chez_url=https://github.com/cisco/ChezScheme

chez_install() {
    if [ "$1" = stable ]; then
        united_step "clone $chez_stable" united_git_clone "$chez_url" src "$chez_stable"
    else
        united_step "clone" united_git_clone "$chez_url" src
    fi
    cd src || exit 1
    # configure defaults to gcc on some systems, e.g. FreeBSD where the
    # compiler is clang: use the system's cc unless CC says otherwise.
    united_step "configure" ./configure --threads --disable-x11 --disable-curses \
        --installprefix="$UNITED_ROOT" CC="${CC:-cc}"
    united_step "build" united_make -j"$(united_jobs)"
    united_step "install" united_make install
    if [ "$1" = stable ]; then
        united_mark_installed "$chez_stable"
    else
        united_mark_installed "git-$(git rev-parse --short HEAD)"
    fi
}

chez_run() { "$UNITED_ROOT/bin/scheme" "$@"; }

# --libdirs replaces the default search path, which is only ".".
chez_exec() {
    if [ -n "$UNITED_DIRS" ]; then
        chez_run --libdirs "$UNITED_DIRS" --program "$UNITED_PROGRAM" "$@"
    else
        chez_run --program "$UNITED_PROGRAM" "$@"
    fi
}

chez_repl() {
    if [ -n "$UNITED_DIRS" ]; then
        chez_run --libdirs "$UNITED_DIRS"
    else
        chez_run
    fi
}

chez_version() { chez_run --version; }
