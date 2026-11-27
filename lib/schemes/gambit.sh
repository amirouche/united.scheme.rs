# Gambit: https://gambitscheme.org/
gambit_stable=v4.9.8
gambit_url=https://github.com/gambit/gambit

gambit_install() {
    if [ "$1" = stable ]; then
        united_step "clone $gambit_stable" united_git_clone "$gambit_url" src "$gambit_stable"
    else
        united_step "clone" united_git_clone "$gambit_url" src
    fi
    cd src || exit 1
    united_step "configure" ./configure --prefix="$UNITED_ROOT" --enable-single-host
    united_step "build" united_make -j"$(united_jobs)"
    united_step "install" united_make install
    if [ "$1" = stable ]; then
        united_mark_installed "$gambit_stable"
    else
        united_mark_installed "$(united_git_version)"
    fi
}

gambit_run() { "$UNITED_ROOT/bin/gsi" "$@"; }

# "-:search=DIR" adds DIR to the module search order.
gambit_search() {
    gambit_options=r7rs
    gambit_ifs=$IFS
    IFS=:
    set -f
    for gambit_dir in $UNITED_DIRS; do
        gambit_options="$gambit_options,search=$gambit_dir"
    done
    set +f
    IFS=$gambit_ifs
    printf -- '-:%s\n' "$gambit_options"
}

# gsi loads every argument as a file: compile the program instead, so
# that the arguments reach it.
gambit_exec() {
    gambit_program=${UNITED_PROGRAM##*/}
    gambit_program=$UNITED_WORK/bin/${gambit_program%.*}
    mkdir -p "$UNITED_WORK/bin"
    # gsc is picky about order: -o right after -exe.
    "$UNITED_ROOT/bin/gsc" "$(gambit_search)" -exe -o "$gambit_program" \
        -nopreload "$UNITED_PROGRAM" || return 1
    "$gambit_program" "$(gambit_search)" "$@"
}

gambit_repl() { gambit_run "$(gambit_search)"; }

gambit_version() { gambit_run -v; }
