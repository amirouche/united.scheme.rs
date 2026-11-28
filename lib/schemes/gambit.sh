# Gambit: https://gambitscheme.org/
united_scheme_gambit_stable=v4.9.8
united_scheme_gambit_url=https://github.com/gambit/gambit

united_scheme_gambit_install() {
    if [ "$1" = stable ]; then
        united_build_step_run "clone $united_scheme_gambit_stable" united_net_git_clone "$united_scheme_gambit_url" src "$united_scheme_gambit_stable"
    else
        united_build_step_run "clone" united_net_git_clone "$united_scheme_gambit_url" src
    fi
    cd src || exit 1
    united_build_step_run "configure" ./configure --prefix="$UNITED_ROOT" --enable-single-host
    united_build_step_run "build" united_host_make_run -j"$(united_host_jobs_print)"
    united_build_step_run "install" united_host_make_run install
    if [ "$1" = stable ]; then
        united_install_scheme_mark "$united_scheme_gambit_stable"
    else
        united_install_scheme_mark "$(united_build_git_print_version)"
    fi
}

united_scheme_gambit_run() { "$UNITED_ROOT/bin/gsi" "$@"; }

# "-:search=DIR" adds DIR to the module search order.
united_scheme_gambit_print_search_option() {
    united_scheme_gambit_options=r7rs
    united_scheme_gambit_ifs=$IFS
    IFS=:
    set -f
    for united_scheme_gambit_dir in $UNITED_DIRS; do
        united_scheme_gambit_options="$united_scheme_gambit_options,search=$united_scheme_gambit_dir"
    done
    set +f
    IFS=$united_scheme_gambit_ifs
    printf -- '-:%s\n' "$united_scheme_gambit_options"
}

# gsi loads every argument as a file: compile the program instead, so
# that the arguments reach it.
united_scheme_gambit_exec() {
    united_scheme_gambit_program=${UNITED_PROGRAM##*/}
    united_scheme_gambit_program=$UNITED_WORK/bin/${united_scheme_gambit_program%.*}
    mkdir -p "$UNITED_WORK/bin"
    # gsc is picky about order: -o right after -exe.
    "$UNITED_ROOT/bin/gsc" "$(united_scheme_gambit_print_search_option)" -exe -o "$united_scheme_gambit_program" \
        -nopreload "$UNITED_PROGRAM" || return 1
    "$united_scheme_gambit_program" "$(united_scheme_gambit_print_search_option)" "$@"
}

united_scheme_gambit_repl() { united_scheme_gambit_run "$(united_scheme_gambit_print_search_option)"; }

united_scheme_gambit_version() { united_scheme_gambit_run -v; }
