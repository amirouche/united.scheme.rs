# Gerbil: https://cons.io/
#
# Gerbil builds its own Gambit, from a git submodule.
united_scheme_gerbil_stable=v0.18.2
united_scheme_gerbil_url=https://github.com/mighty-gerbils/gerbil

# Linux only. Elsewhere the build is very slow: about 170 minutes on
# macOS CI, which passed, and on FreeBSD still running after six hours
# in an emulated VM. The BSD and macOS workarounds below stay, for
# `united install --force`.
united_scheme_gerbil_explain_unsupported_channel() {
    [ "$(uname -s)" != Linux ] || return 1
    echo "Gerbil is only recommended on Linux: elsewhere its build is very slow or does not finish"
}

united_scheme_gerbil_install() {
    if [ "$1" = stable ]; then
        united_build_step_run "clone $united_scheme_gerbil_stable" united_net_git_clone "$united_scheme_gerbil_url" src "$united_scheme_gerbil_stable"
    else
        united_build_step_run "clone" united_net_git_clone "$united_scheme_gerbil_url" src
    fi
    cd src || exit 1
    # Gerbil's build.sh runs make on Gambit, which needs GNU make, and
    # ignores its failure: on the BSDs, put gmake first as make.
    if command -v gmake >/dev/null 2>&1 && ! make --version 2>/dev/null | grep GNU >/dev/null; then
        mkdir -p ../bin
        printf '#!/bin/sh\nexec gmake "$@"\n' >../bin/make
        chmod +x ../bin/make
        PATH=$(cd ../bin && pwd):$PATH
        export PATH
    fi
    # Gerbil runs "gcc" unless GERBIL_GCC says otherwise: FreeBSD has
    # only cc (clang). macOS has a gcc, which is clang too.
    if [ -z "${GERBIL_GCC:-}" ] && ! command -v gcc >/dev/null 2>&1; then
        GERBIL_GCC=${CC:-cc}
        export GERBIL_GCC
    fi
    united_build_step_run "configure" ./configure --prefix="$UNITED_ROOT"
    GERBIL_BUILD_CORES=$(united_host_jobs_print)
    export GERBIL_BUILD_CORES
    united_build_step_run "build" united_host_make_run -j"$(united_host_jobs_print)"
    united_build_step_run "install" united_host_make_run install
    if [ "$1" = stable ]; then
        united_install_scheme_mark "$united_scheme_gerbil_stable"
    else
        united_install_scheme_mark "$(united_build_git_print_version)"
    fi
}

# GERBIL_PATH holds Gerbil's caches and packages: keep it per project.
united_scheme_gerbil_run() {
    GERBIL_PATH=${UNITED_WORK:-${GERBIL_PATH:-$HOME/.gerbil}}/gerbil \
        "$UNITED_ROOT/bin/gxi" "$@"
}

# Gerbil reads R7RS libraries from .ss files in a package whose
# gerbil.pkg selects the :scheme/r7rs prelude: work on copies of the
# directories, with a .ss beside each .sld.
united_scheme_gerbil_prepare_libraries() {
    united_run_dirs_copy
    united_scheme_gerbil_ifs=$IFS
    IFS=:
    set -f
    for united_scheme_gerbil_dir in $UNITED_COPIES; do
        [ -f "$united_scheme_gerbil_dir/gerbil.pkg" ] || echo '(prelude: :scheme/r7rs)' >"$united_scheme_gerbil_dir/gerbil.pkg"
    done
    set +f
    IFS=$united_scheme_gerbil_ifs
    find "$UNITED_WORK/src" -type f -name '*.sld' | while IFS= read -r united_scheme_gerbil_sld; do
        [ -f "${united_scheme_gerbil_sld%.sld}.ss" ] || cp "$united_scheme_gerbil_sld" "${united_scheme_gerbil_sld%.sld}.ss"
    done
}

# gxi cannot load a file that starts with (import ...) in r7rs mode,
# but can include it; arguments after it would be loaded as files, so
# programs cannot take arguments yet.
united_scheme_gerbil_exec() {
    if [ $# -gt 0 ]; then
        united_ui_error_print "gerbil: passing arguments to programs is not supported yet"
        return 1
    fi
    united_scheme_gerbil_prepare_libraries
    united_scheme_gerbil_file=$(printf '%s' "$UNITED_PROGRAM" | sed 's/[\\"]/\\&/g')
    GERBIL_LOADPATH=$UNITED_COPIES united_scheme_gerbil_run --lang r7rs -e "(include \"$united_scheme_gerbil_file\")"
}

united_scheme_gerbil_repl() {
    united_scheme_gerbil_prepare_libraries
    GERBIL_LOADPATH=$UNITED_COPIES united_scheme_gerbil_run --lang r7rs
}

united_scheme_gerbil_version() { united_scheme_gerbil_run --version; }
