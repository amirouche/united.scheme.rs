# Gerbil: https://cons.io/
#
# Gerbil builds its own Gambit, from a git submodule.
gerbil_stable=v0.18.2
gerbil_url=https://github.com/mighty-gerbils/gerbil

# Not yet working on FreeBSD: after fixes for make, autoconf, memory
# and gcc, the build was still running when CI's six hours ran out,
# in an emulated VM; whether it hangs or is only slow is unknown.
gerbil_unsupported() {
    [ "$(uname -s)" = FreeBSD ] || return 1
    echo "the build did not finish within six hours on FreeBSD"
}

gerbil_install() {
    if [ "$1" = stable ]; then
        united_step "clone $gerbil_stable" united_git_clone "$gerbil_url" src "$gerbil_stable"
    else
        united_step "clone" united_git_clone "$gerbil_url" src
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
    united_step "configure" ./configure --prefix="$UNITED_ROOT"
    GERBIL_BUILD_CORES=$(united_jobs)
    export GERBIL_BUILD_CORES
    united_step "build" united_make -j"$(united_jobs)"
    united_step "install" united_make install
    if [ "$1" = stable ]; then
        united_mark_installed "$gerbil_stable"
    else
        united_mark_installed "$(united_git_version)"
    fi
}

# GERBIL_PATH holds Gerbil's caches and packages: keep it per project.
gerbil_run() {
    GERBIL_PATH=${UNITED_WORK:-${GERBIL_PATH:-$HOME/.gerbil}}/gerbil \
        "$UNITED_ROOT/bin/gxi" "$@"
}

# Gerbil reads R7RS libraries from .ss files in a package whose
# gerbil.pkg selects the :scheme/r7rs prelude: work on copies of the
# directories, with a .ss beside each .sld.
gerbil_libraries() {
    united_copy_dirs
    gerbil_ifs=$IFS
    IFS=:
    set -f
    for gerbil_dir in $UNITED_COPIES; do
        [ -f "$gerbil_dir/gerbil.pkg" ] || echo '(prelude: :scheme/r7rs)' >"$gerbil_dir/gerbil.pkg"
    done
    set +f
    IFS=$gerbil_ifs
    find "$UNITED_WORK/src" -type f -name '*.sld' | while IFS= read -r gerbil_sld; do
        [ -f "${gerbil_sld%.sld}.ss" ] || cp "$gerbil_sld" "${gerbil_sld%.sld}.ss"
    done
}

# gxi cannot load a file that starts with (import ...) in r7rs mode,
# but can include it; arguments after it would be loaded as files, so
# programs cannot take arguments yet.
gerbil_exec() {
    if [ $# -gt 0 ]; then
        united_err "gerbil: passing arguments to programs is not supported yet"
        return 1
    fi
    gerbil_libraries
    gerbil_file=$(printf '%s' "$UNITED_PROGRAM" | sed 's/[\\"]/\\&/g')
    GERBIL_LOADPATH=$UNITED_COPIES gerbil_run --lang r7rs -e "(include \"$gerbil_file\")"
}

gerbil_repl() {
    gerbil_libraries
    GERBIL_LOADPATH=$UNITED_COPIES gerbil_run --lang r7rs
}

gerbil_version() { gerbil_run --version; }
