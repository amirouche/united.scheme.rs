# CHICKEN: https://call-cc.org/
#
# Building from git needs an installed CHICKEN, so chicken@git
# bootstraps with chicken@stable.
united_scheme_chicken_stable=6.1.0
united_scheme_chicken_sha256=c6aee9a5374102ba318e0cfae62ded5e1825346577137952d7fb15b3094d49d8
united_scheme_chicken_url=https://code.call-cc.org/git/chicken-core.git

united_scheme_chicken_install() {
    if [ "$1" = stable ]; then
        united_net_tarball_fetch_and_unpack "https://code.call-cc.org/releases/$united_scheme_chicken_stable/chicken-$united_scheme_chicken_stable.tar.gz" \
            "$united_scheme_chicken_sha256"
        cd "chicken-$united_scheme_chicken_stable" || exit 1
        united_build_step_run "configure" ./configure --prefix "$UNITED_ROOT"
    else
        united_build_step_run "install chicken@stable to bootstrap" united_install_spec_ensure chicken@stable
        # code.call-cc.org serves dumb HTTP: no shallow clones.
        united_build_step_run "clone" united_net_git_clone --full "$united_scheme_chicken_url" src
        cd src || exit 1
        united_build_step_run "configure" ./configure --prefix "$UNITED_ROOT" \
            --chicken "$UNITED_PREFIX/chicken/stable/bin/chicken"
    fi
    united_build_step_run "build" united_host_make_run -j"$(united_host_jobs_print)"
    united_build_step_run "install" united_host_make_run install
    if [ "$1" = stable ]; then
        united_install_scheme_mark "$united_scheme_chicken_stable"
    else
        united_install_scheme_mark "git-$(git rev-parse --short HEAD)"
    fi
}

# shellcheck disable=SC2120
united_scheme_chicken_run() { "$UNITED_ROOT/bin/csi" "$@"; }

# CHICKEN does not load libraries from .sld sources on import: compile
# each one into $UNITED_WORK/lib, named after its path relative to its
# directory (DIR/foo/bar.sld is (foo bar), foo.bar.so). Libraries can
# import each other, so retry the failures until no more progress;
# leftovers are reported, and only matter if the program imports them.
united_scheme_chicken_compile_libraries() {
    united_scheme_chicken_lib=$UNITED_WORK/lib
    united_scheme_chicken_log=$UNITED_WORK/libraries.log
    united_scheme_chicken_pending=$UNITED_WORK/pending
    # Start empty: a library that no longer compiles must not be
    # replaced by its previous build.
    rm -rf "$united_scheme_chicken_lib"
    mkdir -p "$united_scheme_chicken_lib"
    : >"$united_scheme_chicken_log"
    : >"$united_scheme_chicken_pending"
    CHICKEN_REPOSITORY_PATH=$united_scheme_chicken_lib:$("$UNITED_ROOT/bin/chicken-install" -repository)
    export CHICKEN_REPOSITORY_PATH

    united_scheme_chicken_ifs=$IFS
    IFS=:
    set -f
    for united_scheme_chicken_dir in $UNITED_DIRS; do
        (cd "$united_scheme_chicken_dir" && find . -type f -name '*.sld') \
            | sed "s|^\./||; s|^|$united_scheme_chicken_dir:|" >>"$united_scheme_chicken_pending"
    done
    set +f
    IFS=$united_scheme_chicken_ifs

    while [ -s "$united_scheme_chicken_pending" ]; do
        united_scheme_chicken_progress=
        : >"$united_scheme_chicken_pending.next"
        while IFS= read -r united_scheme_chicken_line; do
            united_scheme_chicken_dir=${united_scheme_chicken_line%%:*}
            united_scheme_chicken_file=${united_scheme_chicken_line#*:}
            united_scheme_chicken_name=$(printf '%s' "${united_scheme_chicken_file%.sld}" | tr / .)
            if (cd "$united_scheme_chicken_lib" && "$UNITED_ROOT/bin/csc" -s -J \
                    "$united_scheme_chicken_dir/$united_scheme_chicken_file" -o "$united_scheme_chicken_name.so") >>"$united_scheme_chicken_log" 2>&1
            then
                united_scheme_chicken_progress=yes
            else
                printf '%s\n' "$united_scheme_chicken_line" >>"$united_scheme_chicken_pending.next"
            fi
        done <"$united_scheme_chicken_pending"
        mv "$united_scheme_chicken_pending.next" "$united_scheme_chicken_pending"
        if [ -z "$united_scheme_chicken_progress" ] && [ -s "$united_scheme_chicken_pending" ]; then
            united_ui_error_print "chicken: could not compile, see $united_scheme_chicken_log:"
            sed 's/^[^:]*:/  /' "$united_scheme_chicken_pending" >&2
            break
        fi
    done
}

united_scheme_chicken_exec() {
    united_scheme_chicken_compile_libraries
    united_scheme_chicken_program=${UNITED_PROGRAM##*/}
    united_scheme_chicken_program=$UNITED_WORK/bin/${united_scheme_chicken_program%.*}
    mkdir -p "$UNITED_WORK/bin"
    (cd "$UNITED_WORK/lib" && "$UNITED_ROOT/bin/csc" "$UNITED_PROGRAM" -o "$united_scheme_chicken_program") \
        || return 1
    "$united_scheme_chicken_program" "$@"
}

united_scheme_chicken_repl() {
    united_scheme_chicken_compile_libraries
    united_scheme_chicken_run
}

united_scheme_chicken_version() { "$UNITED_ROOT/bin/csi" -release; }
