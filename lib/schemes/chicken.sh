# CHICKEN: https://call-cc.org/
#
# Building from git needs an installed CHICKEN, so chicken@git
# bootstraps with chicken@stable.
chicken_stable=6.1.0
chicken_sha256=c6aee9a5374102ba318e0cfae62ded5e1825346577137952d7fb15b3094d49d8
chicken_url=https://code.call-cc.org/git/chicken-core.git

chicken_install() {
    if [ "$1" = stable ]; then
        chicken_tarball=chicken-$chicken_stable.tar.gz
        united_step "download $chicken_stable" united_fetch \
            "https://code.call-cc.org/releases/$chicken_stable/$chicken_tarball" "$chicken_tarball"
        united_step "verify checksum" united_sha256_check "$chicken_tarball" "$chicken_sha256"
        united_step "unpack" tar xzf "$chicken_tarball"
        cd "chicken-$chicken_stable" || exit 1
        united_step "configure" ./configure --prefix "$UNITED_ROOT"
    else
        united_step "install chicken@stable to bootstrap" united_require chicken@stable
        # code.call-cc.org serves dumb HTTP: no shallow clones.
        united_step "clone" united_git_clone --full "$chicken_url" src
        cd src || exit 1
        united_step "configure" ./configure --prefix "$UNITED_ROOT" \
            --chicken "$UNITED_PREFIX/chicken/stable/bin/chicken"
    fi
    united_step "build" united_make -j"$(united_jobs)"
    united_step "install" united_make install
    if [ "$1" = stable ]; then
        united_mark_installed "$chicken_stable"
    else
        united_mark_installed "git-$(git rev-parse --short HEAD)"
    fi
}

# shellcheck disable=SC2120
chicken_run() { "$UNITED_ROOT/bin/csi" "$@"; }

# CHICKEN does not load libraries from .sld sources on import: compile
# each one into $UNITED_WORK/lib, named after its path relative to its
# directory (DIR/foo/bar.sld is (foo bar), foo.bar.so). Libraries can
# import each other, so retry the failures until no more progress;
# leftovers are reported, and only matter if the program imports them.
chicken_libraries() {
    chicken_lib=$UNITED_WORK/lib
    chicken_log=$UNITED_WORK/libraries.log
    chicken_pending=$UNITED_WORK/pending
    # Start empty: a library that no longer compiles must not be
    # replaced by its previous build.
    rm -rf "$chicken_lib"
    mkdir -p "$chicken_lib"
    : >"$chicken_log"
    : >"$chicken_pending"
    CHICKEN_REPOSITORY_PATH=$chicken_lib:$("$UNITED_ROOT/bin/chicken-install" -repository)
    export CHICKEN_REPOSITORY_PATH

    chicken_ifs=$IFS
    IFS=:
    set -f
    for chicken_dir in $UNITED_DIRS; do
        (cd "$chicken_dir" && find . -type f -name '*.sld') \
            | sed "s|^\./||; s|^|$chicken_dir:|" >>"$chicken_pending"
    done
    set +f
    IFS=$chicken_ifs

    while [ -s "$chicken_pending" ]; do
        chicken_progress=
        : >"$chicken_pending.next"
        while IFS= read -r chicken_line; do
            chicken_dir=${chicken_line%%:*}
            chicken_file=${chicken_line#*:}
            chicken_name=$(printf '%s' "${chicken_file%.sld}" | tr / .)
            if (cd "$chicken_lib" && "$UNITED_ROOT/bin/csc" -s -J \
                    "$chicken_dir/$chicken_file" -o "$chicken_name.so") >>"$chicken_log" 2>&1
            then
                chicken_progress=yes
            else
                printf '%s\n' "$chicken_line" >>"$chicken_pending.next"
            fi
        done <"$chicken_pending"
        mv "$chicken_pending.next" "$chicken_pending"
        if [ -z "$chicken_progress" ] && [ -s "$chicken_pending" ]; then
            united_err "chicken: could not compile, see $chicken_log:"
            sed 's/^[^:]*:/  /' "$chicken_pending" >&2
            break
        fi
    done
}

chicken_exec() {
    chicken_libraries
    chicken_program=${UNITED_PROGRAM##*/}
    chicken_program=$UNITED_WORK/bin/${chicken_program%.*}
    mkdir -p "$UNITED_WORK/bin"
    (cd "$UNITED_WORK/lib" && "$UNITED_ROOT/bin/csc" "$UNITED_PROGRAM" -o "$chicken_program") \
        || return 1
    "$chicken_program" "$@"
}

chicken_repl() {
    chicken_libraries
    chicken_run
}

chicken_version() { "$UNITED_ROOT/bin/csi" -release; }
