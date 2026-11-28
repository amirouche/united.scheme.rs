# Racket, with the r7rs package: https://racket-lang.org/
racket_stable=9.3
racket_sha256=19bdc4f9507737e7f4a11b6411d184683c336b5942d0700ddaf2f4c54d639146
racket_url=https://github.com/racket/racket

# Building from git copies the default package catalogs, and fails on
# the PLaneT compatibility one, which lists a package with an invalid
# name, "planet-tomcoiro-Doodle Draw1". Remove this once
# https://planet-compats.racket-lang.org/pkgs no longer has it.
racket_unsupported() {
    [ "$1" = git ] || return 1
    echo "the git build fails on an invalid entry in Racket's PLaneT package catalog"
}

racket_install() {
    if [ "$1" = stable ]; then
        united_tarball "https://download.racket-lang.org/releases/$racket_stable/installers/racket-minimal-$racket_stable-src.tgz" \
            "$racket_sha256"
        cd "racket-$racket_stable/src" || exit 1
        # On macOS, --prefix needs --enable-macprefix.
        if [ "$(uname -s)" = Darwin ]; then
            united_step "configure" ./configure --prefix="$UNITED_ROOT" --enable-macprefix
        else
            united_step "configure" ./configure --prefix="$UNITED_ROOT"
        fi
        united_step "build" united_make -j"$(united_jobs)"
        united_step "install" united_make install
    else
        united_step "clone" united_git_clone "$racket_url" src
        cd src || exit 1
        united_step "build" united_make -j"$(united_jobs)" unix-style \
            PREFIX="$UNITED_ROOT" PKGS=
    fi
    united_step "install the r7rs package" "$UNITED_ROOT/bin/raco" pkg install \
        --batch --auto --scope installation r7rs
    if [ "$1" = stable ]; then
        united_mark_installed "$racket_stable"
    else
        united_mark_installed "$(united_git_version)"
    fi
}

racket_run() { "$UNITED_ROOT/bin/racket" "$@"; }

# The r7rs package only finds libraries in .rkt files: work on copies
# of the directories, with a "#!r7rs" .rkt beside each .sld that has
# none.
racket_libraries() {
    united_copy_dirs
    find "$UNITED_WORK/src" -type f -name '*.sld' | while IFS= read -r racket_sld; do
        racket_rkt=${racket_sld%.sld}.rkt
        [ -f "$racket_rkt" ] && continue
        { echo '#!r7rs'; cat "$racket_sld"; } >"$racket_rkt"
    done
}

racket_exec() {
    racket_libraries
    eval "set -- $(UNITED_DIRS=$UNITED_COPIES; united_dir_words -S) -f \"\$UNITED_PROGRAM\" \"\$@\""
    racket_run -I r7rs "$@"
}

racket_repl() {
    racket_libraries
    eval "set -- $(UNITED_DIRS=$UNITED_COPIES; united_dir_words -S)"
    racket_run -I r7rs "$@"
}

racket_version() { racket_run -e '(display (version))'; echo; }
