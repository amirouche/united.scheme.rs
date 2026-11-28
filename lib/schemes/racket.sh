# Racket, with the r7rs package: https://racket-lang.org/
united_scheme_racket_stable=9.3
united_scheme_racket_sha256=19bdc4f9507737e7f4a11b6411d184683c336b5942d0700ddaf2f4c54d639146
united_scheme_racket_url=https://github.com/racket/racket

# Building from git copies the default package catalogs, and fails on
# the PLaneT compatibility one, which lists a package with an invalid
# name, "planet-tomcoiro-Doodle Draw1". Remove this once
# https://planet-compats.racket-lang.org/pkgs no longer has it.
united_scheme_racket_explain_unsupported_channel() {
    [ "$1" = git ] || return 1
    echo "the git build fails on an invalid entry in Racket's PLaneT package catalog"
}

united_scheme_racket_install() {
    if [ "$1" = stable ]; then
        united_net_tarball_fetch_and_unpack "https://download.racket-lang.org/releases/$united_scheme_racket_stable/installers/racket-minimal-$united_scheme_racket_stable-src.tgz" \
            "$united_scheme_racket_sha256"
        cd "racket-$united_scheme_racket_stable/src" || exit 1
        # On macOS, --prefix needs --enable-macprefix.
        if [ "$(uname -s)" = Darwin ]; then
            united_build_step_run "configure" ./configure --prefix="$UNITED_ROOT" --enable-macprefix
        else
            united_build_step_run "configure" ./configure --prefix="$UNITED_ROOT"
        fi
        united_build_step_run "build" united_host_make_run -j"$(united_host_jobs_print)"
        united_build_step_run "install" united_host_make_run install
    else
        united_build_step_run "clone" united_net_git_clone "$united_scheme_racket_url" src
        cd src || exit 1
        united_build_step_run "build" united_host_make_run -j"$(united_host_jobs_print)" unix-style \
            PREFIX="$UNITED_ROOT" PKGS=
    fi
    united_build_step_run "install the r7rs package" "$UNITED_ROOT/bin/raco" pkg install \
        --batch --auto --scope installation r7rs
    if [ "$1" = stable ]; then
        united_install_scheme_mark "$united_scheme_racket_stable"
    else
        united_install_scheme_mark "$(united_build_git_print_version)"
    fi
}

united_scheme_racket_run() { "$UNITED_ROOT/bin/racket" "$@"; }

# The r7rs package only finds libraries in .rkt files: work on copies
# of the directories, with a "#!r7rs" .rkt beside each .sld that has
# none.
united_scheme_racket_prepare_libraries() {
    united_run_dirs_copy
    find "$UNITED_WORK/src" -type f -name '*.sld' | while IFS= read -r united_scheme_racket_sld; do
        united_scheme_racket_rkt=${united_scheme_racket_sld%.sld}.rkt
        [ -f "$united_scheme_racket_rkt" ] && continue
        { echo '#!r7rs'; cat "$united_scheme_racket_sld"; } >"$united_scheme_racket_rkt"
    done
}

united_scheme_racket_exec() {
    united_scheme_racket_prepare_libraries
    eval "set -- $(UNITED_DIRS=$UNITED_COPIES; united_text_dirs_print_words -S) -f \"\$UNITED_PROGRAM\" \"\$@\""
    united_scheme_racket_run -I r7rs "$@"
}

united_scheme_racket_repl() {
    united_scheme_racket_prepare_libraries
    eval "set -- $(UNITED_DIRS=$UNITED_COPIES; united_text_dirs_print_words -S)"
    united_scheme_racket_run -I r7rs "$@"
}

united_scheme_racket_version() { united_scheme_racket_run -e '(display (version))'; echo; }
