# MIT/GNU Scheme: https://www.gnu.org/software/mit-scheme/
#
# Release tarballs carry compiled code for one architecture: x86-64 or
# aarch64. Building from git needs an installed MIT Scheme, so mit@git
# bootstraps with mit@stable.
mit_stable=12.1
mit_sha256_x86_64=8cfbb21b0e753ab8874084522e4acfec7cadf83e516098e4ab788368b748ae0c
mit_sha256_aarch64le=708ffec51843adbc77873fc18dd3bafc4bd94c96a8ad5be3010ff591d84a2a8b
mit_url=https://git.savannah.gnu.org/git/mit-scheme.git

mit_arch() {
    case $(uname -m) in
        x86_64|amd64) echo x86-64 ;;
        aarch64|arm64) echo aarch64le ;;
        *) echo unsupported ;;
    esac
}

# CI: FreeBSD has no native code interface, and on Apple silicon
# macOS the native code heap cannot be mapped executable.
mit_unsupported() {
    case $(uname -s)-$(mit_arch) in
        Linux-x86-64|Linux-aarch64le|Darwin-x86-64) return 1 ;;
    esac
    echo "supported on Linux (x86-64, aarch64) and Intel macOS only"
}

mit_install() {
    mit_a=$(mit_arch)
    if [ "$1" = stable ]; then
        eval "mit_sum=\$mit_sha256_$(echo "$mit_a" | tr - _)"
        united_tarball "https://ftp.gnu.org/gnu/mit-scheme/stable.pkg/$mit_stable/mit-scheme-$mit_stable-$mit_a.tar.gz" \
            "$mit_sum"
        cd "mit-scheme-$mit_stable/src" || exit 1
    else
        united_step "install mit@stable to bootstrap" united_require mit@stable
        PATH=$UNITED_PREFIX/mit/stable/bin:$PATH
        export PATH
        united_step "clone" united_git_clone "$mit_url" src
        cd src/src || exit 1
        united_step "setup" ./Setup.sh
    fi
    united_step "configure" ./configure --prefix="$UNITED_ROOT" --without-x
    # The microcode builds with -Werror, which newer compilers trip on.
    united_step "drop -Werror" sh -c \
        'sed "s/ -Werror / /g; s/ -Werror\$//" microcode/Makefile >microcode/Makefile.tmp &&
         mv microcode/Makefile.tmp microcode/Makefile'
    united_step "build" united_make -j"$(united_jobs)"
    united_step "install" united_make install
    if [ "$1" = stable ]; then
        united_mark_installed "$mit_stable"
    else
        united_mark_installed "$(united_git_version)"
    fi
}

mit_run() { "$UNITED_ROOT/bin/mit-scheme" "$@"; }

# R7RS libraries are registered with find-scheme-libraries!.
mit_libraries() {
    mit_forms=
    mit_ifs=$IFS
    IFS=:
    set -f
    for mit_dir in $UNITED_DIRS; do
        mit_dir=$(printf '%s' "$mit_dir" | sed 's/[\\"]/\\&/g')
        mit_forms="$mit_forms (find-scheme-libraries! \"$mit_dir\")"
    done
    set +f
    IFS=$mit_ifs
    printf '(begin%s)\n' "$mit_forms"
}

mit_exec() {
    mit_run --quiet --no-init-file --eval "$(mit_libraries)" \
        --load "$UNITED_PROGRAM" --eval '(exit 0)' -- "$@" </dev/null
}

mit_repl() { mit_run --no-init-file --eval "$(mit_libraries)"; }

# --version prints a banner, then waits for input.
mit_version() {
    mit_run --version </dev/null 2>&1 | sed -n 's|^MIT/GNU Scheme \([0-9][^ ]*\).*|\1|p' | sed 1q
}
