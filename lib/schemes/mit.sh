# MIT/GNU Scheme: https://www.gnu.org/software/mit-scheme/
#
# Release tarballs carry compiled code for one architecture: x86-64 or
# aarch64. Building from git needs an installed MIT Scheme, so mit@git
# bootstraps with mit@stable.
united_scheme_mit_stable=12.1
united_scheme_mit_sha256_x86_64=8cfbb21b0e753ab8874084522e4acfec7cadf83e516098e4ab788368b748ae0c
united_scheme_mit_sha256_aarch64le=708ffec51843adbc77873fc18dd3bafc4bd94c96a8ad5be3010ff591d84a2a8b
united_scheme_mit_url=https://git.savannah.gnu.org/git/mit-scheme.git

united_scheme_mit_print_arch() {
    case $(uname -m) in
        x86_64|amd64) echo x86-64 ;;
        aarch64|arm64) echo aarch64le ;;
        *) echo unsupported ;;
    esac
}

# CI: FreeBSD has no native code interface, and on Apple silicon
# macOS the native code heap cannot be mapped executable.
united_scheme_mit_explain_unsupported_channel() {
    case $(uname -s)-$(united_scheme_mit_print_arch) in
        Linux-x86-64|Linux-aarch64le|Darwin-x86-64) return 1 ;;
    esac
    echo "supported on Linux (x86-64, aarch64) and Intel macOS only"
}

united_scheme_mit_install() {
    united_scheme_mit_a=$(united_scheme_mit_print_arch)
    if [ "$1" = stable ]; then
        eval "united_scheme_mit_sum=\$united_scheme_mit_sha256_$(echo "$united_scheme_mit_a" | tr - _)"
        united_net_tarball_fetch_and_unpack "https://ftp.gnu.org/gnu/mit-scheme/stable.pkg/$united_scheme_mit_stable/mit-scheme-$united_scheme_mit_stable-$united_scheme_mit_a.tar.gz" \
            "$united_scheme_mit_sum"
        cd "mit-scheme-$united_scheme_mit_stable/src" || exit 1
    else
        united_build_step_run "install mit@stable to bootstrap" united_install_spec_ensure mit@stable
        PATH=$UNITED_PREFIX/mit/stable/bin:$PATH
        export PATH
        united_build_step_run "clone" united_net_git_clone "$united_scheme_mit_url" src
        cd src/src || exit 1
        united_build_step_run "setup" ./Setup.sh
    fi
    united_build_step_run "configure" ./configure --prefix="$UNITED_ROOT" --without-x
    # The microcode builds with -Werror, which newer compilers trip on.
    united_build_step_run "drop -Werror" sh -c \
        'sed "s/ -Werror / /g; s/ -Werror\$//" microcode/Makefile >microcode/Makefile.tmp &&
         mv microcode/Makefile.tmp microcode/Makefile'
    united_build_step_run "build" united_host_make_run -j"$(united_host_jobs_print)"
    united_build_step_run "install" united_host_make_run install
    if [ "$1" = stable ]; then
        united_install_scheme_mark "$united_scheme_mit_stable"
    else
        united_install_scheme_mark "$(united_build_git_print_version)"
    fi
}

united_scheme_mit_run() { "$UNITED_ROOT/bin/mit-scheme" "$@"; }

# R7RS libraries are registered with find-scheme-libraries!.
united_scheme_mit_print_library_forms() {
    united_scheme_mit_forms=
    united_scheme_mit_ifs=$IFS
    IFS=:
    set -f
    for united_scheme_mit_dir in $UNITED_DIRS; do
        united_scheme_mit_dir=$(printf '%s' "$united_scheme_mit_dir" | sed 's/[\\"]/\\&/g')
        united_scheme_mit_forms="$united_scheme_mit_forms (find-scheme-libraries! \"$united_scheme_mit_dir\")"
    done
    set +f
    IFS=$united_scheme_mit_ifs
    printf '(begin%s)\n' "$united_scheme_mit_forms"
}

united_scheme_mit_exec() {
    united_scheme_mit_run --quiet --no-init-file --eval "$(united_scheme_mit_print_library_forms)" \
        --load "$UNITED_PROGRAM" --eval '(exit 0)' -- "$@" </dev/null
}

united_scheme_mit_repl() { united_scheme_mit_run --no-init-file --eval "$(united_scheme_mit_print_library_forms)"; }

# --version prints a banner, then waits for input.
united_scheme_mit_version() {
    united_scheme_mit_run --version </dev/null 2>&1 | sed -n 's|^MIT/GNU Scheme \([0-9][^ ]*\).*|\1|p' | sed 1q
}
