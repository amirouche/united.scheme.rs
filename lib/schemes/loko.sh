# Loko Scheme: https://scheme.fail/
#
# Loko runs on x86-64 Linux only. Its build fetches Scheme libraries
# with Akku, which comes as a prebuilt binary and stays in the build
# directory. Release tarballs ship a prebuilt Loko to compile Loko;
# loko@git uses the loko@stable binary for that instead.
united_scheme_loko_stable=0.13.0
united_scheme_loko_sha256=7b8d0b8f096afc1772ff8273d3387c482534880c65f0f00cb15fc49c0509bda5
united_scheme_loko_url=https://scheme.fail/git/loko.git
united_scheme_loko_akku=1.2.0
united_scheme_loko_akku_url=https://gitlab.com/-/project/6808260/uploads/53eb10651ef6971a88bfa708b17c4d43/akku-1.2.0.amd64-linux.tar.xz
united_scheme_loko_akku_sha256=ca95f9c90ba52144979301bd8c9363e635a711629af8e8b0fec07a54abac0ef6
united_scheme_loko_requires=xz

united_scheme_loko_explain_unsupported_channel() {
    if [ "$(uname -s)-$(uname -m)" != Linux-x86_64 ]; then
        echo "Loko runs on x86-64 Linux only"
    elif united_host_libc_check_musl; then
        echo "the prebuilt Akku needs glibc, this system uses musl"
    else
        return 1
    fi
}

united_scheme_loko_install() {
    united_scheme_loko_build=$PWD
    # Akku, kept out of the user's home.
    XDG_DATA_HOME=$united_scheme_loko_build/share
    XDG_CACHE_HOME=$united_scheme_loko_build/cache
    export XDG_DATA_HOME XDG_CACHE_HOME
    united_build_step_run "download akku $united_scheme_loko_akku" united_net_url_fetch "$united_scheme_loko_akku_url" akku.tar.xz
    united_build_step_run "verify checksum" united_file_sha256_check akku.tar.xz "$united_scheme_loko_akku_sha256"
    united_build_step_run "unpack" sh -c 'xz -dc akku.tar.xz | tar xof -'
    (cd "akku-$united_scheme_loko_akku.amd64-linux" && PREFIX=$united_scheme_loko_build/akku sh install.sh) \
        >>"$UNITED_LOG" 2>&1 || { united_build_failure_report "install akku"; exit 1; }
    PATH=$united_scheme_loko_build/akku/bin:$PATH
    export PATH

    if [ "$1" = stable ]; then
        united_net_tarball_fetch_and_unpack "https://scheme.fail/releases/loko-$united_scheme_loko_stable.tar.gz" "$united_scheme_loko_sha256"
        cd "loko-$united_scheme_loko_stable" || exit 1
    else
        united_build_step_run "install loko@stable to bootstrap" united_install_spec_ensure loko@stable
        # scheme.fail serves dumb HTTP, which cannot do shallow clones.
        united_build_step_run "clone" united_net_git_clone --full "$united_scheme_loko_url" src
        cd src || exit 1
        cp "$UNITED_PREFIX/loko/stable/bin/loko" loko-prebuilt
    fi
    united_build_step_run "fetch libraries" akku install
    # akku install made .akku/env newer than loko-prebuilt: without
    # this, make would rebuild loko-prebuilt with Chez Scheme.
    touch loko-prebuilt
    united_build_step_run "build" united_host_make_run PREFIX="$UNITED_ROOT"
    united_build_step_run "install" united_host_make_run PREFIX="$UNITED_ROOT" install
    if [ "$1" = stable ]; then
        united_install_scheme_mark "$united_scheme_loko_stable"
    else
        united_install_scheme_mark "$(united_build_git_print_version)"
    fi
}

united_scheme_loko_run() { "$UNITED_ROOT/bin/loko" "$@"; }

united_scheme_loko_exec() {
    LOKO_LIBRARY_PATH=$UNITED_DIRS united_scheme_loko_run -std=r7rs --script "$UNITED_PROGRAM" "$@"
}

united_scheme_loko_repl() { LOKO_LIBRARY_PATH=$UNITED_DIRS united_scheme_loko_run -std=r7rs; }

# Loko has no version flag: print what united installed.
united_scheme_loko_version() { cat "$UNITED_ROOT/.united"; }
