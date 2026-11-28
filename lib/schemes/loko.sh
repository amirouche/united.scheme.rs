# Loko Scheme: https://scheme.fail/
#
# Loko runs on x86-64 Linux only. Its build fetches Scheme libraries
# with Akku, which comes as a prebuilt binary and stays in the build
# directory. Release tarballs ship a prebuilt Loko to compile Loko;
# loko@git uses the loko@stable binary for that instead.
loko_stable=0.13.0
loko_sha256=7b8d0b8f096afc1772ff8273d3387c482534880c65f0f00cb15fc49c0509bda5
loko_url=https://scheme.fail/git/loko.git
loko_akku=1.2.0
loko_akku_url=https://gitlab.com/-/project/6808260/uploads/53eb10651ef6971a88bfa708b17c4d43/akku-1.2.0.amd64-linux.tar.xz
loko_akku_sha256=ca95f9c90ba52144979301bd8c9363e635a711629af8e8b0fec07a54abac0ef6
loko_requires=xz

loko_unsupported() {
    if [ "$(uname -s)-$(uname -m)" != Linux-x86_64 ]; then
        echo "Loko runs on x86-64 Linux only"
    elif united_musl; then
        echo "the prebuilt Akku needs glibc, this system uses musl"
    else
        return 1
    fi
}

loko_install() {
    loko_build=$PWD
    # Akku, kept out of the user's home.
    XDG_DATA_HOME=$loko_build/share
    XDG_CACHE_HOME=$loko_build/cache
    export XDG_DATA_HOME XDG_CACHE_HOME
    united_step "download akku $loko_akku" united_fetch "$loko_akku_url" akku.tar.xz
    united_step "verify checksum" united_sha256_check akku.tar.xz "$loko_akku_sha256"
    united_step "unpack" sh -c 'xz -dc akku.tar.xz | tar xof -'
    (cd "akku-$loko_akku.amd64-linux" && PREFIX=$loko_build/akku sh install.sh) \
        >>"$UNITED_LOG" 2>&1 || { united_build_failed "install akku"; exit 1; }
    PATH=$loko_build/akku/bin:$PATH
    export PATH

    if [ "$1" = stable ]; then
        united_tarball "https://scheme.fail/releases/loko-$loko_stable.tar.gz" "$loko_sha256"
        cd "loko-$loko_stable" || exit 1
    else
        united_step "install loko@stable to bootstrap" united_require loko@stable
        # scheme.fail serves dumb HTTP, which cannot do shallow clones.
        united_step "clone" united_git_clone --full "$loko_url" src
        cd src || exit 1
        cp "$UNITED_PREFIX/loko/stable/bin/loko" loko-prebuilt
    fi
    united_step "fetch libraries" akku install
    # akku install made .akku/env newer than loko-prebuilt: without
    # this, make would rebuild loko-prebuilt with Chez Scheme.
    touch loko-prebuilt
    united_step "build" united_make PREFIX="$UNITED_ROOT"
    united_step "install" united_make PREFIX="$UNITED_ROOT" install
    if [ "$1" = stable ]; then
        united_mark_installed "$loko_stable"
    else
        united_mark_installed "$(united_git_version)"
    fi
}

loko_run() { "$UNITED_ROOT/bin/loko" "$@"; }

loko_exec() {
    LOKO_LIBRARY_PATH=$UNITED_DIRS loko_run -std=r7rs --script "$UNITED_PROGRAM" "$@"
}

loko_repl() { LOKO_LIBRARY_PATH=$UNITED_DIRS loko_run -std=r7rs; }

# Loko has no version flag: print what united installed.
loko_version() { cat "$UNITED_ROOT/.united"; }
