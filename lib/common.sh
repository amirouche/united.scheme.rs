# Shared code for united. Sourced by ./united; POSIX sh only.
#
# Conventions:
# - No `local`: helper variables carry a `_u_` prefix (or the scheme's
#   own prefix inside lib/schemes/*.sh) to avoid clobbering.
# - Each scheme lives in lib/schemes/NAME.sh and defines, with NAME's
#   dashes turned into underscores:
#     NAME_stable              pinned stable version
#     NAME_requires            extra commands needed to build (optional)
#     NAME_install CHANNEL     build into $UNITED_ROOT, cwd is the build dir
#     NAME_run ARGS...         run the implementation's main binary
#     NAME_exec ARGS...        run $UNITED_PROGRAM with $UNITED_DIRS
#     NAME_repl                start a REPL with $UNITED_DIRS
#     NAME_version             print the implementation's version
#     NAME_unsupported CHANNEL optional: print why CHANNEL cannot be
#                              installed on this machine and return 0,
#                              or return 1 when it can

UNITED_ISSUES=https://github.com/amirouche/united.scheme.rs/issues
UNITED_CHANNELS="stable git"

united_say() { printf '%s\n' "$*"; }
united_err() { printf 'united: %s\n' "$*" >&2; }
united_die() { united_err "$@"; exit 1; }

united_usage() {
    cat <<EOF
usage:
  united shell [-- COMMAND ...]       start \$SHELL (or COMMAND) with united on PATH
  united available [--all | CHANNEL]  list the Schemes this machine supports
  united installed                    list installed Schemes
  united install SCHEME[@CHANNEL] ... build and install (CHANNEL: stable, git)
  united prefix                       print the install prefix
  united os                           print the detected OS family
  united deps [SCHEME ...]            print the system packages to build them
  united SCHEME[@CHANNEL] exec [DIRECTORY ...] PROGRAM [-- ARGUMENT ...]
  united SCHEME[@CHANNEL] repl [DIRECTORY ...]
  united SCHEME[@CHANNEL] check [DIRECTORY ...]
  united SCHEME[@CHANNEL] version
  united SCHEME[@CHANNEL] run [ARGUMENT ...]   run the raw implementation
  united all check [DIRECTORY ...]

environment:
  UNITED_PREFIX   install prefix (default: \$HOME/.local/opt/united)
  UNITED_JOBS     parallel build jobs (default: number of CPUs)
  UNITED_VERBOSE  if set, show build output instead of only logging it
  UNITED_KEEP_BUILD  if set, keep build trees under \$UNITED_PREFIX/build
EOF
}

# --- environment -------------------------------------------------------

united_init() {
    : "${UNITED_PREFIX:=${HOME:?HOME is not set}/.local/opt/united}"
    # Drop trailing slashes, refuse the root directory.
    while :; do
        case $UNITED_PREFIX in
            */) UNITED_PREFIX=${UNITED_PREFIX%/} ;;
            *) break ;;
        esac
    done
    case $UNITED_PREFIX in
        '') united_die "UNITED_PREFIX must not be /" ;;
        /*) ;;
        *) united_die "UNITED_PREFIX must be an absolute path: $UNITED_PREFIX" ;;
    esac
    export UNITED_PREFIX UNITED_HOME
}

united_schemes() {
    for _u_file in "$UNITED_HOME"/lib/schemes/*.sh; do
        _u_name=${_u_file##*/}
        printf '%s\n' "${_u_name%.sh}"
    done
}

# united_unsupported SPEC: print why SPEC cannot be installed here and
# return 0, or return 1 when it can.
united_unsupported() (
    united_select "$1"
    if command -v "${UNITED_FN}_unsupported" >/dev/null 2>&1; then
        "${UNITED_FN}_unsupported" "$UNITED_CHANNEL"
    else
        return 1
    fi
)

# united available [--all | CHANNEL]: the Schemes whose CHANNEL
# (default: stable) can be installed on this machine, or all of them.
united_available() {
    _u_channel=${1:-stable}
    for _u_scheme in $(united_schemes); do
        if [ "$_u_channel" = --all ] \
                || ! united_unsupported "$_u_scheme@$_u_channel" >/dev/null; then
            printf '%s\n' "$_u_scheme"
        fi
    done
}

# Print the OS family used to pick system packages.
united_os() {
    case $(uname -s) in
        Linux)
            _u_ids=
            if [ -r /etc/os-release ]; then
                _u_ids=$(. /etc/os-release && printf '%s %s' "${ID:-}" "${ID_LIKE:-}")
            fi
            for _u_id in $_u_ids; do
                case $_u_id in
                    debian|ubuntu) echo debian; return ;;
                    fedora|rhel|centos) echo fedora; return ;;
                    alpine) echo alpine; return ;;
                    arch) echo arch; return ;;
                    opensuse*|suse|sles) echo suse; return ;;
                esac
            done
            echo linux ;;
        Darwin) echo macos ;;
        FreeBSD) echo freebsd ;;
        OpenBSD) echo openbsd ;;
        NetBSD) echo netbsd ;;
        *) uname -s | tr '[:upper:]' '[:lower:]' ;;
    esac
}

# Libraries from Homebrew, pkg or pkgsrc live outside the compiler's
# default search path: point the compilers and pkg-config at them, for
# builds and for Schemes that compile programs (cyclone, chicken).
united_toolchain_env() {
    case $(uname -s) in
        Darwin) _u_pkg=$(brew --prefix 2>/dev/null) || _u_pkg= ;;
        FreeBSD|OpenBSD|DragonFly) _u_pkg=/usr/local ;;
        NetBSD) _u_pkg=/usr/pkg ;;
        *) _u_pkg= ;;
    esac
    [ -n "$_u_pkg" ] && [ -d "$_u_pkg/include" ] || return 0
    C_INCLUDE_PATH=$_u_pkg/include${C_INCLUDE_PATH:+:$C_INCLUDE_PATH}
    CPLUS_INCLUDE_PATH=$_u_pkg/include${CPLUS_INCLUDE_PATH:+:$CPLUS_INCLUDE_PATH}
    LIBRARY_PATH=$_u_pkg/lib${LIBRARY_PATH:+:$LIBRARY_PATH}
    PKG_CONFIG_PATH=$_u_pkg/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}
    export C_INCLUDE_PATH CPLUS_INCLUDE_PATH LIBRARY_PATH PKG_CONFIG_PATH
}

# Linux with musl libc, e.g. Alpine: glibc binaries do not run.
united_musl() {
    [ "$(uname -s)" = Linux ] && ls /lib/ld-musl-* >/dev/null 2>&1
}

united_jobs() {
    if [ -n "${UNITED_JOBS:-}" ]; then
        echo "$UNITED_JOBS"
    else
        getconf _NPROCESSORS_ONLN 2>/dev/null \
            || sysctl -n hw.ncpu 2>/dev/null \
            || echo 1
    fi
}

united_has() { command -v "$1" >/dev/null 2>&1; }

# GNU make: called gmake on the BSDs.
united_make() {
    if united_has gmake; then gmake "$@"; else make "$@"; fi
}

# united_fetch URL FILE
united_fetch() {
    if united_has curl; then curl -fsSL -o "$2" "$1"
    elif united_has wget; then wget -q -O "$2" "$1"
    elif united_has fetch; then fetch -q -o "$2" "$1"
    elif [ "$(uname -s)" = OpenBSD ]; then ftp -o "$2" "$1"
    else united_err "need curl, wget or fetch to download $1"; return 127
    fi
}

# united_sha256_check FILE SUM
united_sha256_check() {
    if united_has sha256sum; then _u_sum=$(sha256sum "$1")
    elif united_has shasum; then _u_sum=$(shasum -a 256 "$1")
    elif united_has sha256; then _u_sum=$(sha256 -q "$1")
    else united_err "no sha256 tool, cannot verify $1"; return 1
    fi
    _u_sum=${_u_sum%% *}
    if [ "$_u_sum" != "$2" ]; then
        united_err "checksum mismatch for $1: got $_u_sum, expected $2"
        return 1
    fi
}

# united_git_clone [--full] URL DIRECTORY [REF]: clone, of REF if given.
# Shallow unless --full, for servers that only speak dumb HTTP.
united_git_clone() {
    _u_shallow=yes
    if [ "$1" = --full ]; then
        _u_shallow=
        shift
    fi
    if [ $# -ge 3 ]; then
        set -- --branch "$3" "$1" "$2"
    fi
    if [ -n "$_u_shallow" ]; then
        git clone --quiet --depth=1 --recurse-submodules --shallow-submodules "$@"
    else
        git clone --quiet --recurse-submodules "$@"
    fi
}

# Unpack a .tar.gz into the current directory; `tar z` is not POSIX.
# o: do not restore the archive's owners, which fails for root in a
# user namespace (rootless chroots) and is pointless for build trees.
united_unpack() {
    gzip -dc "$1" | tar xof -
}

# united_tarball URL SHA256: download, verify and unpack in the cwd.
united_tarball() {
    _u_tarball=${1##*/}
    united_step "download $_u_tarball" united_fetch "$1" "$_u_tarball"
    united_step "verify checksum" united_sha256_check "$_u_tarball" "$2"
    united_step "unpack" united_unpack "$_u_tarball"
}

# united_git_version: marker text for a git build, run in its checkout.
united_git_version() {
    printf 'git-%s\n' "$(git rev-parse --short HEAD)"
}

# Quote one word for eval.
united_quote() {
    printf "'%s'" "$(printf '%s' "$1" | sed "s/'/'\\\\''/g")"
}

# united_dir_words FLAG [join]: print $UNITED_DIRS as quoted shell words,
# "FLAG DIR ..." or with `join` "FLAGDIR ...". Use with eval and set --.
united_dir_words() {
    _u_words=
    _u_ifs=$IFS
    IFS=:
    set -f
    for _u_dir in $UNITED_DIRS; do
        if [ "${2:-}" = join ]; then
            _u_words="$_u_words $(united_quote "$1$_u_dir")"
        else
            _u_words="$_u_words $(united_quote "$1") $(united_quote "$_u_dir")"
        fi
    done
    set +f
    IFS=$_u_ifs
    printf '%s\n' "$_u_words"
}

# --- scheme selection --------------------------------------------------

# united_select SCHEME[@CHANNEL]: load the scheme module and set
# UNITED_SCHEME, UNITED_CHANNEL, UNITED_FN, UNITED_ROOT.
united_select() {
    case $1 in
        *@*) UNITED_SCHEME=${1%%@*}; UNITED_CHANNEL=${1#*@} ;;
        *) UNITED_SCHEME=$1; UNITED_CHANNEL=stable ;;
    esac
    case $UNITED_CHANNEL in
        stable|git) ;;
        *) united_die "unknown channel '$UNITED_CHANNEL' (expected: $UNITED_CHANNELS)" ;;
    esac
    case $UNITED_SCHEME in
        ''|*/*|.*) united_die "unknown scheme '$UNITED_SCHEME'" ;;
    esac
    [ -f "$UNITED_HOME/lib/schemes/$UNITED_SCHEME.sh" ] \
        || united_die "unknown scheme '$UNITED_SCHEME', see: united available"
    # shellcheck source=/dev/null
    . "$UNITED_HOME/lib/schemes/$UNITED_SCHEME.sh"
    UNITED_FN=$(printf '%s' "$UNITED_SCHEME" | tr - _)
    UNITED_ROOT=$UNITED_PREFIX/$UNITED_SCHEME/$UNITED_CHANNEL
    UNITED_SPEC=$UNITED_SCHEME@$UNITED_CHANNEL
}

united_is_installed() { [ -f "$UNITED_ROOT/.united" ]; }

united_require_installed() {
    united_is_installed \
        || united_die "$UNITED_SPEC is not installed, try: united install $UNITED_SPEC"
}

united_installed() {
    for _u_scheme in $(united_schemes); do
        for _u_channel in $UNITED_CHANNELS; do
            _u_marker=$UNITED_PREFIX/$_u_scheme/$_u_channel/.united
            if [ -f "$_u_marker" ]; then
                printf '%s@%s %s\n' "$_u_scheme" "$_u_channel" "$(cat "$_u_marker")"
            fi
        done
    done
}

# --- installation ------------------------------------------------------

# Build steps print one line each; the output goes to $UNITED_LOG.
# united_step DESCRIPTION COMMAND ...
united_step() {
    _u_desc=$1
    shift
    printf '  - %s\n' "$_u_desc"
    printf '\n$ %s\n' "$*" >>"$UNITED_LOG"
    if [ -n "${UNITED_VERBOSE:-}" ]; then
        _u_status=$UNITED_BUILD/.united-status
        { "$@" 2>&1; echo $? >"$_u_status"; } | tee -a "$UNITED_LOG"
        _u_rc=$(cat "$_u_status")
    else
        "$@" >>"$UNITED_LOG" 2>&1
        _u_rc=$?
    fi
    if [ "$_u_rc" -ne 0 ]; then
        united_build_failed "$_u_desc"
        exit 1
    fi
}

# united_packages [SCHEME ...]: print the system packages listed for
# the current OS in deps/base and deps/SCHEME, on one line.
united_packages() {
    _u_os=$(united_os)
    _u_files=$UNITED_HOME/deps/base
    for _u_scheme in "$@"; do
        _u_files="$_u_files $UNITED_HOME/deps/$_u_scheme"
    done
    for _u_file in $_u_files; do
        [ -f "$_u_file" ] || continue
        sed -n "s/^${_u_os}[[:space:]][[:space:]]*//p" "$_u_file"
    done | tr ' ' '\n' | sed '/^$/d' | sort -u | tr '\n' ' ' | sed 's/ $//'
}

# united deps [SCHEME ...]: packages for this OS, for scripts and CI.
united_deps() {
    for _u_scheme in "$@"; do
        [ -f "$UNITED_HOME/lib/schemes/$_u_scheme.sh" ] \
            || united_die "unknown scheme '$_u_scheme', see: united available"
    done
    _u_pkgs=$(united_packages "$@")
    [ -n "$_u_pkgs" ] || united_die "no package list for '$(united_os)', see deps/"
    printf '%s\n' "$_u_pkgs"
}

united_package_command() {
    case $1 in
        debian) echo "apt-get install" ;;
        fedora) echo "dnf install" ;;
        alpine) echo "apk add" ;;
        arch) echo "pacman -S --needed" ;;
        suse) echo "zypper install" ;;
        macos) echo "brew install" ;;
        freebsd) echo "pkg install" ;;
        openbsd) echo "pkg_add" ;;
        netbsd) echo "pkgin install" ;;
        *) echo "" ;;
    esac
}

united_dependency_hint() {
    _u_os=$(united_os)
    _u_pkgs=$(united_packages "$UNITED_SCHEME")
    _u_cmd=$(united_package_command "$_u_os")
    if [ -n "$_u_pkgs" ] && [ -n "$_u_cmd" ]; then
        united_say "  Make sure the system dependencies are installed ($_u_os), as root:"
        united_say ""
        united_say "    $_u_cmd $_u_pkgs"
        [ "$_u_os" = macos ] && united_say "    xcode-select --install"
    else
        united_say "  No dependency list for '$_u_os' yet: see deps/ in $UNITED_HOME."
    fi
    united_say ""
}

united_issue_hint() {
    united_say "  If they are installed, please open an issue with the log attached:"
    united_say ""
    united_say "    $UNITED_ISSUES/new"
    united_say ""
    united_say "  and mention: $UNITED_SPEC on $(uname -srm) ($(united_os))"
}

united_build_failed() {
    united_say ""
    united_say "* $UNITED_SPEC failed at: $1"
    united_say ""
    tail -n 25 "$UNITED_LOG" | sed 's/^/  | /'
    united_say ""
    united_say "  Full log: $UNITED_LOG"
    united_say ""
    united_dependency_hint
    united_issue_hint
}

# Check build tools before spending time on a build.
united_preflight() {
    _u_missing=
    for _u_tool in git cc ${UNITED_REQUIRES:-}; do
        united_has "$_u_tool" || _u_missing="$_u_missing $_u_tool"
    done
    united_has gmake || united_has make || _u_missing="$_u_missing make"
    united_has curl || united_has wget || united_has fetch \
        || [ "$(uname -s)" = OpenBSD ] || _u_missing="$_u_missing curl"
    [ -z "$_u_missing" ] && return 0
    united_say "* $UNITED_SPEC needs commands that are missing:$_u_missing"
    united_say ""
    united_dependency_hint
    return 1
}

# Called by scheme modules once the build succeeded.
united_mark_installed() {
    printf '%s\n' "$1" >"$UNITED_ROOT/.united"
}

# Install another scheme first, e.g. a release to bootstrap from git.
united_require() {
    (
        united_select "$1"
        united_is_installed || "$UNITED_HOME/united" install "$1"
    )
}

united_write_shim() {
    mkdir -p "$UNITED_PREFIX/bin"
    if [ "$UNITED_CHANNEL" = stable ]; then
        _u_shim=$UNITED_PREFIX/bin/$UNITED_SCHEME
    else
        _u_shim=$UNITED_PREFIX/bin/$UNITED_SCHEME-$UNITED_CHANNEL
    fi
    cat >"$_u_shim" <<EOF
#!/bin/sh
exec $(united_quote "$UNITED_HOME/united") $UNITED_SPEC run "\$@"
EOF
    chmod +x "$_u_shim"
}

united_install_one() (
    united_select "$1"
    UNITED_BUILD=$UNITED_PREFIX/build/$UNITED_SCHEME-$UNITED_CHANNEL
    UNITED_LOG=$UNITED_PREFIX/log/$UNITED_SCHEME-$UNITED_CHANNEL.log
    eval "UNITED_REQUIRES=\${${UNITED_FN}_requires:-}"
    export UNITED_ROOT UNITED_BUILD UNITED_LOG

    if _u_why=$(united_unsupported "$UNITED_SPEC"); then
        united_say "* $UNITED_SPEC is not supported here ($(uname -s) $(uname -m)): $_u_why"
        exit 1
    fi
    united_say "* Installing $UNITED_SPEC into $UNITED_ROOT"
    united_preflight || exit 1

    mkdir -p "$UNITED_PREFIX/log"
    : >"$UNITED_LOG"
    # Builds are not relocatable, so they happen in place: keep the
    # previous install aside, and bring it back if this one fails.
    _u_old=$UNITED_ROOT.old
    # An earlier install was interrupted: its predecessor is in .old.
    if [ -f "$_u_old/.united" ] && ! united_is_installed; then
        rm -rf "$UNITED_ROOT"
        mv "$_u_old" "$UNITED_ROOT"
    fi
    rm -rf "$_u_old" "$UNITED_BUILD"
    if united_is_installed; then
        mv "$UNITED_ROOT" "$_u_old"
    else
        rm -rf "$UNITED_ROOT"
    fi
    mkdir -p "$UNITED_ROOT" "$UNITED_BUILD"

    _u_ok=
    if (cd "$UNITED_BUILD" && "${UNITED_FN}_install" "$UNITED_CHANNEL"); then
        if united_is_installed; then
            _u_ok=yes
        else
            united_build_failed "install did not complete"
        fi
    fi
    if [ -n "$_u_ok" ]; then
        rm -rf "$_u_old"
    else
        rm -rf "$UNITED_ROOT"
        if [ -d "$_u_old" ]; then
            mv "$_u_old" "$UNITED_ROOT"
            united_say "  kept the previous install: $(cat "$UNITED_ROOT/.united")"
        fi
        exit 1
    fi
    united_write_shim
    if [ -z "${UNITED_KEEP_BUILD:-}" ]; then
        rm -rf "$UNITED_BUILD"
        rmdir "$UNITED_PREFIX/build" 2>/dev/null || true
    fi
    united_say "  done: $UNITED_SPEC $(cat "$UNITED_ROOT/.united")"
)

united_install() {
    [ $# -gt 0 ] || { united_usage >&2; exit 1; }
    _u_failed=
    for _u_spec in "$@"; do
        united_install_one "$_u_spec" || _u_failed="$_u_failed $_u_spec"
    done
    if [ -n "$_u_failed" ]; then
        united_err "failed to install:$_u_failed"
        exit 1
    fi
}

# --- running -----------------------------------------------------------

united_abspath() {
    if [ -d "$1" ]; then
        (cd "$1" && pwd -P)
    else
        printf '%s/%s\n' "$(cd "$(dirname "$1")" && pwd -P)" "$(basename "$1")"
    fi
}

# Parse "[DIRECTORY ...] [PROGRAM] [-- ...]" and set UNITED_DIRS
# (colon separated, absolute), UNITED_PROGRAM, UNITED_CONSUMED (how
# many arguments to shift, including "--").
united_parse_targets() {
    UNITED_DIRS=
    UNITED_PROGRAM=
    UNITED_CONSUMED=0
    while [ $# -gt 0 ]; do
        UNITED_CONSUMED=$((UNITED_CONSUMED + 1))
        case $1 in
            --) return 0 ;;
        esac
        if [ -d "$1" ]; then
            _u_dir=$(united_abspath "$1")
            case $_u_dir in
                *:*) united_die "directory names with ':' are not supported: $_u_dir" ;;
            esac
            UNITED_DIRS=${UNITED_DIRS:+$UNITED_DIRS:}$_u_dir
        elif [ -f "$1" ]; then
            [ -z "$UNITED_PROGRAM" ] || united_die "expected one program, got: $UNITED_PROGRAM $1"
            UNITED_PROGRAM=$(united_abspath "$1")
        else
            united_die "no such file or directory: $1"
        fi
        shift
    done
}

# Copy each of $UNITED_DIRS to $UNITED_WORK/src/N, for Schemes that
# write files next to the libraries or need them renamed; sets
# UNITED_COPIES to the colon-separated copies, in the same order.
united_copy_dirs() {
    rm -rf "$UNITED_WORK/src"
    UNITED_COPIES=
    _u_n=0
    _u_ifs=$IFS
    IFS=:
    set -f
    for _u_dir in $UNITED_DIRS; do
        _u_n=$((_u_n + 1))
        mkdir -p "$UNITED_WORK/src/$_u_n"
        cp -Rp "$_u_dir/." "$UNITED_WORK/src/$_u_n/"
        UNITED_COPIES=${UNITED_COPIES:+$UNITED_COPIES:}$UNITED_WORK/src/$_u_n
    done
    set +f
    IFS=$_u_ifs
}

# Per-project scratch space for generated and compiled files.
united_work() {
    UNITED_WORK=$PWD/.united/$UNITED_SCHEME-$UNITED_CHANNEL
    mkdir -p "$UNITED_WORK"
    export UNITED_WORK
}

united_exec() {
    united_parse_targets "$@"
    shift "$UNITED_CONSUMED"
    [ -n "$UNITED_PROGRAM" ] || united_die "exec needs a PROGRAM"
    united_require_installed
    united_work
    "${UNITED_FN}_exec" "$@"
}

united_repl() {
    united_parse_targets "$@"
    [ -z "$UNITED_PROGRAM" ] || united_die "repl takes directories only"
    united_require_installed
    united_work
    "${UNITED_FN}_repl"
}

# Write every .sld file under $UNITED_DIRS to FILE as Scheme strings.
united_library_list() {
    : >"$1"
    _u_ifs=$IFS
    IFS=:
    set -f
    for _u_dir in $UNITED_DIRS; do
        find "$_u_dir" -type f -name '*.sld' | sort \
            | sed 's/[\\"]/\\&/g; s/.*/"&"/' >>"$1"
    done
    set +f
    IFS=$_u_ifs
}

# Run the checks of the selected scheme. Returns 0 pass, 1 fail.
#
# 1. sh lists the .sld files;
# 2. runners/SCHEME.scm + runners/generate.scm, run by that Scheme,
#    read them and write checks.scm, importing every ~check- export
#    (inputs in UNITED_CHECK_* variables);
# 3. runners/harness.scm is appended, and checks.scm runs.
# shellcheck disable=SC2030,SC2031
united_check_selected() (
    united_work
    _u_header=$UNITED_HOME/runners/$UNITED_SCHEME.scm
    [ -f "$_u_header" ] || united_die "no check runner for $UNITED_SCHEME"
    cat "$_u_header" "$UNITED_HOME/runners/generate.scm" >"$UNITED_WORK/generate.scm"
    united_library_list "$UNITED_WORK/libraries.scm"
    rm -f "$UNITED_WORK/checks.scm"

    UNITED_PROGRAM=$UNITED_WORK/generate.scm
    UNITED_CHECK_LABEL=$UNITED_SPEC
    UNITED_CHECK_LIBRARIES=$UNITED_WORK/libraries.scm
    UNITED_CHECK_OUTPUT=$UNITED_WORK/checks.scm
    export UNITED_CHECK_LABEL UNITED_CHECK_LIBRARIES UNITED_CHECK_OUTPUT
    "${UNITED_FN}_exec" \
        || { united_err "$UNITED_SPEC: could not generate checks"; exit 1; }
    cat "$UNITED_HOME/runners/harness.scm" >>"$UNITED_WORK/checks.scm"

    UNITED_PROGRAM=$UNITED_WORK/checks.scm
    "${UNITED_FN}_exec"
)

# shellcheck disable=SC2031
united_check() {
    united_parse_targets "$@"
    [ -z "$UNITED_PROGRAM" ] || united_die "check takes directories only"
    [ -n "$UNITED_DIRS" ] || united_die "check needs at least one DIRECTORY"
    united_require_installed
    united_check_selected
}

# shellcheck disable=SC2031
united_check_all() {
    united_parse_targets "$@"
    [ -z "$UNITED_PROGRAM" ] || united_die "check takes directories only"
    [ -n "$UNITED_DIRS" ] || united_die "check needs at least one DIRECTORY"
    _u_pass=
    _u_fail=
    for _u_spec in $(united_installed | cut -d' ' -f1); do
        united_select "$_u_spec"
        if united_check_selected; then
            _u_pass="$_u_pass $_u_spec"
        else
            _u_fail="$_u_fail $_u_spec"
        fi
    done
    _u_skip=
    for _u_scheme in $(united_available); do
        case " $_u_pass $_u_fail " in
            *" $_u_scheme@"*) ;;
            *) _u_skip="$_u_skip $_u_scheme" ;;
        esac
    done
    # Word splitting is the point: count the words.
    # shellcheck disable=SC2086
    set -- $_u_pass; _u_npass=$#
    # shellcheck disable=SC2086
    set -- $_u_fail; _u_nfail=$#
    # shellcheck disable=SC2086
    set -- $_u_skip; _u_nskip=$#
    united_say ""
    united_say "* Summary: $_u_npass passed, $_u_nfail failed, $_u_nskip not installed"
    [ -z "$_u_pass" ] || united_say "  passed:$_u_pass"
    [ -z "$_u_fail" ] || united_say "  failed:$_u_fail"
    [ -z "$_u_skip" ] || united_say "  not installed:$_u_skip"
    [ "$_u_npass" -gt 0 ] && [ "$_u_nfail" -eq 0 ]
}

united_shell() {
    [ -z "${UNITED_SHELL:-}" ] || united_die "already inside a united shell"
    case ${1:-} in
        --) shift ;;
        '') ;;
        *) united_die "usage: united shell [-- COMMAND ...]" ;;
    esac
    mkdir -p "$UNITED_PREFIX/bin"
    UNITED_SHELL=1
    PATH=$UNITED_PREFIX/bin:$UNITED_HOME:$PATH
    export UNITED_SHELL PATH
    if [ $# -gt 0 ]; then
        exec "$@"
    fi
    united_say "Entering united shell, prefix: $UNITED_PREFIX (exit to leave)"
    exec "${SHELL:-/bin/sh}"
}

united_main() {
    united_init
    united_toolchain_env
    [ $# -gt 0 ] || { united_usage >&2; exit 1; }
    case $1 in
        -h|--help|help) united_usage ;;
        shell) shift; united_shell "$@" ;;
        available) shift; united_available "$@" ;;
        installed) united_installed ;;
        install) shift; united_install "$@" ;;
        prefix) united_say "$UNITED_PREFIX" ;;
        os) united_os ;;
        deps) shift; united_deps "$@" ;;
        all)
            [ "${2:-}" = check ] || united_die "usage: united all check [DIRECTORY ...]"
            shift 2
            united_check_all "$@" ;;
        *)
            [ $# -ge 2 ] || { united_usage >&2; exit 1; }
            united_select "$1"
            _u_command=$2
            shift 2
            case $_u_command in
                exec) united_exec "$@" ;;
                repl) united_repl "$@" ;;
                check) united_check "$@" ;;
                version) united_require_installed; "${UNITED_FN}_version" ;;
                run) united_require_installed; "${UNITED_FN}_run" "$@" ;;
                *) united_die "unknown command '$_u_command', see: united help" ;;
            esac ;;
    esac
}
