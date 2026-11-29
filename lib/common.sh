# Shared code for united. Sourced by ./united; POSIX sh only.
#
# Conventions:
# - Functions are named united_CLASS_NAME_VERB[_COMPLEMENT], e.g.
#   united_net_url_fetch.
# - No `local`: a function's temporaries are _united_CLASS_NAME_VAR
#   (or united_scheme_NAME_VAR in lib/schemes/NAME.sh) to avoid
#   clobbering. Upper case UNITED_* variables are shared state.
# - Each scheme lives in lib/schemes/NAME.sh and defines, with NAME's
#   dashes turned into underscores, and the prefix united_scheme_NAME_:
#     stable              pinned stable version
#     requires            extra commands needed to build (optional)
#     install CHANNEL     build into $UNITED_ROOT, cwd is the build dir
#     run ARGS...         run the implementation's main binary
#     exec ARGS...        run $UNITED_PROGRAM with $UNITED_DIRS
#     repl                start a REPL with $UNITED_DIRS
#     version             print the implementation's version
#     explain_unsupported_channel CHANNEL
#                         optional: print why CHANNEL cannot be
#                         installed on this machine and return 0,
#                         or return 1 when it can

UNITED_ISSUES=https://github.com/amirouche/united.scheme.rs/issues
UNITED_CHANNELS="stable git"
# Set by `united install --force` only, never from the environment.
UNITED_FORCE=

united_ui_message_print() { printf '%s\n' "$*"; }
united_ui_error_print() { printf 'united: %s\n' "$*" >&2; }
united_ui_error_exit() { united_ui_error_print "$@"; exit 1; }

united_ui_usage_print() {
    cat <<EOF
usage:
  united shell [-- COMMAND ...]       start \$SHELL (or COMMAND) with united on PATH
  united available [--all | CHANNEL]  list the Schemes this machine supports
  united installed                    list installed Schemes
  united install [--force] SCHEME[@CHANNEL] ...
                                      build and install (CHANNEL: stable, git)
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

united_env_prefix_init() {
    : "${UNITED_PREFIX:=${HOME:?HOME is not set}/.local/opt/united}"
    # Drop trailing slashes, refuse the root directory.
    while :; do
        case $UNITED_PREFIX in
            */) UNITED_PREFIX=${UNITED_PREFIX%/} ;;
            *) break ;;
        esac
    done
    case $UNITED_PREFIX in
        '') united_ui_error_exit "UNITED_PREFIX must not be /" ;;
        /*) ;;
        *) united_ui_error_exit "UNITED_PREFIX must be an absolute path: $UNITED_PREFIX" ;;
    esac
    export UNITED_PREFIX UNITED_HOME UNITED_SELF
}

united_scheme_all_list() { united_home_schemes_list; }

# united_scheme_spec_explain_unsupported SPEC: print why SPEC cannot be installed here and
# return 0, or return 1 when it can.
united_scheme_spec_explain_unsupported() (
    united_scheme_spec_select "$1"
    if command -v "united_scheme_${UNITED_FN}_explain_unsupported_channel" >/dev/null 2>&1; then
        "united_scheme_${UNITED_FN}_explain_unsupported_channel" "$UNITED_CHANNEL"
    else
        return 1
    fi
)

# united available [--all | CHANNEL]: the Schemes whose CHANNEL
# (default: stable) can be installed on this machine, or all of them.
united_scheme_available_list() {
    _united_scheme_available_channel=${1:-stable}
    for _united_scheme_available_scheme in $(united_scheme_all_list); do
        if [ "$_united_scheme_available_channel" = --all ] \
                || ! united_scheme_spec_explain_unsupported "$_united_scheme_available_scheme@$_united_scheme_available_channel" >/dev/null; then
            printf '%s\n' "$_united_scheme_available_scheme"
        fi
    done
}

# Print the OS family used to pick system packages.
united_host_os_print() {
    case $(uname -s) in
        Linux)
            _united_host_os_ids=
            if [ -r /etc/os-release ]; then
                _united_host_os_ids=$(. /etc/os-release && printf '%s %s' "${ID:-}" "${ID_LIKE:-}")
            fi
            for _united_host_os_id in $_united_host_os_ids; do
                case $_united_host_os_id in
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
united_host_toolchain_export() {
    case $(uname -s) in
        Darwin) _united_host_toolchain_pkg=$(brew --prefix 2>/dev/null) || _united_host_toolchain_pkg= ;;
        FreeBSD|OpenBSD|DragonFly) _united_host_toolchain_pkg=/usr/local ;;
        NetBSD) _united_host_toolchain_pkg=/usr/pkg ;;
        *) _united_host_toolchain_pkg= ;;
    esac
    [ -n "$_united_host_toolchain_pkg" ] && [ -d "$_united_host_toolchain_pkg/include" ] || return 0
    C_INCLUDE_PATH=$_united_host_toolchain_pkg/include${C_INCLUDE_PATH:+:$C_INCLUDE_PATH}
    CPLUS_INCLUDE_PATH=$_united_host_toolchain_pkg/include${CPLUS_INCLUDE_PATH:+:$CPLUS_INCLUDE_PATH}
    LIBRARY_PATH=$_united_host_toolchain_pkg/lib${LIBRARY_PATH:+:$LIBRARY_PATH}
    PKG_CONFIG_PATH=$_united_host_toolchain_pkg/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}
    export C_INCLUDE_PATH CPLUS_INCLUDE_PATH LIBRARY_PATH PKG_CONFIG_PATH
}

# Linux with musl libc, e.g. Alpine: glibc binaries do not run.
united_host_libc_check_musl() {
    [ "$(uname -s)" = Linux ] && ls /lib/ld-musl-* >/dev/null 2>&1
}

united_host_jobs_print() {
    if [ -n "${UNITED_JOBS:-}" ]; then
        echo "$UNITED_JOBS"
    else
        getconf _NPROCESSORS_ONLN 2>/dev/null \
            || sysctl -n hw.ncpu 2>/dev/null \
            || echo 1
    fi
}

united_host_command_check() { command -v "$1" >/dev/null 2>&1; }

# GNU make: called gmake on the BSDs.
united_host_make_run() {
    if united_host_command_check gmake; then gmake "$@"; else make "$@"; fi
}

# united_net_url_fetch URL FILE
united_net_url_fetch() {
    if united_host_command_check curl; then curl -fsSL -o "$2" "$1"
    elif united_host_command_check wget; then wget -q -O "$2" "$1"
    elif united_host_command_check fetch; then fetch -q -o "$2" "$1"
    elif [ "$(uname -s)" = OpenBSD ]; then ftp -o "$2" "$1"
    else united_ui_error_print "need curl, wget or fetch to download $1"; return 127
    fi
}

# united_file_sha256_check FILE SUM
united_file_sha256_check() {
    if united_host_command_check sha256sum; then _united_file_sha256_sum=$(sha256sum "$1")
    elif united_host_command_check shasum; then _united_file_sha256_sum=$(shasum -a 256 "$1")
    elif united_host_command_check sha256; then _united_file_sha256_sum=$(sha256 -q "$1")
    else united_ui_error_print "no sha256 tool, cannot verify $1"; return 1
    fi
    _united_file_sha256_sum=${_united_file_sha256_sum%% *}
    if [ "$_united_file_sha256_sum" != "$2" ]; then
        united_ui_error_print "checksum mismatch for $1: got $_united_file_sha256_sum, expected $2"
        return 1
    fi
}

# united_net_git_clone [--full] URL DIRECTORY [REF]: clone, of REF if given.
# Shallow unless --full, for servers that only speak dumb HTTP.
united_net_git_clone() {
    _united_net_git_shallow=yes
    if [ "$1" = --full ]; then
        _united_net_git_shallow=
        shift
    fi
    if [ $# -ge 3 ]; then
        set -- --branch "$3" "$1" "$2"
    fi
    if [ -n "$_united_net_git_shallow" ]; then
        git clone --quiet --depth=1 --recurse-submodules --shallow-submodules "$@"
    else
        git clone --quiet --recurse-submodules "$@"
    fi
}

# Unpack a .tar.gz into the current directory; `tar z` is not POSIX.
# o: do not restore the archive's owners, which fails for root in a
# user namespace (rootless chroots) and is pointless for build trees.
united_file_tarball_unpack() {
    gzip -dc "$1" | tar xof -
}

# united_net_tarball_fetch_and_unpack URL SHA256: download, verify and unpack in the cwd.
united_net_tarball_fetch_and_unpack() {
    _united_net_tarball_tarball=${1##*/}
    united_build_step_run "download $_united_net_tarball_tarball" united_net_url_fetch "$1" "$_united_net_tarball_tarball"
    united_build_step_run "verify checksum" united_file_sha256_check "$_united_net_tarball_tarball" "$2"
    united_build_step_run "unpack" united_file_tarball_unpack "$_united_net_tarball_tarball"
}

# united_build_git_print_version: marker text for a git build, run in its checkout.
united_build_git_print_version() {
    printf 'git-%s\n' "$(git rev-parse --short HEAD)"
}

# Quote one word for eval.
united_text_word_quote() {
    printf "'%s'" "$(printf '%s' "$1" | sed "s/'/'\\\\''/g")"
}

# united_text_dirs_print_words FLAG [join]: print $UNITED_DIRS as quoted shell words,
# "FLAG DIR ..." or with `join` "FLAGDIR ...". Use with eval and set --.
united_text_dirs_print_words() {
    _united_text_dirs_words=
    _united_text_dirs_ifs=$IFS
    IFS=:
    set -f
    for _united_text_dirs_dir in $UNITED_DIRS; do
        if [ "${2:-}" = join ]; then
            _united_text_dirs_words="$_united_text_dirs_words $(united_text_word_quote "$1$_united_text_dirs_dir")"
        else
            _united_text_dirs_words="$_united_text_dirs_words $(united_text_word_quote "$1") $(united_text_word_quote "$_united_text_dirs_dir")"
        fi
    done
    set +f
    IFS=$_united_text_dirs_ifs
    printf '%s\n' "$_united_text_dirs_words"
}

# --- scheme selection --------------------------------------------------

# united_scheme_spec_select SCHEME[@CHANNEL]: load the scheme module and set
# UNITED_SCHEME, UNITED_CHANNEL, UNITED_FN, UNITED_ROOT.
united_scheme_spec_select() {
    case $1 in
        *@*) UNITED_SCHEME=${1%%@*}; UNITED_CHANNEL=${1#*@} ;;
        *) UNITED_SCHEME=$1; UNITED_CHANNEL=stable ;;
    esac
    case $UNITED_CHANNEL in
        stable|git) ;;
        *) united_ui_error_exit "unknown channel '$UNITED_CHANNEL' (expected: $UNITED_CHANNELS)" ;;
    esac
    case $UNITED_SCHEME in
        ''|*/*|.*) united_ui_error_exit "unknown scheme '$UNITED_SCHEME'" ;;
    esac
    united_home_scheme_check "$UNITED_SCHEME" \
        || united_ui_error_exit "unknown scheme '$UNITED_SCHEME', see: united available"
    united_home_scheme_load "$UNITED_SCHEME"
    UNITED_FN=$(printf '%s' "$UNITED_SCHEME" | tr - _)
    UNITED_ROOT=$UNITED_PREFIX/$UNITED_SCHEME/$UNITED_CHANNEL
    UNITED_SPEC=$UNITED_SCHEME@$UNITED_CHANNEL
}

united_install_scheme_check() { [ -f "$UNITED_ROOT/.united" ]; }

united_install_scheme_require() {
    united_install_scheme_check \
        || united_ui_error_exit "$UNITED_SPEC is not installed, try: united install $UNITED_SPEC"
}

united_install_scheme_list() {
    for _united_install_scheme_scheme in $(united_scheme_all_list); do
        for _united_install_scheme_channel in $UNITED_CHANNELS; do
            _united_install_scheme_marker=$UNITED_PREFIX/$_united_install_scheme_scheme/$_united_install_scheme_channel/.united
            if [ -f "$_united_install_scheme_marker" ]; then
                printf '%s@%s %s\n' "$_united_install_scheme_scheme" "$_united_install_scheme_channel" "$(cat "$_united_install_scheme_marker")"
            fi
        done
    done
}

# --- installation ------------------------------------------------------

# Build steps print one line each; the output goes to $UNITED_LOG.
# united_build_step_run DESCRIPTION COMMAND ...
united_build_step_run() {
    _united_build_step_desc=$1
    shift
    printf '  - %s\n' "$_united_build_step_desc"
    printf '\n$ %s\n' "$*" >>"$UNITED_LOG"
    if [ -n "${UNITED_VERBOSE:-}" ]; then
        _united_build_step_status=$UNITED_BUILD/.united-status
        { "$@" 2>&1; echo $? >"$_united_build_step_status"; } | tee -a "$UNITED_LOG"
        _united_build_step_rc=$(cat "$_united_build_step_status")
    else
        "$@" >>"$UNITED_LOG" 2>&1
        _united_build_step_rc=$?
    fi
    if [ "$_united_build_step_rc" -ne 0 ]; then
        united_build_failure_report "$_united_build_step_desc"
        exit 1
    fi
}

# united_deps_packages_list [SCHEME ...]: print the system packages listed for
# the current OS in deps/base and deps/SCHEME, on one line.
united_deps_packages_list() {
    _united_deps_packages_os=$(united_host_os_print)
    for _united_deps_packages_scheme in base "$@"; do
        united_home_file_check "deps/$_united_deps_packages_scheme" || continue
        united_home_file_print "deps/$_united_deps_packages_scheme" \
            | sed -n "s/^${_united_deps_packages_os}[[:space:]][[:space:]]*//p"
    done | tr ' ' '\n' | sed '/^$/d' | sort -u | tr '\n' ' ' | sed 's/ $//'
}

# united deps [SCHEME ...]: packages for this OS, for scripts and CI.
united_deps_packages_print() {
    for _united_deps_packages_scheme in "$@"; do
        united_home_scheme_check "$_united_deps_packages_scheme" \
            || united_ui_error_exit "unknown scheme '$_united_deps_packages_scheme', see: united available"
    done
    _united_deps_packages_pkgs=$(united_deps_packages_list "$@")
    [ -n "$_united_deps_packages_pkgs" ] || united_ui_error_exit "no package list for '$(united_host_os_print)', see deps/"
    printf '%s\n' "$_united_deps_packages_pkgs"
}

united_deps_manager_print_command() {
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

united_deps_hint_print() {
    _united_deps_hint_os=$(united_host_os_print)
    _united_deps_hint_pkgs=$(united_deps_packages_list "$UNITED_SCHEME")
    _united_deps_hint_cmd=$(united_deps_manager_print_command "$_united_deps_hint_os")
    if [ -n "$_united_deps_hint_pkgs" ] && [ -n "$_united_deps_hint_cmd" ]; then
        united_ui_message_print "  Make sure the system dependencies are installed ($_united_deps_hint_os), as root:"
        united_ui_message_print ""
        united_ui_message_print "    $_united_deps_hint_cmd $_united_deps_hint_pkgs"
        [ "$_united_deps_hint_os" = macos ] && united_ui_message_print "    xcode-select --install"
    else
        united_ui_message_print "  No dependency list for '$_united_deps_hint_os' yet: see deps/ in the united sources."
    fi
    united_ui_message_print ""
}

united_ui_issue_print_hint() {
    united_ui_message_print "  If they are installed, please open an issue with the log attached:"
    united_ui_message_print ""
    united_ui_message_print "    $UNITED_ISSUES/new"
    united_ui_message_print ""
    united_ui_message_print "  and mention: $UNITED_SPEC on $(uname -srm) ($(united_host_os_print))"
}

united_build_failure_report() {
    united_ui_message_print ""
    united_ui_message_print "* $UNITED_SPEC failed at: $1"
    united_ui_message_print ""
    tail -n 25 "$UNITED_LOG" | sed 's/^/  | /'
    united_ui_message_print ""
    united_ui_message_print "  Full log: $UNITED_LOG"
    united_ui_message_print ""
    united_deps_hint_print
    united_ui_issue_print_hint
}

# Check build tools before spending time on a build.
united_build_tools_check() {
    _united_build_tools_missing=
    for _united_build_tools_tool in git cc ${UNITED_REQUIRES:-}; do
        united_host_command_check "$_united_build_tools_tool" || _united_build_tools_missing="$_united_build_tools_missing $_united_build_tools_tool"
    done
    united_host_command_check gmake || united_host_command_check make || _united_build_tools_missing="$_united_build_tools_missing make"
    united_host_command_check curl || united_host_command_check wget || united_host_command_check fetch \
        || [ "$(uname -s)" = OpenBSD ] || _united_build_tools_missing="$_united_build_tools_missing curl"
    [ -z "$_united_build_tools_missing" ] && return 0
    united_ui_message_print "* $UNITED_SPEC needs commands that are missing:$_united_build_tools_missing"
    united_ui_message_print ""
    united_deps_hint_print
    return 1
}

# Called by scheme modules once the build succeeded.
united_install_scheme_mark() {
    printf '%s\n' "$1" >"$UNITED_ROOT/.united"
}

# Install another scheme first, e.g. a release to bootstrap from git.
united_install_spec_ensure() {
    (
        united_scheme_spec_select "$1"
        united_install_scheme_check \
            || /bin/sh "$UNITED_SELF" install ${UNITED_FORCE:+--force} "$1"
    )
}

united_install_shim_write() {
    mkdir -p "$UNITED_PREFIX/bin"
    if [ "$UNITED_CHANNEL" = stable ]; then
        _united_install_shim_shim=$UNITED_PREFIX/bin/$UNITED_SCHEME
    else
        _united_install_shim_shim=$UNITED_PREFIX/bin/$UNITED_SCHEME-$UNITED_CHANNEL
    fi
    cat >"$_united_install_shim_shim" <<EOF
#!/bin/sh
exec /bin/sh $(united_text_word_quote "$UNITED_SELF") $UNITED_SPEC run "\$@"
EOF
    chmod +x "$_united_install_shim_shim"
}

united_install_spec_run() (
    united_scheme_spec_select "$1"
    UNITED_BUILD=$UNITED_PREFIX/build/$UNITED_SCHEME-$UNITED_CHANNEL
    UNITED_LOG=$UNITED_PREFIX/log/$UNITED_SCHEME-$UNITED_CHANNEL.log
    eval "UNITED_REQUIRES=\${united_scheme_${UNITED_FN}_requires:-}"
    export UNITED_ROOT UNITED_BUILD UNITED_LOG

    if _united_install_spec_why=$(united_scheme_spec_explain_unsupported "$UNITED_SPEC"); then
        united_ui_message_print "* $UNITED_SPEC is not supported here ($(uname -s) $(uname -m)): $_united_install_spec_why"
        if [ -z "$UNITED_FORCE" ]; then
            united_ui_message_print "  To try anyway: united install --force $UNITED_SPEC"
            exit 1
        fi
        united_ui_message_print "  Trying anyway, because of --force."
    fi
    united_ui_message_print "* Installing $UNITED_SPEC into $UNITED_ROOT"
    united_build_tools_check || exit 1

    mkdir -p "$UNITED_PREFIX/log"
    : >"$UNITED_LOG"
    # Builds are not relocatable, so they happen in place: keep the
    # previous install aside, and bring it back if this one fails.
    _united_install_spec_old=$UNITED_ROOT.old
    # An earlier install was interrupted: its predecessor is in .old.
    if [ -f "$_united_install_spec_old/.united" ] && ! united_install_scheme_check; then
        rm -rf "$UNITED_ROOT"
        mv "$_united_install_spec_old" "$UNITED_ROOT"
    fi
    rm -rf "$_united_install_spec_old" "$UNITED_BUILD"
    if united_install_scheme_check; then
        mv "$UNITED_ROOT" "$_united_install_spec_old"
    else
        rm -rf "$UNITED_ROOT"
    fi
    mkdir -p "$UNITED_ROOT" "$UNITED_BUILD"

    _united_install_spec_ok=
    if (cd "$UNITED_BUILD" && "united_scheme_${UNITED_FN}_install" "$UNITED_CHANNEL"); then
        if united_install_scheme_check; then
            _united_install_spec_ok=yes
        else
            united_build_failure_report "install did not complete"
        fi
    fi
    if [ -n "$_united_install_spec_ok" ]; then
        rm -rf "$_united_install_spec_old"
    else
        rm -rf "$UNITED_ROOT"
        if [ -d "$_united_install_spec_old" ]; then
            mv "$_united_install_spec_old" "$UNITED_ROOT"
            united_ui_message_print "  kept the previous install: $(cat "$UNITED_ROOT/.united")"
        fi
        exit 1
    fi
    united_install_shim_write
    if [ -z "${UNITED_KEEP_BUILD:-}" ]; then
        rm -rf "$UNITED_BUILD"
        rmdir "$UNITED_PREFIX/build" 2>/dev/null || true
    fi
    united_ui_message_print "  done: $UNITED_SPEC $(cat "$UNITED_ROOT/.united")"
)

united_install_specs_run() {
    if [ "${1:-}" = --force ]; then
        UNITED_FORCE=yes
        shift
    fi
    [ $# -gt 0 ] || { united_ui_usage_print >&2; exit 1; }
    _united_install_specs_failed=
    for _united_install_specs_spec in "$@"; do
        united_install_spec_run "$_united_install_specs_spec" || _united_install_specs_failed="$_united_install_specs_failed $_united_install_specs_spec"
    done
    if [ -n "$_united_install_specs_failed" ]; then
        united_ui_error_print "failed to install:$_united_install_specs_failed"
        exit 1
    fi
}

# --- running -----------------------------------------------------------

united_file_path_print_absolute() {
    if [ -d "$1" ]; then
        (cd "$1" && pwd -P)
    else
        printf '%s/%s\n' "$(cd "$(dirname "$1")" && pwd -P)" "$(basename "$1")"
    fi
}

# Parse "[DIRECTORY ...] [PROGRAM] [-- ...]" and set UNITED_DIRS
# (colon separated, absolute), UNITED_PROGRAM, UNITED_CONSUMED (how
# many arguments to shift, including "--").
united_run_targets_parse() {
    UNITED_DIRS=
    UNITED_PROGRAM=
    UNITED_CONSUMED=0
    while [ $# -gt 0 ]; do
        UNITED_CONSUMED=$((UNITED_CONSUMED + 1))
        case $1 in
            --) return 0 ;;
        esac
        if [ -d "$1" ]; then
            _united_run_targets_dir=$(united_file_path_print_absolute "$1")
            case $_united_run_targets_dir in
                *:*) united_ui_error_exit "directory names with ':' are not supported: $_united_run_targets_dir" ;;
            esac
            UNITED_DIRS=${UNITED_DIRS:+$UNITED_DIRS:}$_united_run_targets_dir
        elif [ -f "$1" ]; then
            [ -z "$UNITED_PROGRAM" ] || united_ui_error_exit "expected one program, got: $UNITED_PROGRAM $1"
            UNITED_PROGRAM=$(united_file_path_print_absolute "$1")
        else
            united_ui_error_exit "no such file or directory: $1"
        fi
        shift
    done
}

# Copy each of $UNITED_DIRS to $UNITED_WORK/src/N, for Schemes that
# write files next to the libraries or need them renamed; sets
# UNITED_COPIES to the colon-separated copies, in the same order.
united_run_dirs_copy() {
    rm -rf "$UNITED_WORK/src"
    UNITED_COPIES=
    _united_run_dirs_n=0
    _united_run_dirs_ifs=$IFS
    IFS=:
    set -f
    for _united_run_dirs_dir in $UNITED_DIRS; do
        _united_run_dirs_n=$((_united_run_dirs_n + 1))
        mkdir -p "$UNITED_WORK/src/$_united_run_dirs_n"
        cp -Rp "$_united_run_dirs_dir/." "$UNITED_WORK/src/$_united_run_dirs_n/"
        UNITED_COPIES=${UNITED_COPIES:+$UNITED_COPIES:}$UNITED_WORK/src/$_united_run_dirs_n
    done
    set +f
    IFS=$_united_run_dirs_ifs
}

# Per-project scratch space for generated and compiled files.
united_run_workdir_prepare() {
    UNITED_WORK=$PWD/.united/$UNITED_SCHEME-$UNITED_CHANNEL
    mkdir -p "$UNITED_WORK"
    export UNITED_WORK
}

united_run_program_exec() {
    united_run_targets_parse "$@"
    shift "$UNITED_CONSUMED"
    [ -n "$UNITED_PROGRAM" ] || united_ui_error_exit "exec needs a PROGRAM"
    united_install_scheme_require
    united_run_workdir_prepare
    "united_scheme_${UNITED_FN}_exec" "$@"
}

united_run_repl_start() {
    united_run_targets_parse "$@"
    [ -z "$UNITED_PROGRAM" ] || united_ui_error_exit "repl takes directories only"
    united_install_scheme_require
    united_run_workdir_prepare
    "united_scheme_${UNITED_FN}_repl"
}

# Write every .sld file under $UNITED_DIRS to FILE as Scheme strings.
united_check_libraries_list() {
    : >"$1"
    _united_check_libraries_ifs=$IFS
    IFS=:
    set -f
    for _united_check_libraries_dir in $UNITED_DIRS; do
        find "$_united_check_libraries_dir" -type f -name '*.sld' | sort \
            | sed 's/[\\"]/\\&/g; s/.*/"&"/' >>"$1"
    done
    set +f
    IFS=$_united_check_libraries_ifs
}

# Run the checks of the selected scheme. Returns 0 pass, 1 fail.
#
# 1. sh lists the .sld files;
# 2. runners/SCHEME.scm + runners/generate.scm, run by that Scheme,
#    read them and write checks.scm, importing every ~check- export
#    (inputs in UNITED_CHECK_* variables);
# 3. runners/harness.scm is appended, and checks.scm runs.
# shellcheck disable=SC2030,SC2031
united_check_scheme_run() (
    united_run_workdir_prepare
    united_home_file_check "runners/$UNITED_SCHEME.scm" \
        || united_ui_error_exit "no check runner for $UNITED_SCHEME"
    {
        united_home_file_print "runners/$UNITED_SCHEME.scm"
        united_home_file_print runners/generate.scm
    } >"$UNITED_WORK/generate.scm"
    united_check_libraries_list "$UNITED_WORK/libraries.scm"
    rm -f "$UNITED_WORK/checks.scm"

    UNITED_PROGRAM=$UNITED_WORK/generate.scm
    UNITED_CHECK_LABEL=$UNITED_SPEC
    UNITED_CHECK_LIBRARIES=$UNITED_WORK/libraries.scm
    UNITED_CHECK_OUTPUT=$UNITED_WORK/checks.scm
    export UNITED_CHECK_LABEL UNITED_CHECK_LIBRARIES UNITED_CHECK_OUTPUT
    "united_scheme_${UNITED_FN}_exec" \
        || { united_ui_error_print "$UNITED_SPEC: could not generate checks"; exit 1; }
    united_home_file_print runners/harness.scm >>"$UNITED_WORK/checks.scm"

    UNITED_PROGRAM=$UNITED_WORK/checks.scm
    "united_scheme_${UNITED_FN}_exec"
)

# shellcheck disable=SC2031
united_check_targets_run() {
    united_run_targets_parse "$@"
    [ -z "$UNITED_PROGRAM" ] || united_ui_error_exit "check takes directories only"
    [ -n "$UNITED_DIRS" ] || united_ui_error_exit "check needs at least one DIRECTORY"
    united_install_scheme_require
    united_check_scheme_run
}

# shellcheck disable=SC2031
united_check_all_run() {
    united_run_targets_parse "$@"
    [ -z "$UNITED_PROGRAM" ] || united_ui_error_exit "check takes directories only"
    [ -n "$UNITED_DIRS" ] || united_ui_error_exit "check needs at least one DIRECTORY"
    _united_check_all_pass=
    _united_check_all_fail=
    for _united_check_all_spec in $(united_install_scheme_list | cut -d' ' -f1); do
        united_scheme_spec_select "$_united_check_all_spec"
        if united_check_scheme_run; then
            _united_check_all_pass="$_united_check_all_pass $_united_check_all_spec"
        else
            _united_check_all_fail="$_united_check_all_fail $_united_check_all_spec"
        fi
    done
    _united_check_all_skip=
    for _united_check_all_scheme in $(united_scheme_available_list); do
        case " $_united_check_all_pass $_united_check_all_fail " in
            *" $_united_check_all_scheme@"*) ;;
            *) _united_check_all_skip="$_united_check_all_skip $_united_check_all_scheme" ;;
        esac
    done
    # Word splitting is the point: count the words.
    # shellcheck disable=SC2086
    set -- $_united_check_all_pass; _united_check_all_npass=$#
    # shellcheck disable=SC2086
    set -- $_united_check_all_fail; _united_check_all_nfail=$#
    # shellcheck disable=SC2086
    set -- $_united_check_all_skip; _united_check_all_nskip=$#
    united_ui_message_print ""
    united_ui_message_print "* Summary: $_united_check_all_npass passed, $_united_check_all_nfail failed, $_united_check_all_nskip not installed"
    [ -z "$_united_check_all_pass" ] || united_ui_message_print "  passed:$_united_check_all_pass"
    [ -z "$_united_check_all_fail" ] || united_ui_message_print "  failed:$_united_check_all_fail"
    [ -z "$_united_check_all_skip" ] || united_ui_message_print "  not installed:$_united_check_all_skip"
    [ "$_united_check_all_npass" -gt 0 ] && [ "$_united_check_all_nfail" -eq 0 ]
}

united_shell_session_start() {
    [ -z "${UNITED_SHELL:-}" ] || united_ui_error_exit "already inside a united shell"
    case ${1:-} in
        --) shift ;;
        '') ;;
        *) united_ui_error_exit "usage: united shell [-- COMMAND ...]" ;;
    esac
    mkdir -p "$UNITED_PREFIX/bin"
    UNITED_SHELL=1
    PATH=$(united_home_shell_print_path):$PATH
    export UNITED_SHELL PATH
    if [ $# -gt 0 ]; then
        exec "$@"
    fi
    united_ui_message_print "Entering united shell, prefix: $UNITED_PREFIX (exit to leave)"
    exec "${SHELL:-/bin/sh}"
}

united_cli_arguments_dispatch() {
    united_env_prefix_init
    united_host_toolchain_export
    [ $# -gt 0 ] || { united_ui_usage_print >&2; exit 1; }
    case $1 in
        -h|--help|help) united_ui_usage_print ;;
        shell) shift; united_shell_session_start "$@" ;;
        available) shift; united_scheme_available_list "$@" ;;
        installed) united_install_scheme_list ;;
        install) shift; united_install_specs_run "$@" ;;
        prefix) united_ui_message_print "$UNITED_PREFIX" ;;
        os) united_host_os_print ;;
        deps) shift; united_deps_packages_print "$@" ;;
        all)
            [ "${2:-}" = check ] || united_ui_error_exit "usage: united all check [DIRECTORY ...]"
            shift 2
            united_check_all_run "$@" ;;
        *)
            [ $# -ge 2 ] || { united_ui_usage_print >&2; exit 1; }
            united_scheme_spec_select "$1"
            _united_cli_arguments_command=$2
            shift 2
            case $_united_cli_arguments_command in
                exec) united_run_program_exec "$@" ;;
                repl) united_run_repl_start "$@" ;;
                check) united_check_targets_run "$@" ;;
                version) united_install_scheme_require; "united_scheme_${UNITED_FN}_version" ;;
                run) united_install_scheme_require; "united_scheme_${UNITED_FN}_run" "$@" ;;
                *) united_ui_error_exit "unknown command '$_united_cli_arguments_command', see: united help" ;;
            esac ;;
    esac
}
