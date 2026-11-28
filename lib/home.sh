# Where united's own files are. This is the source layout; the single
# file made by tools/bundle.sh defines these functions itself.

united_home_schemes_list() {
    for _united_home_schemes_file in "$UNITED_HOME"/lib/schemes/*.sh; do
        _united_home_schemes_name=${_united_home_schemes_file##*/}
        printf '%s\n' "${_united_home_schemes_name%.sh}"
    done
}

# united_home_scheme_check NAME: is there a module for this Scheme?
united_home_scheme_check() { [ -f "$UNITED_HOME/lib/schemes/$1.sh" ]; }

united_home_scheme_load() {
    # shellcheck source=/dev/null
    . "$UNITED_HOME/lib/schemes/$1.sh"
}

# united_home_file_check PATH, united_home_file_print PATH: the data
# files, deps/*, runners/* and lib/patches/*.
united_home_file_check() { [ -f "$UNITED_HOME/$1" ]; }
united_home_file_print() { cat "$UNITED_HOME/$1"; }

# Directories `united shell` puts first on PATH.
united_home_shell_print_path() { printf '%s\n' "$UNITED_PREFIX/bin:$UNITED_HOME"; }
