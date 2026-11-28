#!/bin/sh
# Self test for united: every installed Scheme must pass tests/passing,
# and report exactly 1 pass and 2 failures, exiting non-zero, on
# tests/failing.
set -u
cd "$(dirname "$0")/.." || exit 1
# The united under test: UNITED may name a generated single file.
UNITED=${UNITED:-./united}
export UNITED

specs=$("$UNITED" installed | cut -d' ' -f1)
[ -n "$specs" ] || { echo "selftest: nothing installed" >&2; exit 1; }

bad=
for spec in $specs; do
    if ! "$UNITED" "$spec" check tests/passing; then
        bad="$bad $spec(passing)"
    fi
    out=$("$UNITED" "$spec" check tests/failing 2>&1)
    rc=$?
    printf '%s\n' "$out"
    if [ "$rc" -eq 0 ] || ! printf '%s\n' "$out" | grep -q '^  1 passed, 2 failed$'; then
        bad="$bad $spec(failing)"
    fi
done

echo
if [ -n "$bad" ]; then
    echo "selftest: FAILED:$bad"
    exit 1
fi
echo "selftest: ok: $(printf "%s" "$specs" | tr "\n" " ")"
