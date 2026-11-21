#!/usr/bin/env sh
# Shorten the OpenCode Go footer label from "OpenCode Go" to "Go" so the pi
# status line uses less footer space.
#
# The label is hardcoded in @tinysquid/pi-opencode-go-usage src/footer.ts;
# upstream 0.2.3 has no config field for it, and the extension's `setStatus`
# key is an internal id, so no wrapper extension can change the text. This
# rewrites the installed copy only: the /opencode-go panel and dashboard keep
# the full name.
#
# Usage:
#   sh scripts/pi/fix-opencode-go-footer.sh          # patch the install
#   sh scripts/pi/fix-opencode-go-footer.sh --check  # report, change nothing
#   sh scripts/pi/fix-opencode-go-footer.sh --wire   # patch + re-apply hook
#
# Run OUTSIDE the pi sandbox: ~/.pi/agent is a read-only bind inside it.
#
# --wire appends a guarded call to ~/throwaway/dopatch.sh, which is already
# the postinstall hook in pi's package.json, so a `pi` package install or
# update re-applies the patch automatically.
#
# Idempotent and version-tolerant: only string literals that start with the
# label are rewritten, so a package version bump needs no edit here. The
# install dir may be read-only even outside the sandbox, so bytes are written
# to a /tmp copy first and then cat'ed over the existing inode (cat truncates
# an existing file, which does not need write permission on its directory).
#
# After patching, run /reload in pi (or restart it) to re-import the extension.

set -u

LABEL="Go"
PKG=${OPENCODE_GO_USAGE_PKG:-$HOME/.pi/agent/npm/node_modules/@tinysquid/pi-opencode-go-usage}
FOOTER=$PKG/src/footer.ts
DOPATCH=${DOPATCH_SH:-/home/chris/throwaway/dopatch.sh}

mode=apply
case ${1:-} in
--wire) mode=wire ;;
--check) mode=check ;;
"") ;;
*)
    printf 'usage: %s [--check|--wire]\n' "$0" >&2
    exit 2
    ;;
esac

# Add the re-apply call to dopatch.sh, before its trailing `exit 0`.
wire_dopatch() {
    if [ ! -f "$DOPATCH" ]; then
        printf '[skip]   no %s to wire\n' "$DOPATCH"
        return 0
    fi
    if grep -q 'fix-opencode-go-footer.sh' "$DOPATCH" 2>/dev/null; then
        printf '[ok]     dopatch.sh already wired\n'
        return 0
    fi
    self=$(CDPATH='' cd -- "$(dirname -- "$0")" && pwd)/$(basename -- "$0")
    if ! python3 - "$DOPATCH" "$self" <<'PYEOF'
import sys

path, hook = sys.argv[1], sys.argv[2]
lines = open(path).readlines()
block = f"""# OpenCode Go footer label ("Go" instead of "OpenCode Go"); see the script
# for the why. Idempotent, so it is safe to call on every install.
if [ -f "{hook}" ]; then
    sh "{hook}" || true
fi
"""
# Insert before the trailing `exit 0`; appending after it would never run.
index = len(lines)
for i in range(len(lines) - 1, -1, -1):
    if lines[i].strip() == "exit 0":
        index = i
        break
lines.insert(index, block)
if index and lines[index - 1].strip():
    lines.insert(index, "\n")
with open(path, "w") as handle:
    handle.writelines(lines)
PYEOF
    then
        printf '[fail]   could not edit %s\n' "$DOPATCH"
        return 1
    fi
    printf '[ok]     wired into %s\n' "$DOPATCH"
}

if [ ! -f "$FOOTER" ]; then
    printf '[fail]   footer.ts not found: %s\n' "$FOOTER"
    printf '         Is @tinysquid/pi-opencode-go-usage installed?\n'
    exit 1
fi

version=$(sed -n 's/.*"version": *"\([^"]*\)".*/\1/p' "$PKG/package.json" 2>/dev/null | head -n 1)
version=${version:-unknown}

if ! grep -q 'OpenCode Go' "$FOOTER"; then
    printf '[ok]     already patched to "%s" (package %s)\n' "$LABEL" "$version"
    [ "$mode" = wire ] && wire_dopatch
    exit 0
fi

if [ "$mode" = check ]; then
    printf '[pending] label is still "OpenCode Go" (package %s)\n' "$version"
    printf '         Run without --check to patch it.\n'
    exit 0
fi

tmp=$(mktemp "${TMPDIR:-/tmp}/opencode-go-footer.XXXXXX") || exit 1
# Rewrite the label only where it opens a string literal, so comments and
# identifiers that mention the plan name are left alone.
if ! sed "s/\([\"\`]\)OpenCode Go/\1$LABEL/g" "$FOOTER" >"$tmp"; then
    rm -f "$tmp"
    printf '[fail]   could not read %s\n' "$FOOTER"
    exit 1
fi

if cmp -s "$FOOTER" "$tmp"; then
    rm -f "$tmp"
    printf '[fail]   "OpenCode Go" is present but no string literal matched.\n'
    printf '         footer.ts changed upstream: update the sed pattern in %s\n' "$0"
    exit 1
fi

changed=$(diff "$FOOTER" "$tmp" | grep -c '^>')
backup=${TMPDIR:-/tmp}/pi-opencode-go-footer-$version.orig.ts
[ -f "$backup" ] || cp "$FOOTER" "$backup" 2>/dev/null

if ! cat "$tmp" >"$FOOTER"; then
    rm -f "$tmp"
    printf '[fail]   cannot write %s\n' "$FOOTER"
    exit 1
fi
rm -f "$tmp"

printf '[ok]     patched %s line(s) to "%s" (package %s)\n' "$changed" "$LABEL" "$version"
printf '         original: %s\n' "$backup"
[ "$mode" = wire ] && wire_dopatch
printf '\nRun /reload in pi (or restart) to pick up the new label.\n'
