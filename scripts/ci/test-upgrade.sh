#!/usr/bin/env bash
# End-to-end test of `typr upgrade`: the given binary replaces a copy of itself
# with a real published release. Runs on Linux, macOS and Windows (Git Bash).
#
#   scripts/ci/test-upgrade.sh <path-to-typr>
#
# crates/typr-cli/tests/upgrade.rs covers the error paths, but only on Unix and
# with a shell script standing in for typr. This one checks what it cannot: the
# real archive is unpacked, the real binary starts, and a running `.exe` is
# replaced on Windows.
#
# Needs `gh` (authenticated, or GH_TOKEN) and Python. The release metadata is
# fetched with `gh` and served locally, because the anonymous GitHub API limit
# (60 requests per hour per IP) is often used up on shared CI runners. The
# archive and checksums.txt come from github.com, as for a user.
set -euo pipefail

REPO=we-data-ch/typr
BIN=${1:?usage: scripts/ci/test-upgrade.sh <path-to-typr>}
PORT=${TYPR_TEST_PORT:-8917}

fail() { echo "FAIL: $*" >&2; exit 1; }

case "$(uname -s)" in
  MINGW*|MSYS*|CYGWIN*) EXE=typr.exe; PYTHON=python;  native() { cygpath -m "$1"; } ;;
  *)                    EXE=typr;     PYTHON=python3; native() { printf '%s\n' "$1"; } ;;
esac

WORK=$(mktemp -d)
SERVER=
cleanup() {
  if [ -n "$SERVER" ]; then kill "$SERVER" 2>/dev/null || true; wait "$SERVER" 2>/dev/null || true; fi
  rm -rf "$WORK" || true
}
trap cleanup EXIT

mkdir "$WORK/bin"
cp "$BIN" "$WORK/bin/$EXE"
TYPR="$WORK/bin/$EXE"
version() { "$TYPR" --version | tr -d '\r' | awk '{print $NF}'; }
CURRENT=$(version)

# The most recent stable release that is not the version under test: usually
# older than it, which is why the tag is pinned (a downgrade must be explicit).
TAG=$(gh api "repos/$REPO/releases?per_page=30" \
  --jq "[.[] | select((.draft or .prerelease) | not) | .tag_name | select(. != \"v$CURRENT\")][0]" | tr -d '\r')
case "$TAG" in v*) ;; *) fail "no release other than v$CURRENT to install" ;; esac
echo "== $CURRENT -> $TAG"

API="$WORK/api/repos/$REPO/releases/tags"
mkdir -p "$API"
gh api "repos/$REPO/releases/tags/$TAG" > "$API/$TAG"
"$PYTHON" -m http.server "$PORT" --bind 127.0.0.1 --directory "$(native "$WORK/api")" >/dev/null 2>&1 &
SERVER=$!
curl --silent --fail --output /dev/null --retry 20 --retry-delay 1 --retry-connrefused \
  "http://127.0.0.1:$PORT/repos/$REPO/releases/tags/$TAG" || fail "the local API server did not start"

export TYPR_UPGRADE_API_BASE="http://127.0.0.1:$PORT"
# Marks the folder as ours: outside the home directory, upgrade would refuse it.
TYPR_INSTALL_DIR=$(native "$WORK/bin")
export TYPR_INSTALL_DIR

echo "== --check reports and changes nothing"
code=0; "$TYPR" upgrade --check --version "$TAG" || code=$?
[ "$code" -eq 1 ] || fail "--check exited $code instead of 1"
[ "$(version)" = "$CURRENT" ] || fail "--check changed the binary"

echo "== upgrade replaces the running binary"
"$TYPR" upgrade --version "$TAG" --yes || fail "upgrade exited $?"
[ "v$(version)" = "$TAG" ] || fail "the binary announces $(version) instead of $TAG"

# On Windows the previous .exe cannot be deleted while it runs: the next upgrade
# does it. Elsewhere this second run just has nothing to do.
echo "== a second upgrade is a no-op and leaves only $EXE"
"$TYPR" upgrade --version "$TAG" --yes || fail "the second upgrade exited $?"
LEFT=$(ls -A "$WORK/bin")
[ "$LEFT" = "$EXE" ] || fail "files left behind: $LEFT"

echo "OK: typr upgrade works on $(uname -s)"
