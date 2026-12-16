#!/usr/bin/env bash
set -euo pipefail

source_directory=$(cd "$(dirname "$0")/.." && pwd)
test_directory=$(mktemp -d)
trap 'rm -rf "$test_directory"' EXIT
mkdir "$test_directory/bin"
cp "$source_directory/tests/privacy-git-command.sh" "$test_directory/bin/git"
chmod +x "$test_directory/bin/git"
status=0
PRIVACY_GUARD_LOG="$test_directory/git.log" PATH="$test_directory/bin:$PATH" \
  bash "$source_directory/tests/run-ci.sh" > "$test_directory/output.log" 2>&1 || status=$?
if [[ "$status" != 42 ]]; then
  cat "$test_directory/output.log" >&2
  echo "Privacy guard did not propagate the Git failure." >&2
  exit 1
fi
calls=$(cat "$test_directory/git.log")
if [[ "$calls" != "-c safe.directory=$source_directory ls-files -- *.gpg" ]]; then
  echo "Unexpected Git invocation in privacy guard." >&2
  exit 1
fi
echo "Privacy guard: Git listing failures stop CI before copying private files"
