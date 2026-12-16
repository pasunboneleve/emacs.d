#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."
source_directory=$PWD
tracked_private_files=$(git -c safe.directory="$source_directory" ls-files -- '*.gpg')
if [[ -n "$tracked_private_files" ]]; then
  echo "Private encrypted configuration must not be tracked." >&2
  exit 1
fi
bash tests/privacy-guard.sh
test_root=${CI_TEST_ROOT:-$(mktemp -d)}
mkdir -p "$test_root/config" "$test_root/home" "$test_root/logs"
export HOME="$test_root/home"
export GNUPGHOME="$HOME/.gnupg"
mkdir -m 700 "$GNUPGHOME"
export EMACS_TEST_DIRECTORY="$test_root/config"
export NATIVE_DISABLED=1
trap 'gpgconf --kill all' EXIT

# Copy only tracked sources: local bytecode and package caches must not mask failures.
git -c safe.directory="$source_directory" ls-files -z -- '*.el' '*.gpg' '*.py' '*.sh' | while IFS= read -r -d '' path; do
  mkdir -p "$EMACS_TEST_DIRECTORY/$(dirname "$path")"
  cp "$source_directory/$path" "$EMACS_TEST_DIRECTORY/$path"
done
cd "$EMACS_TEST_DIRECTORY"
emacs --version | head -n 1
emacs -Q --batch -l tests/check-lisp.el 2>&1 | tee "$test_root/logs/syntax.log"
emacs -Q --batch -l tests/compiler-tests.el -f ert-run-tests-batch-and-exit 2>&1 | tee "$test_root/logs/compiler.log"
emacs -Q --batch -l tests/startup-default-tests.el -f ert-run-tests-batch-and-exit 2>&1 | tee "$test_root/logs/startup-defaults.log"
emacs -Q --batch -l tests/portability-tests.el -f ert-run-tests-batch-and-exit 2>&1 | tee "$test_root/logs/portability.log"
emacs -Q --batch -l tests/bundled-eglot-tests.el -f ert-run-tests-batch-and-exit 2>&1 | tee "$test_root/logs/bundled-eglot.log"
emacs -Q --batch -l tests/tool-installation-tests.el -f ert-run-tests-batch-and-exit 2>&1 | tee "$test_root/logs/tool-installation.log"
emacs -Q --batch -l tests/machine-policy-tests.el -f ert-run-tests-batch-and-exit 2>&1 | tee "$test_root/logs/machine-policy.log"
emacs -Q --batch -l tests/secrets-integration.el -f ert-run-tests-batch-and-exit 2>&1 | tee "$test_root/logs/secrets.log"

# Exercise HTTPS fallback despite a pre-existing SSH rewrite and no private keys.
git config --global url.git@github.com:.insteadOf https://github.com/
emacs -Q --batch -l tests/first-use-smoke.el 2>&1 | tee "$test_root/logs/first-use.log"
GIT_CONFIG_GLOBAL=/dev/null emacs -Q --batch \
  -L "$EMACS_TEST_DIRECTORY/elpaca/sources/elpaca" \
  -l tests/package-menu-tests.el -f ert-run-tests-batch-and-exit \
  2>&1 | tee "$test_root/logs/package-menu.log"
NATIVE_DISABLED=0 emacs -Q --batch -l tests/bootstrap-smoke.el 2>&1 | tee "$test_root/logs/ordinary-startup.log"
emacs -Q --batch -l tests/tools-smoke.el 2>&1 | tee "$test_root/logs/tools.log"
