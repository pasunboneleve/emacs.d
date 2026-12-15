#!/usr/bin/env bash
set -euo pipefail
[[ ${HOMEBREW_NO_ASK:-} == 1 ]]
[[ "$*" == 'install gnupg' ]]
printf 'installed\n' > "$BE_BREW_TEST_MARKER"
