#!/usr/bin/env bash
set -euo pipefail
printf '%s\n' "$*" >> "$PRIVACY_GUARD_LOG"
exit 42
