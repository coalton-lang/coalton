#!/usr/bin/env bash

set -euo pipefail

SCRIPT_DIR=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
PROJECT_ROOT=$(cd -- "$SCRIPT_DIR/.." && pwd)

MISER_BIN=${MISER_BIN:-miser}

cd "$PROJECT_ROOT"

"$MISER_BIN" \
  --load coalton-config.lisp \
  --load ci/build-mine.lisp
