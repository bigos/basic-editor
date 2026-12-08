#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "${BASH_SOURCE[0]}")"
exec sbcl --non-interactive --load ./all-tests-loader.lisp
