#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "${BASH_SOURCE[0]}")"

if [[ -z "${RUN_GUI_TESTS:-}" && -z "${DISPLAY:-}" && -z "${WAYLAND_DISPLAY:-}" ]]; then
    echo "error: GUI tests require RUN_GUI_TESTS, DISPLAY, or WAYLAND_DISPLAY" >&2
    exit 1
fi


exec sbcl --noinform --load ./all-tests-loader.lisp
