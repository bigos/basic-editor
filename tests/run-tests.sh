#!/usr/bin/env bash

cd "$(dirname "${BASH_SOURCE[0]}")"

sbcl --load ./all-tests-loader.lisp
