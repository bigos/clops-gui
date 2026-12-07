#!/usr/bin/env bash
# Run the clops-gui test suite headlessly.
# Exit status: 0 if all checks pass, 1 otherwise.

set -u

cd "$(dirname "$0")" || exit 1

sbcl --noinform --load ./terminal-test-loader.lisp
status=$?

exit "$status"
