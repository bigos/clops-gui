#!/usr/bin/env bash
# Run the clops-gui test suite headlessly.
# Exit status: 0 if all checks pass, 1 otherwise.

set -u

cd "$(dirname "$0")" || exit 1


sbcl --noinform \
     --eval '(pushnew :clops-gui-gtk4 *features*)' \
     --eval '(ql:quickload :clops-gui/gtk4-tests)' \
     --load ./terminal-test-loader.lisp

status=$?
exit "$status"
