#!/usr/bin/env bash
# Run the clops-gui test suite headlessly.
# Exit status: 0 if all checks pass, 1 otherwise.

set -u

cd "$(dirname "$0")" || exit 1

# sbcl --noinform --load ./terminal-test-loader.lisp
# status=$?

# exit "$status"

sbcl --noinform \
     --eval '(pushnew :clops-gui-gtk4 *features*)' \
     --eval '(ql:quickload :clops-gui/gtk4-tests)' \
     --eval '(sb-ext:exit :code (if (clops-gui-tests::run-gtk4-tests) 0 1))'
