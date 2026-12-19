#!/bin/bash

# Install the fallback TypeScript language server.
# A project with TypeScript 7 or later does not use it.
# For that project, Emacs uses the tsc of the project as the language server.

set -euo pipefail

if ! command -v npm >/dev/null 2>&1; then
    echo "Install Node.js and npm, then run this script again." >&2
    exit 1
fi

# typescript-language-server needs tsserver.  TypeScript 7 does not have tsserver.
# Thus install TypeScript 6 for projects that do not have TypeScript.
npm install --global --prefix "$HOME/.local" typescript-language-server typescript@6
