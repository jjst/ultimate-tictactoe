#!/bin/bash
# Install Elm and elm-test, and download the project's Elm packages.
set -euo pipefail
cd "$(dirname "$0")/.."

npm install -g --no-fund --no-audit elm@0.19.1-6 elm-test@0.19.1
scripts/elm-fetch-packages elm.json
