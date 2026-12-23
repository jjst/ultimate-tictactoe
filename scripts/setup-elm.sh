#!/bin/bash
# Set up Elm in a Claude Code cloud session. See AGENTS.md.
set -euo pipefail
cd "$(dirname "$0")/.."

npm install -g --no-fund --no-audit elm@0.19.1-6 elm-test@0.19.1
scripts/elm-fetch-packages elm.json
