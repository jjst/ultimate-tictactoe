#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")"
rev=$(git rev-parse --short HEAD)
pages=$(mktemp -d)
trap 'rm -rf "$pages"' EXIT
# Preserve the custom domain and publish only the built assets.
git fetch origin gh-pages
git worktree add --detach "$pages" FETCH_HEAD
trap 'git worktree remove --force "$pages"' EXIT
sed "s|\$CSS_HASH|${CSS_HASH:?}|g" < index.html > "$pages/index.html"
cp -P main.js bootstrap.js 404.html style.css "$pages/"
cd "$pages"
git add -f main.js bootstrap.js index.html 404.html style.css
git diff --cached --quiet && exit 0
git -c user.name="github-actions[bot]" -c user.email="41898282+github-actions[bot]@users.noreply.github.com" commit -m "Build Pages from $rev"
git push origin HEAD:gh-pages
