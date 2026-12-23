# Working on this repo

Ultimate Tic-Tac-Toe, a browser game written in Elm 0.19.1. The app's entry point is `src/Main.elm`; tests are in `tests/`.

## Set up

```bash
scripts/setup-elm.sh
```

This needs Node.js, Python 3 and `curl`. It installs `elm` and `elm-test` globally with npm, then downloads the packages listed in `elm.json`.

### If Elm can't download packages

`elm make` may fail with `PROBLEM DOWNLOADING PACKAGE` and `400 Bad Request`. Elm requests GitHub URLs that end in `/`, and some proxies reject them, including the one in Claude Code cloud sessions. Download the packages with the script instead:

```bash
scripts/elm-fetch-packages elm.json
```

Run it again whenever the dependencies in `elm.json` change. `elm install` can fail for the same reason; if it does, add the package to `elm.json` by hand, including its indirect dependencies, then run the script.

The script needs access to `package.elm-lang.org`, `github.com` and `codeload.github.com`.

## Build and test

```bash
elm make src/Main.elm --output=main.js
elm-test
```

`main.js` is a build output: don't commit it.

## Run

After building, serve the repo root and open http://localhost:8000:

```bash
python3 -m http.server 8000
```

Serve it from the root of the domain: `index.html` loads `/main.js` and `/style.css` with absolute paths.

"2 Players (remote)" needs the [game server](https://github.com/jjst/ultimate-tictactoe-server), which is not currently deployed (#26).

## Deployment

Pushing to `master` runs `.github/workflows/build.yml`, which tests, builds and publishes to the `gh-pages` branch with `deploy.sh`. Don't run `deploy.sh` locally: it resets the checkout's branch and pushes to `gh-pages`.
