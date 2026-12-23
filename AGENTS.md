# Working on this repo

Ultimate Tic-Tac-Toe, a browser game written in Elm 0.19.1. The app's entry point is `src/Main.elm`; tests are in `tests/`.

## Set up

With Node.js installed:

```bash
npm install -g elm@0.19.1-6 elm-test@0.19.1
```

Elm downloads the project's packages on the first build.

### In Claude Code cloud sessions

Run this instead. It also needs Python 3 and `curl`:

```bash
scripts/setup-elm.sh
```

It works around a problem seen in those sessions (December 2026), where `elm make` fails with `PROBLEM DOWNLOADING PACKAGE` and `400 Bad Request`. The error comes from the session's GitHub proxy, which rejects the trailing `/` in the package URLs. It is not known to happen anywhere else.

If the dependencies in `elm.json` change, run `scripts/elm-fetch-packages elm.json` again. `elm install` may fail for the same reason; if it does, add the package to `elm.json` by hand, including its indirect dependencies, then run the script.

If plain `elm make` works in a new cloud session, the workaround is no longer needed: delete `scripts/` and this section.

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
