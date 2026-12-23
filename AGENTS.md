# Working on this repo

Ultimate Tic-Tac-Toe, a browser game written in Elm 0.19.1. The app's entry point is `src/Main.elm`; tests are in `tests/`.

## Set up

With Node.js installed:

```bash
npm install -g elm@0.19.1-6 elm-test@0.19.1
```

Elm downloads the project's packages on the first build.

In Claude Code cloud sessions, that download can fail with `400 Bad Request`, because the session's GitHub proxy rejects the trailing `/` in Elm's package URLs (seen in December 2026). It is not a problem with this project. Use a cloud environment that downloads the packages in its setup script.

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
