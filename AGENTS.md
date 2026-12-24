# Working on this repository

The Elm 0.19.3 browser game lives in `ui/`. The Scala multiplayer server
lives in `server/`. Run commands from the indicated directory.

## UI

Use Node.js 24 and the tools pinned in `ui/package-lock.json`.

```sh
cd ui
npm ci
npm run check
npx serve@14.2.4 -s . -l tcp://127.0.0.1:8000
```

Open http://127.0.0.1:8000. Serve the UI with a trailing slash so relative
asset URLs and game links work at the root or under a project path. The entry point is `ui/src/Main.elm`.
It wraps `ui/src/App.elm`, where `init` and `update` return an `Effect`
(`ui/src/Effect.elm`) instead of a `Cmd`. Add new side effects there.
Tests live in `ui/tests/`. `AppTest.elm` runs the whole app with
`elm-program-test`: clicks, time, HTTP and ports, without a browser. The check runs format validation, lint, tests
and an optimized build. Use `npm run format` to apply formatting.
Keep generated `ui/main.js` out of Git.

Elm fetches packages on first use. Some Claude Code cloud proxies reject
GitHub package URLs ending in a slash with HTTP 400. In that environment,
populate the Elm cache during environment setup.

## Server

Use JDK 21 and sbt.

```sh
cd server
sbt check
sbt run
```

Use `sbt fmt` to format Scala and sbt files. The server defaults to port
8080. For local remote play, temporarily set `remotePlayServerUrl` in
`ui/bootstrap.js` to `http://127.0.0.1:8080`. Keep that override local.
Check both projects when changing the shared WebSocket text protocol.

## Deployment

The UI and server workflows in `.github/workflows/` run independently.
On pushes to `master`, the UI workflow publishes the tested static files
directly to GitHub Pages using an artifact and OIDC. Configure the custom
domain in Settings → Pages. The Server workflow deploys to Cloud Run after
`sbt check` passes on pushes to `master` affecting `server/` or the workflow.
Each deployment ends active games. Keep the deploy job serialized and
verify `/health` after rollout. Only that job gets an OIDC token. Keep
the runtime account role-free and the workflow path in sync with the
Google provider condition in `server/setup-deploy.sh`. For setup, see "Deploy to Cloud Run" in `README.md`.
