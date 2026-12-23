<a href='http://www.recurse.com' title='Made with love at the Recurse Center'><img src='https://cloud.githubusercontent.com/assets/2883345/11325206/336ea5f4-9150-11e5-9e90-d86ad31993d8.png' height='20px'/></a>

[Play it here!](https://ultimate-tictactoe.live)

# Ultimate Tic-tac-toe
An implementation of [Ultimate Tic-tac-toe](https://mathwithbaddrawings.com/2013/06/16/ultimate-tic-tac-toe/) in your browser, in Elm. Supports singleplayer, as well as local and remote multiplayer modes.

![A Gif showing the gameplay](https://i.imgur.com/VblIjJ4.gif)

## Run the UI

Install Node.js 22, then run

```sh
git clone https://github.com/jjst/ultimate-tictactoe.git
cd ultimate-tictactoe/ui
npm install -g elm@0.19.1-6 elm-test@0.19.1-revision9
elm-test
elm make src/Main.elm --output=main.js
npx serve@14.2.4 -s . -l tcp://127.0.0.1:8000
```

Open http://127.0.0.1:8000 for single-player or local multiplayer.

## Multiplayer server

The Scala server handles remote games over HTTP and WebSockets.
From the repository root, with JDK 21 and sbt installed, run

```sh
cd server
sbt test
sbt run
```

The server listens on port 8080 by default. Set `PORT` to change it.

For local testing with the UI, temporarily set `remotePlayServerUrl` in
`ui/index.html` to `http://127.0.0.1:8080` and reload the page. The old
Scalingo endpoint is offline. Server hosting is tracked in
[#26](https://github.com/jjst/ultimate-tictactoe/issues/26).

## Continuous integration

Pull requests and pushes to `master` run the checks for each changed
directory. After a successful UI build on `master`, the UI workflow uses
the `GH_TOKEN` repository secret to publish the built files at the root of
`gh-pages`. The server workflow runs the Scala tests.
