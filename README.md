<a href='http://www.recurse.com' title='Made with love at the Recurse Center'><img src='https://cloud.githubusercontent.com/assets/2883345/11325206/336ea5f4-9150-11e5-9e90-d86ad31993d8.png' height='20px'/></a>

[Play it here!](https://ultimate-tictactoe.live)

# Ultimate Tic-tac-toe
An implementation of [Ultimate Tic-tac-toe](https://mathwithbaddrawings.com/2013/06/16/ultimate-tic-tac-toe/) in your browser, in Elm. Supports singleplayer, as well as local and remote multiplayer modes.

![A Gif showing the gameplay](https://i.imgur.com/VblIjJ4.gif)

## Run the UI

Install Node.js, then run

```sh
git clone https://github.com/jjst/ultimate-tictactoe.git
cd ultimate-tictactoe/ui
npm install -g elm@0.19.1-6 elm-test@0.19.1-revision9
elm-test
elm make src/Main.elm --output=main.js
python3 -m http.server 8000 --bind 127.0.0.1
```

Open http://localhost:8000 for single-player or local multiplayer.

## Multiplayer server

The Scala server handles remote games over HTTP and WebSockets.
From the repository root, with Java and sbt installed, run

```sh
cd server
sbt test
sbt run
```

The server listens on port 8080 by default. Set `PORT` to change it.
