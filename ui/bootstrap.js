const app = Elm.Main.init({
  flags: {
    basePath: new URL(".", document.currentScript.src).pathname,
    remotePlayServerUrl:
      "https://ultimate-tictactoe-server-444118021172.europe-west1.run.app",
  },
});

let socket = null;

function disconnect() {
  if (socket) {
    socket.close();
    socket = null;
  }
}

app.ports.joinRemoteGame.subscribe(function (gameUrl) {
  disconnect();
  console.log("Creating new websocket to url: " + gameUrl);
  let newSocket;
  try {
    newSocket = new WebSocket(gameUrl);
  } catch (err) {
    app.ports.gameMessageReceiver.send("E " + err);
    return;
  }
  socket = newSocket;

  // A socket that has been replaced must not affect the current game.
  function receive(message) {
    if (socket === newSocket) {
      app.ports.gameMessageReceiver.send(message);
    }
  }
  // Also sent after an "error" event.
  newSocket.addEventListener("close", function () {
    receive("E connection closed");
  });
  newSocket.addEventListener("message", function (event) {
    receive(event.data);
  });
});

app.ports.leaveRemoteGame.subscribe(disconnect);

app.ports.sendGameMessage.subscribe(function (message) {
  if (socket && socket.readyState === WebSocket.OPEN) {
    socket.send(message);
  }
});
