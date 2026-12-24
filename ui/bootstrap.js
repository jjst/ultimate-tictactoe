const app = Elm.Main.init({
  flags: {
    basePath: new URL(".", document.currentScript.src).pathname,
    remotePlayServerUrl:
      "https://ultimate-tictactoe-server-444118021172.europe-west1.run.app",
    canShare: typeof navigator.share === "function",
    reducedMotion: matchMedia("(prefers-reduced-motion: reduce)").matches,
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

async function copyLink(link) {
  try {
    await navigator.clipboard.writeText(link);
    app.ports.linkCopied.send(true);
  } catch {
    app.ports.linkCopied.send(false);
  }
}

app.ports.copyLink.subscribe(copyLink);

app.ports.shareLink.subscribe(async function (link) {
  try {
    // Messaging apps send the text with the link. Others, such as email, use the
    // title as well. The text may end up before or after the link, or on its own.
    await navigator.share({
      title: "Ultimate Tic-Tac-Toe",
      text: "Think you can beat me at Ultimate Tic-Tac-Toe? ❌⭕ Join my game!",
      url: link,
    });
  } catch (err) {
    // An "AbortError" means that the player closed the share menu.
    if (err.name !== "AbortError") {
      await copyLink(link);
    }
  }
});
