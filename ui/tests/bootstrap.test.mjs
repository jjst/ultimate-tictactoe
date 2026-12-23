import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { test } from "node:test";
import { runInNewContext } from "node:vm";

const source = readFileSync(new URL("../bootstrap.js", import.meta.url));

// Runs bootstrap.js with a fake Elm app and fake sockets.
function start() {
  const listeners = {};
  const sockets = [];
  const received = [];
  const outgoing = (name) => ({
    subscribe: (listener) => (listeners[name] ??= []).push(listener),
  });

  class FakeWebSocket {
    static OPEN = 1;
    readyState = 1;
    sent = [];
    handlers = {};

    constructor(url) {
      this.url = url;
      sockets.push(this);
    }
    addEventListener(name, handler) {
      this.handlers[name] = handler;
    }
    send(message) {
      this.sent.push(message);
    }
    close() {
      this.readyState = 3;
    }
  }

  const ports = {
    joinRemoteGame: outgoing("join"),
    leaveRemoteGame: outgoing("leave"),
    sendGameMessage: outgoing("send"),
    gameMessageReceiver: { send: (message) => received.push(message) },
  };
  runInNewContext(source, {
    console: { log() {}, error() {} },
    document: { currentScript: { src: "https://game.example/bootstrap.js" } },
    Elm: { Main: { init: () => ({ ports }) } },
    URL,
    WebSocket: FakeWebSocket,
  });

  const emit = (name, value) =>
    (listeners[name] ?? []).forEach((listener) => listener(value));
  return { emit, sockets, received };
}

test("sends each move once after joining again", () => {
  const { emit, sockets } = start();
  emit("join", "wss://server.example/o");
  emit("join", "wss://server.example/x");
  emit("send", "M X 1 1 1 1");
  assert.deepEqual(
    sockets.map((socket) => socket.sent),
    [[], ["M X 1 1 1 1"]],
  );
});

test("closes the previous connection when joining again", () => {
  const { emit, sockets } = start();
  emit("join", "wss://server.example/o");
  emit("join", "wss://server.example/x");
  assert.deepEqual(
    sockets.map((socket) => socket.readyState),
    [3, 1],
  );
});

test("closes the connection when leaving", () => {
  const { emit, sockets } = start();
  emit("join", "wss://server.example/o");
  emit("leave", null);
  assert.equal(sockets[0].readyState, 3);
});

test("reports a lost connection once", () => {
  const { emit, sockets, received } = start();
  emit("join", "wss://server.example/o");
  // Browsers send both events when a connection fails.
  sockets[0].handlers.error?.("failed");
  sockets[0].handlers.close();
  assert.deepEqual(received, ["E connection closed"]);
});

test("does not report a connection closed on purpose", () => {
  const { emit, sockets, received } = start();
  emit("join", "wss://server.example/o");
  emit("leave", null);
  sockets[0].handlers.close();
  assert.deepEqual(received, []);
});

test("ignores messages and errors from a previous connection", () => {
  const { emit, sockets, received } = start();
  emit("join", "wss://server.example/o");
  emit("join", "wss://server.example/x");
  sockets[0].handlers.message({ data: "S" });
  sockets[0].handlers.close();
  sockets[1].handlers.message({ data: "J X" });
  assert.deepEqual(received, ["J X"]);
});
