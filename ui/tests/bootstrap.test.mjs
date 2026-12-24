import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { test } from "node:test";
import { runInNewContext } from "node:vm";

const source = readFileSync(new URL("../bootstrap.js", import.meta.url));

// Runs bootstrap.js with a fake Elm app, fake sockets and the given navigator.
function start(navigator = {}, reducedMotion = false) {
  const listeners = {};
  const sockets = [];
  const received = [];
  const copied = [];
  let flags;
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
    copyLink: outgoing("copy"),
    shareLink: outgoing("share"),
    linkCopied: { send: (success) => copied.push(success) },
  };
  runInNewContext(source, {
    console: { log() {}, error() {} },
    document: { currentScript: { src: "https://game.example/bootstrap.js" } },
    Elm: {
      Main: {
        init: (options) => {
          flags = options.flags;
          return { ports };
        },
      },
    },
    matchMedia: (query) => ({
      matches: reducedMotion && query === "(prefers-reduced-motion: reduce)",
    }),
    navigator,
    URL,
    WebSocket: FakeWebSocket,
  });

  const emit = (name, value) =>
    Promise.all((listeners[name] ?? []).map((listener) => listener(value)));
  return { emit, sockets, received, copied, flags };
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

// A clipboard that keeps what is written to it.
function fakeClipboard() {
  const texts = [];
  return { texts, writeText: async (text) => void texts.push(text) };
}

function failingShare(name) {
  return async () => {
    throw Object.assign(new Error(name), { name });
  };
}

test("tells whether the browser can share", () => {
  assert.equal(start().flags.canShare, false);
  assert.equal(start({ share() {} }).flags.canShare, true);
});

test("tells whether the player prefers reduced motion", () => {
  assert.equal(start().flags.reducedMotion, false);
  assert.equal(start({}, true).flags.reducedMotion, true);
});

test("copies the link", async () => {
  const clipboard = fakeClipboard();
  const { emit, copied } = start({ clipboard });
  await emit("copy", "https://game.example/?game=ABCD");
  assert.deepEqual(clipboard.texts, ["https://game.example/?game=ABCD"]);
  assert.deepEqual(copied, [true]);
});

test("reports when the link cannot be copied", async () => {
  // There is no clipboard on pages served without HTTPS.
  const { emit, copied } = start();
  await emit("copy", "https://game.example/?game=ABCD");
  assert.deepEqual(copied, [false]);
});

test("shares the link with an invitation", async () => {
  const shared = [];
  const { emit, copied } = start({ share: async (data) => shared.push(data) });
  await emit("share", "https://game.example/?game=ABCD");
  assert.equal(shared.length, 1);
  // Some browsers and apps drop the text when there is also a "url".
  assert.equal(shared[0].url, undefined);
  assert.match(
    shared[0].text,
    /Join my game! https:\/\/game\.example\/\?game=ABCD$/,
  );
  assert.deepEqual(copied, []);
});

test("does nothing when the share menu is closed", async () => {
  const clipboard = fakeClipboard();
  const share = failingShare("AbortError");
  const { emit, copied } = start({ clipboard, share });
  await emit("share", "https://game.example/?game=ABCD");
  assert.deepEqual(copied, []);
});

test("copies the link when sharing fails", async () => {
  const clipboard = fakeClipboard();
  const share = failingShare("NotAllowedError");
  const { emit, copied } = start({ clipboard, share });
  await emit("share", "https://game.example/?game=ABCD");
  assert.deepEqual(clipboard.texts, ["https://game.example/?game=ABCD"]);
  assert.deepEqual(copied, [true]);
});
