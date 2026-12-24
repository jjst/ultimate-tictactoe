import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { mkdtempSync, readFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { before, test } from "node:test";
import { fileURLToPath } from "node:url";
import { JSDOM } from "jsdom";

// Marks are animated when their element is created. Elm creates elements again
// when others are added before them, which replays the animation of old marks.

const marks =
  ".animated-cross, .animated-circle, .animated-meta-cross, .animated-meta-circle";
let program;

before(() => {
  const directory = mkdtempSync(join(tmpdir(), "tictactoe-"));
  const output = join(directory, "main.js");
  try {
    execFileSync("elm", ["make", "src/Main.elm", `--output=${output}`], {
      cwd: fileURLToPath(new URL("..", import.meta.url)),
      stdio: "pipe",
    });
    program = readFileSync(output, "utf8");
  } finally {
    rmSync(directory, { recursive: true });
  }
});

// Runs the real app. Its timers fire at once, so that the AI plays immediately.
function start(t) {
  const { window } = new JSDOM("<!doctype html><body></body>", {
    url: "https://game.example/",
    runScripts: "outside-only",
  });
  t.after(() => window.close());
  window.setTimeout = (callback) => setTimeout(callback, 0);
  window.requestAnimationFrame = (callback) => setTimeout(callback, 0);
  window.eval(program);
  window.Elm.Main.init({
    flags: { basePath: "/", remotePlayServerUrl: null, canShare: false },
  });
  return window;
}

async function settle() {
  for (let i = 0; i < 6; i++) {
    await new Promise((resolve) => setTimeout(resolve, 0));
  }
}

async function click(window, element) {
  element.dispatchEvent(new window.MouseEvent("click", { bubbles: true }));
  await settle();
}

async function choose(window, label) {
  const button = [...window.document.querySelectorAll("button")].find(
    (b) => b.textContent === label,
  );
  assert.ok(button, `no "${label}" button`);
  await click(window, button);
}

// Plays the first free cell until the game ends. After each turn, all the marks
// that were on the board must still be the same elements.
async function playWholeGame(window) {
  const { document } = window;
  let previous = [];
  let turns = 0;
  for (;;) {
    const cell = document.querySelector(".active-board .ghost rect");
    if (!cell) break;
    await click(window, cell);
    turns++;
    const current = new Set(document.querySelectorAll(marks));
    const redrawn = previous.filter((mark) => !current.has(mark)).length;
    assert.equal(redrawn, 0, `turn ${turns} drew ${redrawn} old marks again`);
    assert.ok(current.size > previous.length, `turn ${turns} drew no mark`);
    previous = [...current];
  }
  assert.ok(turns > 8, `the game stopped after ${turns} turns`);
}

test("only new marks are drawn, with two players on one screen", async (t) => {
  const window = start(t);
  await choose(window, "2 Players (local)");
  await playWholeGame(window);
});

test("only the last move of each tutorial page is animated", async (t) => {
  const window = start(t);
  await choose(window, "How to play");
  const pages = [
    // The last move wins a small board and the game
    { marks: 1, wonBoards: 1, strokes: 2, fadingBoards: 1 },
    { marks: 1, wonBoards: 0, strokes: 0, fadingBoards: 8 },
    { marks: 1, wonBoards: 0, strokes: 0, fadingBoards: 7 },
  ];
  for (const [index, expected] of pages.entries()) {
    if (index > 0) await choose(window, "Next");
    const picture = window.document.querySelector(".tutorial-board");
    const count = (selector) =>
      [...picture.querySelectorAll(selector)].filter(
        (element) =>
          !element.matches(".settled, .settled-marks, .settled-marks *"),
      ).length;
    assert.deepEqual(
      {
        marks: count(".animated-cross, .animated-circle"),
        wonBoards: count(".animated-meta-cross, .animated-meta-circle"),
        strokes: count(".animated-stroke"),
        fadingBoards: count(".active-board, .inactive-board"),
      },
      expected,
    );
  }
});

test("only new marks are drawn, against the AI", async (t) => {
  const window = start(t);
  await choose(window, "1 Player vs AI");
  await choose(window, "Easy");
  await playWholeGame(window);
});
