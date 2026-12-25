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
  ".animated-cross, .animated-circle, .animated-meta-cross, .animated-meta-circle, .animated-stroke";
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
  // The game behind the menu never stops by itself.
  let isClosed = false;
  t.after(() => {
    isClosed = true;
    window.close();
  });
  const runSoon = (callback) => setTimeout(() => isClosed || callback(), 0);
  window.setTimeout = runSoon;
  window.requestAnimationFrame = runSoon;
  window.eval(program);
  window.Elm.Main.init({
    flags: {
      basePath: "/",
      remotePlayServerUrl: null,
      canShare: false,
      reducedMotion: false,
    },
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

async function pick(window, label) {
  const selector = `.options [aria-label="${label}"]`;
  await click(window, window.document.querySelector(selector));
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
  await choose(window, "Play");
  await playWholeGame(window);
});

test("only new marks are drawn, behind the menu", async (t) => {
  const window = start(t);
  const { document } = window;
  let previous = [];
  let moves = 0;
  while (moves < 8) {
    await new Promise((resolve) => setTimeout(resolve, 0));
    const current = [...document.querySelectorAll(marks)];
    if (current.length === previous.length) continue;
    const redrawn = previous.filter((mark) => !current.includes(mark)).length;
    assert.equal(redrawn, 0, `move ${moves} drew ${redrawn} old marks again`);
    previous = current;
    moves++;
  }
});

for (const side of ["X", "O"]) {
  test(`only new marks are drawn, against the AI as ${side}`, async (t) => {
    const window = start(t);
    await choose(window, "1 Player vs AI");
    await pick(window, side);
    await pick(window, "Easy");
    await choose(window, "Play");
    await playWholeGame(window);
  });
}

test("only new marks are drawn, when stepping through a replay", async (t) => {
  const window = start(t);
  const { document } = window;
  await choose(window, "2 Players (local)");
  await choose(window, "Play");
  await playWholeGame(window);
  await choose(window, "Watch replay");
  await click(window, document.querySelector('[aria-label="Pause"]'));
  let previous = [...document.querySelectorAll(marks)];
  let steps = 0;
  for (;;) {
    const next = document.querySelector('[aria-label="Next move"]');
    if (!next) break;
    await click(window, next);
    steps++;
    const current = new Set(document.querySelectorAll(marks));
    const redrawn = previous.filter((mark) => !current.has(mark)).length;
    // The last step also brings the result screen back
    assert.equal(redrawn, 0, `step ${steps} drew ${redrawn} old marks again`);
    assert.ok(current.size > previous.length, `step ${steps} drew no mark`);
    previous = [...current];
  }
  assert.ok(steps > 8, `the replay stopped after ${steps} steps`);
});
