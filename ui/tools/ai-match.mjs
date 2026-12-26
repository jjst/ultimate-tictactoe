// Makes two AIs play each other. See "Compare AIs" in README.md.
import { execFileSync } from "node:child_process";
import { mkdtempSync, renameSync, rmSync } from "node:fs";
import { createRequire } from "node:module";
import { availableParallelism, tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";
import { parseArgs } from "node:util";
import {
  Worker,
  isMainThread,
  parentPort,
  workerData,
} from "node:worker_threads";

const usage =
  "Usage: npm run ai-match -- <ai> <ai> [--games 240] [--seed 1]\n" +
  "AIs: random, easy, normal, hard, depth:<depths>[:<noise>] (such as depth:3,4 or depth:1:2.5)";

if (isMainThread) {
  await main();
} else {
  playPairs(workerData);
}

async function main() {
  const { names, games, seed } = readArguments();
  const directory = mkdtempSync(join(tmpdir(), "ai-match-"));
  try {
    const results = await playMatch(compile(directory), names, games / 2, seed);
    report(names, results);
  } catch (error) {
    console.error(error.message);
    process.exitCode = 1;
  } finally {
    rmSync(directory, { recursive: true });
  }
}

function readArguments() {
  try {
    const { values, positionals } = parseArgs({
      allowPositionals: true,
      options: {
        games: { type: "string", default: "240" },
        seed: { type: "string", default: "1" },
      },
    });
    const games = Number(values.games);
    const seed = Number(values.seed);
    if (positionals.length !== 2) throw new Error("Give two AIs.");
    if (!Number.isInteger(games) || games < 2 || games % 2 !== 0)
      throw new Error("--games must be a positive even number.");
    if (!Number.isInteger(seed)) throw new Error("--seed must be an integer.");
    return { names: positionals, games, seed };
  } catch (error) {
    console.error(`${error.message}\n${usage}`);
    process.exit(1);
  }
}

function compile(directory) {
  const ui = fileURLToPath(new URL("..", import.meta.url));
  const output = join(directory, "match.js");
  execFileSync(
    join(ui, "node_modules/.bin/elm"),
    ["make", "tools/AiMatch.elm", "--optimize", `--output=${output}`],
    { cwd: ui, stdio: ["ignore", "ignore", "inherit"] },
  );
  // Elm needs a .js output, and this makes sure that Node loads it as CommonJS
  const script = join(directory, "match.cjs");
  renameSync(output, script);
  return script;
}

// Hands out the pairs of games one by one, to keep all the threads busy
async function playMatch(script, names, pairs, firstSeed) {
  const results = [];
  let started = 0;
  const threads = Math.min(availableParallelism(), pairs);
  await Promise.all(
    Array.from(
      { length: threads },
      () =>
        new Promise((resolve, reject) => {
          const worker = new Worker(new URL(import.meta.url), {
            workerData: { script, names },
          });
          const next = () =>
            worker.postMessage(started < pairs ? firstSeed + started++ : null);
          worker.on("message", (pair) => {
            results.push(pair);
            next();
          });
          worker.on("error", reject);
          worker.on("exit", resolve);
          next();
        }),
    ),
  );
  return results;
}

function playPairs({ script, names }) {
  const app = createRequire(import.meta.url)(script).Elm.AiMatch.init();
  let onPlayed;
  app.ports.played.subscribe(({ result }) => onPlayed(result));

  const move = async (name) => {
    // Elm computes the move during send, but only announces it later
    const played = new Promise((resolve) => (onPlayed = resolve));
    const start = performance.now();
    app.ports.command.send(name);
    const time = performance.now() - start;
    const result = await played;
    if (result === "error") throw new Error(`"${name}" cannot play.\n${usage}`);
    return { result, time };
  };

  const playGame = async (seed, sides) => {
    const times = [[], []];
    app.ports.command.send(`new:${seed}`);
    await move("random");
    await move("random");
    for (let turn = 0; ; turn = 1 - turn) {
      const ai = sides[turn];
      const { result, time } = await move(names[ai]);
      times[ai].push(time);
      if (result === "draw") return { winner: null, times };
      if (result !== "") return { winner: sides["XO".indexOf(result)], times };
    }
  };

  parentPort.on("message", async (seed) => {
    if (seed === null) return parentPort.close();
    parentPort.postMessage([
      await playGame(seed, [0, 1]),
      await playGame(seed, [1, 0]),
    ]);
  });
}

function report(names, pairs) {
  const games = pairs.flat();
  const count = (winner) => games.filter((g) => g.winner === winner).length;
  console.log(`${names[0]} against ${names[1]}, ${games.length} games`);
  console.log(`Won ${count(0)}, drawn ${count(null)}, lost ${count(1)}`);

  // The two games of a pair are alike, so the margin comes from the pairs
  const points = (game) => (game.winner === null ? 0.5 : 1 - game.winner);
  const scores = pairs.map(([a, b]) => (points(a) + points(b)) / 2);
  const mean = scores.reduce((a, b) => a + b, 0) / scores.length;
  const squares = scores.reduce((sum, s) => sum + (s - mean) ** 2, 0);
  const margin =
    1.96 * Math.sqrt(squares / (scores.length - 1) / scores.length);
  const percent = (value) => `${(100 * value).toFixed(1)}%`;
  console.log(
    `Score ${percent(mean)}` +
      (scores.length < 30
        ? " (too few games for a margin of error)"
        : ` ± ${percent(margin)} (95% confidence, a draw is half a win)`),
  );

  names.forEach((name, ai) => {
    const times = games.flatMap((g) => g.times[ai]).sort((a, b) => a - b);
    const at = (share) =>
      `${times[Math.floor(share * (times.length - 1))].toFixed(1)} ms`;
    console.log(
      `Time per move of ${name}: median ${at(0.5)}, 95th percentile ${at(0.95)}, slowest ${at(1)}`,
    );
  });
}
