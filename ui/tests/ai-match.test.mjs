import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import test from "node:test";
import { fileURLToPath } from "node:url";

const script = fileURLToPath(new URL("../tools/ai-match.mjs", import.meta.url));

test("two AIs can play a match", () => {
  const output = execFileSync(
    process.execPath,
    [script, "advantage:1", "easy", "--games", "2"],
    { encoding: "utf8" },
  );

  assert.match(output, /^advantage:1 against easy, 2 games$/m);
  const [, ...counts] = output.match(/Won (\d+), drawn (\d+), lost (\d+)/);
  assert.equal(
    counts.map(Number).reduce((a, b) => a + b),
    2,
  );
});
