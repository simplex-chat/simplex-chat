import assert from "node:assert/strict";
import { test } from "node:test";
import { until } from "./boot.js";

test("until waits for an outcome that a hash resolving off the main thread delays by 50 ms", async () => {
  let hashed = false;
  const slowHash = new Promise<void>((resolve) => setTimeout(() => { hashed = true; resolve(); }, 50));
  await until(() => hashed, "the slow hash");
  await slowHash;
  assert.ok(hashed);
});
