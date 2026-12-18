import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import path from 'node:path';

const runfilesDir = process.env.RUNFILES_DIR || process.env.TEST_SRCDIR;
if (!runfilesDir) {
  throw new Error('RUNFILES_DIR or TEST_SRCDIR must be set');
}
const workspace = process.env.TEST_WORKSPACE || '_main';
const emitter = path.join(runfilesDir, workspace, 'libraries/core-language/lower-to-wasm-test');

function emitWasm(name) {
  const res = spawnSync(emitter, [name], { encoding: null, maxBuffer: 64 * 1024 * 1024 });
  assert.equal(res.error, undefined, `Failed to spawn emitter for ${name}: ${res.error}`);
  assert.equal(res.signal, null, `Emitter killed by signal for ${name}: ${res.signal}`);
  assert.equal(
    res.status,
    0,
    `Emitter failed for ${name} (exit ${res.status}): ${res.stderr.toString('utf8')}`,
  );
  assert.ok(res.stdout.length > 0, `Emitter produced empty output for ${name}`);
  assert.ok(WebAssembly.validate(res.stdout), `[${name}] WebAssembly.validate failed`);
  return res.stdout;
}

async function runCase(name, expectedResult) {
  const bytes = emitWasm(name);
  const { instance } = await WebAssembly.instantiate(bytes);
  const actual = instance.exports.run();
  assert.equal(
    actual,
    expectedResult,
    `[${name}] expected ${expectedResult.toString()}, got ${actual.toString()}`,
  );
  console.log(`PASS [${name}]: run() = 0x${actual.toString(16)}`);
}

async function runTrapCase(name, expectedSubstr) {
  const bytes = emitWasm(name);
  const { instance } = await WebAssembly.instantiate(bytes);
  assert.throws(
    () => {
      const val = instance.exports.run();
      throw new Error(`Expected WebAssembly.RuntimeError trap, got ${val}`);
    },
    (err) => err instanceof WebAssembly.RuntimeError && err.message.includes(expectedSubstr),
  );
  console.log(`PASS [${name}]: trapped with ${JSON.stringify(expectedSubstr)}`);
}

await runCase('signed_unsigned_mem', 0x1234n);
await runCase('unsigned_u64_ops', 0xCAFEBABEn);
await runCase('control_flow_and_truthiness', 42n);
await runCase('closures_nested_calls_and_alignment', 77n);
await runCase('highbit_literals', 0n);
await runCase('many_locals', 592n);
await runTrapCase('trap_fallthrough', 'unreachable');
await runTrapCase('trap_div0', 'divide by zero');
await runTrapCase('trap_rem0', 'remainder by zero');
await runTrapCase('trap_oob_load', 'memory access out of bounds');
await runTrapCase('trap_null_call', 'null function');
