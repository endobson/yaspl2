import assert from 'node:assert/strict';
import { emitWasmBytes, resolveRunfilesPath } from '../yaspl/wasm-test-harness.mjs';

const emitter = resolveRunfilesPath('libraries/core-language/lower-to-wasm-test');

async function runCase(name, expectedResult) {
  const bytes = emitWasmBytes(emitter, name);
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
  const bytes = emitWasmBytes(emitter, name);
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
