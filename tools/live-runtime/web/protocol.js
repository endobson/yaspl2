const textEncoder = new TextEncoder();
const textDecoder = new TextDecoder('utf-8', { fatal: true });

function toUtf8Bytes(value, fieldName) {
  if (value instanceof Uint8Array) {
    return value;
  }
  if (typeof value === 'string') {
    return textEncoder.encode(value);
  }
  throw new TypeError(`Expected string or Uint8Array for ${fieldName}`);
}

function toBinaryBytes(value, fieldName) {
  if (value instanceof Uint8Array) {
    return value;
  }
  if (value instanceof ArrayBuffer) {
    return new Uint8Array(value);
  }
  if (ArrayBuffer.isView(value)) {
    return new Uint8Array(value.buffer, value.byteOffset, value.byteLength);
  }
  throw new TypeError(`Expected Uint8Array, ArrayBuffer, or typed array view for ${fieldName}`);
}

/**
 * Encodes a CompileRequest frame (`u32_le` length-prefixed):
 *   u32_le stdlib_bundle_len, stdlib_bundle_bytes
 *   u32_le user_src_len, user_src_bytes
 *
 * @param {Uint8Array | ArrayBuffer | ArrayBufferView} stdlibBundle
 * @param {string | Uint8Array} userSource
 * @returns {Uint8Array}
 */
export function encodeRequest(stdlibBundle, userSource) {
  const bundleBytes = toBinaryBytes(stdlibBundle, 'stdlibBundle');
  const userBytes = toUtf8Bytes(userSource, 'userSource');

  const totalLength = 4 + bundleBytes.byteLength + 4 + userBytes.byteLength;
  const out = new Uint8Array(totalLength);
  const view = new DataView(out.buffer);
  let offset = 0;

  view.setUint32(offset, bundleBytes.byteLength, true);
  offset += 4;
  out.set(bundleBytes, offset);
  offset += bundleBytes.byteLength;

  view.setUint32(offset, userBytes.byteLength, true);
  offset += 4;
  out.set(userBytes, offset);
  offset += userBytes.byteLength;

  return out;
}

/**
 * Decodes a CompileResponse frame (`u32_le` length-prefixed):
 *   u8 ok (1 = compile succeeded, 0 = failed)
 *   u32_le module_name_len, module_name_bytes
 *   u32_le imports_len, imports_bytes
 *   u32_le exports_len, exports_bytes
 *   u32_le ir_len, ir_bytes
 *   u32_le error_len, error_bytes
 *   u32_le wasm_len, wasm_bytes
 *
 * @param {Uint8Array | ArrayBuffer | ArrayBufferView} input
 * @returns {{ ok: boolean, moduleName: string, imports: string, exports: string, ir: string, error: string, wasm: Uint8Array }}
 */
export function decodeResponse(input) {
  const rawBytes = toBinaryBytes(input, 'input');

  if (rawBytes.byteLength < 1) {
    throw new Error('Truncated compiler response: empty buffer (missing ok byte)');
  }

  const view = new DataView(rawBytes.buffer, rawBytes.byteOffset, rawBytes.byteLength);
  let offset = 0;

  const okByte = rawBytes[offset];
  offset += 1;
  if (okByte !== 0 && okByte !== 1) {
    throw new Error(`Malformed CompileResponse: invalid ok byte ${okByte}`);
  }

  function readChunk(fieldName) {
    if (offset + 4 > rawBytes.byteLength) {
      throw new Error(
        `Truncated compiler response: truncated length for ${fieldName} at offset ${offset}`,
      );
    }
    const len = view.getUint32(offset, true);
    offset += 4;
    if (offset + len > rawBytes.byteLength) {
      throw new Error(
        `Truncated compiler response: truncated bytes for ${fieldName} (declares ${len} bytes at offset ${offset}, only ${rawBytes.byteLength - offset} remain)`,
      );
    }
    const slice = rawBytes.subarray(offset, offset + len);
    offset += len;
    return slice;
  }

  const moduleName = textDecoder.decode(readChunk('moduleName'));
  const imports = textDecoder.decode(readChunk('imports'));
  const exportsText = textDecoder.decode(readChunk('exports'));
  const ir = textDecoder.decode(readChunk('ir'));
  const error = textDecoder.decode(readChunk('error'));
  const wasm = new Uint8Array(readChunk('wasm'));

  if (offset !== rawBytes.byteLength) {
    throw new Error(
      `Trailing garbage in compiler response: consumed ${offset} bytes, ${rawBytes.byteLength - offset} trailing bytes`,
    );
  }

  return {
    ok: okByte === 1,
    moduleName,
    imports,
    exports: exportsText,
    ir,
    error,
    wasm,
  };
}
