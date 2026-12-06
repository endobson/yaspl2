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

/**
 * Encodes a CompileRequest frame:
 *   u32_be num_libs
 *   repeated num_libs times: u32_be path_len, path_bytes, u32_be src_len, src_bytes
 *   u32_be user_src_len, user_src_bytes
 *
 * @param {Array<{name?: string | Uint8Array, path?: string | Uint8Array, source: string | Uint8Array}>} libs
 * @param {string | Uint8Array} userSource
 * @returns {Uint8Array}
 */
export function encodeRequest(libs, userSource) {
  if (!Array.isArray(libs)) {
    throw new TypeError('libs must be an array');
  }

  const encodedLibs = libs.map((lib, idx) => {
    if (!lib || typeof lib !== 'object') {
      throw new TypeError(`libs[${idx}] must be an object`);
    }
    const libName = lib.name !== undefined ? lib.name : lib.path;
    const nameBytes = toUtf8Bytes(libName, `libs[${idx}].name`);
    const srcBytes = toUtf8Bytes(lib.source, `libs[${idx}].source`);
    return { nameBytes, srcBytes };
  });

  const userBytes = toUtf8Bytes(userSource, 'userSource');

  let totalLength = 4; // num_libs
  for (const { nameBytes, srcBytes } of encodedLibs) {
    totalLength += 4 + nameBytes.length + 4 + srcBytes.length;
  }
  totalLength += 4 + userBytes.length;

  const out = new Uint8Array(totalLength);
  const view = new DataView(out.buffer);
  let offset = 0;

  view.setUint32(offset, encodedLibs.length, false);
  offset += 4;

  for (const { nameBytes, srcBytes } of encodedLibs) {
    view.setUint32(offset, nameBytes.length, false);
    offset += 4;
    out.set(nameBytes, offset);
    offset += nameBytes.length;

    view.setUint32(offset, srcBytes.length, false);
    offset += 4;
    out.set(srcBytes, offset);
    offset += srcBytes.length;
  }

  view.setUint32(offset, userBytes.length, false);
  offset += 4;
  out.set(userBytes, offset);
  offset += userBytes.length;

  return out;
}

/**
 * Decodes a CompileResponse frame:
 *   u8 ok (1 = compile succeeded, 0 = failed)
 *   u32_be module_name_len, module_name_bytes
 *   u32_be imports_len, imports_bytes
 *   u32_be exports_len, exports_bytes
 *   u32_be ir_len, ir_bytes
 *   u32_be error_len, error_bytes
 *   u32_be wasm_len, wasm_bytes
 *
 * @param {Uint8Array | ArrayBuffer | ArrayBufferView} input
 * @returns {{ ok: boolean, moduleName: string, imports: string, exports: string, ir: string, error: string, wasm: Uint8Array }}
 */
export function decodeResponse(input) {
  let rawBytes;
  if (input instanceof Uint8Array) {
    rawBytes = input;
  } else if (input instanceof ArrayBuffer) {
    rawBytes = new Uint8Array(input);
  } else if (ArrayBuffer.isView(input)) {
    rawBytes = new Uint8Array(input.buffer, input.byteOffset, input.byteLength);
  } else {
    throw new TypeError('decodeResponse expects a Uint8Array, ArrayBuffer, or typed array view');
  }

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
    const len = view.getUint32(offset, false);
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
