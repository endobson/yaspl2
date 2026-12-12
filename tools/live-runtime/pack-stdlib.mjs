import fs from 'node:fs';
import path from 'node:path';

function compareNames(a, b) {
  if (a < b) return -1;
  if (a > b) return 1;
  return 0;
}

function encodeU32Be(buf, offset, value) {
  if (!Number.isInteger(value) || value < 0 || value > 0xFFFFFFFF) {
    throw new RangeError(`u32_be value out of range: ${value}`);
  }
  buf.writeUInt32BE(value, offset);
}

function packStdlib(manifestPath, outputPath) {
  const manifest = JSON.parse(fs.readFileSync(manifestPath, 'utf8'));
  if (!Array.isArray(manifest)) {
    throw new Error('Stdlib manifest must be a JSON array');
  }

  const bySigFile = new Map();
  const byModName = new Map();
  const nodes = [];

  for (const entry of manifest) {
    if (!entry || typeof entry !== 'object') {
      throw new Error('Invalid manifest entry');
    }
    const { moduleNameFile, sigFile, objFile, inputSigFiles } = entry;
    if (!moduleNameFile || !sigFile || !objFile || !Array.isArray(inputSigFiles)) {
      throw new Error(`Incomplete manifest entry: ${JSON.stringify(entry)}`);
    }
    if (bySigFile.has(sigFile)) {
      throw new Error(`Duplicate sigFile in manifest: ${sigFile}`);
    }

    const name = fs.readFileSync(moduleNameFile, 'utf8').trim();
    if (!name) {
      throw new Error(`Empty module name in ${moduleNameFile}`);
    }
    if (byModName.has(name)) {
      throw new Error(
        `Duplicate module name ${name} in stdlib bundle: ${byModName.get(name).sigFile} vs ${sigFile}`,
      );
    }

    const sigBytes = fs.readFileSync(sigFile);
    const objBytes = fs.readFileSync(objFile);
    const nameBytes = Buffer.from(name, 'utf8');

    const node = {
      name,
      nameBytes,
      sigFile,
      objFile,
      sigBytes,
      objBytes,
      inputSigFiles: Array.from(new Set(inputSigFiles)),
      inDegree: 0,
      dependents: [],
    };
    bySigFile.set(sigFile, node);
    byModName.set(name, node);
    nodes.push(node);
  }

  for (const node of nodes) {
    for (const depSig of node.inputSigFiles) {
      if (depSig === node.sigFile) {
        throw new Error(`Self-dependency in module ${node.name} (${node.sigFile})`);
      }
      const depNode = bySigFile.get(depSig);
      if (!depNode) {
        throw new Error(`Missing dependency signature ${depSig} required by ${node.name}`);
      }
      depNode.dependents.push(node);
      node.inDegree += 1;
    }
  }

  const ready = nodes.filter((n) => n.inDegree === 0).sort((a, b) => compareNames(a.name, b.name));
  const sorted = [];

  while (ready.length > 0) {
    const current = ready.shift();
    sorted.push(current);
    for (const dependent of current.dependents) {
      dependent.inDegree -= 1;
      if (dependent.inDegree === 0) {
        ready.push(dependent);
      }
    }
    ready.sort((a, b) => compareNames(a.name, b.name));
  }

  if (sorted.length !== nodes.length) {
    const stuck = nodes.filter((n) => n.inDegree > 0).map((n) => n.name);
    throw new Error(`Cycle detected in stdlib module graph involving: ${stuck.join(', ')}`);
  }

  const indexBySigFile = new Map();
  sorted.forEach((node, idx) => {
    indexBySigFile.set(node.sigFile, idx);
  });

  let totalBytes = 4 + 4; // "YSB1" + module count
  for (let i = 0; i < sorted.length; i++) {
    const node = sorted[i];
    node.depIndices = node.inputSigFiles
      .map((depSig) => indexBySigFile.get(depSig))
      .sort((a, b) => a - b);
    for (const depIdx of node.depIndices) {
      if (!Number.isInteger(depIdx) || depIdx < 0 || depIdx >= i) {
        throw new Error(
          `Topological ordering violation for ${node.name} (index ${i}, depIndex ${depIdx})`,
        );
      }
    }
    totalBytes +=
      4 +
      node.nameBytes.length +
      4 +
      node.sigBytes.length +
      4 +
      node.objBytes.length +
      4 +
      node.depIndices.length * 4;
  }

  const out = Buffer.allocUnsafe(totalBytes);
  let offset = 0;
  out.write('YSB1', offset, 'ascii');
  offset += 4;
  encodeU32Be(out, offset, sorted.length);
  offset += 4;

  for (const node of sorted) {
    encodeU32Be(out, offset, node.nameBytes.length);
    offset += 4;
    node.nameBytes.copy(out, offset);
    offset += node.nameBytes.length;

    encodeU32Be(out, offset, node.sigBytes.length);
    offset += 4;
    node.sigBytes.copy(out, offset);
    offset += node.sigBytes.length;

    encodeU32Be(out, offset, node.objBytes.length);
    offset += 4;
    node.objBytes.copy(out, offset);
    offset += node.objBytes.length;

    encodeU32Be(out, offset, node.depIndices.length);
    offset += 4;
    for (const depIdx of node.depIndices) {
      encodeU32Be(out, offset, depIdx);
      offset += 4;
    }
  }

  if (offset !== totalBytes) {
    throw new Error(`Internal framing mismatch: wrote ${offset} bytes, expected ${totalBytes}`);
  }

  const outDir = path.dirname(outputPath);
  fs.mkdirSync(outDir, { recursive: true });
  const tmpPath = `${outputPath}.tmp-${process.pid}`;
  fs.writeFileSync(tmpPath, out);
  fs.renameSync(tmpPath, outputPath);
}

function main(argv) {
  if (argv.length !== 2) {
    console.error('Usage: pack-stdlib.mjs <manifest.json> <output.bin>');
    process.exit(2);
  }
  packStdlib(argv[0], argv[1]);
}

main(process.argv.slice(2));
