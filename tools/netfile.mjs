// 重みのファイルを読み書きする（形式は src/Blk/NetFile.purs と同じ。数の並びだけの JSON も読める）
//   loadWeights(パス) … 重み（数の配列）を返す
//   saveWeights(パス, 重み, 名前) … パスが .net.json で終わるなら層ごとの行列の形式（blk-net）、.safetensors ならその形式（float32）、それ以外は数の並び
//   safetensors のテンソルは fc1.weight [24,17]・fc1.bias・fc2.weight [12,24]・fc2.bias・fc3.weight [1,12]・fc3.bias（src/Blk/NetFile.purs と同じ）
import fs from 'node:fs';
const nIn = 17, legacyIn = 13, nH1 = 24, nH2 = 12; // 特徴が13個だったころの重み（649個）は、足した入力を0にして読む
const rows = (w, n, k, o) => Array.from({ length: n }, (_, j) => w.slice(o + j * k, o + (j + 1) * k));
const tensorsOf = k => [['fc1.weight', [nH1, k]], ['fc1.bias', [nH1]], ['fc2.weight', [nH2, nH1]], ['fc2.bias', [nH2]], ['fc3.weight', [1, nH2]], ['fc3.bias', [1]]];
const tensors = tensorsOf(nIn);
const sizes = { F64: 8, F32: 4, F16: 2, BF16: 2 };
const half = h => { const s = h & 0x8000 ? -1 : 1, e = (h >> 10) & 0x1f, f = h & 0x3ff; return e === 0 ? s * f * 2 ** -24 : e === 31 ? (f ? NaN : s * Infinity) : s * (1 + f / 1024) * 2 ** (e - 15); };
export const upgradeWeights = w => {
  const legacyW = nH1 * legacyIn + nH1 + nH2 * nH1 + nH2 + nH2 + 1;
  if (w.length === legacyW) return [...Array.from({ length: nH1 }, (_, j) => [...w.slice(j * legacyIn, (j + 1) * legacyIn), ...Array(nIn - legacyIn).fill(0)]).flat(), ...w.slice(nH1 * legacyIn)];
  return w;
};
const readSafetensors = (buf, tensors = tensorsOf(nIn)) => {
  const dv = new DataView(buf.buffer, buf.byteOffset, buf.byteLength);
  const hl = Number(dv.getBigUint64(0, true)), base = 8 + hl;
  const h = JSON.parse(buf.subarray(8, base).toString('utf8'));
  return tensors.flatMap(([name, shape]) => {
    const t = h[name]; const n = shape.reduce((a, b) => a * b, 1);
    if (!t || t.shape.join() !== shape.join() || !sizes[t.dtype] || t.data_offsets[1] - t.data_offsets[0] !== n * sizes[t.dtype]) throw new Error('safetensors の形が合いません: ' + name);
    return Array.from({ length: n }, (_, i) => { const p = base + t.data_offsets[0] + i * sizes[t.dtype];
      return t.dtype === 'F64' ? dv.getFloat64(p, true) : t.dtype === 'F32' ? dv.getFloat32(p, true) : t.dtype === 'F16' ? half(dv.getUint16(p, true)) : new Float32Array(new Uint32Array([dv.getUint16(p, true) << 16]).buffer)[0]; });
  });
};
const writeSafetensors = (w, name) => {
  let off = 0; const header = { __metadata__: { format: 'blk-net', name } };
  for (const [n, shape] of tensors) { const end = off + 4 * shape.reduce((a, b) => a * b, 1); header[n] = { dtype: 'F32', shape, data_offsets: [off, end] }; off = end; }
  const h = Buffer.from(JSON.stringify(header)); const hl = Math.ceil(h.length / 8) * 8;
  const out = Buffer.alloc(8 + hl + off, 0x20); out.writeBigUInt64LE(BigInt(hl), 0); h.copy(out, 8);
  for (let i = 0; i < w.length; i++) out.writeFloatLE(w[i], 8 + hl + i * 4);
  return out;
};
export const loadWeights = path => {
  if (path.endsWith('.safetensors')) {
    const buf = fs.readFileSync(path);
    try { return readSafetensors(buf); } catch (e) { return upgradeWeights(readSafetensors(buf, tensorsOf(legacyIn))); }
  }
  const v = JSON.parse(fs.readFileSync(path, 'utf8'));
  if (Array.isArray(v)) return upgradeWeights(v);
  if (v.format !== 'blk-net' || !Array.isArray(v.layers) || v.layers.length !== 3) throw new Error('重みのファイルの形式が違います: ' + path);
  return upgradeWeights(v.layers.flatMap(l => [...l.W.flat(), ...l.b]));
};
export const saveWeights = (path, w, name = '') => {
  const oB1 = nH1 * nIn, oW2 = oB1 + nH1, oB2 = oW2 + nH2 * nH1, oW3 = oB2 + nH2, oB3 = oW3 + nH2;
  if (path.endsWith('.safetensors')) { fs.writeFileSync(path + '.tmp', writeSafetensors(w, name)); fs.renameSync(path + '.tmp', path); return; }
  const data = path.endsWith('.net.json')
    ? { format: 'blk-net', version: 1, name, shape: [nIn, nH1, nH2, 1], activation: 'relu',
        layers: [{ W: rows(w, nH1, nIn, 0), b: w.slice(oB1, oB1 + nH1) }, { W: rows(w, nH2, nH1, oW2), b: w.slice(oB2, oB2 + nH2) }, { W: rows(w, 1, nH2, oW3), b: w.slice(oB3, oB3 + 1) }] }
    : w;
  // 途中で止まっても書きかけが残らないように、一時ファイルに書いてから置き換える
  fs.writeFileSync(path + '.tmp', JSON.stringify(data));
  fs.renameSync(path + '.tmp', path);
};
