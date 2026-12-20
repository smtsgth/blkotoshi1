// 重みのファイルを読み書きする（形式は src/Blk/NetFile.purs と同じ。数の並びだけの JSON も読める）
//   loadWeights(パス) … 重み（数の配列）を返す
//   saveWeights(パス, 重み, 名前) … パスが .net.json で終わるなら層ごとの行列の形式（blk-net）、.safetensors ならその形式（float32）、それ以外は数の並び
//   safetensors のテンソルは fc1.weight [48,67]・fc1.bias・fc2.weight [24,48]・fc2.bias・fc3.weight [1,24]・fc3.bias（src/Blk/NetFile.purs と同じ）
import fs from 'node:fs';
const nIn = 17 + 2 * 25, nH1 = 48, nH2 = 24; const curShape = { i: nIn, a: nH1, b: nH2 }; const legacyShapes = [{ i: 67, a: 24, b: 12 }, { i: 17, a: 24, b: 12 }, { i: 13, a: 24, b: 12 }]; // 特徴が13個だったころの重み（649個）は、足した入力を0にして読む
const rows = (w, n, k, o) => Array.from({ length: n }, (_, j) => w.slice(o + j * k, o + (j + 1) * k));
const tensorsOf = s => [['fc1.weight', [s.a, s.i]], ['fc1.bias', [s.a]], ['fc2.weight', [s.b, s.a]], ['fc2.bias', [s.b]], ['fc3.weight', [1, s.b]], ['fc3.bias', [1]]];
const tensors = tensorsOf(curShape);
const sizes = { F64: 8, F32: 4, F16: 2, BF16: 2 };
const half = h => { const s = h & 0x8000 ? -1 : 1, e = (h >> 10) & 0x1f, f = h & 0x3ff; return e === 0 ? s * f * 2 ** -24 : e === 31 ? (f ? NaN : s * Infinity) : s * (1 + f / 1024) * 2 ** (e - 15); };
export const upgradeWeights = w => {
  const wf = s => s.a * s.i + s.a + s.b * s.a + s.b + s.b + 1;
  const s = legacyShapes.find(k => w.length === wf(k));
  if (!s) return w;
  const seed = (j, n) => Array.from({ length: n }, (_, i) => 0.05 * Math.sin((j * 1000 + i) * 12.9898));
  const o2 = s.a * s.i + s.a, o2b = o2 + s.b * s.a, o3 = o2b + s.b;
  const l1 = Array.from({ length: nH1 }, (_, j) => j < s.a ? [...w.slice(j * s.i, (j + 1) * s.i), ...Array(nIn - s.i).fill(0)] : seed(j, nIn)).flat();
  const b1 = [...w.slice(s.a * s.i, o2), ...Array(nH1 - s.a).fill(0)];
  const l2 = Array.from({ length: nH2 }, (_, k) => k < s.b ? [...w.slice(o2 + k * s.a, o2 + (k + 1) * s.a), ...Array(nH1 - s.a).fill(0)] : seed(500 + k, nH1)).flat();
  const b2 = [...w.slice(o2b, o3), ...Array(nH2 - s.b).fill(0)];
  return [...l1, ...b1, ...l2, ...b2, ...w.slice(o3, o3 + s.b), ...Array(nH2 - s.b).fill(0), w[o3 + s.b]];
};
export const loadWeights = path => {
  if (path.endsWith('.safetensors')) {
    const buf = fs.readFileSync(path);
    for (const k of [curShape, ...legacyShapes]) { try { return upgradeWeights(readSafetensors(buf, tensorsOf(k))); } catch (e) { /* 次の形で読む */ } }
    throw new Error('重みの形が合いません');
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
