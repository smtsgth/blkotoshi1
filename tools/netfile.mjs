// 重みのファイルを読み書きする（形式は src/Blk/NetFile.purs と同じ。数の並びだけの JSON も読める）
//   loadWeights(パス) … 重み（数の配列）を返す
//   saveWeights(パス, 重み, 名前) … パスが .net.json で終わるなら層ごとの行列の形式（blk-net）、それ以外は数の並び
import fs from 'node:fs';
const nIn = 13, nH1 = 24, nH2 = 12;
const rows = (w, n, k, o) => Array.from({ length: n }, (_, j) => w.slice(o + j * k, o + (j + 1) * k));
export const loadWeights = path => {
  const v = JSON.parse(fs.readFileSync(path, 'utf8'));
  if (Array.isArray(v)) return v;
  if (v.format !== 'blk-net' || !Array.isArray(v.layers) || v.layers.length !== 3) throw new Error('重みのファイルの形式が違います: ' + path);
  return v.layers.flatMap(l => [...l.W.flat(), ...l.b]);
};
export const saveWeights = (path, w, name = '') => {
  const oB1 = nH1 * nIn, oW2 = oB1 + nH1, oB2 = oW2 + nH2 * nH1, oW3 = oB2 + nH2, oB3 = oW3 + nH2;
  const data = path.endsWith('.net.json')
    ? { format: 'blk-net', version: 1, name, shape: [nIn, nH1, nH2, 1], activation: 'relu',
        layers: [{ W: rows(w, nH1, nIn, 0), b: w.slice(oB1, oB1 + nH1) }, { W: rows(w, nH2, nH1, oW2), b: w.slice(oB2, oB2 + nH2) }, { W: rows(w, 1, nH2, oW3), b: w.slice(oB3, oB3 + 1) }] }
    : w;
  // 途中で止まっても書きかけが残らないように、一時ファイルに書いてから置き換える
  fs.writeFileSync(path + '.tmp', JSON.stringify(data));
  fs.renameSync(path + '.tmp', path);
};
