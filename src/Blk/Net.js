// ニューラルネットの重み（数の配列）を読み書きするための、判断を持たない橋渡し
export const getN = (a, i) => a[i];
export const setN = (a, i, v) => { a[i] = v; };
export const newN = n => new Array(n).fill(0);
// 価値を出す（順方向だけ）。層の途中の配列は使い回して、呼ぶたびに配列を作らない。dims は learnImpl と同じ。数の計算だけ
const scratch1 = [], scratch2 = [], nz = [];
export const valueImpl = (w, x, dims) => {
  const [nIn, nH1, nH2, oB1, oW2, oB2, oW3, oB3] = dims;
  // 0 でない入力だけを数える（次のブロックと HOLD の入力は、ほとんど 0 の並び）
  let m = 0;
  for (let i = 0; i < nIn; i++) if (x[i] !== 0) nz[m++] = i;
  for (let j = 0; j < nH1; j++) {
    let s = w[oB1 + j]; const o = j * nIn;
    for (let t = 0; t < m; t++) { const i = nz[t]; s += w[o + i] * x[i]; }
    scratch1[j] = s > 0 ? s : 0;
  }
  // 第1層で 0 になったユニットは飛ばす（ReLU で半分ほどが 0）
  let a = 0;
  for (let j = 0; j < nH1; j++) if (scratch1[j] > 0) nz[a++] = j;
  for (let k = 0; k < nH2; k++) {
    let s = w[oB2 + k]; const o = oW2 + k * nH1;
    for (let t = 0; t < a; t++) { const j = nz[t]; s += w[o + j] * scratch1[j]; }
    scratch2[k] = s > 0 ? s : 0;
  }
  let v = w[oB3];
  for (let k = 0; k < nH2; k++) v += w[oW3 + k] * scratch2[k];
  return v;
};
// 学習1回（誤差逆伝播）：dims = [nIn, nH1, nH2, oB1, oW2, oB2, oW3, oB3]。判断は持たず、数の計算だけ。
// 順方向で h1・h2・価値 v を出し、誤差（target − v、±1.5で切る）を出力側から戻して、重み w をその場で書き換える。
// 誤差は更新の前の重みで求める。戻り値は target − v
export const learnImpl = (w, x, target, lr, dims) => {
  const [nIn, nH1, nH2, oB1, oW2, oB2, oW3, oB3] = dims;
  const h1 = new Array(nH1), h2 = new Array(nH2);
  for (let j = 0; j < nH1; j++) {
    let s = w[oB1 + j]; const o = j * nIn;
    for (let i = 0; i < nIn; i++) s += w[o + i] * x[i];
    h1[j] = s > 0 ? s : 0;
  }
  for (let k = 0; k < nH2; k++) {
    let s = w[oB2 + k]; const o = oW2 + k * nH1;
    for (let j = 0; j < nH1; j++) s += w[o + j] * h1[j];
    h2[k] = s > 0 ? s : 0;
  }
  let v = w[oB3];
  for (let k = 0; k < nH2; k++) v += w[oW3 + k] * h2[k];
  const err = Math.max(-1.5, Math.min(1.5, target - v));
  const d2 = new Array(nH2), d1 = new Array(nH1);
  for (let k = 0; k < nH2; k++) d2[k] = h2[k] > 0 ? err * w[oW3 + k] : 0;
  for (let j = 0; j < nH1; j++) {
    if (h1[j] > 0) {
      let a = 0;
      for (let k = 0; k < nH2; k++) a += d2[k] * w[oW2 + k * nH1 + j];
      d1[j] = a;
    } else d1[j] = 0;
  }
  w[oB3] += lr * err;
  for (let k = 0; k < nH2; k++) {
    w[oW3 + k] += lr * err * h2[k];
    const g = lr * d2[k];
    if (g !== 0) {
      w[oB2 + k] += g;
      const o = oW2 + k * nH1;
      for (let j = 0; j < nH1; j++) w[o + j] += g * h1[j];
    }
  }
  for (let j = 0; j < nH1; j++) {
    const g = lr * d1[j];
    if (g !== 0) {
      w[oB1 + j] += g;
      const o = j * nIn;
      for (let i = 0; i < nIn; i++) w[o + i] += g * x[i];
    }
  }
  return target - v;
};
// 盤面（行ごとのビット）から、特徴のもとになる数を数える。数える・合計するだけで、特徴の決め方（割り算など）は Net.purs にある。
// 戻り値：[高さの合計, いちばん高い列, いちばん低い列, 穴, 穴のある行, 横の切り替わり, 縦の切り替わり, でこぼこ, いちばん深い井戸の深さ, その列（なければ -1）, 埋まったマス, あと1〜2マスで消える行の数, 深さ1以上・2以上・3以上の溝の数]
const pop = x => { let n = 0; while (x) { x &= x - 1; n++; } return n; };
export const statsImpl = (b, rows, cols, full, colBits) => {
  let top = 0;
  while (top < rows && b[top] === 0) top++;
  const h = new Array(cols);
  let total = 0, maxH = 0, minH = rows;
  for (let x = 0; x < cols; x++) {
    let y = top;
    while (y < rows && (b[y] & colBits[x]) === 0) y++;
    const v = y >= rows ? 0 : rows - y;
    h[x] = v; total += v;
    if (v > maxH) maxH = v;
    if (v < minH) minH = v;
  }
  let bump = 0;
  for (let x = 1; x < cols; x++) bump += Math.abs(h[x] - h[x - 1]);
  let well = 0, wx = -1, pit1 = 0, pit2 = 0, pit3 = 0;
  for (let x = 0; x < cols; x++) {
    const l = x > 0 ? h[x - 1] : rows, r = x < cols - 1 ? h[x + 1] : rows;
    const d = (l < r ? l : r) - h[x];
    if (d > well) { well = d; wx = x; }
    if (d >= 1) pit1++;
    if (d >= 2) pit2++;
    if (d >= 3) pit3++;
  }
  const wall = (1 << (cols + 1)) - 1;
  let covered = 0, holes = 0, holeRows = 0, rowTrans = 0, colTrans = 0, cells = 0, almost = 0;
  for (let y = top; y < rows; y++) {
    const row = b[y];
    const hc = pop((full ^ row) & covered);
    const ext = (row << 1) | 1 | (1 << (cols + 1));
    rowTrans += pop((ext ^ (ext >> 1)) & wall);
    colTrans += pop(row ^ (y === top ? 0 : b[y - 1]));
    holes += hc; if (hc > 0) holeRows++;
    const pc = pop(row);
    cells += pc;
    if (pc >= cols - 2 && pc < cols) almost++;
    covered |= row;
  }
  if (top < rows) colTrans += pop(full ^ b[rows - 1]);
  return [total, maxH, minH, holes, holeRows, rowTrans, colTrans, bump, well, wx, cells, almost, pit1, pit2, pit3];
};
