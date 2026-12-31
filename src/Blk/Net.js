// ニューラルネットのための、判断を持たない橋渡し：重み（数の配列）の読み書き、数の計算のループ、重みのファイルのバイト列の変換
// 配列を読む・その場で書き換える・0 で埋めて作る
export const getN = (a, i) => a[i];
export const setN = (a, i, v) => { a[i] = v; };
export const newN = n => new Array(n).fill(0);
// ネットの形：入力 x（nIn 個）→ 第1層（nH1 個・ReLU）→ 第2層（nH2 個・ReLU）→ 出力1個（盤面の価値）。
// 重み w は1本の配列で、並びは「第1層の重み（ユニットごとに nIn 個）→第1層の偏り→第2層の重み→第2層の偏り→出力の重み→出力の偏り」。
// oB1 などは、それぞれの始まりの位置（Net.purs の dims）。ReLU は max(0, s)。
// 価値を出す（順方向だけ）。層の途中の配列は使い回して、呼ぶたびに配列を作らない。dims は learnImpl と同じ。数の計算だけ
const scratch1 = [], scratch2 = [], nz = [];
export const valueImpl = (w, x, dims) => {
  const { nIn, nH1, nH2, oB1, oW2, oB2, oW3, oB3 } = dims;
  // 0 でない入力だけを数える（次のブロックと HOLD の入力は、ほとんど 0 の並び）
  let m = 0;
  for (let i = 0; i < nIn; i++) if (x[i] !== 0) nz[m++] = i;
  // 第1層：偏り＋（重み×入力）の合計。0 でない入力だけ足す
  for (let j = 0; j < nH1; j++) {
    let s = w[oB1 + j]; const o = j * nIn;
    for (let t = 0; t < m; t++) { const i = nz[t]; s += w[o + i] * x[i]; }
    scratch1[j] = s > 0 ? s : 0;
  }
  // 第2層：第1層で 0 になったユニットは足しても 0 なので飛ばす（ReLU で半分ほどが 0）
  let a = 0;
  for (let j = 0; j < nH1; j++) if (scratch1[j] > 0) nz[a++] = j;
  for (let k = 0; k < nH2; k++) {
    let s = w[oB2 + k]; const o = oW2 + k * nH1;
    for (let t = 0; t < a; t++) { const j = nz[t]; s += w[o + j] * scratch1[j]; }
    scratch2[k] = s > 0 ? s : 0;
  }
  // 出力：第2層の合計（活性化なし。価値は負にもなる）
  let v = w[oB3];
  for (let k = 0; k < nH2; k++) v += w[oW3 + k] * scratch2[k];
  return v;
};
// 学習1回（誤差逆伝播）：dims = { nIn, nH1, nH2, oB1, oW2, oB2, oW3, oB3 }。判断は持たず、数の計算だけ。
// 順方向で h1・h2・価値 v を出し、誤差（target − v、±clip で切る）を出力側から戻して、重み w をその場で書き換える。
// 誤差は更新の前の重みで求める。戻り値は target − v
// 重みが大きくふくらみかけると、同じ学習の細かさでも価値が目標を大きく行き過ぎ、くり返すと重みが数でなくなる。
// そこで、出力の変わりやすさ（勾配の2乗の和）× 学習の細かさ が stepMax を超えるときは、細かさを小さくする
export const learnImpl = (w, x, target, lr, dims, clip, stepMax) => {
  const { nIn, nH1, nH2, oB1, oW2, oB2, oW3, oB3 } = dims;
  // 重みは1本の配列：第1層の重み（先頭から nH1×nIn）・その偏り（oB1）・第2層の重み（oW2）・偏り（oB2）・出力の重み（oW3）・偏り（oB3）。
  // 順方向：h1・h2 は各層の出力（ReLU：負なら 0）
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
  // 誤差（目標 − 今の価値）。大きすぎる誤差は ±clip に切る
  const err = Math.max(-clip, Math.min(clip, target - v));
  // 誤差を後ろの層から前へ戻す（誤差逆伝播）。ReLU が 0 のユニットには、誤差は流れない
  //  d2[k]・d1[j]：第2層 k 番・第1層 j 番の値が 1 増えたときの、出力の増え方
  const d2 = new Array(nH2), d1 = new Array(nH1);
  for (let k = 0; k < nH2; k++) d2[k] = h2[k] > 0 ? w[oW3 + k] : 0;
  for (let j = 0; j < nH1; j++) {
    if (h1[j] > 0) {
      let a = 0;
      for (let k = 0; k < nH2; k++) a += d2[k] * w[oW2 + k * nH1 + j];
      d1[j] = a;
    } else d1[j] = 0;
  }
  // 出力の変わりやすさ n：すべての重みと偏りについての勾配の2乗の和
  let xx = 1, hh1 = 1, n = 1;
  for (let i = 0; i < nIn; i++) xx += x[i] * x[i];
  for (let j = 0; j < nH1; j++) { hh1 += h1[j] * h1[j]; n += d1[j] * d1[j] * xx; }
  for (let k = 0; k < nH2; k++) n += h2[k] * h2[k] + d2[k] * d2[k] * hh1;
  // この更新の刻み（学習の細かさ × 誤差）。数にならないときは、重みを変えない
  const step = (lr * n > stepMax ? stepMax / n : lr) * err;
  if (!Number.isFinite(step)) return target - v;
  // 重みの更新：重み += 刻み × そのユニットの出力への効き × そのユニットへの入力
  w[oB3] += step;
  for (let k = 0; k < nH2; k++) {
    w[oW3 + k] += step * h2[k];
    const g = step * d2[k];
    if (g !== 0) {
      w[oB2 + k] += g;
      const o = oW2 + k * nH1;
      for (let j = 0; j < nH1; j++) w[o + j] += g * h1[j];
    }
  }
  for (let j = 0; j < nH1; j++) {
    const g = step * d1[j];
    if (g !== 0) {
      w[oB1 + j] += g;
      const o = j * nIn;
      for (let i = 0; i < nIn; i++) w[o + i] += g * x[i];
    }
  }
  return target - v;
};
// 盤面（行ごとのビット）から、特徴のもとになる数を数える。
// 用語：高さ＝列でいちばん上のブロックから底までの段数。穴＝上にブロックがある空きマス。
// 横（縦）の切り替わり＝1行（1列）を端から見て、埋まり／空きが入れ替わる回数（横は左右の壁と底の床を埋まりとして、縦は山の上の空きを空きとして数える）。
// 井戸＝両隣より低い列（深さ＝低いほうの隣との高さの差）。数える・合計するだけで、特徴の決め方（割り算など）は Net.purs にある。
// 戻り値：[高さの合計, いちばん高い列, いちばん低い列, 穴, 穴のある行, 横の切り替わり, 縦の切り替わり, でこぼこ, いちばん深い井戸の深さ, その列（なければ -1）, 埋まったマス, あと1〜2マスで消える行の数, 深さ1以上・2以上・3以上の溝の数]
// pop：立っているビットの数
const pop = x => { let n = 0; while (x) { x &= x - 1; n++; } return n; };
export const statsImpl = (b, rows, cols, full, colBits) => {
  // いちばん上の埋まっている行（それより上は空）
  let top = 0;
  while (top < rows && b[top] === 0) top++;
  // 列ごとの高さ h と、その合計・最大・最小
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
  // でこぼこ：隣の列との高さの差の合計
  let bump = 0;
  for (let x = 1; x < cols; x++) bump += Math.abs(h[x] - h[x - 1]);
  // 井戸：両隣（壁の外は、盤面の高さいっぱいの列として数える）の低いほうより、どれだけ低いか
  let well = 0, wx = -1, pit1 = 0, pit2 = 0, pit3 = 0;
  for (let x = 0; x < cols; x++) {
    const l = x > 0 ? h[x - 1] : rows, r = x < cols - 1 ? h[x + 1] : rows;
    const d = (l < r ? l : r) - h[x];
    if (d > well) { well = d; wx = x; }
    if (d >= 1) pit1++;
    if (d >= 2) pit2++;
    if (d >= 3) pit3++;
  }
  // 行を上から順に見て、穴・切り替わり・埋まりマスを数える（covered＝ここまでに埋まっていた列のビット）
  const wall = (1 << (cols + 1)) - 1;
  let covered = 0, holes = 0, holeRows = 0, rowTrans = 0, colTrans = 0, cells = 0, almost = 0;
  for (let y = top; y < rows; y++) {
    // row：この行のビット
    const row = b[y];
    // 上の行のどこかで埋まっていて、この行では空いている列が穴
    const hc = pop((full ^ row) & covered);
    // 左右に壁のビットを足して、1つずらしたものと比べると、切り替わる所だけ 1 になる
    const ext = (row << 1) | 1 | (1 << (cols + 1));
    rowTrans += pop((ext ^ (ext >> 1)) & wall);
    colTrans += pop(row ^ (y === top ? 0 : b[y - 1]));
    // hc：この行の穴の数。1つでもあれば、穴のある行に数える
    holes += hc; if (hc > 0) holeRows++;
    const pc = pop(row);
    cells += pc;
    // あと1〜2マスで消える行
    if (pc >= cols - 2 && pc < cols) almost++;
    covered |= row;
  }
  // 床は埋まっているとみなすので、いちばん下の行の空いている列も、縦の切り替わりに数える
  if (top < rows) colTrans += pop(full ^ b[rows - 1]);
  return [total, maxH, minH, holes, holeRows, rowTrans, colTrans, bump, well, wx, cells, almost, pit1, pit2, pit3];
};

// ===== 重みのファイル =====
// 重みのファイルまわりの橋渡し：safetensors のバイト列の読み書き、base64 の変換。判断は持たない

// ===== safetensors（先頭8バイトにヘッダの長さ、次にヘッダの JSON、そのあとに数のデータ）=====
// 数・バイトの変換だけ。ヘッダの中身の決まりは Net.purs にある
const enc = new TextEncoder();
const dec = new TextDecoder();

// ヘッダの文字と、float32 に直す数の並びから、ファイルの中身（バイト列）を作る（ヘッダは8の倍数になるよう空白で埋める）
export const encodeSafetensors = header => w => {
  const h = enc.encode(header);
  const hl = Math.ceil(h.length / 8) * 8;
  const out = new Uint8Array(8 + hl + w.length * 4);
  const dv = new DataView(out.buffer);
  // 先頭8バイトにヘッダの長さ（小さい桁から）、ヘッダ、余りを空白で埋めて、そのあとに数
  dv.setBigUint64(0, BigInt(hl), true);
  out.set(h, 8);
  out.fill(0x20, 8 + h.length, 8 + hl);
  for (let i = 0; i < w.length; i++) dv.setFloat32(8 + hl + i * 4, w[i], true);
  return out;
};

// バイト列から、ヘッダの文字とデータの始まりの位置を取り出す（形が違えば null）
export const safetensorsParts = bytes => {
  if (bytes.length < 8) return null;
  const dv = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
  const hl = dv.getBigUint64(0, true);
  if (hl > BigInt(bytes.length - 8)) return null;
  const n = Number(hl);
  return { header: dec.decode(bytes.subarray(8, 8 + n)), base: 8 + n };
};

// 数1つのバイト数（0 なら知らない型）
export const dtypeSize = dtype => ({ F64: 8, F32: 4, F16: 2, BF16: 2 })[dtype] ?? 0;

// float16 の2バイト（整数として読んだもの）を、数にする
const half = h => {
  const s = h & 0x8000 ? -1 : 1, e = (h >> 10) & 0x1f, f = h & 0x3ff;
  // 指数が 0：とても小さい数、31：無限か NaN、ほか：ふつうの数
  if (e === 0) return s * f * 2 ** -24;
  if (e === 31) return f ? NaN : s * Infinity;
  return s * (1 + f / 1024) * 2 ** (e - 15);
};

// データの start〜end バイトを、数の並びとして読む
export const readTensor = bytes => base => dtype => start => end => {
  const sz = dtypeSize(dtype);
  const dv = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
  // p：読む位置。1つ sz バイトずつ進む
  const out = [];
  for (let p = base + start; p + sz <= base + end; p += sz) {
    out.push(dtype === 'F64' ? dv.getFloat64(p, true)
      : dtype === 'F32' ? dv.getFloat32(p, true)
      : dtype === 'F16' ? half(dv.getUint16(p, true))
      // bfloat16 は float32 の上半分なので、下半分に 0 を足して読む
      : new Float32Array(new Uint32Array([dv.getUint16(p, true) << 16]).buffer)[0]);
  }
  return out;
};

// バイト列の長さと、文字への変換
export const bytesLength = bytes => bytes.length;
export const bytesToText = bytes => dec.decode(bytes);

// base64（文字だけで受け渡せるように）。大きくても動くよう、少しずつ文字にする
export const toBase64 = bytes => {
  let s = '';
  for (let i = 0; i < bytes.length; i += 0x8000) s += String.fromCharCode.apply(null, bytes.subarray(i, i + 0x8000));
  return btoa(s);
};
// 空白・改行を除いて戻す（base64 でなければ null）
export const fromBase64 = text => {
  try {
    const bin = atob(text.replace(/\s+/g, ''));
    const out = new Uint8Array(bin.length);
    for (let i = 0; i < bin.length; i++) out[i] = bin.charCodeAt(i);
    return out;
  } catch (e) { return null; }
};
