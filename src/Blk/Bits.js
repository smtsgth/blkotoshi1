// 速さのための小さな橋渡し：配列をそのまま読む（範囲内と分かっているところだけで使う）
export const ix = (b, i) => b[i];

// 数の計算だけのループ（判断は PureScript 側）。ビットを x だけ左へ（負なら右へ）ずらす
const sh = (m, x) => (x >= 0 ? m << x : m >> -x);

// 形（行の位置 dys・ビット masks）を (x, y) に置くと重なる／底を抜けるか
const hitAt = (rows, b, dys, masks, x, y) => {
  for (let i = 0; i < dys.length; i++) {
    const py = y + dys[i];
    if (py >= rows) return true;
    if (py >= 0 && (b[py] & sh(masks[i], x)) !== 0) return true;
  }
  return false;
};

// y から1段ずつ落として、これ以上落ちない段を返す
export const fallImpl = (rows, b, dys, masks, x, y) => {
  while (!hitAt(rows, b, dys, masks, x, y + 1)) y++;
  return y;
};

// 形を書き込んだ新しい盤面
export const placeImpl = (b, dys, masks, x, y) => {
  const nb = b.slice();
  for (let i = 0; i < dys.length; i++) nb[y + dys[i]] |= sh(masks[i], x);
  return nb;
};

// そろった行（full）を消して、上に空の行を足した盤面
export const clearImpl = (nb, full) => {
  const out = [];
  for (let i = 0; i < nb.length; i++) if (nb[i] !== full) out.push(nb[i]);
  const k = nb.length - out.length;
  const res = new Array(k).fill(0);
  for (let i = 0; i < out.length; i++) res.push(out[i]);
  return res;
};

// 盤面 b が前のどれかと同じ要素を除く（順番はそのまま。見分けは、行の数をつなげた文字）
export const uniqImpl = ps => {
  const seen = new Set();
  return ps.filter(p => { const k = p.b.join(); return !seen.has(k) && !!seen.add(k); });
};
