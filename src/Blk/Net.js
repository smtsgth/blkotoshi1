// ニューラルネットの重み（数の配列）を読み書きするための、判断を持たない橋渡し
export const getN = (a, i) => a[i];
export const setN = (a, i, v) => { a[i] = v; };
export const newN = n => new Array(n).fill(0);
// 内積（重みの o 番目から n 個と、入力の先頭から n 個の積の和に b を足す）。判断を持たない数の計算だけ。
// PureScript で書くと1回ごとに関数の呼び出しが入って遅いので、ここだけ JavaScript のループにしている
export const dotImpl = (w, x, o, n, b) => { let s = b; for (let i = 0; i < n; i++) s += w[o + i] * x[i]; return s; };
// 1つの層（行列とベクトルの積に偏りを足して ReLU）。nOut 個の出力の配列を返す。dotImpl と同じく数の計算だけ
export const denseImpl = (w, x, oW, oB, nOut, nInp) => {
  const out = new Array(nOut);
  for (let k = 0; k < nOut; k++) {
    let s = w[oB + k];
    const o = oW + k * nInp;
    for (let i = 0; i < nInp; i++) s += w[o + i] * x[i];
    out[k] = s > 0 ? s : 0;
  }
  return out;
};
