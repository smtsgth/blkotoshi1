// ニューラルネットの重み（数の配列）を読み書きするための、判断を持たない橋渡し
export const getN = (a, i) => a[i];
export const setN = (a, i, v) => { a[i] = v; };
export const newN = n => new Array(n).fill(0);
