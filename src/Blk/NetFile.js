// 重みのファイル（JSON）の文字との変換だけの橋渡し
export const stringify = v => JSON.stringify(v);
export const parseJson = s => { try { return JSON.parse(s); } catch (e) { return null; } };
