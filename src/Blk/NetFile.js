// 重みのファイルまわりの橋渡し：JSON の文字との変換、safetensors のバイト列の読み書き、base64 の変換。判断は持たない
export const stringify = v => JSON.stringify(v);
export const parseJson = s => { try { return JSON.parse(s); } catch (e) { return null; } };

// ===== safetensors（先頭8バイトにヘッダの長さ、次にヘッダの JSON、そのあとに数のデータ）=====
// 数・バイトの変換だけ。ヘッダの中身の決まりは NetFile.purs にある
const enc = new TextEncoder();
const dec = new TextDecoder();

// ヘッダの文字と、float32 に直す数の並びから、ファイルの中身（バイト列）を作る（ヘッダは8の倍数になるよう空白で埋める）
export const encodeSafetensors = header => w => {
  const h = enc.encode(header);
  const hl = Math.ceil(h.length / 8) * 8;
  const out = new Uint8Array(8 + hl + w.length * 4);
  const dv = new DataView(out.buffer);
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

// 数の1バイト幅（0 なら知らない型）
export const dtypeSize = dtype => ({ F64: 8, F32: 4, F16: 2, BF16: 2 })[dtype] ?? 0;

const half = h => {
  const s = h & 0x8000 ? -1 : 1, e = (h >> 10) & 0x1f, f = h & 0x3ff;
  if (e === 0) return s * f * 2 ** -24;
  if (e === 31) return f ? NaN : s * Infinity;
  return s * (1 + f / 1024) * 2 ** (e - 15);
};

// データの start〜end バイトを、数の並びとして読む
export const readTensor = bytes => base => dtype => start => end => {
  const sz = dtypeSize(dtype);
  const dv = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
  const out = [];
  for (let p = base + start; p + sz <= base + end; p += sz) {
    out.push(dtype === 'F64' ? dv.getFloat64(p, true)
      : dtype === 'F32' ? dv.getFloat32(p, true)
      : dtype === 'F16' ? half(dv.getUint16(p, true))
      : new Float32Array(new Uint32Array([dv.getUint16(p, true) << 16]).buffer)[0]);
  }
  return out;
};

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
