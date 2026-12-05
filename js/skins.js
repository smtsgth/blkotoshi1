// ブロックの見た目（スキン）。どれも1マスをすき間なく塗る。
// 追加したいときは { id, name, draw(ctx, x, y, s, color) } をこの配列に足すだけ
// draw は呼び出し側の ctx.globalAlpha を尊重する（ゴースト表示で薄く描くため）

// 色を明るく(amt>0)・暗く(amt<0)する
export function shade(hex, amt) {
  const n = parseInt(hex.slice(1), 16);
  const t = amt < 0 ? 0 : 255, k = Math.abs(amt);
  const mix = v => Math.round((t - v) * k + v);
  return `rgb(${mix(n >> 16)},${mix((n >> 8) & 255)},${mix(n & 255)})`;
}

export const SKINS = [
  {
    id: 'gloss', name: 'つやつや',
    draw(ctx, x, y, s, c) {
      ctx.fillStyle = c; ctx.fillRect(x, y, s, s);
      ctx.fillStyle = shade(c, 0.4); ctx.fillRect(x, y, s, s * 0.14);
      ctx.fillStyle = shade(c, -0.18); ctx.fillRect(x, y + s * 0.82, s, s * 0.18);
      ctx.fillStyle = 'rgba(255,255,255,.55)'; ctx.fillRect(x + s * 0.18, y + s * 0.24, s * 0.36, s * 0.12);
      ctx.strokeStyle = shade(c, -0.22); ctx.lineWidth = 1; ctx.strokeRect(x + 0.5, y + 0.5, s - 1, s - 1);
    },
  },
  {
    id: 'flat', name: 'フラット',
    draw(ctx, x, y, s, c) {
      ctx.fillStyle = c; ctx.fillRect(x, y, s, s);
      const w = Math.max(1, s * 0.06);
      ctx.strokeStyle = shade(c, -0.15); ctx.lineWidth = w; ctx.strokeRect(x + w / 2, y + w / 2, s - w, s - w);
    },
  },
  {
    id: 'retro', name: 'レトロ',
    draw(ctx, x, y, s, c) {
      const b = Math.max(1, s * 0.17);
      ctx.fillStyle = shade(c, 0.5);                      // 左上の明るい面
      ctx.beginPath(); ctx.moveTo(x, y); ctx.lineTo(x + s, y); ctx.lineTo(x + s - b, y + b); ctx.lineTo(x + b, y + b); ctx.lineTo(x + b, y + s - b); ctx.lineTo(x, y + s); ctx.fill();
      ctx.fillStyle = shade(c, -0.35);                    // 右下の影の面
      ctx.beginPath(); ctx.moveTo(x + s, y); ctx.lineTo(x + s, y + s); ctx.lineTo(x, y + s); ctx.lineTo(x + b, y + s - b); ctx.lineTo(x + s - b, y + s - b); ctx.lineTo(x + s - b, y + b); ctx.fill();
      ctx.fillStyle = c; ctx.fillRect(x + b, y + b, s - 2 * b, s - 2 * b);
    },
  },
  {
    id: 'jelly', name: 'ゼリー',
    draw(ctx, x, y, s, c) {
      const g = ctx.createRadialGradient(x + s * 0.35, y + s * 0.3, s * 0.05, x + s * 0.5, y + s * 0.5, s * 0.75);
      g.addColorStop(0, shade(c, 0.6)); g.addColorStop(0.45, c); g.addColorStop(1, shade(c, -0.25));
      ctx.fillStyle = g; ctx.fillRect(x, y, s, s);
      ctx.fillStyle = 'rgba(255,255,255,.7)';
      ctx.beginPath(); ctx.ellipse(x + s * 0.32, y + s * 0.27, s * 0.13, s * 0.08, -0.5, 0, Math.PI * 2); ctx.fill();
    },
  },
  {
    id: 'glass', name: 'ガラス',
    draw(ctx, x, y, s, c) {
      const a = ctx.globalAlpha;
      ctx.globalAlpha = a * 0.5; ctx.fillStyle = c; ctx.fillRect(x, y, s, s);
      ctx.globalAlpha = a;
      const w = Math.max(1, s * 0.09);
      ctx.strokeStyle = c; ctx.lineWidth = w; ctx.strokeRect(x + w / 2, y + w / 2, s - w, s - w);
      ctx.fillStyle = 'rgba(255,255,255,.45)';
      ctx.beginPath(); ctx.moveTo(x + w, y + w); ctx.lineTo(x + s * 0.55, y + w); ctx.lineTo(x + w, y + s * 0.55); ctx.fill();
    },
  },
];
