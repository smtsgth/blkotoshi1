import { PENTO } from './engine.js';
// 見た目のテーマ。色を変えたいときはここだけ直せばよい
// bg=背景 panel=枠 board=盤面 ink=文字 dim=薄い文字 acc=強調 btn=ボタン garbage=せり上がり
export const THEMES = [
  {
    id: 'soda', name: 'ソーダ',
    bg: '#d6f1ff', panel: '#ffffff', board: '#f2faff', ink: '#16324f', dim: '#5b7590', acc: '#ff5d8f', btn: '#bfe6ff', garbage: '#b3c3d3',
    blocks: { I: '#1ec6f0', O: '#ffc93c', T: '#a66bff', S: '#35d68a', Z: '#ff5d73', J: '#3d7bff', L: '#ff9640' },
  },
  {
    id: 'strawberry', name: 'いちごミルク',
    bg: '#ffdde8', panel: '#ffffff', board: '#fff5f8', ink: '#4a1d2e', dim: '#9a6578', acc: '#ff3d7f', btn: '#ffc4d7', garbage: '#dcbac6',
    blocks: { I: '#ff8fb8', O: '#ffcf5c', T: '#cf78ff', S: '#6fd690', Z: '#ff5072', J: '#8a9dff', L: '#ffa057' },
  },
  {
    id: 'lemon', name: 'レモン',
    bg: '#fff1a8', panel: '#fffdf0', board: '#fffbe3', ink: '#3d3200', dim: '#857532', acc: '#ff7a00', btn: '#ffe377', garbage: '#d4ca9c',
    blocks: { I: '#26c0d4', O: '#ffcc00', T: '#9b6bff', S: '#63c93a', Z: '#ff584c', J: '#3a88ff', L: '#ff9419' },
  },
  {
    id: 'mint', name: 'ミント',
    bg: '#ccf5e2', panel: '#fbfffd', board: '#effcf6', ink: '#0f3b2c', dim: '#4c7b69', acc: '#00a873', btn: '#a3ecca', garbage: '#a9c9bb',
    blocks: { I: '#22c2c9', O: '#f9c846', T: '#8e7bff', S: '#2fcf7f', Z: '#ff6b6b', J: '#4a8cff', L: '#ff9a4a' },
  },
  {
    id: 'lavender', name: 'ラベンダー',
    bg: '#e6dfff', panel: '#fdfcff', board: '#f6f3ff', ink: '#2a1f55', dim: '#6c64a0', acc: '#7a4dff', btn: '#d3c7ff', garbage: '#c0b9da',
    blocks: { I: '#4fc3f7', O: '#ffd166', T: '#b277ff', S: '#5fd39b', Z: '#ff6f91', J: '#6d7cff', L: '#ffa26b' },
  },
];

// ===== 5マスのブロック専用の色 =====
// テーマの7色の明るさ・鮮やかさの平均に合わせて、色相を少しずつずらした18色を作る。
// 4マスの色と見分けやすいよう、少し深め（暗め）にする

function hexToHsl(hex) {
  const n = parseInt(hex.slice(1), 16), r = (n >> 16) / 255, g = ((n >> 8) & 255) / 255, b = (n & 255) / 255;
  const max = Math.max(r, g, b), min = Math.min(r, g, b), l = (max + min) / 2, d = max - min;
  const s = d ? d / (1 - Math.abs(2 * l - 1)) : 0;
  return { s, l };
}
function hslToHex(h, s, l) {
  const k = n => (n + h / 30) % 12, a = s * Math.min(l, 1 - l);
  const f = n => Math.round(255 * (l - a * Math.max(-1, Math.min(k(n) - 3, 9 - k(n), 1)))).toString(16).padStart(2, '0');
  return `#${f(0)}${f(8)}${f(4)}`;
}
const OFFSET = { soda: 8, strawberry: 330, lemon: 40, mint: 150, lavender: 260 };   // テーマごとに色の並びの始まりを変える
for (const t of THEMES) {
  const hs = Object.values(t.blocks).map(hexToHsl);
  const s = Math.min(0.7, hs.reduce((a, c) => a + c.s, 0) / hs.length * 0.85);
  const l = Math.max(0.5, hs.reduce((a, c) => a + c.l, 0) / hs.length - 0.06);
  t.pento = Object.fromEntries(PENTO.map((type, i) => [type, hslToHex((OFFSET[t.id] ?? 0) + i * (360 / PENTO.length), s, l)]));
}
