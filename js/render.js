// 描画だけを扱う（ゲームの状態は読むだけで変えない）
import { COLS, ROWS, SHAPES, colorKey, PENTO } from './engine.js';

// キャンバスを表示サイズに合わせ、高解像度画面でもくっきり描けるようにする
export function sizeCanvas(cv, w, h) {
  const d = window.devicePixelRatio || 1;
  cv.style.width = w + 'px';
  cv.style.height = h + 'px';
  cv.width = Math.round(w * d);
  cv.height = Math.round(h * d);
  const ctx = cv.getContext('2d');
  ctx.setTransform(d, 0, 0, d, 0, 0);
  return ctx;
}

// 色：せり上がりは灰色、5マスは専用の色（設定で4マスと同じ色にもできる）、4マスはテーマの7色
export const colorOf = (type, theme) => (type === 'G' ? theme.garbage : (pentoColors && theme.pento?.[type]) || theme.blocks[colorKey(type)]);
let pentoColors = true;
export function setPentoColors(on) { pentoColors = on; }

// ブロック1マスの絵は、見た目・色・大きさごとに一度だけ描いて使い回す（毎回描くより速い）
const sprites = new Map();
// 5マスのブロックは、別の見た目（スキン）で描ける。null なら4マスと同じ
let pentoSkin = null;
const PENTO_SET = new Set(PENTO);
export function setPentoSkin(skin) { pentoSkin = skin; }
const skinFor = (type, skin) => (pentoSkin && PENTO_SET.has(type) ? pentoSkin : skin);

function cellImage(ctx, skin, x, y, s, color) {
  const d = window.devicePixelRatio || 1;
  const key = `${skin.id}|${color}|${s}|${d}`;
  let img = sprites.get(key);
  if (!img) {
    if (sprites.size > 600) sprites.clear();
    img = document.createElement('canvas');
    img.width = img.height = Math.max(1, Math.ceil(s * d));
    const c = img.getContext('2d');
    c.scale(img.width / s, img.height / s);
    skin.draw(c, 0, 0, s, color);
    sprites.set(key, img);
  }
  ctx.drawImage(img, x, y, s, s);
}

export function drawBoard(ctx, game, cell, theme, skin, { ghost = true, fx = null } = {}) {
  const W = COLS * cell, H = ROWS * cell;
  ctx.fillStyle = theme.board;
  ctx.fillRect(0, 0, W, H);

  ctx.save();
  const [ox, oy] = fx ? fx.offset(cell) : [0, 0];
  ctx.translate(ox, oy);

  ctx.strokeStyle = theme.ink + '12';
  ctx.lineWidth = 1;
  ctx.beginPath();
  for (let x = 1; x < COLS; x++) { ctx.moveTo(x * cell + 0.5, 0); ctx.lineTo(x * cell + 0.5, H); }
  for (let y = 1; y < ROWS; y++) { ctx.moveTo(0, y * cell + 0.5); ctx.lineTo(W, y * cell + 0.5); }
  ctx.stroke();

  if (game) {
    game.board.forEach((row, y) => row.forEach((t, x) => {
      if (t !== null) cellImage(ctx, skinFor(t, skin), x * cell, y * cell, cell, colorOf(t, theme));
    }));

    const p = game.piece;
    if (p && !game.over) {
      const color = colorOf(p.type, theme), pskin = skinFor(p.type, skin);
      if (ghost) {
        const gy = game.ghostY();
        ctx.globalAlpha = 0.22;
        for (const [cx, cy] of p.cells) if (gy + cy >= 0) cellImage(ctx, pskin, (p.x + cx) * cell, (gy + cy) * cell, cell, color);
        ctx.globalAlpha = 1;
      }
      for (const [cx, cy] of p.cells) if (p.y + cy >= 0) cellImage(ctx, pskin, (p.x + cx) * cell, (p.y + cy) * cell, cell, color);
    }

    // 受け取ったせり上がりの予告（左端の帯）
    // 濃い部分：もうせり上がる段数　薄い部分：遅れて待っている段数
    const all = Math.min(game.pending, ROWS), ready = Math.min(game.pendingReady, all);
    if (all > 0) {
      const w = Math.max(3, cell * 0.22);
      ctx.fillStyle = theme.acc;
      ctx.globalAlpha = 0.35;
      ctx.fillRect(0, H - all * cell, w, all * cell);
      ctx.globalAlpha = 1;
      ctx.fillRect(0, H - ready * cell, w, ready * cell);
    }
  }
  fx?.draw(ctx, cell, theme, COLS, ROWS);
  ctx.restore();

  if (game?.over) {
    ctx.fillStyle = 'rgba(255,255,255,.6)';
    ctx.fillRect(0, 0, W, H);
  }
}

// ===== HOLD と NEXT の帯（盤面の横） =====
// u は小さいブロック1マスの大きさ。枠は横4.6マス×縦2.8マス
const BOX_W = 4.6, BOX_H = 2.8, LABEL = 1.3, SEP = 0.6;

export function sideUnits(next, hold) {
  return (hold ? LABEL + hold * BOX_H + (next ? SEP : 0) : 0) + (next ? LABEL + next * BOX_H : 0);
}
export const sideWidth = u => BOX_W * u;

// HOLD の何番目の枠か（枠の外なら -1）。y は帯の上端からのピクセル
export function holdSlotAt(y, u, hold) {
  const i = Math.floor((y / u - LABEL) / BOX_H);
  return hold && y / u >= LABEL && i < hold ? i : -1;
}

function drawMini(ctx, type, x, y, u, theme, skin, alpha = 1) {
  ctx.fillStyle = theme.board;
  ctx.beginPath();
  if (ctx.roundRect) ctx.roundRect(x, y, BOX_W * u, (BOX_H - 0.3) * u, Math.min(3, u * 0.2)); else ctx.rect(x, y, BOX_W * u, (BOX_H - 0.3) * u);
  ctx.fill();
  if (!type) return;
  const cells = SHAPES[type];
  const minX = Math.min(...cells.map(c => c[0])), minY = Math.min(...cells.map(c => c[1]));
  const w = Math.max(...cells.map(c => c[0])) - minX + 1, h = Math.max(...cells.map(c => c[1])) - minY + 1;
  const k = u * Math.min(1, 4.2 / w, 2.3 / h);   // 5マスのブロックは枠に入るよう少し小さく
  const ox = x + (BOX_W * u - w * k) / 2, oy = y + ((BOX_H - 0.3) * u - h * k) / 2;
  ctx.globalAlpha = alpha;
  for (const [cx, cy] of cells) cellImage(ctx, skinFor(type, skin), ox + (cx - minX) * k, oy + (cy - minY) * k, k, colorOf(type, theme));
  ctx.globalAlpha = 1;
}

export function drawSide(ctx, game, u, theme, skin, next, hold) {
  const W = BOX_W * u;
  ctx.clearRect(0, 0, W, sideUnits(next, hold) * u + 2);
  // 見出しは枠の幅に入る大きさに（細い帯でも「HOLD」「NEXT」が切れないように）
  let fs = Math.max(10, u * 0.95);
  const setFont = () => { ctx.font = `800 ${fs}px "M PLUS Rounded 1c", system-ui, sans-serif`; };
  setFont();
  while (fs > 6 && Math.max(ctx.measureText('HOLD').width, ctx.measureText('NEXT').width) > W - 3) { fs -= 0.5; setFont(); }
  const showLabel = Math.max(ctx.measureText('HOLD').width, ctx.measureText('NEXT').width) <= W - 2;   // 入りきらないほど小さい盤面では見出しを出さない
  ctx.textBaseline = 'middle';
  ctx.textAlign = 'left';
  let y = 0;
  const label = text => { if (showLabel) { ctx.fillStyle = theme.dim; ctx.fillText(text, 2, y + LABEL * u * 0.5); } y += LABEL * u; };
  if (hold) {
    label('HOLD');
    for (let i = 0; i < hold; i++) {
      drawMini(ctx, game?.holds[i] ?? null, 0, y, u, theme, skin, game && !game.canHold ? 0.55 : 1);
      y += BOX_H * u;
    }
    if (next) y += SEP * u;
  }
  if (next) {
    label('NEXT');
    for (let i = 0; i < next; i++) {
      drawMini(ctx, game?.queue[i] ?? null, 0, y, u, theme, skin);
      y += BOX_H * u;
    }
  }
}

// メニューの見本：T と O を並べて描く
const SAMPLE = [[0, 0, 'T'], [1, 0, 'T'], [2, 0, 'T'], [1, 1, 'T'], [3, 0, 'O'], [4, 0, 'O'], [3, 1, 'O'], [4, 1, 'O'], [0, 1, 'S'], [2, 1, 'Z']];
// 5マスの見本：F と I5（5マスの色で）
const SAMPLE5 = [[1, 0, 'F'], [2, 0, 'F'], [0, 1, 'F'], [1, 1, 'F'], [1, 2, 'F'], [0, 3, 'I5'], [1, 3, 'I5'], [2, 3, 'I5'], [3, 3, 'I5'], [4, 3, 'I5']];
export function drawSample5(cv, skin, theme) {
  const ctx = sizeCanvas(cv, 60, 48), s = 12;
  for (const [x, y, t] of SAMPLE5) skin.draw(ctx, x * s, y * s, s, colorOf(t, theme));
}

export function drawSample(cv, skin, theme) {
  const w = 60, h = 24, s = 12;
  const ctx = sizeCanvas(cv, w, h);
  for (const [x, y, t] of SAMPLE) skin.draw(ctx, x * s, y * s, s, theme.blocks[t]);
}
