// 描画の窓口。描く中身は PureScript（src/Blk/Render.purs・Skins.purs・Look.purs）にあり、
// ここは画面側（main.js）から今までどおりの形で呼べるようにするだけ
import * as R from '../output/Blk.Render/index.js';
import * as C from '../output/Blk.Canvas/index.js';
import * as L from '../output/Blk.Look/index.js';
import * as M from '../output/Data.Maybe/index.js';
import { COLS, ROWS } from './engine.js';

// キャンバスを表示サイズに合わせ、高解像度画面でもくっきり描けるようにする
export const sizeCanvas = (cv, w, h) => C.sizeCanvasImpl(cv, w, h);

export const colorOf = (type, theme) => L.colorOf(theme)(type)();
export const setPentoColors = on => L.setPentoColors(on)();
// 5マスのブロックだけ別の見た目にする（null なら4マスと同じ）
export const setPentoSkin = skin => L.setPentoSkin(skin ? new M.Just(skin) : M.Nothing.value)();

export function drawBoard(ctx, game, cell, theme, skin, { ghost = true, fx = null } = {}) {
  const cols = game ? game.opts.cols : COLS, rows = game ? game.opts.rows : ROWS;
  R.drawBoard(ctx)(game ? game.s : null)(cols)(rows)(cell)(theme)(skin)(ghost)(fx ? fx.fx : null)();
}

export const sideUnits = (next, hold) => R.sideUnits(next)(hold);
export const sideWidth = u => R.sideWidth(u);
// HOLD の何番目の枠か（枠の外なら -1）。y は帯の上端からのピクセル
export const holdSlotAt = (y, u, hold) => R.holdSlotAt(y)(u)(hold);
export function drawSide(ctx, game, u, theme, skin, next, hold) {
  R.drawSide(ctx)(game ? game.s : null)(u)(theme)(skin)(next)(hold)();
}

// メニューの見本
export const drawSample = (cv, skin, theme) => R.drawSample(cv)(skin)(theme)();
export const drawSample5 = (cv, skin, theme) => R.drawSample5(cv)(skin)(theme)();
