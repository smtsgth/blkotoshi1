// ルールの窓口。ルールそのものは PureScript（src/Blk/Engine.purs）にあり、
// ここは画面側（JavaScript）から今までどおりの形で使えるように橋渡しするだけ
import * as E from '../output/Blk.Engine/index.js';
import * as EJ from '../output/Blk.EngineJs/index.js';
import * as S from '../output/Blk.Shapes/index.js';

// 盤面の大きさ。setSize で変えられる（ほかのファイルからも常に最新の値が見える）
export let COLS = 10, ROWS = 20;
export const SIZE_LIMITS = { cols: E.sizeLimits.cols, rows: E.sizeLimits.rows };   // 幅は16まで（AIが1行を16ビットで扱うため）
export function setSize(cols, rows) {
  const s = E.clampSize(cols | 0)(rows | 0);
  COLS = s.cols;
  ROWS = s.rows;
}

export const TETRO = S.tetro;
export const SHAPES = Object.fromEntries(S.shapeList.map(s => [s.name, s.cells.map(c => [c.x, c.y])]));
export const TYPES = S.types;
export const PENTO = S.pento;
export const colorKey = S.colorKey;

// 出てくるブロックの組み合わせ
export const PIECE_SETS = {
  tetro: { name: '4マスだけ' },
  mix:   { name: '4＋5マス' },
  pento: { name: '5マスだけ' },
};
export const ATTACK = E.attackTable;

const nul = c => (c === '' ? null : c);   // PureScript 側では空きマスを '' で表す

// 1人ぶんのゲーム。状態は PureScript の値（this.s）で持ち、操作のたびに新しい値に置き換える。
// 起きたこと（置いた・消した・攻撃など）は、今までどおり onLock などで知らせる
export class Game {
  constructor({ holdCount = 0, garbageDelay = 0, comboRate = 0, pieces = 'tetro', pentoRatio = 0.5 } = {}) {
    this.opts = {
      cols: COLS, rows: ROWS, holdCount, garbageDelay, comboRate,
      pieces: PIECE_SETS[pieces] ? pieces : 'tetro',
      pentoRatio: Math.max(0, Math.min(1, pentoRatio)),
    };
    this.onAttack = null;   // (段数) => void  相手に送るとき
    this.onClear = null;    // (ライン数) => void
    this.onLock = null;     // ({cells, rows, colors, cleared, hard, combo}) => void  演出用
    this.onGarbage = null;  // (段数) => void  せり上がったとき
    this.onLevel = null;    // (レベル) => void
    this.reset();
  }

  reset() {
    this.s = EJ.newGameJs(this.opts)((Math.random() * 2 ** 31) | 1);
    this.cache = {};
  }

  // ===== 今の様子（読むだけ） =====
  get holdCount() { return this.opts.holdCount; }
  get pieces() { return this.opts.pieces; }
  get score() { return this.s.score; }
  get lines() { return this.s.lines; }
  get level() { return this.s.level; }
  get over() { return this.s.over; }
  get pieceId() { return this.s.pieceId; }
  get combo() { return this.s.combo; }
  get maxCombo() { return this.s.maxCombo; }
  get placed() { return this.s.placed; }
  get clearCounts() { return this.s.clearCounts; }
  get canHold() { return this.s.canHold; }
  get clock() { return this.s.clock; }
  get queue() { return this.s.queue; }
  get incoming() { return this.s.incoming; }
  get speed() { return EJ.speedJs(this.s); }
  get pending() { return EJ.pendingJs(this.s); }
  get pendingReady() { return EJ.pendingReadyJs(this.s); }
  ghostY() { return EJ.ghostYJs(this.s); }
  holdPreview() { const h = EJ.holdPreviewJs(this.s); return { type: nul(h.kind), rest: h.rest }; }

  // 盤面・ブロック・HOLD は、値が変わったときだけ画面向けの形に直す
  conv(key, src, f) {
    const c = this.cache[key];
    if (c && c.src === src) return c.val;
    const val = f(src);
    this.cache[key] = { src, val };
    return val;
  }
  get board() { return this.conv('board', this.s.board, b => b.map(r => r.map(nul))); }
  get holds() { return this.conv('holds', this.s.holds, h => h.map(nul)); }
  get piece() {
    return this.conv('piece', this.s.piece, p => ({ type: p.kind, cells: p.cells.map(c => [c.x, c.y]), x: p.x, y: p.y, rot: p.rot }));
  }

  // ===== 操作 =====
  // 動けた・回せた・HOLD できたら true
  apply(next) { if (next === null) return false; this.s = next; return true; }
  move(dx) { return this.apply(EJ.moveJs(dx)(this.s)); }
  rotate() { return this.apply(EJ.rotateJs(this.s)); }
  hold(slot = -1) { return this.apply(EJ.holdJs(slot)(this.s)); }
  softDrop() { this.run(EJ.softDropJs(this.s)); }
  hardDrop() { this.run(EJ.hardDropJs(this.s)); }
  update(dt) { this.run(EJ.updateJs(dt)(this.s)); }
  receive(n) { this.s = EJ.receiveJs(n)(this.s); }

  // 新しい状態にしてから、起きたことを順に知らせる
  run(step) {
    this.s = step.game;
    for (const e of step.events) {
      if (e.kind === 'lock') {
        const i = e.info;
        const colors = Object.fromEntries(i.rows.map((y, k) => [y, i.colors[k].map(nul)]));
        this.onLock?.({ cells: i.cells.map(c => [c.x, c.y]), rows: i.rows, colors, cleared: i.cleared, hard: i.hard, combo: i.combo, raw: i });
      } else if (e.kind === 'level') this.onLevel?.(e.n);
      else if (e.kind === 'clear') this.onClear?.(e.n);
      else if (e.kind === 'attack') this.onAttack?.(e.n);
      else if (e.kind === 'garbage') this.onGarbage?.(e.n);
    }
  }
}
