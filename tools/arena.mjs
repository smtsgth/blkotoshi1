// CPU どうしを本物のエンジンで対戦させて、勝率を見る（npm run build のあと node tools/arena.mjs 設定A 設定B 試合数）
//   設定は AIControl のプリセット名（easy／normal／hard／max／neural）。ニューラルは NET=重み.json で重みを指定できる
//   例：NET=重み.json node tools/arena.mjs neural max 20
//   PIECES=tetro|mix|pento で出てくるブロック（既定 tetro）、MAXFRAMES=数 で1試合の長さの上限（既定 3000 フレーム）、
//   TIMING=keep で操作・考える時間をプリセットのままにする（既定は両方 0）。A・B の割り当て（盤面の乱数の種）は1試合ごとに入れ替える
import * as E from '../output/Blk.Engine/index.js';
import * as AC from '../output/Blk.AIControl/index.js';
import * as N from '../output/Blk.Net/index.js';
import * as NI from '../output/Blk.Data.NetInit/index.js';
import * as M from '../output/Data.Maybe/index.js';
import fs from 'node:fs';
import { loadWeights } from './netfile.mjs';
N.replace(process.env.NET ? loadWeights(process.env.NET) : NI.initial)();
const [nameA = 'neural', nameB = 'max', games = '10'] = process.argv.slice(2);
const pieces = process.env.PIECES ?? 'tetro';
const unJust = m => m instanceof M.Just ? m.value0 : null;
const rules = { ...E.defaultSize, holdCount: 1, garbageDelay: 600, comboRate: 0.5, pieces, pentoRatio: 0.3 };
const frameMs = 16, maxFrames = Number(process.env.MAXFRAMES ?? 3000);

function match(seed, swap) {
  // P：対戦する2人（盤面 g・設定名 name・操作する ctl）
  const mk = s => E.newGame(rules)(s);
  const P = [{ g: mk(seed), name: swap ? nameB : nameA }, { g: mk(seed + 7919), name: swap ? nameA : nameB }];
  // i 番目の盤面を進めた結果を入れ、攻撃があれば相手におじゃまを送る
  const apply = (i, step) => {
    P[i].g = step.game;
    for (const ev of step.events) if (ev instanceof E.Attack) P[1 - i].g = E.receive(ev.value0)(P[1 - i].g);
  };
  for (const [i, p] of P.entries()) {
    // AIControl に渡す操作（できたら true）。画面の代わりに、エンジンを直接動かす
    const tryS = f => () => { const r = unJust(f(p.g)); if (r) { p.g = r; return true; } return false; };
    const run = f => () => apply(i, f(p.g));
    const h = { game: () => p.g, move: dx => tryS(E.move(dx)), rotate: tryS(E.rotate), hold: tryS(E.hold(E.anySlot)), hardDrop: run(E.hardDrop), softDrop: run(E.softDrop) };
    // 速さの差で勝負が決まらないよう、操作と考える時間は両方0（TIMING=keep なら、プリセットのまま）
    const cfg = process.env.TIMING === 'keep' ? AC.makeConfig(p.name) : { ...AC.makeConfig(p.name), step: 0, think: 0 };
    p.ctl = AC.newCtl(h)(() => cfg)(false)();
  }
  let frames = 0;
  while (!P[0].g.over && !P[1].g.over && frames < maxFrames) {
    for (const [i, p] of P.entries()) { if (!p.g.over) AC.update(p.ctl)(frameMs)(true)(); if (!p.g.over) apply(i, E.update(frameMs)(p.g)); }
    frames++;
  }
  // 勝ち：先に終わらなかった側。同時や時間切れは引き分け
  const a = P[0].g.over, b = P[1].g.over;
  const winner = a === b ? -1 : (a ? 1 : 0);
  return { winner: winner < 0 ? -1 : (swap ? 1 - winner : winner), lines: [P[0].g.lines, P[1].g.lines], frames };
}

let wa = 0, wb = 0, draw = 0; const t0 = Date.now();
for (let k = 0; k < Number(games); k++) {
  const r = match(1000 + k * 31, k % 2 === 1);
  if (r.winner === 0) wa++; else if (r.winner === 1) wb++; else draw++;
  console.log(`game ${k + 1}: winner ${r.winner < 0 ? '-' : (r.winner === 0 ? nameA : nameB)}  lines ${r.lines}  frames ${r.frames}`);
}
console.log(`${nameA} ${wa} 勝 / ${nameB} ${wb} 勝 / 引き分け ${draw}  (${((Date.now() - t0) / 1000).toFixed(0)}s)`);
