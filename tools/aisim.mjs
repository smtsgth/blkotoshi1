// AI を Node で動かして、詰まらないか・遅くないかを見る（npm run build のあと node tools/aisim.mjs）
import * as E from '../output/Blk.Engine/index.js';
import * as AC from '../output/Blk.AIControl/index.js';
import * as M from '../output/Data.Maybe/index.js';
import * as N from '../output/Blk.Net/index.js';
import * as NI from '../output/Blk.NetInit/index.js';
import fs from 'node:fs';
import { loadWeights } from './netfile.mjs';
// NET=重み.json を付けると、ニューラルの重みをそれにする（無ければ src/Blk/NetInit.purs の重み）
// LEARN=1 なら、遊びながらの学習もオンにする（重みが変わっても詰まらないかを見る）
// PRESETS=neural,hard のようにカンマで区切ると、見るプリセットを選べる（既定は normal,hard,max,neural）。DEPTH=数・WIDTH=数 で先読みの手数・幅を上書きできる
// 4マス・混ぜ・5マスの3通りで、最大 500 個ブロックを置くまで（詰まったら途中で終わる）の消したライン数と時間を出す
if (process.env.LEARN) N.learnOn.value = true;
N.replace(process.env.NET ? loadWeights(process.env.NET) : NI.initial)();
const unJust = m => m instanceof M.Just ? m.value0 : null;
for (const p of (process.env.PRESETS ?? 'normal,hard,max,neural').split(',')) for (const pieces of ['tetro', 'mix', 'pento']) {
  let g = E.newGame({ cols: 10, rows: 20, holdCount: 1, garbageDelay: 0, comboRate: 1, pieces, pentoRatio: 0.3 })(12345);
  const tryS = f => () => { const r = unJust(f(g)); if (r) { g = r; return true; } return false; };
  const run = f => () => { g = f(g).game; };
  const h = { game: () => g, move: dx => tryS(E.move(dx)), rotate: tryS(E.rotate), hold: tryS(E.hold(-1)), hardDrop: run(E.hardDrop), softDrop: run(E.softDrop) };
  const cfg = AC.makeConfig(p);
  if (process.env.DEPTH) cfg.depth = Number(process.env.DEPTH);
  if (process.env.WIDTH) cfg.width = Number(process.env.WIDTH);
  const ctl = AC.newCtl(h)(() => cfg)(false)();
  const t0 = Date.now(); let n = 0;
  while (!g.over && g.pieceId < 500 && n < 400000) { AC.update(ctl)(16)(true)(); g = E.update(16)(g).game; n++; }
  console.log(p, pieces, 'pieces', g.pieceId, 'lines', g.lines, 'over', g.over, (Date.now() - t0) + 'ms', process.env.LEARN ? 'learned ' + N.updates.value : '');
}
