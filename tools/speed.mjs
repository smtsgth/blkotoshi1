// 学習の速さを測る（node tools/speed.mjs [秒]）。最初の重みで、対戦とひとりを同じ時間ずつ学習して、1秒あたりの手数を出す
import * as T from '../output/Blk.Train/index.js';
import * as N from '../output/Blk.Net/index.js';
import * as NI from '../output/Blk.NetInit/index.js';
const secs = Number(process.argv[2] ?? 8);
for (const versus of [true, false]) {
  const w = Array.from(NI.initial);
  const cfg = { ...T.defaultConfig, pieces: 'any', versus, eps: 0.05 };
  const t0 = performance.now(); let moves = 0, games = 0;
  while (performance.now() - t0 < secs * 1000) { moves += T.playGame(cfg)(w)().moves; games++; }
  console.log(versus ? '対戦 ' : 'ひとり', Math.round(moves / ((performance.now() - t0) / 1000)), '手/秒', games, 'ゲーム');
}
