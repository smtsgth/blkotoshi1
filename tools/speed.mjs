// 学習の速さを測る（node tools/speed.mjs [秒]）。最初の重みで、対戦とひとりを同じ時間ずつ学習して、1秒あたりの手数を出す
import * as T from '../output/Blk.Train/index.js';
import * as N from '../output/Blk.Net/index.js';
import * as NI from '../output/Blk.Data.NetInit/index.js';
// 1つの遊び方につき測る秒数
const secs = Number(process.argv[2] ?? 8);
for (const players of [2, 1]) {
  // 毎回、同じ最初の重みから始める（学習で重みが変わっていくため）
  const w = Array.from(NI.initial);
  const cfg = { ...T.defaultConfig, pieces: 'any', players, eps: 0.05 };
  const t0 = performance.now(); let moves = 0, games = 0;
  while (performance.now() - t0 < secs * 1000) { moves += T.playGame(cfg)(w)().moves; games++; }
  console.log(players > 1 ? '対戦 ' : 'ひとり', Math.round(moves / ((performance.now() - t0) / 1000)), '手/秒', games, 'ゲーム');
}
