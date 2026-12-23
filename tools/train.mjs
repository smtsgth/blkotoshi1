// ニューラルネットの学習を Node で動かす（npm run build のあと node tools/train.mjs [分] [versus|solo|3|4] [出力ファイル]）
//   画面なしの自己対戦で学習し、途中の腕前（1人で積み上げたときの平均ライン数）を表示する。
//   重みを書き出す（出力ファイルを指定したとき。.net.json なら層ごとの行列の JSON、.safetensors なら safetensors、それ以外は数の並びの JSON）。
//   15秒ごとと終わりに書くので、途中で止まっても使える
//   環境変数：INIT=重みのファイル（そこから学習を続ける。無ければ乱数）、LR=学習の細かさ（既定 0.002）、PIECES=ブロックの種類（既定 tetro）、
//   COLS・ROWS=盤面の大きさ、EMA=重みの移動平均の係数、BENCH_PIECES=腕前の測定で使うブロックの種類
import * as T from '../output/Blk.Train/index.js';
import * as N from '../output/Blk.Net/index.js';
import fs from 'node:fs';
import { loadWeights, saveWeights } from './netfile.mjs';
const minutes = Number(process.argv[2] ?? 1);
const mode = process.argv[3] ?? 'versus';
const players = mode === 'solo' ? 1 : mode === 'versus' ? 2 : Number(mode); // versus＝2人、solo＝1人、数字ならその人数
const out = process.argv[4];
const init = process.env.INIT ? loadWeights(process.env.INIT) : null;
const cfg0 = { ...T.defaultConfig, players, lr: Number(process.env.LR ?? 0.002), pieces: process.env.PIECES ?? 'tetro', cols: Number(process.env.COLS ?? 10), rows: Number(process.env.ROWS ?? 20) };
const w = init ?? N.fresh();
// 重みの移動平均（EMA=係数。例 0.001）。学習中の重みは行ったり来たりするので、平均を取ると安定する。出力と腕前の測定は平均のほうを使う
const emaA = Number(process.env.EMA ?? 0);
const avg = emaA > 0 ? Array.from(w) : null;
const out_w = () => avg ?? w;
const bench = n => T.benchmark({ ...cfg0, pieces: process.env.BENCH_PIECES ?? cfg0.pieces })(out_w())(n)();
const t0 = Date.now(); let games = 0, moves = 0, lastShow = 0;
// 途中で止まっても使えるように書き出す（出力が .net.json で終わるなら、層ごとの行列の形式。tools/netfile.mjs）
const saveOut = () => { if (!out) return; saveWeights(out, Array.from(out_w())); };
const show = () => { const b = bench(20); console.log(`${((Date.now() - t0) / 1000).toFixed(0)}s games ${games} moves ${moves} | bench avgLines ${b.avgLines.toFixed(1)} avgMoves ${b.avgMoves.toFixed(0)} survived ${(b.survived * 100).toFixed(0)}%`); };
show();
while (Date.now() - t0 < minutes * 60000) {
  const eps = Math.max(0.02, 0.25 * Math.pow(0.9985, games));
  const r = T.playGame({ ...cfg0, eps })(w)(); games++; moves += r.moves;
  if (avg) for (let i = 0; i < avg.length; i++) avg[i] += emaA * (w[i] - avg[i]);
  if (Date.now() - lastShow > 15000) { lastShow = Date.now(); show(); saveOut(); }
}
show();
saveOut();
