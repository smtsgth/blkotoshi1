// ニューラルネットの学習を Node で動かす（npm run build のあと node tools/train.mjs [分] [versus|solo|3|4] [出力ファイル]）
//   画面なしの自己対戦で学習し、途中の腕前（1人で積み上げたときの平均ライン数）を表示する。
//   重みは JSON で書き出す（出力ファイルを指定したとき。15秒ごとと終わりに書くので、途中で止まっても使える）
import * as T from '../output/Blk.Train/index.js';
import * as N from '../output/Blk.Net/index.js';
import fs from 'node:fs';
const minutes = Number(process.argv[2] ?? 1);
const mode = process.argv[3] ?? 'versus';
const players = mode === 'solo' ? 1 : mode === 'versus' ? 2 : Number(mode); // versus＝2人、solo＝1人、数字ならその人数
const out = process.argv[4];
const init = process.env.INIT ? JSON.parse(fs.readFileSync(process.env.INIT, 'utf8')) : null;
const cfg0 = { ...T.defaultConfig, players, lr: Number(process.env.LR ?? 0.002), pieces: process.env.PIECES ?? 'tetro', cols: Number(process.env.COLS ?? 10), rows: Number(process.env.ROWS ?? 20) };
const w = init ?? N.fresh();
// 重みの移動平均（EMA=係数。例 0.001）。学習中の重みは行ったり来たりするので、平均を取ると安定する。出力と腕前の測定は平均のほうを使う
const emaA = Number(process.env.EMA ?? 0);
const avg = emaA > 0 ? Array.from(w) : null;
const out_w = () => avg ?? w;
const bench = n => T.benchmark({ ...cfg0, pieces: process.env.BENCH_PIECES ?? cfg0.pieces })(out_w())(n)();
const t0 = Date.now(); let games = 0, moves = 0, lastShow = 0;
// 途中で止まっても使えるように、書き出しは一時ファイルに書いてから置き換える（書きかけのファイルが残らない）
const saveOut = () => { if (!out) return; fs.writeFileSync(out + '.tmp', JSON.stringify(Array.from(out_w()))); fs.renameSync(out + '.tmp', out); };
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
