// ニューラルネットの学習を Node で動かす（npm run build のあと node tools/train.mjs [分] [versus|solo|3|4] [出力ファイル]）
//   画面なしの自己対戦で学習し、途中の腕前（1人で積み上げたときの平均ライン数）を表示する。
//   重みを書き出す（出力ファイルを指定したとき。.net.json なら層ごとの行列の JSON、.safetensors なら safetensors、それ以外は数の並びの JSON）。
//   15秒ごとと終わりに書くので、途中で止まっても使える
//   環境変数：INIT=重みのファイル（そこから学習を続ける。無ければ乱数）、LR=学習の細かさ、PIECES=ブロックの種類（どれも無ければ T.defaultConfig の値）、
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
const d = T.defaultConfig;
const cfg0 = { ...d, players, lr: Number(process.env.LR ?? d.lr), pieces: process.env.PIECES ?? d.pieces, search: Number(process.env.SEARCH ?? d.search), replay: Number(process.env.REPLAY ?? d.replay), ppo: Number(process.env.PPO ?? d.ppo), cols: Number(process.env.COLS ?? d.cols), rows: Number(process.env.ROWS ?? d.rows) };
const startEps = 0.25; // ためしにランダムに置く割合の始め（ゲーム数とともに下がる。下げ方は T.epsFor）
const saveMs = 15000; // 腕前を表示して重みを書き出す間隔
const benchGames = 20; // 腕前の測定で遊ぶ数
const w = init ?? N.fresh();
// 重みの移動平均（EMA=係数。例 0.001）。学習中の重みは行ったり来たりするので、平均を取ると安定する。出力と腕前の測定は平均のほうを使う
const emaA = Number(process.env.EMA ?? 0);
const avg = emaA > 0 ? Array.from(w) : null;
const out_w = () => avg ?? w;
const bench = n => T.benchmark({ ...cfg0, pieces: process.env.BENCH_PIECES ?? cfg0.pieces })(out_w())(n)();
const t0 = Date.now(); let games = 0, moves = 0, lastShow = 0;
// 途中で止まっても使えるように書き出す（出力が .net.json で終わるなら、層ごとの行列の形式。tools/netfile.mjs）
const saveOut = () => { if (!out) return; saveWeights(out, Array.from(out_w())); };
// 経過とゲーム数、腕前を1行で出す
const show = () => { const b = bench(benchGames); console.log(`${((Date.now() - t0) / 1000).toFixed(0)}s games ${games} moves ${moves} | bench avgLines ${b.avgLines.toFixed(1)} avgMoves ${b.avgMoves.toFixed(0)} survived ${(b.survived * 100).toFixed(0)}%`); };
show();
// 時間が来るまで、1ゲームずつ学習する
while (Date.now() - t0 < minutes * 60000) {
  const eps = T.epsFor({ ...cfg0, eps: startEps })(games);
  const r = T.playGame({ ...cfg0, eps })(w)(); games++; moves += r.moves;
  if (avg) for (let i = 0; i < avg.length; i++) avg[i] += emaA * (w[i] - avg[i]);
  if (Date.now() - lastShow > saveMs) { lastShow = Date.now(); show(); saveOut(); }
}
show();
saveOut();
