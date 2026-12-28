// 腕前の測り方：おじゃまを降らせながら1人で積んで、生き残った平均の手数を出す
//   node tools/survive.mjs 重み.json [ゲーム数=100] [間隔=5] [段数=1]
//   出てくるブロックは 4マス／混ぜ／5マス の3通り。手数が多いほど強い（上限 2000 手）。
//   盤面の特徴・形を変えたときは、変えた側のビルド（output/）で測る。昔の形の重みは足した入力・ユニットを補って読めるが、
//   それ以外の形は読めない（重みの数が合わないと止まる）。変更前のビルドの結果は、変更前に測って控えておく
import * as T from '../output/Blk.Train/index.js';
import * as N from '../output/Blk.Net/index.js';
import { loadWeights } from './netfile.mjs';
const [file, games = '100', every = '5', lines = '1'] = process.argv.slice(2);
if (!file) { console.log('使い方: node tools/survive.mjs 重み.json [ゲーム数] [間隔] [段数]'); process.exit(1); }
const w = loadWeights(file);
if (!N.replace(w)()) { console.error('重みの数が合いません（', w.length, '個）'); process.exit(1); }
const t0 = Date.now(); const out = [];
// 3通りのルールで、同じ数だけ遊んで測る
for (const pieces of ['tetro', 'mix', 'pento']) {
  const cfg = { ...T.defaultConfig, pieces, maxPieces: 2000 };
  const b = T.survival(cfg)(w)(Number(games))(Number(every))(Number(lines))();
  out.push(`${pieces} ${b.avgMoves.toFixed(0)}手（最後まで ${(b.survived * 100).toFixed(0)}%）`);
}
console.log(file.split('/').pop(), '|', out.join(' | '), `(${((Date.now() - t0) / 1000).toFixed(0)}s)`);
