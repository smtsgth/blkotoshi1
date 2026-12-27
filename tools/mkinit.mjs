// 学習した重み（train.mjs が書き出したファイル。JSON・safetensors どちらも読める）から、最初から入れておく重み src/Blk/Data/NetInit.purs を作る
//   使い方：node tools/mkinit.mjs 重み.json
import fs from 'node:fs';
import { loadWeights } from './netfile.mjs';
const w = loadWeights(process.argv[2]);
// 小数4けたに丸め、10個ずつの行にする（負の数は PureScript の書き方に合わせて括弧で囲む）
const round = x => Math.round(x * 1e4) / 1e4;
const lines = [];
for (let i = 0; i < w.length; i += 10) lines.push('  ' + (i === 0 ? '[ ' : ', ') + w.slice(i, i + 10).map(x => { const r = round(x); return r < 0 ? `(${r.toFixed(4)})` : r.toFixed(4); }).join(', '));
const src = `-- | 最初から入れておくニューラルネットの重み（tools/train.mjs で学習したものを tools/mkinit.mjs で書き出す）。
-- | 空なら、乱数の重みから始める
module Blk.Data.NetInit (initial) where

import Prelude (negate)

initial :: Array Number
initial =
${lines.join('\n')}
  ]
`;
fs.writeFileSync(new URL('../src/Blk/Data/NetInit.purs', import.meta.url), src);
console.log('weights', w.length);
