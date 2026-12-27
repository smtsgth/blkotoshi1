// できあがりを作る：PureScript をコンパイルした output/ と js/ をまとめて、dist/ に3つのファイルにする
//   dist/app.js      … ページ本体（index.html が読み込む）
//   dist/aiworker.js … AI を別の処理で考えるワーカー
//   dist/trainworker.js … ニューラルネットを画面なしの自己対戦で学習するワーカー
// 使い方：npm run build（spago build のあとにこれが動く）
import { build } from 'esbuild';
import fs from 'node:fs';
import { appName } from './output/Blk.Data.Text/index.js';

const common = { bundle: true, format: 'esm', target: 'es2020', minify: true, legalComments: 'none', logLevel: 'warning' };
await build({ ...common, entryPoints: ['js/main.js'], outfile: 'dist/app.js' });
await build({ ...common, entryPoints: ['js/aiworker.js'], outfile: 'dist/aiworker.js' });
await build({ ...common, entryPoints: ['js/trainworker.js'], outfile: 'dist/trainworker.js' });
// 古い絵や処理がブラウザに残らないよう、index.html の CSS と app.js の読み込みに作った時刻を付ける（ワーカーも app.js と同じ印で読む）
const stamp = Date.now().toString(36);
const htmlName = appName.replace(/&/g, '&amp;').replace(/</g, '&lt;');
const jsonName = JSON.stringify(appName);
rewrite('index.html', [
  [/(css\/style\.css)(?:\?v=\w+)?(")/, `?v=${stamp}`],
  [/(dist\/app\.js)(?:\?v=\w+)?(")/, `?v=${stamp}`],
  // アプリの名前（Data/Text の appName）：タブ、対戦画面の上、メニューの題名
  [/(<title>)[^<]*(<)/, htmlName],
  [/(<h1 class="title">)[^<]*(<)/, htmlName],
  [/(<h1 id="ovTitle">)[^<]*(<)/, htmlName],
]);
// ホーム画面に追加したときの名前
rewrite('manifest.webmanifest', [
  [/("name": )"(?:[^"\\]|\\.)*"(,)/, jsonName],
  [/("short_name": )"(?:[^"\\]|\\.)*"(,)/, jsonName],
]);
console.log('dist/app.js・dist/aiworker.js・dist/trainworker.js を作りました');

// ファイルの中の決まった場所（前後の目印にはさまれた所）を書き換える。目印が見つからなければ、古いまま公開しないように止める
function rewrite(file, rules) {
  let s = fs.readFileSync(file, 'utf8');
  for (const [re, text] of rules) {
    if (!re.test(s)) throw new Error(`${file} に ${re} が見つかりません`);
    s = s.replace(re, (_, before, after) => before + text + after);
  }
  fs.writeFileSync(file, s);
}
