// できあがりを作る：PureScript をコンパイルした output/ と js/ をまとめて、dist/ に2つのファイルにする
//   dist/app.js      … ページ本体（index.html が読み込む）
//   dist/aiworker.js … AI を別の処理で考えるワーカー
//   dist/trainworker.js … ニューラルネットを画面なしの自己対戦で学習するワーカー
// 使い方：npm run build（spago build のあとにこれが動く）
import { build } from 'esbuild';

const common = { bundle: true, format: 'esm', target: 'es2020', minify: true, legalComments: 'none', logLevel: 'warning' };
await build({ ...common, entryPoints: ['js/main.js'], outfile: 'dist/app.js' });
await build({ ...common, entryPoints: ['js/aiworker.js'], outfile: 'dist/aiworker.js' });
await build({ ...common, entryPoints: ['js/trainworker.js'], outfile: 'dist/trainworker.js' });
console.log('dist/app.js・dist/aiworker.js・dist/trainworker.js を作りました');
