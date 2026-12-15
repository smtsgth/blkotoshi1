// できあがりを作る：PureScript をコンパイルした output/ と js/ をまとめて、dist/ に2つのファイルにする
//   dist/app.js      … ページ本体（index.html が読み込む）
//   dist/aiworker.js … AI を別の処理で考えるワーカー
// 使い方：npm run build（spago build のあとにこれが動く）
import { build } from 'esbuild';

const common = { bundle: true, format: 'esm', target: 'es2020', minify: true, legalComments: 'none', logLevel: 'warning' };
await build({ ...common, entryPoints: ['js/main.js'], outfile: 'dist/app.js' });
await build({ ...common, entryPoints: ['js/aiworker.js'], outfile: 'dist/aiworker.js' });
console.log('dist/app.js と dist/aiworker.js を作りました');
