# このリポジトリでの開発のしかた

「ブロック落とし」（スマホのブラウザで遊ぶ落ちものパズル）の正本です。開発はこのリポジトリで進めます。

これまでに決めたこと・はまったところ・AI の調整の経緯は `docs/HISTORY.md` にまとめてある。作業を始める前に読むこと。

## 進め方

- 変更はこのリポジトリで行い、確認してから `main` にコミットして push する（持ち主はスマホから使うので、ブランチやプルリクエストは頼まれたときだけ）。
- `main` に push すると GitHub Pages（https://smtsgth.github.io/blkotoshi1/ ）が自動で更新される。
- コミットメッセージは日本語で、何をなぜ変えたかを書く。
- 説明や返事は日本語で、スマホで読みやすく短めに。

## PureScript

- 持ち主の頼みで、全部を PureScript に移した（`src/Blk/`）。`js/` に残るのは入口の2行だけ（`js/main.js` が `Blk.Main` の、`js/aiworker.js` が `Blk.Worker` の `main` を呼ぶ）。
- ブラウザの機能（DOM・Canvas・Web Audio・Worker・localStorage）は、`*.js` の薄い橋渡し（FFI）から使う。橋渡しには判断を書かず、中身は PureScript に書く。

## ビルドと確認

- ビルドが必要：`npm install` のあと `npm run build`（`spago build` で `output/` に PureScript をコンパイルし、`build.mjs`（esbuild）で `dist/app.js` と `dist/aiworker.js` にまとめる）。`index.html` は `dist/app.js` を読む。
- GitHub Pages は `main` をそのまま公開しているので、**`dist/` もコミットする**（ビルドし忘れると古いまま公開される）。`output/`・`node_modules/`・`.spago/` はコミットしない。
- このクラウド環境では、spago がパッケージを取るのに `NODE_USE_ENV_PROXY=1 NODE_EXTRA_CA_CERTS=/root/.ccr/ca-bundle.crt` が要る（packages.registry.purescript.org を許可した環境「blkotoshi1」を使う）。
- 開いて動かすときは `python3 -m http.server`（`file://` では動かない）。
- 変更した JavaScript は `node --check js/<ファイル>.js`、PureScript は `npx spago build` で警告なしを確かめる。
- 見た目を変えたら、スマホ幅（縦向き 360〜412px、横向き）で、盤面・名前欄・操作ボタンがはみ出したり重なったりしないかを確かめる。持ち主は Android の Claude アプリでも開くので、ページが見えている範囲より高い枠に入っている場合（`--app-h` / `--app-top`）も考える。
- AI を変えたら、ビルドのあと `node tools/aisim.mjs` でエンジンと AI を Node で動かして、詰まらないか・極端に遅くないかを確かめる。

## 作り

| ファイル | 役割 |
|---|---|
| `index.html` | ページの骨組み |
| `css/style.css` | 見た目 |
| `js/main.js` / `js/aiworker.js` | 入口（中身は PureScript）。ワーカーは AI を別処理で考えさせる |
| `src/Blk/Main.purs` | 全体のつなぎ役（メニュー、進行、対戦、配置、画面の高さ、設定の読み書き）。おじゃまの調整は `garbageRules` の表から作る |
| `src/Blk/Dom.purs`（＋`Dom.js`） | DOM・イベント・タイマー・localStorage を使うための薄い橋渡しと、保存してあった値を型を確かめて読む関数（`mergeTyped` など。標準の `foreign` パッケージを使う） |
| `src/Blk/Input.purs` | ボタン・タッチ・キーボード（くり返しの間隔、スワイプのしきい値、キーの表） |
| `src/Blk/Shapes.purs` | ブロックの形・色・回転 |
| `src/Blk/Engine.purs` | ルール（ブロック、回転、ライン消去、HOLD、おじゃま、乱数）。状態は値で、操作ごとに新しい状態と「起きたこと」を返す |
| `src/Blk/AI.purs`（＋`AI.js`） | AI の思考（ビット盤面のビームサーチ）。`AI.js` は配列を速く読むための1行の橋渡し |
| `src/Blk/Worker.purs`（＋`Worker.js`） | ワーカーの中で AI に問い合わせを受けて答える |
| `src/Blk/AIControl.purs`（＋`AIControl.js`） | AI の設定表（`params`）・プリセット（`presets`）・操作。`AIControl.js` はワーカーの橋渡し |
| `src/Blk/Stats.purs`（＋`Stats.js`） | 一人用のモード（`modes`）と成績の記録・表示（保存は `blk-stats`）。`Stats.js` は日時の表示だけ |
| `src/Blk/Canvas.purs`（＋`Canvas.js`） | Canvas 2D を使うための薄い橋渡し |
| `src/Blk/Color.purs` / `Themes.purs` / `Skins.purs` / `Look.purs` | 色の計算、色のテーマ（`themes`）、ブロックの見た目（`skins`）、5マスの色・見た目の切り替え |
| `src/Blk/Backgrounds.purs` | 画面の背景の模様（`backgrounds`。色はテーマの CSS 変数から作る） |
| `src/Blk/Render.purs` | 盤面・HOLD・NEXT・メニューの見本の描画 |
| `src/Blk/Effects.purs` / `AttackFx.purs` | 盤面の演出（`tiers`・設定の `fxOptions`・`attackShake`）、おじゃまを送る演出（`styles`。キャンバスでなく、`#fxLayer` の中の小さな `div` を動かす） |
| `src/Blk/Sound.purs` / `Audio.purs`（＋`Audio.js`） | 効果音（`sfxList`）と BGM（`tracks`・作曲）、やわらかさ。Web Audio は `Audio.js` の薄い橋渡しから使う |
| `src/Blk/Perf.purs` | 計測表示（メニューの「計測表示」か、アドレスに `?perf` で fps・処理時間・AI の時間を出す。`?dpr=数` で画素の倍率の上限。`&nodraw`・`&notag`・`&flat`・`&bitmap`・`&half` で原因を切り分ける） |
| `build.mjs` / `spago.yaml` / `package.json` | ビルドの設定 |
| `tools/aisim.mjs` | AI を Node で動かす確かめ用 |
| `favicon.svg` ほか | アイコン（タブ用の SVG と PNG、ホーム画面用の PNG）。`favicon.svg` を直したら PNG も作り直す |
| `manifest.webmanifest` | ホーム画面に追加したときの名前・アイコン・色 |

- 描画は、毎フレーム「前に描いたときから変わったところ」だけ描き直す（`Main.purs` の `paint`、盤面の止まっている部分は `Render.purs` の `Layer` に作り置き）。色・見た目・配置など、ゲームの状態以外で絵が変わる設定を足したら、変えたあとに `draw`（全部描き直す）を呼ぶ。
- 調整できる値は、なるべくファイル先頭の表（`params`、`presets`、`garbageRules`、`tiers`、`sfxList`、`tracks`、`modes`、`backgrounds` など）にまとめ、画面はその表から作る。
- 設定は `localStorage`（`blk-` で始まるキー）に保存する。項目を増やすときは、古い保存データでも動くように初期値を補う。
- 外部ライブラリは使わない（文字は Google Fonts の M PLUS Rounded 1c）。PureScript の標準的なパッケージ（prelude、arrays など）と、ビルド用の purescript・spago・esbuild だけ使う。
