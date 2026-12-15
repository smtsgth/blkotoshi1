# このリポジトリでの開発のしかた

「ブロック落とし」（スマホのブラウザで遊ぶ落ちものパズル）の正本です。開発はこのリポジトリで進めます。

これまでに決めたこと・はまったところ・AI の調整の経緯は `docs/HISTORY.md` にまとめてある。作業を始める前に読むこと。

## 進め方

- 変更はこのリポジトリで行い、確認してから `main` にコミットして push する（持ち主はスマホから使うので、ブランチやプルリクエストは頼まれたときだけ）。
- `main` に push すると GitHub Pages（https://smtsgth.github.io/blkotoshi1/ ）が自動で更新される。
- コミットメッセージは日本語で、何をなぜ変えたかを書く。
- 説明や返事は日本語で、スマホで読みやすく短めに。

## PureScript への移植（進行中）

- 持ち主の頼みで、PureScript に少しずつ移している。今はルール（`Engine.purs`）、AI の思考（`AI.purs`）、描画・演出（`Render.purs`・`Effects.purs`・`AttackFx.purs` ほか）、音（`Sound.purs`）、成績（`Stats.purs`）が PureScript。入力・メニューはまだ `js/` の JavaScript で、`js/engine.js`・`js/ai.js`・`js/render.js`・`js/effects.js`・`js/attackfx.js`・`js/themes.js`・`js/skins.js`・`js/sound.js`・`js/stats.js` は PureScript を呼ぶ窓口。次は入力・メニューの順に移す予定。
- 移し終えるまでは、どちらからでも動くよう、窓口（`src/Blk/EngineJs.purs` と `js/engine.js`）で形を合わせている。

## ビルドと確認

- ビルドが必要：`npm install` のあと `npm run build`（`spago build` で `output/` に PureScript をコンパイルし、`build.mjs`（esbuild）で `dist/app.js` と `dist/aiworker.js` にまとめる）。`index.html` は `dist/app.js` を読む。
- GitHub Pages は `main` をそのまま公開しているので、**`dist/` もコミットする**（ビルドし忘れると古いまま公開される）。`output/`・`node_modules/`・`.spago/` はコミットしない。
- このクラウド環境では、spago がパッケージを取るのに `NODE_USE_ENV_PROXY=1 NODE_EXTRA_CA_CERTS=/root/.ccr/ca-bundle.crt` が要る（packages.registry.purescript.org を許可した環境「blkotoshi1」を使う）。
- 開いて動かすときは `python3 -m http.server`（`file://` では動かない）。
- 変更した JavaScript は `node --check js/<ファイル>.js`、PureScript は `npx spago build` で警告なしを確かめる。
- 見た目を変えたら、スマホ幅（縦向き 360〜412px、横向き）で、盤面・名前欄・操作ボタンがはみ出したり重なったりしないかを確かめる。持ち主は Android の Claude アプリでも開くので、ページが見えている範囲より高い枠に入っている場合（`--app-h` / `--app-top`）も考える。
- AI を変えたら、エンジンと AI を Node で動かして、詰まらないか・極端に遅くないかを確かめる。

## 作り

| ファイル | 役割 |
|---|---|
| `index.html` | ページの骨組み |
| `css/style.css` | 見た目 |
| `js/main.js` | 全体のつなぎ役（メニュー、進行、対戦、配置、画面の高さ） |
| `src/Blk/Shapes.purs` | ブロックの形・色・回転（PureScript） |
| `src/Blk/Engine.purs` | ルール（ブロック、回転、ライン消去、HOLD、おじゃま、乱数）。状態は値で、操作ごとに新しい状態と「起きたこと」を返す |
| `src/Blk/AI.purs`（＋`AI.js`） | AI の思考（ビット盤面のビームサーチ）。`AI.js` は配列を速く読むための1行の橋渡し |
| `src/Blk/EngineJs.purs` | JavaScript 側から使うための窓口（Maybe を null に、Event を記録に） |
| `js/engine.js` | ルールの窓口（PureScript の状態を、今までの `Game` の形で見せる） |
| `js/ai.js` / `js/aiworker.js` | AI の設定表・プリセット・操作（考える中身は PureScript）と、別処理で動かすワーカー |
| `build.mjs` / `spago.yaml` / `package.json` | ビルドの設定 |
| `src/Blk/Stats.purs`（＋`Stats.js`） | 一人用のモード（`modes`）と成績の記録・表示。記録は値で、記録するたびに新しい値を返す。`Stats.js` は日時の表示だけ |
| `js/stats.js` | 成績の窓口と端末への保存（`blk-stats`。保存の形は前と同じ） |
| `src/Blk/Canvas.purs`（＋`Canvas.js`） | Canvas 2D を PureScript から使うための薄い橋渡し |
| `src/Blk/Color.purs` / `Themes.purs` / `Skins.purs` / `Look.purs` | 色の計算、色のテーマ（`themes`）、ブロックの見た目（`skins`）、5マスの色・見た目の切り替え |
| `src/Blk/Render.purs` | 盤面・HOLD・NEXT・メニューの見本の描画（`js/render.js` が窓口） |
| `src/Blk/Effects.purs` / `AttackFx.purs` | 盤面の演出（`tiers` の表）、おじゃまを送る演出（`styles` の表） |
| `js/input.js` | ボタン・タッチ・キーボード |
| `js/render.js` / `js/themes.js` / `js/skins.js` | 描画・テーマ・見た目の窓口（中身は PureScript） |
| `js/backgrounds.js` | 画面の背景の模様（`BACKGROUNDS`。色はテーマの CSS 変数から作る） |
| `js/effects.js` / `js/attackfx.js` | 演出の設定表（`FX_OPTIONS`・`ATTACK_SHAKE`）と、演出の窓口（中身は PureScript） |
| `src/Blk/Sound.purs` / `Audio.purs`（＋`Audio.js`） | 効果音（`sfxList`）と BGM（`tracks`・作曲）、やわらかさ。Web Audio は `Audio.js` の薄い橋渡しから使う |
| `js/sound.js` | 音の窓口（`Sound`・`SFX`・`TRACKS` を今までの形で見せる） |
| `favicon.svg` ほか | アイコン（タブ用の SVG と PNG、ホーム画面用の PNG）。`favicon.svg` を直したら PNG も作り直す |
| `manifest.webmanifest` | ホーム画面に追加したときの名前・アイコン・色 |

- 調整できる値は、なるべくファイル先頭の表（`PARAMS`、`PRESETS`、`tiers`、`sfxList`、`tracks`、`modes`、`BACKGROUNDS` など）にまとめ、画面はその表から作る。
- 設定は `localStorage`（`blk-` で始まるキー）に保存する。項目を増やすときは、古い保存データでも動くように初期値を補う。
- 外部ライブラリは使わない（文字は Google Fonts の M PLUS Rounded 1c）。PureScript の標準的なパッケージ（prelude、arrays など）と、ビルド用の purescript・spago・esbuild だけ使う。
