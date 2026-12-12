# このリポジトリでの開発のしかた

「ブロック落とし」（スマホのブラウザで遊ぶ落ちものパズル）の正本です。開発はこのリポジトリで進めます。

これまでに決めたこと・はまったところ・AI の調整の経緯は `docs/HISTORY.md` にまとめてある。作業を始める前に読むこと。

## 進め方

- 変更はこのリポジトリで行い、確認してから `main` にコミットして push する（持ち主はスマホから使うので、ブランチやプルリクエストは頼まれたときだけ）。
- `main` に push すると GitHub Pages（https://smtsgth.github.io/blkotoshi1/ ）が自動で更新される。
- コミットメッセージは日本語で、何をなぜ変えたかを書く。
- 説明や返事は日本語で、スマホで読みやすく短めに。

## 確認

- ビルドは不要。`python3 -m http.server` で開いて動かす（JavaScript をモジュールで読み込むので `file://` では動かない）。
- 変更したファイルは `node --check js/<ファイル>.js` で文法を確かめる。
- 見た目を変えたら、スマホ幅（縦向き 360〜412px、横向き）で、盤面・名前欄・操作ボタンがはみ出したり重なったりしないかを確かめる。持ち主は Android の Claude アプリでも開くので、ページが見えている範囲より高い枠に入っている場合（`--app-h` / `--app-top`）も考える。
- AI を変えたら、エンジンと AI を Node で動かして、詰まらないか・極端に遅くないかを確かめる。

## 作り

| ファイル | 役割 |
|---|---|
| `index.html` | ページの骨組み |
| `css/style.css` | 見た目 |
| `js/main.js` | 全体のつなぎ役（メニュー、進行、対戦、配置、画面の高さ） |
| `js/engine.js` | ルール（ブロック、回転、ライン消去、HOLD、おじゃま、盤面の大きさ） |
| `js/ai.js` / `js/aiworker.js` | AI の思考（ビット盤面のビームサーチ）と、別処理で動かすワーカー |
| `js/stats.js` | 一人用のモード（`MODES`）と成績の記録（`blk-stats`） |
| `js/render.js` | 盤面・HOLD・NEXT の描画 |
| `js/input.js` | ボタン・タッチ・キーボード |
| `js/themes.js` / `js/skins.js` | 色のテーマ、ブロックの見た目 |
| `js/backgrounds.js` | 画面の背景の模様（`BACKGROUNDS`。色はテーマの CSS 変数から作る） |
| `js/effects.js` / `js/attackfx.js` | 盤面の演出、おじゃまを送る演出 |
| `js/sound.js` | 効果音と BGM（その場で合成） |
| `favicon.svg` ほか | アイコン（タブ用の SVG と PNG、ホーム画面用の PNG）。`favicon.svg` を直したら PNG も作り直す |
| `manifest.webmanifest` | ホーム画面に追加したときの名前・アイコン・色 |

- 調整できる値は、なるべくファイル先頭の表（`PARAMS`、`PRESETS`、`TIERS`、`SFX`、`TRACKS`、`MODES`、`BACKGROUNDS` など）にまとめ、画面はその表から作る。
- 設定は `localStorage`（`blk-` で始まるキー）に保存する。項目を増やすときは、古い保存データでも動くように初期値を補う。
- 外部ライブラリは使わない（文字は Google Fonts の M PLUS Rounded 1c）。
