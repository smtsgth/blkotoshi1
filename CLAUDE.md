# このリポジトリでの開発のしかた

「よこけし」（スマホのブラウザで遊ぶ落ちものパズル）の正本です。開発はこのリポジトリで進めます。

これまでに決めたこと・はまったところ・AI の調整の経緯は `docs/HISTORY.md` にまとめてある。作業を始める前に読むこと。

## 進め方

- 変更はこのリポジトリで行い、確認してから `main` にコミットして push する（持ち主はスマホから使うので、ブランチやプルリクエストは頼まれたときだけ）。
- `main` に push すると GitHub Pages（https://smtsgth.github.io/yokokeshi/ ）が自動で更新される。
- コミットメッセージは日本語で、何をなぜ変えたかを書く。
- 説明や返事は日本語で、スマホで読みやすく短めに。

## PureScript

- 持ち主の頼みで、全部を PureScript に移した（`src/Blk/`）。`js/` に残るのは入口だけ（`js/main.js` が `Blk.Main` の `main` を、`js/aiworker.js` が `Blk.AI` の、`js/trainworker.js` が `Blk.Train` の `workerMain` を呼ぶ）。
- ブラウザの機能（DOM・Canvas・Web Audio・Worker・localStorage）は、`*.js` の薄い橋渡し（FFI）から使う。橋渡しには判断を書かず、中身は PureScript に書く。

## ビルドと確認

- ビルドが必要：`npm install` のあと `npm run build`（`spago build` で `output/` に PureScript をコンパイルし、`build.mjs`（esbuild）で `dist/app.js`・`dist/aiworker.js`・`dist/trainworker.js` にまとめる）。`index.html` は `dist/app.js` を読む。
- GitHub Pages は `main` をそのまま公開しているので、**`dist/` もコミットする**（ビルドし忘れると古いまま公開される）。`output/`・`node_modules/`・`.spago/` はコミットしない。
- このクラウド環境では、spago がパッケージを取るのに `NODE_USE_ENV_PROXY=1 NODE_EXTRA_CA_CERTS=/root/.ccr/ca-bundle.crt` が要る（packages.registry.purescript.org を許可した環境「blkotoshi1」を使う）。
- `npm run build` は index.html の CSS と app.js の読み込みに作った時刻（`?v=…`）を付ける（ブラウザに古い版が残らないように。ワーカーも同じ印で読む）。アプリの名前（`Data/Text` の `appName`）も、index.html（タブ・対戦画面の上・メニューの題名）と manifest.webmanifest に書き込む（この2つのファイルの名前は手で直さない）。
- 開いて動かすときは `python3 -m http.server`（`file://` では動かない）。
- 変更した JavaScript は `node --check js/<ファイル>.js`、PureScript は `npx spago build` で警告なしを確かめる。
- 見た目を変えたら、スマホ幅（縦向き 360〜412px、横向き）で、盤面・名前欄・操作ボタンがはみ出したり重なったりしないかを確かめる。持ち主は Android の Claude アプリでも開くので、ページが見えている範囲より高い枠に入っている場合（`--app-h` / `--app-top`）も考える。
- AI を変えたら、ビルドのあと `node tools/aisim.mjs` でエンジンと AI を Node で動かして、詰まらないか・極端に遅くないかを確かめる。ニューラルの特徴・形（`Net.purs`）を変えたら、重みの数が変わって保存してある重みが使えなくなるので、`tools/train.mjs` で学習し直して `tools/mkinit.mjs` で `NetInit.purs` を作り直す（`Net.replace` は数が合わない重みを受け付けない）。

## 作り

| ファイル | 役割 |
|---|---|
| `index.html` | ページの骨組み（対戦画面の上に操作説明バー `#helpBar`。メニューの「操作説明を対戦画面に出す」で有／無、保存は `blk-help`。キー表示は PC（hover:hover）のときだけ） |
| `css/style.css` | 見た目 |
| `js/main.js` / `js/aiworker.js` / `js/trainworker.js` | 入口（中身は PureScript）。`aiworker` は AI を別処理で考えさせ、`trainworker` はニューラルネットの学習を別処理で行う |
| `src/Blk/Data/`（`Game.purs`・`AI.purs`・`Look.purs`・`Sound.purs`・`Ui.purs`・`Text.purs`・`Demo.purs`・`NetInit.purs`） | 表のデータと作り込みの値、画面に出す文字。`Game`：ブロックの形・回転のずらし順・ルールの数・得点と攻撃の表・一人用モード・おじゃまの調整項目。`AI`：CPU の強さのプリセット・調整画面の項目・評価の係数・学習の条件と加点・腕前の測り方・CPU の操作の速さ・ネットの形とファイルの形式。`Look`：テーマの色・ブロックの形（`SkinShape`）・背景の模様・盤面と HOLD・NEXT の寸法・演出・おじゃまを送る演出・作り置きの上限。`Sound`：音の時間・音色（`Timbre`）・効果音の楽譜（`Voice`）・BGM の曲と伴奏・やわらかさ・残響。`Ui`：並べ方・文字の大きさ・操作の手ざわり・振動・メニューの動き・設定の初期値・学習の保存枠と書き出しの形式・保存と復元・Gist・描画と処理の区切り。`Text`：画面に出す文字（ボタン・項目名・お知らせ・結果・成績・学習の画面の説明・計測表示）。`Demo`：ルール説明の実演の台本（始めの盤面・置くブロック・項目の文と吹き出し・時間と選べる速さ・枠の見た目）。`NetInit`：最初から入れておく重み（`tools/mkinit.mjs` が書き出す。手で直さない）。**値や言い回しを変えるときはここを直す**（描く・鳴らす・考えるしくみは下の各ファイル） |
| `src/Blk/Main.purs` | ゲームの進行（1手の処理・毎フレーム・攻撃・順位・決着）、リプレイの再生と起動、入力（`bindControls`：ボタン・タッチ・キーボード。くり返しの間隔、スワイプのしきい値、キーの表は `Data/Ui`）。起動は、保存した設定で `App` を作り、各画面の `bind〜` を順に呼ぶ（一時停止・HOLD のタップ・操作キーの結びつけは Main） |
| `src/Blk/Replay.purs` | リプレイ：盤面ごとの「乱数の種＋操作の順番（何回進めたあとか）」の記録と、保存（`blk-replay-<時刻>`。成績から使わなくなったものは消す）。盤面への操作は `Main` の `doOp` だけを通し、時間は `stepMs` ごとに区切って進める（再生は同じ操作を同じ回数のところで行う）。**ルール（`Engine`・`Data/Game`）を変えて前の記録が再現できなくなったら、`Data/Game` の `replayVersion` を上げる**（前の版の記録は「再生できません」になる） |
| `src/Blk/Screen.purs` | 画面に出すもの：全体の状態（`App`）、いまの様子、レイアウト（並べ方の計算は `choosePlan`）、拡大表示とその操作、画面の高さ、名前欄、描画（`paint`・`draw`）。Main と Menu が使う |
| `src/Blk/Menu.purs` | メニュー：テーマの反映、表示、ボタン（押したときの処理は `choices` の表）、AI の調整画面、学習・成績の画面、音、おじゃま・盤面の大きさ。画面ごとの `bind〜` を Main が呼ぶ。メニューの代わりに出す画面を増やしたら、`views`（出す・隠すの一覧。`showView` が使う）と `closeSub`（Esc・P で閉じる）にも足す |
| `src/Blk/Dom.purs`（＋`Dom.js`） | DOM・イベント・タイマー・localStorage と Canvas 2D、ワーカー（画面側と中の側）・画面の点灯・ファイル・クリップボード・通信・タブの間の鍵を使うための薄い橋渡し（`*.js` をほかに持つのは、音の `Sound` と、速さが要る計算の `Bits`・`Net` だけ）と、保存してあった値を型を確かめて読む関数（`mergeTyped` など。標準の `foreign` パッケージを使う） |
| `src/Blk/Engine.purs` | ルール（ブロックの色・回転、ライン消去、HOLD、おじゃま、乱数。形と決まりの数は `Data/Game`）。状態は値で、操作ごとに新しい状態と「起きたこと」を返す。攻撃・相殺・せり上がりの計算は学習（`Train`）も同じものを使う |
| `src/Blk/AI.purs` | AI の思考（ビームサーチ。盤面の評価は手で決めた式か、ニューラルネット）。ワーカー（`dist/aiworker.js`）の入口 `workerMain` もここ |
| `src/Blk/Bits.purs`（＋`Bits.js`） | ビット盤面の部品（置く・消す・高さや穴を数える・おじゃまのせり上がり）。AI・ネット・学習が使う。`Bits.js` は配列を速く読む橋渡しと、落とす・書き込む・行を消す数のループ（`fallImpl`・`placeImpl`・`clearImpl`）、同じ盤面を除く `uniqImpl` |
| `src/Blk/Net.purs`（＋`Net.js`） | ニューラルネット（入力67個（盤面の特徴17個＋次のブロックの種類25＋HOLD のブロックの種類25）→48→24→1（以前の形の重みは、足した入力は0・足した隠れのユニットは出力側を0にして読む。以前の13個・17個・67個入力の重みは、足した入力を0にして読む `upgrade`））と TD 学習。乱数の重みは出力の層を小さく作り（`outputScale`）、学習1回の刻みは `stepLimit` までに抑える（どちらも学習の始めに壊れないように）。重みは1本の配列で、`current` が今使っているもの。重みのファイルの書き出し・読み込みもここ：JSON（形式 `blk-net`＝層ごとの行列。数の並びだけの JSON も読める）と safetensors（float32 で書き、float64・float16・bfloat16 も読める。テンソルは `fc1.weight`〜`fc3.bias`）と、safetensors を base64 の文字にしたもの（ファイル、またはコピー・貼り付け）。読み込みは中身で見分ける。メニューの「ファイル」（形式は JSON／safetensors／base64 を選ぶ。保存は `blk-learnfmt`）と各保存枠の「書き出し」が使う。`tools/netfile.mjs` が同じ形式を Node で読み書きする（層の大きさや昔の形は `output/` の `Blk.Net` の値を使う。`tools/train.mjs` の出力を `.net.json` なら JSON の層ごとの形式、`.safetensors` なら safetensors で書く）。`Net.js` は配列の読み書き・数の計算の素直なループ（価値の計算 `valueImpl`・学習1回・盤面の数え上げ）と、ファイルのバイト列の変換 |
| `src/Blk/Train.purs` | 画面なしの自己対戦（1〜4人。`players`）と腕前の測定。学習ワーカー（`dist/trainworker.js`）の入口 `workerMain` もここ：画面側からの start／stop／setw／bench を受けて、60msずつ学習して知らせる（複数本を並べて学習する）。橋渡しの `Dom.js` は `tools/` の Node やワーカーからも読むので、`MessageChannel` や `document` は使うときだけ触る |
| `src/Blk/Learn.purs` | 学習の画面（メニューの「ニューラルネットCPUの学習」から開く別画面。対戦相手は P2 から席ごとに固定するか「無作為」にする。無作為の席は、割り当て候補（最大 `foePoolMax`。`Data/Ui`。保存は `blk-learnpool`）から、ゲームごとに引く。選べるのは P1 の重み・CPU（プリセットと、調整画面のカスタム）・別の重み（席の保存は `blk-learnfoes`。相手の重みは、席の右の「学習」釦が押してあれば学習して元の場所に書き戻し（初期値）、外すと固定して打つだけ（外した席を `blk-learnoff` に保存）。ワーカーには重みの並びを渡し、書き戻し先は `outTo`・`extras`）。「使う重み」と「遊びながら学習」は CPU の調整画面の `#netUse` に出す（中身と操作はこのファイル）。画面なし学習の操作（学習の方法は「1手先」「探索つき」「再利用」。探索つきは、点数の高い `searchWidth` 手を次のブロックまで読む。再利用は、打った手をためてランダムに `replayBatch` 個ずつ学び直し、目標は固定した重みの写しで出す（`Train` の `replay`）。保存は `blk-learnmethod`）、重みの保存 `blk-net`。学習結果の保存先を選べる。保存枠を足す・消すときは `addSlot`・`dropSlot` を通す（ほかの枠の番号がずれるので、選んでいる番号も合わせる）。別のタブが変えた保存枠は `mergeSlots` で取り込む。今の重みや保存枠が消えるボタンは2回押しで確かめる（`action` の `askFirst` と、`askBtn`・`askLabel`。確認待ちは `ask`）。ワーカーは選んだ数（自動なら使える処理の数−1本、上限 `maxWorkers`=4。`Data/Ui`。保存は `blk-learnpar`）を並べ、1秒ごとの知らせがそろったら重みを平均して配り直す） |
| `src/Blk/Demo.purs` | ルール説明の実演（メニューの「ルール説明」）：小さな盤面2つを本物の `Engine` で台本（`Data/Demo`）どおりに動かし、枠・吹き出し・飛ぶおじゃまを重ねて描く。**`Engine` の乱数や攻撃の表を変えたら、台本どおりに行がそろうかを見て確かめる** |
| `src/Blk/Settings.purs` | メニューの設定の読み込み・おじゃまの調整の表（`garbageRules`。値は `Data/Game`）・一人用モードの目標、画面まわりの小さな道具（数の書き方・`data-○○` の読み方・ボタンの HTML の組み立て（`button`・`attr`・`segBtn` など。メニューと学習の画面のボタンはこれで作る）・id の部品の文字や中身を変える（`putText`・`putHtml`・`setHide`）・キーで選んでいる所の移動（`focusOn`）・押しっぱなしのくり返し（`newRepeater`）など） |
| `src/Blk/AIControl.purs` | AI の設定表（`params`。名前や範囲・プリセットは `Data/AI`）・操作 |
| `src/Blk/Transfer.purs` | 設定・成績・重みの保存と復元（メニューの「設定・成績・重みの保存と復元」）：設定・成績・重みをファイルか文字（形式 `blk-data` の JSON）にして保存し、この端末や別の端末で復元する。復元は選んだ種類を入れ替えて、読み込み直す。保存の名前を足したら、`Data/Ui` の `settingKeys`・`statsKeys`・`weightKeys` のどれかに入れる（どれにも無い名前は、保存・復元・自動共有の中身に入らない）。外から読み込めるので、保存してあった文字を HTML に入れるときは `D.esc` を通す。**同じファイルの後半は Gist での送受信**。Gist での送受信（メニューの「設定・成績・重みの保存と復元」の後半）：持ち主の非公開の Gist 1つに、目印のファイル、設定・成績（`Transfer` と同じ形式）、重み1つにつき1ファイルを置く。重みは選んで送り、保存枠に受け取り、Gist から消せる（重みの欄は、メニューと学習の画面の2か所に出す。id の頭が `gist` と `netg`）。トークンは `blk-gisttoken` にだけ持ち、`deviceKeys`（`Data/Ui`）で保存や自動共有の中身から外す（**秘密の保存や、この端末だけの保存を足したらここに入れる**）。通信は `Dom.request`。Gist を新しく作るときは、二重に作らないように鍵（`Dom.withLock`）を取って探し直す。**同じファイルの後半は自動共有**。設定と成績の自動共有（重みは含めない）：Gist の `blk-sync.json` と、この端末と、前にそろえた内容（`blk-syncbase`）の3つからまとめる。起動・画面に戻ったとき・変わったとき（ゲーム中はしない）に行い、同じ端末のタブは鍵（`Dom.withLock`）で1つずつにする。端末に書くのは Gist に書けてから。そろえた内容（`blk-syncbase`）は、Gist とこの端末の両方に入っている分にする（ずれると二重に足すか、相手の分が消える）。復元や手動の受け取りで入れ替えた種類は、そろえた内容から忘れる（`Transfer.replace`。入れ替えた設定は、この端末で変えたことになる）。成績のまとめ方は `Stats.merge`（**`Stats.Data` に項目を足したら、`merge` にもまとめ方を足す**） |
| `src/Blk/Stats.purs` | 成績の記録・表示（一人用・対戦・通算・最近の結果・CPU だけのゲーム。保存は `blk-stats`。モードの表は `Data/Game`） |
| `src/Blk/Look.purs` | 見た目まわり：色の計算（`shade` など）、テーマ（`themes`）とブロックの見た目（`skins`）を表から作って描く（値は `Data/Look`。背景の色はテーマの CSS 変数から作る）、5マスの色・見た目の切り替え |
| `src/Blk/Render.purs` | 盤面・HOLD・NEXT・メニューの見本・題名の絵の描画 |
| `src/Blk/Effects.purs` | 盤面の演出と、おじゃまを送る演出（キャンバスでなく、`#fxLayer` の中の小さな `div` を動かす）。表（`tiers`・`fxOptions`・`attackShake`・`attackStyles`）と強さ・長さ・色の値は `Data/Look` |
| `src/Blk/Sound.purs`（＋`Sound.js`） | 効果音と BGM（作曲）。前半は Web Audio の薄い橋渡し（`Sound.js`）と、その上の音の部品（`tone`・`noise`・`note`・`bell`・`arp`）、後半が効果音と BGM の組み立て。音色（`instruments`）・楽譜（`sfxList`）・曲（`tracks`）・やわらかさは `Data/Sound` |
| `src/Blk/Perf.purs` | 計測表示（メニューの「計測表示」か、アドレスに `?perf` で fps・処理時間・AI の時間を出す。`?dpr=数` で画素の倍率の上限。`&nodraw`・`&notag`・`&flat`・`&bitmap` で原因を切り分ける） |
| `build.mjs` / `spago.yaml` / `package.json` | ビルドの設定（`build.mjs` は、まとめたあと index.html と manifest.webmanifest に時刻や名前も書き込む） |
| `tools/aisim.mjs` | AI を Node で動かす確かめ用（`PRESETS=neural NET=重み.json` でニューラルも） |
| `tools/arena.mjs` | CPU どうしを本物のエンジンで対戦させて勝率を見る（`node tools/arena.mjs neural hard 6`） |
| `tools/survive.mjs` | 腕前の測り方：おじゃまを降らせながら1人で積んで、生き残った平均の手数を出す（`node tools/survive.mjs 重み.json 100 5 1`。4マス・混ぜ・5マスの3通り。上限2000手）。`aisim` の「500手で何ライン」は上限に近くて差が出ないので、ネットの比べ合いにはこちらを使う |
| `tools/speed.mjs` | 自己対戦学習の速さ（手/秒）を測る |
| `tools/train.mjs` / `tools/mkinit.mjs` | ニューラルネットを Node で画面なしに学習する（`node tools/train.mjs 分 versus|solo|3|4 出力.json`）／学習した重みを `NetInit.purs` にする |
| `fonts/` / `tools/mkfont.py` | 画面で使う文字だけのフォント（太さ 500・800。M PLUS Rounded 1c の、なめらかにする指定を直したもの。CSS での名前は `Blk Rounded`。ライセンスは `fonts/OFL.txt`）と、それを作る道具（Python の fonttools と brotli が要る。元の TTF の取り方は `docs/HISTORY.md`）。画面に出す文字に新しい漢字などを足したら作り直す（作り直すまで、その文字だけ Google Fonts から出る） |
| `icons/` | アイコンの画像（タブ用の SVG と PNG、ホーム画面用の PNG）。`favicon.svg` を直したら PNG も作り直し、`index.html` と `manifest.webmanifest` の `?v=` の数を増やす |
| `manifest.webmanifest` | ホーム画面に追加したときの名前（ビルドで `appName` から入る）・アイコン・色 |

- 描画は、毎フレーム「前に描いたときから変わったところ」だけ描き直す（`Screen.purs` の `paint`、盤面の止まっている部分は `Render.purs` の `Layer` に作り置き）。色・見た目・配置など、ゲームの状態以外で絵が変わる設定を足したら、変えたあとに `draw`（全部描き直す）を呼ぶ。拡大表示の間は、後ろの盤面を描かない（閉じるときに `closeZoom` が追いつかせる）。
- 調整できる値・表のデータ・絵や音の作り込みの値は `src/Blk/Data/` に置き、画面はその表から作る。ロジックのファイルに数を直に書かない。画面に出す文字は `Data/Text` に置き、ロジックのファイルに日本語の文字列を直に書かない（表の項目の名前はその表に、`index.html` の固定の文字は HTML に置く）。キャッシュや同時に出す数の上限、ワーカーの時間の区切りも `Data/` に置く。使うファイルに残すのは、選択の「今の重み」を表す -1 のような目印の値、保存の鍵、乱数の計算式や単位の換算だけ。複数のファイルで使う決まりの値（盤面の大きさの範囲と標準・人数の上限・行数など）は `Data/Game` に置き（`Engine` からも出る）、`index.html` や `tools/` には写さない（スライダーの範囲などはプログラムから付ける）。
- 設定は `localStorage`（`blk-` で始まるキー）に保存する。項目を増やすときは、古い保存データでも動くように初期値を補う。
- リポジトリやアプリの名前が変わっても動くように、コードにはリポジトリ名も公開先の住所も書かない（ファイルはすべて相対の場所で読む。`package.json`・`spago.yaml` の名前は、モジュールと同じ `blk`）。
- 外部ライブラリは使わない（文字は M PLUS Rounded 1c。よく使う文字は `fonts/`、ほかは Google Fonts）。PureScript の標準的なパッケージ（prelude、arrays など）と、ビルド用の purescript・spago・esbuild だけ使う（ニューラルネットも自前）。
