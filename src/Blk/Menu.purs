-- | メニュー：テーマの反映、メニューの表示、AI の調整画面、音、おじゃまの設定（表示と値の保存。ボタンの結びつけは Blk.Main の起動で行う）
module Blk.Menu where

import Prelude

import Blk.AIControl (AIParams, ParamKind(..))
import Blk.AIControl as AC
import Blk.AttackFx as AF
import Blk.Look as BG
import Blk.Dom as D
import Blk.Effects as F
import Blk.Engine as E
import Blk.Settings (GarbageRule, attrBool, el, fixed2, garbageRules, jsNum, modeOf, ruleNow, targetOf, upTo)
import Blk.Perf as Perf
import Blk.Render as R
import Blk.Look as Sk
import Blk.Audio (instruments)
import Blk.Sound as Snd
import Blk.Stats as S
import Blk.Look as T
import Data.Array as A
import Data.Foldable (all, for_)
import Data.Int (floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Nullable (toMaybe)
import Data.Number as N
import Data.String as Str
import Data.Traversable (for)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Ref as Ref
import Foreign.Object as O
import Blk.Screen (App, aiCfg, aiLabel, clearPlayers, draw, holdCount, inGame, isHumanSlot, layout, maybe', setSize, traverse_)

-- ===== テーマ =====

-- | 色のテーマを反映する：テーマの色を CSS の変数（--bg・--panel・--acc など）に入れ、ブラウザの上部の色も変えて、
-- | メニューと盤面を描き直す。選んだテーマは保存する（localStorage の theme）
applyTheme :: App -> String -> Effect Unit
applyTheme app id = do
  let t = fromMaybe (unsafeHead T.themes) (A.find (\x -> x.id == id) T.themes)
  Ref.write t app.theme
  Ref.modify_ (_ { theme = t.id }) app.set
  D.storeSet "theme" t.id
  for_ [ "bg" /\ t.bg, "panel" /\ t.panel, "board" /\ t.board, "ink" /\ t.ink, "dim" /\ t.dim, "acc" /\ t.acc, "btn" /\ t.btn ] \(k /\ v) ->
    D.rootVar ("--" <> k) v
  D.setThemeColor t.bg
  renderMenu app
  draw app

-- | 配列の先頭（空でないと分かっている配列用。空なら止まらない：テーマ・プリセットの表は空にならない前提）
unsafeHead :: forall a. Array a -> a
unsafeHead xs = case A.head xs of
  Just x -> x
  Nothing -> unsafeHead xs

-- ===== メニュー =====

-- | 表（配列）の各項目をボタンなどの HTML にして、つなげる
seg :: forall a. Array a -> (a -> String) -> String
seg xs f = A.foldMap f xs

-- | メニューの中身を、今の設定・状態から作り直す。人数・モード・ブロックの種類・見た目・演出・音・プレイヤー欄など、
-- | 選んでいる項目に aria-pressed="true" を付ける（ボタンの結びつけは Main.main 側で、この HTML の data-○○ 属性を読む）。
-- | 盤面の大きさを変えてゲーム中のときは「次のゲームから」の注意書き（sizeNote）を出し、操作ボタンの表示も切り替える
renderMenu :: App -> Effect Unit
renderMenu app = do
  s <- Ref.read app.set
  o <- Ref.read app.fxo
  th <- Ref.read app.theme
  ps <- Ref.read app.players
  game <- inGame app
  sz <- Ref.read app.size
  el "countSeg" >>= flip D.setHtml (seg [ 1, 2, 3, 4 ] \n ->
    "<button type=\"button\" data-count=\"" <> show n <> "\" aria-pressed=\"" <> attrBool (n == s.count) <> "\">" <> show n <> "人</button>")

  -- 1人のときのモードと目標（modes の表から作る）
  el "modeField" >>= flip D.setHidden (s.count /= 1)
  el "modeSeg" >>= flip D.setHtml (seg S.modes \m ->
    "<button type=\"button\" data-mode=\"" <> m.id <> "\" aria-pressed=\"" <> attrBool (m.id == s.mode) <> "\">" <> m.menu <> "</button>")
  let mm = modeOf s.mode
  el "targetSeg" >>= flip D.setHidden (A.null mm.targets)
  el "targetSeg" >>= flip D.setHtml (seg mm.targets \t ->
    "<button type=\"button\" data-target=\"" <> show t <> "\" aria-pressed=\"" <> attrBool (t == targetOf s s.mode) <> "\">" <> show t <> mm.unit <> "</button>")
  el "modeHint" >>= flip D.setText mm.hint

  el "colsIn" >>= flip D.setValue (show s.cols)
  el "rowsIn" >>= flip D.setValue (show s.rows)
  el "colsOut" >>= flip D.setText (show s.cols)
  el "rowsOut" >>= flip D.setText (show s.rows)
  el "sizeNote" >>= flip D.setHidden (not game || (s.cols == sz.cols && s.rows == sz.rows))

  el "pieceSeg" >>= flip D.setHtml (seg E.pieceSets \k ->
    "<button type=\"button\" data-pieces=\"" <> k.id <> "\" aria-pressed=\"" <> attrBool (k.id == s.pieces) <> "\">" <> k.name <> "</button>")
  el "ratioBox" >>= flip D.setHidden (s.pieces /= "mix")
  el "ratioIn" >>= flip D.setValue (show s.pentoRatio)
  el "ratioOut" >>= flip D.setText (show s.pentoRatio <> "%")
  el "pcolSeg" >>= flip D.setHtml (seg [ true /\ "専用の色", false /\ "4マスと同じ色" ] \(v /\ name) ->
    "<button type=\"button\" data-pcol=\"" <> attrBool v <> "\" aria-pressed=\"" <> attrBool (v == s.pentoColor) <> "\">" <> name <> "</button>")
  el "pcolField" >>= flip D.setHidden (s.pieces == "tetro")

  el "nextSeg" >>= flip D.setHtml (seg (upTo 0 6) \n ->
    "<button type=\"button\" data-next=\"" <> show n <> "\" aria-pressed=\"" <> attrBool (n == s.next) <> "\">" <> show n <> "</button>")
  el "holdSeg" >>= flip D.setHtml (seg (upTo 0 5) \n ->
    "<button type=\"button\" data-hold=\"" <> show n <> "\" aria-pressed=\"" <> attrBool (n == s.hold) <> "\">" <> (if n > 0 then show n else "なし") <> "</button>")
  hc <- holdCount app
  pads <- el "pads"
  D.toggleClass pads "withHold" (hc > 0)

  rows <- for (upTo 0 (s.count - 1)) \i -> do
    lb <- aiLabel app i
    let
      human = isHumanSlot s i
      kind =
        if i == 0 then "<div class=\"seg mini\"><button type=\"button\" data-p1=\"human\" aria-pressed=\"" <> attrBool human <> "\">人</button><button type=\"button\" data-p1=\"ai\" aria-pressed=\"" <> attrBool (not human) <> "\">AI</button></div>"
        else "<span class=\"fixed\">AI</span>"
      right =
        if human then "<span class=\"you\">あなたが操作</span>"
        else "<button type=\"button\" class=\"tune\" data-tune=\"" <> show i <> "\"><span>" <> lb <> "</span><small>調整 ›</small></button>"
    pure ("<div class=\"prow\"><b class=\"pn\">P" <> show (i + 1) <> "</b>" <> kind <> right <> "</div>")
  el "playerList" >>= flip D.setHtml (Str.joinWith "" rows)

  el "themeSeg" >>= flip D.setHtml (seg T.themes \t ->
    "\n    <button type=\"button\" class=\"swatch\" data-theme-id=\"" <> t.id <> "\" aria-pressed=\"" <> attrBool (t.id == s.theme) <> "\" style=\"--sw-bg:" <> t.bg <> ";--sw-acc:" <> t.acc <> "\">\n"
      <> "      <span class=\"dots\">" <> seg [ "I", "O", "T", "Z" ] (\k -> "<i style=\"background:" <> fromMaybe "" (O.lookup k t.blocks) <> "\"></i>") <> "</span>\n"
      <> "      <span>" <> t.name <> "</span>\n    </button>")

  el "bgSeg" >>= flip D.setHtml (seg BG.backgrounds \k ->
    "\n    <button type=\"button\" class=\"swatch bgsw\" data-bg=\"" <> k.id <> "\" aria-pressed=\"" <> attrBool (k.id == s.bg) <> "\" style=\"--sw-acc:" <> th.acc <> "\">\n"
      <> "      <span class=\"bgprev\" data-bgprev=\"" <> k.id <> "\"></span><span>" <> k.name <> "</span>\n    </button>")
  D.queryAll "[data-bgprev]" >>= traverse_ \e -> do
    id <- fromMaybe "" <<< toMaybe <$> D.getData e "bgprev"
    void (BG.applyBackground id e 0.5)

  el "skinSeg" >>= flip D.setHtml (seg Sk.skins \k ->
    "\n    <button type=\"button\" class=\"skin\" data-skin=\"" <> k.id <> "\" aria-pressed=\"" <> attrBool (k.id == s.skin) <> "\">\n"
      <> "      <canvas data-sample=\"" <> k.id <> "\"></canvas><span>" <> k.name <> "</span>\n    </button>")
  D.queryAll "[data-sample]" >>= traverse_ \cv -> do
    id <- fromMaybe "" <<< toMaybe <$> D.getData cv "sample"
    R.drawSample (D.toCanvas cv) (Sk.skinById id) th

  -- 5マスの見た目（5マスが出るルールのときだけ表示）
  el "skin5Seg" >>= flip D.setHtml (seg Sk.skins \k ->
    "\n    <button type=\"button\" class=\"skin\" data-skin5=\"" <> k.id <> "\" aria-pressed=\"" <> attrBool (k.id == s.skin5) <> "\">\n"
      <> "      <canvas data-sample5=\"" <> k.id <> "\"></canvas><span>" <> k.name <> "</span>\n    </button>")
  D.queryAll "[data-sample5]" >>= traverse_ \cv -> do
    id <- fromMaybe "" <<< toMaybe <$> D.getData cv "sample5"
    R.drawSample5 (D.toCanvas cv) (Sk.skinById id) th
  el "skin5Field" >>= flip D.setHidden (s.pieces == "tetro")

  el "atkShakeSeg" >>= flip D.setHtml (seg F.attackShake \k ->
    "<button type=\"button\" data-atk-shake=\"" <> jsNum k.v <> "\" aria-pressed=\"" <> attrBool (k.v == o.atkShake) <> "\">" <> k.name <> "</button>")

  pf <- Perf.shown
  el "helpSeg" >>= flip D.setHtml ("<button type=\"button\" data-help=\"1\" aria-pressed=\"" <> attrBool s.help <> "\">有</button><button type=\"button\" data-help=\"0\" aria-pressed=\"" <> attrBool (not s.help) <> "\">無</button>")
  el "miniFpsSeg" >>= flip D.setHtml (A.foldMap (\f -> "<button type=\"button\" data-minifps=\"" <> show f <> "\" aria-pressed=\"" <> attrBool (f == s.miniFps) <> "\">" <> show f <> "fps</button>") [ 30, 60 ])
  el "perfSeg" >>= flip D.setHtml ("<div class=\"seg\"><button type=\"button\" data-perf=\"1\" aria-pressed=\"" <> attrBool pf <> "\">有</button><button type=\"button\" data-perf=\"0\" aria-pressed=\"" <> attrBool (not pf) <> "\">無</button></div>")

  el "atkSeg" >>= flip D.setHtml (seg AF.styles \k ->
    "<button type=\"button\" class=\"chip\" data-atk=\"" <> k.id <> "\" aria-pressed=\"" <> attrBool (k.id == s.attackFx) <> "\">" <> k.name <> "</button>")

  el "fxSeg" >>= flip D.setHtml (seg F.fxOptions (\x ->
    "<button type=\"button\" class=\"chip\" data-fx=\"" <> x.key <> "\" aria-pressed=\"" <> attrBool (F.getOpt x.key o) <> "\">" <> x.label <> "</button>")
    <> "<button type=\"button\" class=\"chip all\" data-fx=\"*\">" <> (if all (\x -> F.getOpt x.key o) F.fxOptions then "すべてオフ" else "すべてオン") <> "</button>")

  renderRecord app
  D.toggleClass pads "off" (if game then not (maybe' false _.human (A.head ps)) else s.p1 /= "human")

-- | メニューの記録の1行と「成績」の中身（ルールや人数を変えたら作り直す）
renderRecord :: App -> Effect Unit
renderRecord app = do
  s <- Ref.read app.set
  d <- Ref.read app.stats
  el "record" >>= flip D.setText (if s.p1 /= "human" then "" else S.summary d { count: s.count, mode: s.mode, target: targetOf s s.mode, rule: ruleNow s })
  box <- el "statsBox"
  open <- D.isOpen box
  when open (el "statsBody" >>= flip D.setHtml (S.html d (ruleNow s)))

showOverlay :: App -> String -> String -> String -> Effect Unit
showOverlay app kind title text = do
  el "ovTitle" >>= flip D.setText title
  el "ovText" >>= flip D.setText text
  el "ovText" >>= flip D.setHidden (text == "")
  el "ranking" >>= flip D.setHidden true
  el "resultStats" >>= flip D.setHidden true
  el "resumeBtn" >>= flip D.setHidden (kind /= "pause")
  el "startBtn" >>= flip D.setText (if kind == "menu" then "スタート" else if kind == "pause" then "最初から" else "もう一度")
  el "aiView" >>= flip D.setHidden true
  el "learnView" >>= flip D.setHidden true
  el "menuView" >>= flip D.setHidden false
  renderMenu app
  ov <- el "overlay"
  D.toggleClass ov "on" true
  el "menuView" >>= flip D.setScrollTop 0.0 -- 前にスクロールした位置のままだと、結果や題名が見えないため
  Snd.setDuck app.sound 0.5

hideOverlay :: App -> Effect Unit
hideOverlay app = do
  ov <- el "overlay"
  D.toggleClass ov "on" false
  Snd.setDuck app.sound 1.0

-- ===== AI の調整画面（params の表から作る） =====

-- | AI 調整のスライダーの値の文字（刻みが1未満なら小数2けた。単位があれば付ける）
fmtParam :: Number -> String -> Number -> String
fmtParam step unit v =
  let
    n = if step < 1.0 then fixed2 v else jsNum v
  in
    if unit == "" then n else n <> " " <> unit

-- | AI 調整画面のプリセットのボタン。今の設定が、どれかのプリセットと同じならそれを選んだ状態に、違えば「カスタム」にする
renderPresets :: App -> Effect Unit
renderPresets app = do
  e <- Ref.read app.editing
  c <- aiCfg app e
  let cur = AC.presetOf c
  el "presetSeg" >>= flip D.setHtml (seg AC.presets (\p ->
    "<button type=\"button\" data-preset=\"" <> p.id <> "\" aria-pressed=\"" <> attrBool (Just p.id == cur) <> "\">" <> p.name <> "</button>")
    <> "<button type=\"button\" disabled aria-pressed=\"" <> attrBool (isNothing cur) <> "\">カスタム</button>")

-- | AI 調整画面を、AIControl.params の表から作る（表に1行足すだけでスライダーやスイッチが増える）。
-- | 見出し（group）が変わるところに小見出しを入れる
renderAI :: App -> Effect Unit
renderAI app = do
  e <- Ref.read app.editing
  c <- aiCfg app e
  el "aiTitle" >>= flip D.setText ("P" <> show (e + 1) <> " のAI")
  renderPresets app
  let
    step acc p =
      let
        head = if p.group /= "" && p.group /= acc.group then "<h3>" <> p.group <> "</h3>" else ""
        body = case p.kind of
          Toggle t ->
            "\n        <label class=\"param toggle\">\n          <span><b>" <> p.label <> "</b><small>" <> p.hint <> "</small></span>\n"
              <> "          <input type=\"checkbox\" data-key=\"" <> p.key <> "\" " <> (if t.get c then "checked" else "") <> ">\n        </label>"
          Slider sl ->
            "\n      <div class=\"param\">\n        <label for=\"pr-" <> p.key <> "\"><b>" <> p.label <> "</b><output id=\"out-" <> p.key <> "\">" <> fmtParam sl.step sl.unit (sl.get c) <> "</output></label>\n"
              <> "        <input type=\"range\" id=\"pr-" <> p.key <> "\" data-key=\"" <> p.key <> "\" min=\"" <> jsNum sl.min <> "\" max=\"" <> jsNum sl.max <> "\" step=\"" <> jsNum sl.step <> "\" value=\"" <> jsNum (sl.get c) <> "\">\n"
              <> "        <small>" <> p.hint <> "</small>\n      </div>"
      in
        { group: if p.group /= "" then p.group else acc.group, html: acc.html <> head <> body }
  el "paramList" >>= flip D.setHtml (A.foldl step { group: "", html: "" } AC.params).html

-- | AI の調整画面を開く（i 番目の CPU）。メニューの代わりに出す
openAI :: App -> Int -> Effect Unit
openAI app i = do
  Ref.write i app.editing
  renderAI app
  el "menuView" >>= flip D.setHidden true
  el "aiView" >>= flip D.setHidden false
  el "aiView" >>= flip D.setScrollTop 0.0

-- | 学習の画面を開く（メニューの代わりに出す）
openLearn :: Effect Unit
openLearn = do
  el "menuView" >>= flip D.setHidden true
  el "learnView" >>= flip D.setHidden false
  el "learnView" >>= flip D.setScrollTop 0.0

closeLearn :: App -> Effect Unit
closeLearn app = do
  el "learnView" >>= flip D.setHidden true
  el "menuView" >>= flip D.setHidden false
  renderMenu app

-- | AI の調整画面を閉じてメニューに戻る（設定を反映するため、盤面も描き直す）
closeAI :: App -> Effect Unit
closeAI app = do
  el "aiView" >>= flip D.setHidden true
  el "menuView" >>= flip D.setHidden false
  renderMenu app
  draw app

-- | 全 CPU の設定を端末（localStorage の ais）に保存する
saveAIs :: App -> Effect Unit
saveAIs app = Ref.read app.ais >>= D.storeSet "ais"

-- | i 番目の CPU の設定を f で書き換える（保存は saveAIs で別に行う）
modifyAI :: App -> Int -> (AIParams -> AIParams) -> Effect Unit
modifyAI app i f = Ref.modify_ (\a -> fromMaybe a (A.modifyAt i f a)) app.ais

-- ===== 音 =====

-- | 音の設定を端末（localStorage の sound）に保存する
saveSound :: App -> Effect Unit
saveSound app = Ref.read app.snd >>= D.storeSet "sound"

-- | 音の設定（BGM・効果音の音色・音量・やわらかさ）を画面に反映する
renderSound :: App -> Effect Unit
renderSound app = do
  s <- Ref.read app.snd
  el "bgmSeg" >>= flip D.setHtml (seg (map (\t -> { id: t.id, name: t.name }) Snd.tracks <> [ { id: "off", name: "オフ" } ]) \k ->
    "<button type=\"button\" class=\"chip\" data-track=\"" <> k.id <> "\" aria-pressed=\"" <> attrBool (k.id == s.track) <> "\">" <> k.name <> "</button>")
  el "instSeg" >>= flip D.setHtml (seg instruments \k ->
    "<button type=\"button\" class=\"chip\" data-inst=\"" <> k.id <> "\" aria-pressed=\"" <> attrBool (k.id == s.inst) <> "\">" <> k.name <> "</button>")
  let pct x = show (floor (x * 100.0 + 0.5))
  el "bgmVol" >>= flip D.setValue (pct s.bgm)
  el "sfxVol" >>= flip D.setValue (pct s.sfx)
  el "softVol" >>= flip D.setValue (pct s.soft)
  el "softOut" >>= \e -> el "softVol" >>= D.getValue >>= D.setText e
  el "bgmOut" >>= \e -> el "bgmVol" >>= D.getValue >>= D.setText e
  el "sfxOut" >>= \e -> el "sfxVol" >>= D.getValue >>= D.setText e

-- ===== おじゃまのルール（次のゲームから） =====

-- | スライダーと −／＋ボタンの HTML（表から作る）
garbageHtml :: GarbageRule -> String
garbageHtml r =
  "<div class=\"vol\"><span><button type=\"button\" class=\"vlabel\" data-tip=\"" <> r.key <> "\">" <> r.label <> "</button><output id=\"" <> r.id <> "Out\"></output>"
    <> "<button type=\"button\" class=\"rst\" data-reset=\"" <> r.key <> "\">初期値</button></span>"
    <> "<div class=\"tip\" id=\"" <> r.id <> "Tip\" hidden>" <> r.desc <> "</div>"
    <> "<div class=\"sl\">" <> btn (-r.fine) "−" "へらす"
    <> "<input type=\"range\" id=\"" <> r.id <> "In\" min=\"" <> jsNum r.lo <> "\" max=\"" <> jsNum r.hi
    <> "\" step=\"" <> jsNum r.step <> "\" aria-label=\"" <> r.aria <> "\">"
    <> btn r.fine "＋" "ふやす" <> "</div></div>"
  where
  btn d sym word = "<button type=\"button\" data-adj=\"" <> r.key <> "\" data-d=\"" <> jsNum d
    <> "\" aria-label=\"" <> r.fineName <> word <> "\">" <> sym <> "</button>"

-- | おじゃま設定のスライダーと数字を、今の設定の値に合わせる。連続の倍率の説明には、今の値での例（2連続 +○…）を出す
renderGarbage :: App -> Effect Unit
renderGarbage app = do
  s <- Ref.read app.set
  for_ garbageRules \r -> do
    el (r.id <> "In") >>= flip D.setValue (jsNum (r.get s))
    el (r.id <> "Out") >>= flip D.setText (r.fmt (r.get s))
  let ex = Str.joinWith "・" (map (\c -> show c <> "連続 +" <> show (floor (s.comboRate * toNumber (c - 1) + 1.0e-9))) [ 2, 3, 4, 5 ])
  el "comboTip" >>= flip D.setText ("連続して消したとき、消した行のぶんに加えて送る段数の倍率です。今の値では " <> ex <> "。")

-- | 値を変えて保存し、表示を直す
setGarbage :: App -> GarbageRule -> Number -> Effect Unit
setGarbage app r v = do
  Ref.modify_ (r.set v) app.set
  D.storeSet r.key v
  renderGarbage app

-- | −／＋ボタン：表の fine ずつ（範囲内、0.01 に丸める）
adjust :: App -> GarbageRule -> Number -> Effect Unit
adjust app r d = do
  s <- Ref.read app.set
  setGarbage app r (N.round (min r.hi (max r.lo (r.get s + d)) * 100.0) / 100.0)

-- | 盤面の大きさ：プレイ中は次のゲームから。ゲーム前ならすぐ見た目に反映
changeSize :: App -> Int -> Int -> Effect Unit
changeSize app cols rows = do
  Ref.modify_ (_ { cols = cols, rows = rows }) app.set
  D.storeSet "cols" cols
  D.storeSet "rows" rows
  el "colsOut" >>= flip D.setText (show cols)
  el "rowsOut" >>= flip D.setText (show rows)
  game <- inGame app
  unless game do
    setSize app cols rows
    clearPlayers app
    layout app
  sz <- Ref.read app.size
  el "sizeNote" >>= flip D.setHidden (not game || (cols == sz.cols && rows == sz.rows))
  renderRecord app
