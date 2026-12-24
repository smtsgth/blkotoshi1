-- | メニュー：テーマの反映、メニューの表示とボタン、AI の調整画面、学習・成績の画面、音、おじゃま・盤面の大きさの設定。
-- | ボタンの結びつけ（bind〜）は、起動のとき Blk.Main が1回ずつ呼ぶ
module Blk.Menu where

import Prelude

import Data.Array as A
import Data.Foldable (all, for_, traverse_)
import Data.Int (floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.Nullable (toMaybe)
import Data.Number as N
import Data.String as Str
import Data.Traversable (for)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Ref as Ref
import Foreign.Object as O
import Blk.AIControl (AIParams, ParamKind(..))
import Blk.AIControl as AC
import Blk.Data.Game (comboRule, maxHold, maxNext)
import Blk.Data.Text as Tx
import Blk.Data.Ui
  ( Settings, adjustRepeat, bgPreviewScale, comboExamples, confirmMs, doneMs, menuDuck, miniFpsChoices, previewSounds
  , swatchPieces, tipMs )
import Blk.Dom as D
import Blk.Effects as F
import Blk.Engine as E
import Blk.Learn as Learn
import Blk.Look as Look
import Blk.Perf as Perf
import Blk.Render as R
import Blk.Screen (App, aiCfg, aiLabel, applyHelp, applySkin5, clearPlayers, closeZoom, draw, holdCount, inGame, isHumanSlot, layout, setSize, sfx)
import Blk.Settings (GarbageRule, attrBool, closestN, dataOf, el, fixed2, garbageRules, intOf, jsNum, numOf, onClick, onPick, ruleNow, targetOf, upTo)
import Blk.Sound as Snd
import Blk.Stats as S

-- ===== テーマ =====

-- | 色のテーマを反映する：テーマの色を CSS の変数（--bg・--panel・--acc など）に入れ、ブラウザの上部の色も変えて、
-- | メニューと盤面を描き直す。選んだテーマは保存する（localStorage の theme）
applyTheme :: App -> String -> Effect Unit
applyTheme app id = do
  let t = fromMaybe Look.sodaTheme (A.find (\x -> x.id == id) Look.themes)
  Ref.write t app.theme
  Ref.modify_ (_ { theme = t.id }) app.set
  D.storeSet "theme" t.id
  for_ [ "bg" /\ t.bg, "panel" /\ t.panel, "board" /\ t.board, "ink" /\ t.ink, "dim" /\ t.dim, "acc" /\ t.acc, "btn" /\ t.btn ] \(k /\ v) ->
    D.rootVar ("--" <> k) v
  D.setThemeColor t.bg
  renderMenu app
  draw app

-- ===== メニューの表示 =====

-- | 表（配列）の各項目をボタンなどの HTML にして、つなげる
seg :: forall a. Array a -> (a -> String) -> String
seg xs f = A.foldMap f xs

-- | メニューの中身を、今の設定・状態から作り直す。人数・モード・ブロックの種類・見た目・演出・音・プレイヤー欄など、
-- | 選んでいる項目に aria-pressed="true" を付ける（ボタンは bindMenu が、この HTML の data-○○ 属性で見分ける）。
-- | 盤面の大きさを変えてゲーム中のときは「次のゲームから」の注意書き（sizeNote）を出し、操作ボタンの表示も切り替える
renderMenu :: App -> Effect Unit
renderMenu app = do
  renderRules app
  renderPlayers app
  renderLooks app
  renderSwitches app
  renderRecord app
  s <- Ref.read app.set
  ps <- Ref.read app.players
  game <- inGame app
  pads <- el "pads"
  D.toggleClass pads "off" (if game then not (maybe false _.human (A.head ps)) else s.p1 /= "human")

-- | 遊び方：人数、一人用のモードと目標、盤面の大きさ、ブロックの種類、NEXT・HOLD の数
renderRules :: App -> Effect Unit
renderRules app = do
  s <- Ref.read app.set
  game <- inGame app
  sz <- Ref.read app.size
  el "countSeg" >>= flip D.setHtml (seg (A.range 1 E.maxPlayers) \n ->
    "<button type=\"button\" data-count=\"" <> show n <> "\" aria-pressed=\"" <> attrBool (n == s.count) <> "\">" <> Tx.common.people n <> "</button>")

  -- 1人のときのモードと目標（modes の表から作る）
  el "modeField" >>= flip D.setHidden (s.count /= 1)
  el "modeSeg" >>= flip D.setHtml (seg S.modes \m ->
    "<button type=\"button\" data-mode=\"" <> m.id <> "\" aria-pressed=\"" <> attrBool (m.id == s.mode) <> "\">" <> m.menu <> "</button>")
  let mm = S.modeOf s.mode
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
  el "pcolSeg" >>= flip D.setHtml (seg [ true /\ Tx.menu.pentoOwn, false /\ Tx.menu.pentoSame ] \(v /\ name) ->
    "<button type=\"button\" data-pcol=\"" <> attrBool v <> "\" aria-pressed=\"" <> attrBool (v == s.pentoColor) <> "\">" <> name <> "</button>")
  el "pcolField" >>= flip D.setHidden (s.pieces == "tetro")

  el "nextSeg" >>= flip D.setHtml (seg (upTo 0 maxNext) \n ->
    "<button type=\"button\" data-next=\"" <> show n <> "\" aria-pressed=\"" <> attrBool (n == s.next) <> "\">" <> show n <> "</button>")
  el "holdSeg" >>= flip D.setHtml (seg (upTo 0 maxHold) \n ->
    "<button type=\"button\" data-hold=\"" <> show n <> "\" aria-pressed=\"" <> attrBool (n == s.hold) <> "\">" <> (if n > 0 then show n else Tx.common.none) <> "</button>")
  hc <- holdCount app
  pads <- el "pads"
  D.toggleClass pads "withHold" (hc > 0)

-- | プレイヤーの欄：P1 は人か AI かを選べて、CPU には強さの調整ボタンを出す
renderPlayers :: App -> Effect Unit
renderPlayers app = do
  s <- Ref.read app.set
  rows <- for (upTo 0 (s.count - 1)) \i -> do
    lb <- aiLabel app i
    let
      human = isHumanSlot s i
      kind =
        if i == 0 then "<div class=\"seg mini\"><button type=\"button\" data-p1=\"human\" aria-pressed=\"" <> attrBool human <> "\">" <> Tx.menu.human <> "</button><button type=\"button\" data-p1=\"ai\" aria-pressed=\"" <> attrBool (not human) <> "\">" <> Tx.menu.ai <> "</button></div>"
        else "<span class=\"fixed\">" <> Tx.menu.ai <> "</span>"
      right =
        if human then "<span class=\"you\">" <> Tx.menu.youPlay <> "</span>"
        else "<button type=\"button\" class=\"tune\" data-tune=\"" <> show i <> "\"><span>" <> lb <> "</span><small>" <> Tx.menu.tune <> "</small></button>"
    pure ("<div class=\"prow\"><b class=\"pn\">" <> Tx.common.player i <> "</b>" <> kind <> right <> "</div>")
  el "playerList" >>= flip D.setHtml (Str.joinWith "" rows)

-- | 見た目：色のテーマ、画面の背景、ブロックの見た目（4マス・5マス）
renderLooks :: App -> Effect Unit
renderLooks app = do
  s <- Ref.read app.set
  th <- Ref.read app.theme
  el "themeSeg" >>= flip D.setHtml (seg Look.themes \t ->
    "\n    <button type=\"button\" class=\"swatch\" data-theme-id=\"" <> t.id <> "\" aria-pressed=\"" <> attrBool (t.id == s.theme) <> "\" style=\"--sw-bg:" <> t.bg <> ";--sw-acc:" <> t.acc <> "\">\n"
      <> "      <span class=\"dots\">" <> seg swatchPieces (\k -> "<i style=\"background:" <> fromMaybe "" (O.lookup k t.blocks) <> "\"></i>") <> "</span>\n"
      <> "      <span>" <> t.name <> "</span>\n    </button>")

  el "bgSeg" >>= flip D.setHtml (seg Look.backgrounds \k ->
    "\n    <button type=\"button\" class=\"swatch bgsw\" data-bg=\"" <> k.id <> "\" aria-pressed=\"" <> attrBool (k.id == s.bg) <> "\" style=\"--sw-acc:" <> th.acc <> "\">\n"
      <> "      <span class=\"bgprev\" data-bgprev=\"" <> k.id <> "\"></span><span>" <> k.name <> "</span>\n    </button>")
  D.queryAll "[data-bgprev]" >>= traverse_ \e -> do
    id <- fromMaybe "" <<< toMaybe <$> D.getData e "bgprev"
    void (Look.applyBackground id e bgPreviewScale)

  el "skinSeg" >>= flip D.setHtml (seg Look.skins \k ->
    "\n    <button type=\"button\" class=\"skin\" data-skin=\"" <> k.id <> "\" aria-pressed=\"" <> attrBool (k.id == s.skin) <> "\">\n"
      <> "      <canvas data-sample=\"" <> k.id <> "\"></canvas><span>" <> k.name <> "</span>\n    </button>")
  D.queryAll "[data-sample]" >>= traverse_ \cv -> do
    id <- fromMaybe "" <<< toMaybe <$> D.getData cv "sample"
    R.drawSample (D.toCanvas cv) (Look.skinById id) th

  -- 5マスの見た目（5マスが出るルールのときだけ表示）
  el "skin5Seg" >>= flip D.setHtml (seg Look.skins \k ->
    "\n    <button type=\"button\" class=\"skin\" data-skin5=\"" <> k.id <> "\" aria-pressed=\"" <> attrBool (k.id == s.skin5) <> "\">\n"
      <> "      <canvas data-sample5=\"" <> k.id <> "\"></canvas><span>" <> k.name <> "</span>\n    </button>")
  D.queryAll "[data-sample5]" >>= traverse_ \cv -> do
    id <- fromMaybe "" <<< toMaybe <$> D.getData cv "sample5"
    R.drawSample5 (D.toCanvas cv) (Look.skinById id) th
  el "skin5Field" >>= flip D.setHidden (s.pieces == "tetro")

-- | 切り替え：ゆれの強さ、操作説明、小さい盤面のfps、計測表示、おじゃまを送る演出、盤面の演出
renderSwitches :: App -> Effect Unit
renderSwitches app = do
  s <- Ref.read app.set
  o <- Ref.read app.fxo
  el "atkShakeSeg" >>= flip D.setHtml (seg F.attackShake \k ->
    "<button type=\"button\" data-atk-shake=\"" <> jsNum k.v <> "\" aria-pressed=\"" <> attrBool (k.v == o.atkShake) <> "\">" <> k.name <> "</button>")

  pf <- Perf.shown
  el "helpSeg" >>= flip D.setHtml ("<button type=\"button\" data-help=\"1\" aria-pressed=\"" <> attrBool s.help <> "\">" <> Tx.common.yes <> "</button><button type=\"button\" data-help=\"0\" aria-pressed=\"" <> attrBool (not s.help) <> "\">" <> Tx.common.no <> "</button>")
  el "miniFpsSeg" >>= flip D.setHtml (A.foldMap (\f -> "<button type=\"button\" data-minifps=\"" <> show f <> "\" aria-pressed=\"" <> attrBool (f == s.miniFps) <> "\">" <> Tx.menu.fps f <> "</button>") miniFpsChoices)
  el "perfSeg" >>= flip D.setHtml ("<div class=\"seg\"><button type=\"button\" data-perf=\"1\" aria-pressed=\"" <> attrBool pf <> "\">" <> Tx.common.yes <> "</button><button type=\"button\" data-perf=\"0\" aria-pressed=\"" <> attrBool (not pf) <> "\">" <> Tx.common.no <> "</button></div>")

  el "atkSeg" >>= flip D.setHtml (seg F.attackStyles \k ->
    "<button type=\"button\" class=\"chip\" data-atk=\"" <> k.id <> "\" aria-pressed=\"" <> attrBool (k.id == s.attackFx) <> "\">" <> k.name <> "</button>")

  el "fxSeg" >>= flip D.setHtml (seg F.fxOptions (\x ->
    "<button type=\"button\" class=\"chip\" data-fx=\"" <> x.key <> "\" aria-pressed=\"" <> attrBool (F.getOpt x.key o) <> "\">" <> x.label <> "</button>")
    <> "<button type=\"button\" class=\"chip all\" data-fx=\"*\">" <> (if all (\x -> F.getOpt x.key o) F.fxOptions then Tx.menu.allOff else Tx.menu.allOn) <> "</button>")

showOverlay :: App -> String -> String -> String -> Effect Unit
showOverlay app kind title text = do
  closeZoom app -- 拡大表示はメニューより手前に出るので、閉じる（一時停止や結果が隠れていた）
  el "ovTitle" >>= flip D.setText title
  el "ovText" >>= flip D.setText text
  el "ovText" >>= flip D.setHidden (text == "")
  el "ranking" >>= flip D.setHidden true
  el "resultStats" >>= flip D.setHidden true
  el "resumeBtn" >>= flip D.setHidden (kind /= "pause")
  el "startBtn" >>= flip D.setText (if kind == "menu" then Tx.menu.start else if kind == "pause" then Tx.menu.restart else Tx.menu.again)
  el "aiView" >>= flip D.setHidden true
  el "learnView" >>= flip D.setHidden true
  el "menuView" >>= flip D.setHidden false
  renderMenu app
  ov <- el "overlay"
  D.toggleClass ov "on" true
  el "menuView" >>= flip D.setScrollTop 0.0 -- 前にスクロールした位置のままだと、結果や題名が見えないため
  Snd.setDuck app.sound menuDuck

hideOverlay :: App -> Effect Unit
hideOverlay app = do
  ov <- el "overlay"
  D.toggleClass ov "on" false
  Snd.setDuck app.sound 1.0

-- ===== メニューのボタン =====
-- ボタンの data-○○ 属性を見て、何の設定かを決める（menuView の1つの listener で全部受ける）

-- | ボタン1種類：data-○○ の名前（dataset のキー）と、押したときの処理（v は属性の中身）
type Choice = { key :: String, act :: App -> String -> Effect Unit }

-- | ボタンの一覧。選んだ値を設定（set）に入れて保存し、メニューを描き直す
choices :: Array Choice
choices =
  [ { key: "count", act: \app v -> keep app "count" (_ { count = intOf v }) (intOf v) *> restartIdle app }
  , { key: "mode", act: \app v -> keep app "mode" (_ { mode = v }) v *> restartIdle app } -- モードは次のゲームから
  , { key: "target", act: chooseTarget }
  , { key: "pcol", act: choosePentoColor } -- 色はすぐ変わる
  , { key: "pieces", act: \app v -> keep app "pieces" (_ { pieces = v }) v } -- 次のゲームから
  , { key: "next", act: \app v -> keep app "next" (_ { next = intOf v }) (intOf v) *> layout app } -- 表示数はプレイ中でもすぐ変わる
  , { key: "hold", act: \app v -> keep app "hold" (_ { hold = intOf v }) (intOf v) *> restartIdle app } -- HOLD の数は次のゲームから
  , { key: "p1", act: \app v -> keep app "p1" (_ { p1 = v }) v *> restartIdle app }
  , { key: "tune", act: \app v -> openAI app (intOf v) }
  , { key: "themeId", act: applyTheme }
  , { key: "bg", act: chooseBackground }
  , { key: "skin5", act: chooseSkin5 }
  , { key: "skin", act: \app v -> keep app "skin" (_ { skin = v }) v *> draw app }
  , { key: "atkShake", act: chooseShake } -- プレイ中でもすぐ反映
  , { key: "atk", act: \app v -> keep app "attackFx" (_ { attackFx = v }) v }
  , { key: "help", act: chooseHelp }
  , { key: "minifps", act: \app v -> keep app "miniFps" (_ { miniFps = intOf v }) (intOf v) *> draw app }
  , { key: "perf", act: choosePerf }
  , { key: "fx", act: toggleFx }
  ]

bindMenu :: App -> Effect Unit
bindMenu app = do
  bindSliderScroll
  menuView <- el "menuView"
  D.on menuView "click" \e -> do
    mb <- closestN (D.target e) "button"
    for_ mb \b ->
      let
        from i = for_ (A.index choices i) \c -> dataOf b c.key >>= case _ of
          Just v -> c.act app v
          Nothing -> from (i + 1)
      in
        from 0

-- | スライダーに指を置いて画面をスクロールすると、触れた所の値に変わってしまう。
-- | ブラウザがスクロールに切り替えたとき（pointercancel）は、触れる前の値に戻す
bindSliderScroll :: Effect Unit
bindSliderScroll = do
  held <- Ref.new Nothing
  D.onDocCaptureUntil "pointerdown" \e -> do
    let t = D.target e
    slider <- D.matches t "input[type=range]"
    when slider (D.getValue t >>= \v -> Ref.write (Just { t, v }) held) -- 値が変わる前に覚える
    pure false -- 外さずに聞き続ける
  D.onDoc "pointercancel" \e ->
    Ref.read held >>= traverse_ \h -> when (D.same h.t (D.target e)) do
      D.setValue h.t h.v
      D.fireInput h.t -- 戻した値を、それぞれの設定にも反映する

-- | 設定を書き換えて保存し（key は保存のキー、v は保存する値）、メニューを描き直す
keep :: forall a. App -> String -> (Settings -> Settings) -> a -> Effect Unit
keep app key f v = do
  Ref.modify_ f app.set
  D.storeSet key v
  renderMenu app

-- | ゲーム中でなければ、前のゲームの盤面を片づけて配置し直す（選んだ人数などをすぐ見た目に出す）
restartIdle :: App -> Effect Unit
restartIdle app = do
  game <- inGame app
  unless game (clearPlayers app *> layout app)

-- | 一人用モードの目標（行数か分）
chooseTarget :: App -> String -> Effect Unit
chooseTarget app v = do
  s <- Ref.read app.set
  if s.mode == "sprint" then keep app "sprintLines" (_ { sprintLines = intOf v }) (intOf v)
  else keep app "ultraMin" (_ { ultraMin = intOf v }) (intOf v)
  restartIdle app

-- | 5マスに専用の色を使うか
choosePentoColor :: App -> String -> Effect Unit
choosePentoColor app v = do
  let on = v == "true"
  Ref.modify_ (_ { pentoColor = on }) app.set
  D.storeSet "pentoColor" on
  Look.setPentoColors on
  applySkin5 app
  renderMenu app
  draw app

-- | 画面の背景の模様
chooseBackground :: App -> String -> Effect Unit
chooseBackground app v = do
  bodyEl <- D.body
  b <- Look.applyBackground v bodyEl 1.0
  keep app "bg" (_ { bg = b.id }) b.id

-- | 5マスのブロックの見た目
chooseSkin5 :: App -> String -> Effect Unit
chooseSkin5 app v = do
  Ref.modify_ (_ { skin5 = v }) app.set
  D.storeSet "skin5" v
  applySkin5 app
  renderMenu app
  draw app

-- | おじゃまのときの揺れの強さ
chooseShake :: App -> String -> Effect Unit
chooseShake app v = do
  Ref.modify_ (_ { atkShake = numOf v }) app.fxo
  Ref.read app.fxo >>= D.storeSet "fx"
  renderMenu app

-- | 対戦画面の操作説明を出すか
chooseHelp :: App -> String -> Effect Unit
chooseHelp app v = do
  let on = v == "1"
  Ref.modify_ (_ { help = on }) app.set
  D.storeSet "help" on
  applyHelp app
  renderMenu app

-- | 計測表示を出すか
choosePerf :: App -> String -> Effect Unit
choosePerf app v = do
  let on = v == "1"
  Perf.setShown on
  D.storeSet "perf" on
  renderMenu app

-- | 盤面の演出のオン・オフ（v が "*" なら全部まとめて）
toggleFx :: App -> String -> Effect Unit
toggleFx app v = do
  o <- Ref.read app.fxo
  let
    o' =
      if v == "*" then
        let on = not (all (\x -> F.getOpt x.key o) F.fxOptions) in A.foldl (\acc x -> F.setOpt x.key on acc) o F.fxOptions
      else F.setOpt v (not (F.getOpt v o)) o
  Ref.write o' app.fxo
  D.storeSet "fx" o'
  renderMenu app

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
    <> "<button type=\"button\" disabled aria-pressed=\"" <> attrBool (isNothing cur) <> "\">" <> Tx.common.custom <> "</button>")

-- | AI 調整画面を、AIControl.params の表から作る（表に1行足すだけでスライダーやスイッチが増える）。
-- | 見出し（group）が変わるところに小見出しを入れる
renderAI :: App -> Effect Unit
renderAI app = do
  e <- Ref.read app.editing
  c <- aiCfg app e
  el "aiTitle" >>= flip D.setText (Tx.menu.aiTitle (Tx.common.player e))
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

-- | AI の調整画面：スライダーやスイッチを動かすたびに、その CPU の設定を更新して保存する。
-- | プリセットのボタンは、決まった設定を一度に入れる。「全AIにこの設定を使う」は、今の設定を全員に写す
bindAI :: App -> Effect Unit
bindAI app = do
  paramList <- el "paramList"
  D.on paramList "input" \e -> do
    let t = D.target e
    key <- fromMaybe "" <<< toMaybe <$> D.getData t "key"
    i <- Ref.read app.editing
    for_ (A.find (\p -> p.key == key) AC.params) \p -> do
      case p.kind of
        Toggle tg -> D.getChecked t >>= \v -> modifyAI app i (tg.set v)
        Slider sl -> do
          v <- numOf <$> D.getValue t
          modifyAI app i (sl.set v)
          el ("out-" <> key) >>= flip D.setText (fmtParam sl.step sl.unit v)
      saveAIs app
      renderPresets app
  onPick "presetSeg" "preset" \id -> do
    i <- Ref.read app.editing
    modifyAI app i (const (AC.makeConfig id))
    saveAIs app
    renderAI app
  copyAll <- el "copyAll"
  copyLabel <- D.getText copyAll -- ボタンの文字は index.html のもの（知らせのあと、これに戻す）
  D.on copyAll "click" \_ -> do
    i <- Ref.read app.editing
    src <- aiCfg app i
    Ref.modify_ (map (const src)) app.ais
    saveAIs app
    D.setText copyAll Tx.menu.copiedAll
    void (D.setTimeout_ doneMs (D.setText copyAll copyLabel))
  onClick "aiBack" (closeAI app)
  onClick "aiDone" (closeAI app)

-- ===== 学習の画面（中身は Blk.Learn） =====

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

-- | ニューラルネットCPUの学習：開くときに中身を作り、中のボタンは data-learn 属性で Learn.action に渡す
bindLearn :: App -> Effect Unit
bindLearn app = do
  onClick "learnOpen" (Learn.render *> openLearn)
  onClick "learnBack" (closeLearn app)
  el "learnView" >>= \v -> D.on v "input" \_ -> Learn.keepTyped
  onPick "learnView" "learn" \v -> do
    s <- Ref.read app.set
    sz <- Ref.read app.size
    Learn.action v
      { cols: sz.cols, rows: sz.rows, pieces: s.pieces, pentoRatio: toNumber s.pentoRatio / 100.0
      , comboRate: s.comboRate, delayMs: s.garbageDelay }
  Learn.render

-- ===== 成績 =====

-- | メニューの記録の1行と「成績」の中身（ルールや人数を変えたら作り直す）
renderRecord :: App -> Effect Unit
renderRecord app = do
  s <- Ref.read app.set
  d <- Ref.read app.stats
  el "record" >>= flip D.setText (if s.p1 /= "human" then "" else S.summary d { count: s.count, mode: s.mode, target: targetOf s s.mode, rule: ruleNow s })
  box <- el "statsBox"
  open <- D.isOpen box
  when open (el "statsBody" >>= flip D.setHtml (S.html d (ruleNow s)))

-- | 成績を端末（localStorage の blk-stats）に保存する
saveStats :: App -> Effect Unit
saveStats app = Ref.read app.stats >>= D.storeSet "stats"

-- | 成績：開いたときに中身を作る。「すべて消す」は押し間違えないよう2回押しで
bindStats :: App -> Effect Unit
bindStats app = do
  statsBox <- el "statsBox"
  D.on statsBox "toggle" \_ -> do
    open <- D.isOpen statsBox
    when open do
      s <- Ref.read app.set
      d <- Ref.read app.stats
      el "statsBody" >>= flip D.setHtml (S.html d (ruleNow s))
  statsClear <- el "statsClear"
  clearLabel <- D.getText statsClear -- ボタンの文字は index.html のもの（知らせのあと、これに戻す）
  D.on statsClear "click" \_ -> do
    now <- D.dateNow
    armed <- Ref.read app.clearArmed
    if now - armed > toNumber confirmMs then do
      Ref.write now app.clearArmed
      D.setText statsClear Tx.menu.clearAgain
      void $ D.setTimeout_ (confirmMs + 100) do -- 時間が過ぎたあとに確かめる（間に押し直したら、そのまま）
        t <- D.dateNow
        a <- Ref.read app.clearArmed
        when (t - a >= toNumber confirmMs) (D.setText statsClear clearLabel)
    else do
      Ref.write 0.0 app.clearArmed
      Ref.write S.empty app.stats
      saveStats app
      D.setText statsClear Tx.menu.cleared
      void (D.setTimeout_ doneMs (D.setText statsClear clearLabel))
      renderMenu app

-- ===== 音 =====

-- | 音の設定を端末（localStorage の sound）に保存する
saveSound :: App -> Effect Unit
saveSound app = Ref.read app.snd >>= D.storeSet "sound"

-- | 音の設定（BGM・効果音の音色・音量・やわらかさ）を画面に反映する
renderSound :: App -> Effect Unit
renderSound app = do
  s <- Ref.read app.snd
  el "bgmSeg" >>= flip D.setHtml (seg (map (\t -> { id: t.id, name: t.name }) Snd.tracks <> [ { id: "off", name: Tx.common.off } ]) \k ->
    "<button type=\"button\" class=\"chip\" data-track=\"" <> k.id <> "\" aria-pressed=\"" <> attrBool (k.id == s.track) <> "\">" <> k.name <> "</button>")
  el "instSeg" >>= flip D.setHtml (seg Snd.instruments \k ->
    "<button type=\"button\" class=\"chip\" data-inst=\"" <> k.id <> "\" aria-pressed=\"" <> attrBool (k.id == s.inst) <> "\">" <> k.name <> "</button>")
  let pct x = show (floor (x * 100.0 + 0.5))
  el "bgmVol" >>= flip D.setValue (pct s.bgm)
  el "sfxVol" >>= flip D.setValue (pct s.sfx)
  el "softVol" >>= flip D.setValue (pct s.soft)
  el "softOut" >>= \e -> el "softVol" >>= D.getValue >>= D.setText e
  el "bgmOut" >>= \e -> el "bgmVol" >>= D.getValue >>= D.setText e
  el "sfxOut" >>= \e -> el "sfxVol" >>= D.getValue >>= D.setText e

-- | 音を使えるようにしてから鳴らす（ボタンを押したその場で音が出るように）
withSound :: App -> Effect Unit -> Effect Unit
withSound app play = Snd.unlock app.sound >>= \ok -> when ok play

-- | 音：最初のタップで使えるようにする、効果音の試聴、BGM・音色・音量、ボタンを押したときの音
bindSound :: App -> Effect Unit
bindSound app = do
  -- 最初のタップで音を使えるようにし、BGM を流し始める
  D.onDocCaptureUntil "pointerdown" \_ -> do
    ok <- Snd.unlock app.sound
    when ok do
      has <- Snd.hasBgm app.sound
      s <- Ref.read app.snd
      when (not has && s.track /= "off") (Snd.setBgm app.sound s.track)
    pure ok
  el "sfxSummary" >>= flip D.setText (Tx.menu.sfxTitle (A.length Snd.sfxList))
  sfxGrid <- el "sfxGrid"
  D.setHtml sfxGrid (seg Snd.sfxList \x -> "<button type=\"button\" class=\"chip\" data-sfx=\"" <> x.id <> "\">" <> x.name <> "</button>")
  onPick "sfxGrid" "sfx" \id -> withSound app (Snd.play app.sound id true 0)
  onPick "bgmSeg" "track" \id -> do
    Ref.modify_ (_ { track = id }) app.snd
    saveSound app
    renderSound app
    withSound app (Snd.setBgm app.sound id) -- "off" なら止まる
  onPick "instSeg" "inst" \id -> do
    Ref.modify_ (_ { inst = id }) app.snd
    saveSound app
    renderSound app
    withSound app (for_ previewSounds.inst \x -> Snd.play app.sound x true 0) -- 試しに鳴らす
  for_ [ "bgmVol" /\ "bgm", "sfxVol" /\ "sfx", "softVol" /\ "soft" ] \(id /\ k) -> do
    input <- el id
    D.on input "input" \_ -> do
      raw <- D.getValue input
      let v = numOf raw / 100.0
      Ref.modify_ (\s -> if k == "bgm" then s { bgm = v } else if k == "sfx" then s { sfx = v } else s { soft = v }) app.snd
      el (k <> "Out") >>= flip D.setText raw
      Snd.applyVolume app.sound
      saveSound app
  -- やわらかさ・効果音の音量を決めたら、試しに鳴らす
  for_ [ "softVol", "sfxVol" ] \id -> el id >>= \input -> D.on input "change" \_ ->
    withSound app (for_ previewSounds.volume \x -> Snd.play app.sound x true 0)
  -- メニューのボタンを押したときの音（スタート・再開はそれぞれの音を鳴らす）
  overlay <- el "overlay"
  D.on overlay "click" \e -> do
    b <- closestN (D.target e) "button"
    for_ b \be -> do
      skip <- D.matches be "#startBtn, #resumeBtn, [data-sfx]"
      unless skip (sfx app "tap")
  renderSound app

-- ===== おじゃまのルール（次のゲームから） =====

-- | スライダーと −／＋ボタンの HTML（表から作る）
garbageHtml :: GarbageRule -> String
garbageHtml r =
  "<div class=\"vol\"><span><button type=\"button\" class=\"vlabel\" data-tip=\"" <> r.key <> "\">" <> r.label <> "</button><output id=\"" <> r.id <> "Out\"></output>"
    <> "<button type=\"button\" class=\"rst\" data-reset=\"" <> r.key <> "\">" <> Tx.menu.reset <> "</button></span>"
    <> "<div class=\"tip\" id=\"" <> r.id <> "Tip\" hidden>" <> r.desc <> "</div>"
    <> "<div class=\"sl\">" <> btn (-r.fine) Tx.menu.minus Tx.menu.decrease
    <> "<input type=\"range\" id=\"" <> r.id <> "In\" min=\"" <> jsNum r.lo <> "\" max=\"" <> jsNum r.hi
    <> "\" step=\"" <> jsNum r.step <> "\" aria-label=\"" <> r.aria <> "\">"
    <> btn r.fine Tx.menu.plus Tx.menu.increase <> "</div></div>"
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
  let ex = Str.joinWith Tx.common.dot (map (\c -> Tx.menu.comboExample c (E.comboBonus s.comboRate c)) comboExamples)
  el "comboTip" >>= flip D.setText (comboRule.desc <> Tx.menu.comboNow ex)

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

-- | おじゃまのルール：Settings.garbageRules の表から、スライダーと −／＋ボタンの部品を作る（項目を足すときは表に1行足すだけ）
bindGarbage :: App -> Effect Unit
bindGarbage app = do
  el "garbageVols" >>= flip D.setHtml (A.foldMap garbageHtml garbageRules)
  tipT <- Ref.new Nothing
  let
    showTip r = do
      for_ garbageRules \q -> el (q.id <> "Tip") >>= flip D.setHidden (q.key /= r.key)
      Ref.read tipT >>= traverse_ D.clearTimeout_
      t <- D.setTimeout_ tipMs (for_ garbageRules \q -> el (q.id <> "Tip") >>= flip D.setHidden true)
      Ref.write (Just t) tipT
  for_ garbageRules \r -> do
    el (r.id <> "In") >>= \input -> D.on input "input" \_ ->
      D.getValue input >>= \v -> setGarbage app r (numOf v) *> showTip r
    D.queryAll ("[data-tip=\"" <> r.key <> "\"]") >>= traverse_ \b -> D.on b "click" \_ -> showTip r
    D.queryAll ("[data-reset=\"" <> r.key <> "\"]") >>= traverse_ \b -> D.on b "click" \_ -> setGarbage app r r.def *> showTip r
  -- −／＋ボタン：押しっぱなしで続けて変わる
  for_ garbageRules \r -> D.queryAll ("[data-adj=\"" <> r.key <> "\"]") >>= traverse_ \b -> do
    t1 <- Ref.new Nothing
    t2 <- Ref.new Nothing
    before <- Ref.new 0.0 -- 押す前の値
    let
      stopRep = do
        Ref.read t1 >>= traverse_ D.clearTimeout_
        Ref.read t2 >>= traverse_ D.clearInterval_
    D.on b "pointerdown" \e -> do
      D.preventDefault e
      stopRep -- 前の指のくり返しを止めてから始める（指2本で押すと、値が変わり続けた）
      Ref.read app.set >>= \s -> Ref.write (r.get s) before
      d <- maybe 0.0 numOf <$> dataOf b "d"
      let go = adjust app r d *> showTip r
      go
      t <- D.setTimeout_ adjustRepeat.delay (D.setInterval_ adjustRepeat.every go >>= \i -> Ref.write (Just i) t2)
      Ref.write (Just t) t1
    for_ [ "pointerup", "pointerleave" ] \ev -> D.on b ev \_ -> stopRep
    -- 指を置いたまま画面をスクロールした：押す前の値に戻す
    D.on b "pointercancel" \_ -> stopRep *> (Ref.read before >>= setGarbage app r)
    D.on b "contextmenu" D.preventDefault
  renderGarbage app

-- ===== 盤面の大きさ・5マスの割合 =====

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

-- | 盤面の大きさのスライダーと、5マスの割合のスライダー。スライダーの範囲・刻みと「標準に戻す」の文字は、Engine の値から付ける
bindSizes :: App -> Effect Unit
bindSizes app = do
  for_ [ "cols" /\ E.sizeLimits.cols, "rows" /\ E.sizeLimits.rows ] \(k /\ lim) -> do
    input <- el (k <> "In")
    D.setAttr input "min" (show lim.min)
    D.setAttr input "max" (show lim.max)
  el "ratioIn" >>= \input -> D.setAttr input "step" (show (100 / E.mixBagSize)) -- 1セット（mixBagSize 個）でぴったりの割合になる刻み
  el "sizeReset" >>= flip D.setText (Tx.menu.sizeReset E.defaultSize.cols E.defaultSize.rows)
  el "colsIn" >>= \input -> D.on input "input" \_ -> do
    v <- intOf <$> D.getValue input
    s <- Ref.read app.set
    changeSize app v s.rows
  el "rowsIn" >>= \input -> D.on input "input" \_ -> do
    v <- intOf <$> D.getValue input
    s <- Ref.read app.set
    changeSize app s.cols v
  onClick "sizeReset" (changeSize app E.defaultSize.cols E.defaultSize.rows *> renderMenu app)
  -- 5マスの割合（4マス＋5マスのとき、次のゲームから）
  el "ratioIn" >>= \input -> D.on input "input" \_ -> do
    v <- intOf <$> D.getValue input
    Ref.modify_ (_ { pentoRatio = v }) app.set
    D.storeSet "pentoRatio" v
    el "ratioOut" >>= flip D.setText (show v <> "%")
    renderRecord app
