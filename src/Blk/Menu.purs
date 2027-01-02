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
import Blk.Data.Game (comboRule, maxHold, maxNext, sprint, piecesTetro, piecesMix)
import Blk.Data.Look (titleColors)
import Blk.Data.Text as Tx
import Blk.Data.Ui
  ( Settings, SoundSet, adjustRepeat, bgPreviewScale, comboExamples, confirmMs, confirmSlack, doneMs, menuDuck, miniFpsChoices, previewSounds
  , resultGuardMs, swatchPieces, tipHoldMs, tipMs )
import Blk.Dom as D
import Blk.Effects as F
import Blk.Engine as E
import Blk.Learn as Learn
import Blk.Look as Look
import Blk.Perf as Perf
import Blk.Render as R
import Blk.Replay as Rp
import Blk.Screen (App, aiCfg, aiLabel, applyHelp, applySkin5, clearPlayers, closeZoom, draw, inGame, isHumanSlot, layout, p1Human, setSize, sfx, skinNow)
import Blk.Settings
  ( GarbageRule, attr, attrBool, button, chipBtn, closestN, dataOf, disabledIf, el, fixed2, focusOn, garbageRules, intOf, jsNum, keepFocus, newRepeater, numOf, onClick
  , onPick, pressed, putHtml, putText, ruleNow, segBtn, setHide, targetOf, upTo )
import Blk.Sound as Snd
import Blk.Stats as S

-- ===== テーマ =====

-- | 色のテーマを反映する：テーマの色を CSS の変数（--bg・--panel・--acc など）に入れ、ブラウザの上部の色も変えて、
-- | メニューと盤面を描き直す。選んだテーマは保存する（localStorage の blk-theme）
applyTheme :: App -> String -> Effect Unit
applyTheme app id = setTheme app id *> renderMenu app *> draw app

-- | テーマを選んで、色を CSS に渡す（描き直しは呼ぶ側で行う。起動のときは、あとでまとめて描く）
setTheme :: App -> String -> Effect Unit
setTheme app id = do
  let t = fromMaybe Look.sodaTheme (A.find (\x -> x.id == id) Look.themes)
  Ref.write t app.theme
  Ref.modify_ (_ { theme = t.id }) app.set
  D.storeSet "theme" t.id
  for_ [ "bg" /\ t.bg, "panel" /\ t.panel, "board" /\ t.board, "ink" /\ t.ink, "dim" /\ t.dim, "acc" /\ t.acc, "btn" /\ t.btn ] \(k /\ v) ->
    D.rootVar ("--" <> k) v
  D.setThemeColor t.bg

-- ===== メニューの表示 =====

-- | 表（配列）の各項目をボタンなどの HTML にして、つなげる
seg :: forall a. Array a -> (a -> String) -> String
seg xs f = A.foldMap f xs

-- | 有・無の2つのボタン（data-<key> は "1"／"0"）
yesNo :: String -> Boolean -> String
yesNo key on = segBtn key "1" on Tx.common.yes <> segBtn key "0" (not on) Tx.common.no

-- | メニューの中身を、今の設定・状態から作り直す。人数・モード・ブロックの種類・見た目・演出・プレイヤー欄など、
-- | 選んでいる項目に aria-pressed="true" を付ける（ボタンは bindMenu が、この HTML の data-○○ 属性で見分ける）。
-- | ゲーム中に盤面の大きさを変えていたら、「最初から」で反映するという注意書き（sizeNote）を出し、操作ボタンの表示も切り替える。
-- | 音とおじゃまの欄は、起動のときと値が変わったときに、別に直す（renderSound・renderGarbage）
renderMenu :: App -> Effect Unit
renderMenu app = do
  -- 欄ごとに作り直す
  renderRules app
  renderPlayers app
  renderLooks app
  renderSwitches app
  renderRecord app
  s <- Ref.read app.set
  ps <- Ref.read app.players
  game <- inGame app
  -- 操作ボタンは、人が操作しないときは隠す（ゲーム中は今の P1、始まる前は設定で見る）
  pads <- el "pads"
  D.toggleClass pads "off" (if game then not (p1Human ps) else s.p1 /= "human")
  renderHero app

-- | 遊び方：人数、一人用のモードと目標、盤面の大きさ、ブロックの種類、NEXT・HOLD の数
renderRules :: App -> Effect Unit
renderRules app = do
  s <- Ref.read app.set
  game <- inGame app
  sz <- Ref.read app.size
  -- 人数（ボタンは毎回作り直し、選んでいるものに印を付ける。以下の欄も同じ）
  putHtml "countSeg" (seg (A.range 1 E.maxPlayers) \n ->
    segBtn "count" (show n) (n == s.count) (Tx.common.people n))

  -- 1人のときのモードと目標（modes の表から作る）
  setHide "modeField" (s.count /= 1)
  putHtml "modeSeg" (seg S.modes \m ->
    segBtn "mode" m.id (m.id == s.mode) m.menu)
  let mm = S.modeOf s.mode
  setHide "targetSeg" (A.null mm.targets)
  putHtml "targetSeg" (seg mm.targets \t ->
    segBtn "target" (show t) (t == targetOf s s.mode) (show t <> mm.unit))
  putText "modeHint" mm.hint

  -- 盤面の大きさ（遊んでいる盤面と違うときだけ「次のゲームから」と出す）
  el "colsIn" >>= flip D.setValue (show s.cols)
  el "rowsIn" >>= flip D.setValue (show s.rows)
  putText "colsOut" (show s.cols)
  putText "rowsOut" (show s.rows)
  setHide "sizeNote" (not game || (s.cols == sz.cols && s.rows == sz.rows))

  -- ブロックの種類と、5マスの割合・色（関係ある種類を選んでいるときだけ出す）
  putHtml "pieceSeg" (seg E.pieceSets \k ->
    segBtn "pieces" k.id (k.id == s.pieces) k.name)
  setHide "ratioBox" (s.pieces /= piecesMix)
  el "ratioIn" >>= flip D.setValue (show s.pentoRatio)
  putText "ratioOut" (show s.pentoRatio <> "%")
  putHtml "pcolSeg" (seg [ true /\ Tx.menu.pentoOwn, false /\ Tx.menu.pentoSame ] \(v /\ name) ->
    segBtn "pcol" (attrBool v) (v == s.pentoColor) name)
  setHide "pcolField" (s.pieces == piecesTetro)

  -- NEXT・HOLD の数
  putHtml "nextSeg" (seg (upTo 0 maxNext) \n ->
    segBtn "next" (show n) (n == s.next) (show n))
  putHtml "holdSeg" (seg (upTo 0 maxHold) \n ->
    segBtn "hold" (show n) (n == s.hold) (if n > 0 then show n else Tx.common.none))

-- | プレイヤーの欄：P1 は人か AI かを選べて、CPU には強さの調整ボタンを出す
renderPlayers :: App -> Effect Unit
renderPlayers app = do
  s <- Ref.read app.set
  -- プレイヤー1人につき1行を作る
  rows <- for (upTo 0 (s.count - 1)) \i -> do
    lb <- aiLabel app i
    let
      human = isHumanSlot s i
      -- P1 だけ、人か AI かを選べる
      kind =
        if i == 0 then "<div class=\"seg mini\">" <> segBtn "p1" "human" human Tx.menu.human <> segBtn "p1" "ai" (not human) Tx.menu.ai <> "</div>"
        else "<span class=\"fixed\">" <> Tx.menu.ai <> "</span>"
      -- 右側：人なら「あなたが操作」、AI なら強さと調整ボタン（リプレイの強さの名前は、保存してあった文字なので D.esc する）
      right =
        if human then "<span class=\"you\">" <> Tx.menu.youPlay <> "</span>"
        else button (attr "class" "tune" <> attr "data-tune" (show i)) ("<span>" <> D.esc lb <> "</span><small>" <> Tx.menu.tune <> "</small>")
    pure ("<div class=\"prow\"><b class=\"pn\">" <> Tx.common.player i <> "</b>" <> kind <> right <> "</div>")
  putHtml "playerList" (Str.joinWith "" rows)

-- | 見た目：色のテーマ、画面の背景、ブロックの見た目（4マス・5マス）
renderLooks :: App -> Effect Unit
renderLooks app = do
  s <- Ref.read app.set
  th <- Ref.read app.theme
  -- 色のテーマ：そのテーマの色で塗った丸（swatchPieces の分）と名前
  putHtml "themeSeg" (seg Look.themes \t ->
    "\n    " <> button (attr "class" "swatch" <> attr "data-theme-id" t.id <> pressed (t.id == s.theme) <> attr "style" ("--sw-bg:" <> t.bg <> ";--sw-acc:" <> t.acc))
      ( "\n      <span class=\"dots\">" <> seg swatchPieces (\k -> "<i style=\"background:" <> fromMaybe "" (O.lookup k t.blocks) <> "\"></i>") <> "</span>\n"
          <> "      <span>" <> t.name <> "</span>\n    " ))

  -- 背景：ボタンを作ってから、中の見本に模様を付ける（色は今のテーマのもの）
  putHtml "bgSeg" (seg Look.backgrounds \k ->
    "\n    " <> button (attr "class" "swatch bgsw" <> attr "data-bg" k.id <> pressed (k.id == s.bg) <> attr "style" ("--sw-acc:" <> th.acc))
      ("\n      <span class=\"bgprev\" data-bgprev=\"" <> k.id <> "\"></span><span>" <> k.name <> "</span>\n    "))
  D.queryAll "[data-bgprev]" >>= traverse_ \e -> do
    id <- fromMaybe "" <<< toMaybe <$> D.getData e "bgprev"
    void (Look.applyBackground id e bgPreviewScale)

  -- ブロックの見た目：ボタンを作ってから、中の canvas（data-<key>）に見本を描く
  let
    -- samples：data-<key> の canvas すべてに、書かれた名前の見た目を draw1 で描く
    samples key draw1 = D.queryAll ("[data-" <> key <> "]") >>= traverse_ \cv -> do
      id <- fromMaybe "" <<< toMaybe <$> D.getData cv key
      draw1 (D.toCanvas cv) (Look.skinById id) th
  putHtml "skinSeg" (seg Look.skins \k -> skinBtn "skin" "sample" k (k.id == s.skin))
  samples "sample" R.drawSample

  -- 5マスの見た目（5マスが出るルールのときだけ表示）
  putHtml "skin5Seg" (seg Look.skins \k -> skinBtn "skin5" "sample5" k (k.id == s.skin5))
  samples "sample5" R.drawSample5
  setHide "skin5Field" (s.pieces == piecesTetro)

-- | 最初の画面の飾り（menuView が hero のとき）：題名の上の絵と、題名の1文字ずつの色。テーマや見た目を変えたら描き直す
renderHero :: App -> Effect Unit
renderHero app = do
  view <- el "menuView"
  hero <- D.hasClass view "hero"
  -- 飾りは最初の画面だけ（一時停止や結果の画面には出さない）
  when hero do
    th <- Ref.read app.theme
    sk <- skinNow app
    el "titleArt" >>= \c -> R.drawTitle (D.toCanvas c) sk th
    let
      -- 題名の1文字。色は titleColors の順にくり返す（読み上げは、題名の aria-label に任せる）
      letter i ch =
        let
          color = A.index titleColors (i `mod` A.length titleColors) >>= \t -> O.lookup t th.blocks
        in
          "<span aria-hidden=\"true\" style=\"color:" <> fromMaybe th.ink color <> "\">" <> Str.singleton ch <> "</span>"
    putHtml "ovTitle" (A.fold (A.mapWithIndex letter (Str.toCodePointArray Tx.appName)))

-- | ブロックの見た目のボタン（data-<key> に id を持たせ、中の canvas には data-<sample> を付けて、あとで見本を描く）
skinBtn :: String -> String -> Look.Skin -> Boolean -> String
skinBtn key sample k on =
  "\n    " <> button (attr "class" "skin" <> attr ("data-" <> key) k.id <> pressed on)
    ("\n      <canvas data-" <> sample <> "=\"" <> k.id <> "\"></canvas><span>" <> k.name <> "</span>\n    ")

-- | 切り替え：ゆれの強さ、操作説明、小さい盤面のfps、計測表示、おじゃまを送る演出、盤面の演出
renderSwitches :: App -> Effect Unit
renderSwitches app = do
  s <- Ref.read app.set
  o <- Ref.read app.fxo
  -- おじゃまが届いたときの、揺れの強さ
  putHtml "atkShakeSeg" (seg F.attackShake \k ->
    segBtn "atk-shake" (jsNum k.v) (k.v == o.atkShake) k.name)

  -- 操作説明・小さい盤面を描く速さ・計測表示
  pf <- Perf.shown
  putHtml "helpSeg" (yesNo "help" s.help)
  putHtml "miniFpsSeg" (seg miniFpsChoices \f -> segBtn "minifps" (show f) (f == s.miniFps) (Tx.menu.fps f))
  putHtml "perfSeg" (segBtn "perf" "1" pf Tx.common.on <> segBtn "perf" "0" (not pf) Tx.common.off)

  -- おじゃまを送る演出の種類（1つ選ぶ）
  putHtml "atkSeg" (seg F.attackStyles \k -> chipBtn "atk" k.id (k.id == s.attackFx) k.name)

  -- 盤面の演出（1つずつオン・オフ。最後のボタンで全部まとめて切り替える）
  putHtml "fxSeg" (seg F.fxOptions (\x -> chipBtn "fx" x.key (F.getOpt x.key o) x.label)
    <> button (attr "class" "chip all" <> attr "data-fx" "*") (if all (\x -> F.getOpt x.key o) F.fxOptions then Tx.menu.allOff else Tx.menu.allOn))

-- | メニューの枠の中で、入れ替えて出す画面の id（メニュー・CPU の調整・学習）。増やしたら closeSub にも足す
views :: Array String
views = [ "menuView", "aiView", "learnView" ]

-- | views のうち、id の画面だけを出して、ほかを隠す
showView :: String -> Effect Unit
showView id = for_ views \v -> setHide v (v /= id)

-- | メニューの枠（#overlay）を出す。kind は "menu"（最初の画面）・"pause"（一時停止）・"result"（結果）で、再開のボタンの有無とスタートの文字が変わる。"result" では、出した直後だけ押せなくする。
-- | 出している間は、後ろの画面（#app）を押すこともキーで選ぶこともできなくする（hideOverlay で戻す）
-- | title・text は上に出す題名と説明（text が空なら出さない）。順位と結果の数字はいったん隠し、結果のときは Blk.Main がこのあとで出す
showOverlay :: App -> String -> String -> String -> Effect Unit
showOverlay app kind title text = do
  closeZoom app -- 拡大表示はメニューより手前に出るので、閉じる（一時停止や結果が隠れていた）
  putText "ovTitle" title
  el "ovTitle" >>= \h -> D.setAttr h "aria-label" title -- 1文字ずつ分けて色を付けても、読み上げは1つの題名
  el "menuView" >>= \v -> D.toggleClass v "hero" (kind == "menu") -- 最初の画面だけ、題名を飾って絵を出す
  putText "ovText" text
  setHide "ovText" (text == "")
  setHide "ranking" true
  setHide "resultStats" true
  setHide "resumeBtn" (kind /= "pause")
  putText "startBtn" (if kind == "menu" then Tx.menu.start else if kind == "pause" then Tx.menu.restart else Tx.menu.again)
  showView "menuView"
  renderMenu app
  ov <- el "overlay"
  D.toggleClass ov "on" true
  el "app" >>= flip D.setInert true -- 一時停止のボタンが選ばれたまま残って、再開したあとの Enter でまた止まるのも、これで防ぐ
  el "menuView" >>= flip D.setScrollTop 0.0 -- 前にスクロールした位置のままだと、結果や題名が見えないため
  Snd.setDuck app.sound menuDuck
  -- 結果は急に出るので、少しの間は押せなくする（落とすボタンを連打していると、同じ所にある設定を押してしまう）
  when (kind == "result") do
    D.toggleClass ov "guard" true
    void (D.setTimeout_ resultGuardMs (D.toggleClass ov "guard" false))

-- | メニューの枠をしまい、後ろの画面を押せるようにして、小さくしていた BGM を元の大きさに戻す
hideOverlay :: App -> Effect Unit
hideOverlay app = do
  ov <- el "overlay"
  D.toggleClass ov "on" false
  el "app" >>= flip D.setInert false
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

-- | メニューのボタン：押したボタンの data-○○ を choices の上から順に見て、最初に合った処理をする
bindMenu :: App -> Effect Unit
bindMenu app = do
  bindSliderScroll
  menuView <- el "menuView"
  -- ボタンは作り直されるので、1つずつでなく、メニュー全体で受け取る
  D.on menuView "click" \e -> do
    mb <- closestN (D.target e) "button"
    for_ mb \b ->
      -- data-○○ の名前と、することの表（choices）を上から順に当てはめる
      let
        -- choices の i 番目から順に見る。当てはまる data-○○ が無いボタン（スタートなど）は、何もしない
        from i = for_ (A.index choices i) \c -> dataOf b c.key >>= case _ of
          Just v -> keepFocus e c.key v (c.act app v)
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
keep app key f v = save app key f v *> renderMenu app

-- | 設定を書き換えて保存するだけ（メニューを描き直す前に、することがあるとき）
save :: forall a. App -> String -> (Settings -> Settings) -> a -> Effect Unit
save app key f v = Ref.modify_ f app.set *> D.storeSet key v

-- | ゲーム中でなければ、前のゲームの盤面を片づけて、今の設定の大きさと人数で配置し直す（選んだことをすぐ見た目に出す）
restartIdle :: App -> Effect Unit
restartIdle app = do
  game <- inGame app
  unless game do
    s <- Ref.read app.set
    setSize app s.cols s.rows -- 一時停止中に変えた大きさも、ここで見た目に出す
    clearPlayers app
    layout app

-- | 一人用モードの目標（行数か分）
chooseTarget :: App -> String -> Effect Unit
chooseTarget app v = do
  s <- Ref.read app.set
  if s.mode == sprint.id then keep app "sprintLines" (_ { sprintLines = intOf v }) (intOf v)
  else keep app "ultraMin" (_ { ultraMin = intOf v }) (intOf v)
  restartIdle app

-- | 5マスに専用の色を使うか
choosePentoColor :: App -> String -> Effect Unit
choosePentoColor app v = do
  let on = v == "true"
  save app "pentoColor" (_ { pentoColor = on }) on
  Look.setPentoColors on
  redrawPento app

-- | 画面の背景の模様
chooseBackground :: App -> String -> Effect Unit
chooseBackground app v = do
  bodyEl <- D.body
  b <- Look.applyBackground v bodyEl 1.0
  keep app "bg" (_ { bg = b.id }) b.id

-- | 5マスのブロックの見た目
chooseSkin5 :: App -> String -> Effect Unit
chooseSkin5 app v = do
  save app "skin5" (_ { skin5 = v }) v
  redrawPento app

-- | 5マスのブロックの色か見た目を変えたあと：絵の作り方を直して、メニューの見本と盤面を描き直す
redrawPento :: App -> Effect Unit
redrawPento app = applySkin5 app *> renderMenu app *> draw app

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
  keep app "help" (_ { help = on }) on
  applyHelp app
  layout app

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
      -- 1つでもオフがあれば全部オンに、全部オンなら全部オフにする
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

-- | CPU の調整画面の名前は、決まった言葉（Tx.menu.breakAfter）のあとで改行する
broken :: String -> String
broken = Str.replace (Str.Pattern Tx.menu.breakAfter) (Str.Replacement (Tx.menu.breakAfter <> "<br>"))

-- | AI 調整画面のプリセットのボタン。今の設定が、どれかのプリセットと同じならそれを選んだ状態に、違えば「カスタム」にする
renderPresets :: App -> Effect Unit
renderPresets app = do
  e <- Ref.read app.editing
  c <- aiCfg app e
  let cur = AC.presetOf c
  putHtml "presetSeg" (seg AC.presets (\p -> segBtn "preset" p.id (Just p.id == cur) (broken p.name))
    <> button (disabledIf true <> pressed (isNothing cur)) Tx.common.custom)

-- | AI 調整画面を、AIControl.params の表から作る（項目を足すときは、値と範囲を Blk.Data.AI に書いて、この表に1行足す）。
-- | 見出し（group）が変わるところに小見出しを入れる
renderAI :: App -> Effect Unit
renderAI app = do
  e <- Ref.read app.editing
  c <- aiCfg app e
  putText "aiTitle" (Tx.menu.aiTitle (Tx.common.player e))
  renderPresets app
  let
    -- 項目を順に HTML にしてつなぐ。前と見出し（group）が違えば、その前に小見出しを入れる
    -- acc.group：直前の項目の見出し、acc.html：ここまでの HTML
    step acc p =
      let
        head = if p.group /= "" && p.group /= acc.group then "<h3>" <> p.group <> "</h3>" else ""
        -- 名前と、説明の吹き出しを開く「？」（name が同じ details は、1つだけ開く）
        name =
          "<span class=\"pname\"><label for=\"pr-" <> p.key <> "\"><b>" <> broken p.label <> "</b></label>"
            <> "<details class=\"tip\" name=\"tip\"><summary aria-label=\"" <> Tx.menu.tipLabel p.label <> "\">" <> Tx.menu.tipMark <> "</summary></details></span>"
        -- 説明の吹き出し。出すのは CSS（「？」で開いた・見出し・？・つまみに重ねた）と、下の moving（つまみを動かした）
        bubble = "<small class=\"bub\">" <> p.hint <> "</small>"
        body = case p.kind of
          -- オン・オフの項目
          Toggle t ->
            "<div class=\"param toggle\">" <> name
              <> "<input type=\"checkbox\" id=\"pr-" <> p.key <> "\" data-key=\"" <> p.key <> "\" " <> (if t.get c then "checked" else "") <> ">" <> bubble <> "</div>"
          -- スライダーの項目（名前の右に、今の値を出す）
          Slider sl ->
            "<div class=\"param\"><div class=\"phead\">" <> name <> "<output id=\"out-" <> p.key <> "\">" <> fmtParam sl.step sl.unit (sl.get c) <> "</output></div>"
              <> "<input type=\"range\" id=\"pr-" <> p.key <> "\" data-key=\"" <> p.key <> "\" min=\"" <> jsNum sl.min <> "\" max=\"" <> jsNum sl.max <> "\" step=\"" <> jsNum sl.step <> "\" value=\"" <> jsNum (sl.get c) <> "\">" <> bubble <> "</div>"
      in
        { group: if p.group /= "" then p.group else acc.group, html: acc.html <> head <> body }
  putHtml "paramList" (A.foldl step { group: "", html: "" } AC.params).html

-- | AI の調整画面を開く（i 番目の CPU）。メニューの代わりに出す
openAI :: App -> Int -> Effect Unit
openAI app i = do
  Ref.write i app.editing
  renderAI app
  showView "aiView"
  el "aiView" >>= flip D.setScrollTop 0.0

-- | AI の調整画面を閉じてメニューに戻る（設定を反映するため、盤面も描き直す）。キーで続けられるように、開いたボタンを選んでおく
closeAI :: App -> Effect Unit
closeAI app = do
  showView "menuView"
  renderMenu app
  draw app
  i <- Ref.read app.editing
  focusOn ("[data-tune=\"" <> show i <> "\"]")

-- | 全 CPU の設定を端末（localStorage の blk-ais）に保存する
saveAIs :: App -> Effect Unit
saveAIs app = Ref.read app.ais >>= D.storeSet "ais"

-- | i 番目の CPU の設定を f で書き換える（保存は saveAIs で別に行う）
modifyAI :: App -> Int -> (AIParams -> AIParams) -> Effect Unit
modifyAI app i f = Ref.modify_ (\a -> fromMaybe a (A.modifyAt i f a)) app.ais

-- | AI の調整画面：スライダーやスイッチを動かすたびに、その CPU の設定を更新して保存する。
-- | プリセットのボタンは、決まった設定を一度に入れる。「全AIにこの設定を使う」は、今の設定を全員に写す
bindAI :: App -> Effect Unit
bindAI app = do
  -- スライダーとスイッチは作り直すので、まとめて入れ物で受けて、data-key でどの項目かを見る
  paramList <- el "paramList"
  -- つまみを動かした項目の説明を少しの間出す。shown：今出している項目と、消すタイマー
  shown <- Ref.new Nothing
  let
    showTip t = do
      Ref.read shown >>= traverse_ \old -> do
        D.clearTimeout_ old.timer
        D.toggleClass old.el "moving" false
      (toMaybe <$> D.closest t ".param") >>= traverse_ \param -> do
        D.toggleClass param "moving" true
        timer <- D.setTimeout_ tipHoldMs (D.toggleClass param "moving" false)
        Ref.write (Just { el: param, timer }) shown
  D.on paramList "input" \e -> do
    let t = D.target e
    key <- fromMaybe "" <<< toMaybe <$> D.getData t "key"
    -- 調整しているのは何番目の CPU か
    i <- Ref.read app.editing
    for_ (A.find (\p -> p.key == key) AC.params) \p -> do
      case p.kind of
        Toggle tg -> D.getChecked t >>= \v -> modifyAI app i (tg.set v)
        Slider sl -> do
          showTip t
          v <- numOf <$> D.getValue t
          modifyAI app i (sl.set v)
          putText ("out-" <> key) (fmtParam sl.step sl.unit v)
      saveAIs app
      -- プリセットと同じ値になったか、外れたか（カスタム）を出し直す
      renderPresets app
  -- プリセット：その CPU の設定をまるごと入れ替えて、画面も出し直す
  onPick "presetSeg" "preset" \id -> do
    i <- Ref.read app.editing
    modifyAI app i (const (AC.makeConfig id))
    saveAIs app
    renderAI app
  -- 全員に写す：ボタンの文字を少しの間だけ知らせに変える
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
  showView "learnView"
  el "learnView" >>= flip D.setScrollTop 0.0

-- | 学習の画面を閉じてメニューに戻る。キーで続けられるように、開いたボタンを選んでおく
closeLearn :: App -> Effect Unit
closeLearn app = do
  showView "menuView"
  renderMenu app
  el "learnOpen" >>= D.focus

-- | 調整か学習の画面が開いていれば閉じてメニューに戻り、true を返す。一時停止のキーが使う（Main の bindKeys）。
-- | メニューの代わりに出す画面を増やしたら、ここにも足す
closeSub :: App -> Effect Boolean
closeSub app = do
  ai <- not <$> (el "aiView" >>= flip D.matches "[hidden]")
  learn <- not <$> (el "learnView" >>= flip D.matches "[hidden]")
  when ai (closeAI app)
  when learn (closeLearn app)
  pure (ai || learn)

-- | ニューラルネットCPUの学習：開くときに中身を作り、中のボタンは data-learn 属性で Learn.action に渡す
bindLearn :: App -> Effect Unit
bindLearn app = do
  onClick "learnOpen" (Learn.opened *> openLearn)
  onClick "learnBack" (closeLearn app)
  -- 文字を打つたびに覚えておく（画面を作り直しても消えないように）
  el "learnView" >>= \v -> D.on v "input" \_ -> Learn.keepTyped
  -- 学習の条件（盤面の大きさ・ブロック・おじゃま）は、押したときのメニューの設定を渡す
  -- CPU の調整画面の「使う重み」「遊びながら学習」も、同じ data-learn
  for_ [ "learnView", "aiView" ] \view -> onPick view "learn" \v -> do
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
  putText "record" (if s.p1 /= "human" then "" else S.summary d { count: s.count, mode: s.mode, target: targetOf s s.mode, rule: ruleNow s })
  open <- el "statsBox" >>= D.isOpen
  busy <- inGame app
  when open (putHtml "statsBody" (S.html d (ruleNow s) (not busy)))

-- | 成績を端末（localStorage の blk-stats）に保存して、できたかを返す（空きが足りないと false）
saveStats :: App -> Effect Boolean
saveStats app = Ref.read app.stats >>= D.storeTry "stats"

-- | 成績：開いたときに中身を作る。「すべて消す」は押し間違えないよう2回押しで
bindStats :: App -> Effect Unit
bindStats app = do
  -- 開いたときに作る（閉じている間に増えた分も出るように）
  statsBox <- el "statsBox"
  D.on statsBox "toggle" \_ -> renderRecord app
  statsClear <- el "statsClear"
  clearLabel <- D.getText statsClear -- ボタンの文字は index.html のもの（知らせのあと、これに戻す）
  D.on statsClear "click" \_ -> do
    -- armed：1回目を押した時刻。confirmMs 以内にもう一度押されたら消す
    now <- D.dateNow
    armed <- Ref.read app.clearArmed
    if now - armed > toNumber confirmMs then do
      Ref.write now app.clearArmed
      D.setText statsClear Tx.menu.clearAgain
      void $ D.setTimeout_ (confirmMs + confirmSlack) do -- 時間が過ぎても2回目が押されていなければ戻す（2回目で消したか、時間が過ぎてから押し直していたら、いまの表示のまま）
        a <- Ref.read app.clearArmed
        when (a == now) (D.setText statsClear clearLabel)
    -- 2回目：成績と、成績から見ていたリプレイを消す
    else do
      Ref.write 0.0 app.clearArmed
      Ref.write S.empty app.stats
      void (saveStats app)
      Rp.prune []
      D.setText statsClear Tx.menu.cleared
      void (D.setTimeout_ doneMs (D.setText statsClear clearLabel))
      renderMenu app

-- ===== 音 =====

-- | 音の設定を端末（localStorage の blk-sound）に保存する
saveSound :: App -> Effect Unit
saveSound app = Ref.read app.snd >>= D.storeSet "sound"

-- | 音のスライダー（音量とやわらかさ）：入力欄の id、数字の欄の id、音の設定の読み書き
volumes :: Array { id :: String, out :: String, get :: SoundSet -> Number, set :: Number -> SoundSet -> SoundSet }
volumes =
  [ { id: "bgmVol", out: "bgmOut", get: _.bgm, set: \v s -> s { bgm = v } }
  , { id: "sfxVol", out: "sfxOut", get: _.sfx, set: \v s -> s { sfx = v } }
  , { id: "softVol", out: "softOut", get: _.soft, set: \v s -> s { soft = v } }
  ]

-- | 音の設定（BGM・効果音の音色・音量・やわらかさ）を画面に反映する
renderSound :: App -> Effect Unit
renderSound app = do
  s <- Ref.read app.snd
  -- BGM の曲（最後に「オフ」を足す）と、効果音の音色
  putHtml "bgmSeg" (seg (map (\t -> { id: t.id, name: t.name }) Snd.tracks <> [ { id: "off", name: Tx.common.off } ]) \k ->
    chipBtn "track" k.id (k.id == s.track) k.name)
  putHtml "instSeg" (seg Snd.instruments \k ->
    chipBtn "inst" k.id (k.id == s.inst) k.name)
  -- 音量などのスライダー（保存は 0〜1、画面は 0〜100）。値はスライダーに入れてから読み直す（範囲や刻みに合わせた値を出すため）
  for_ volumes \r -> do
    input <- el r.id
    D.setValue input (show (floor (r.get s * 100.0 + 0.5)))
    D.getValue input >>= \v -> putText r.out v

-- | 音を使えるようにしてから鳴らす（ボタンを押したその場で音が出るように）
withSound :: App -> Effect Unit -> Effect Unit
withSound app play = Snd.unlock app.sound >>= \ok -> when ok play

-- | 音：最初のタップかキーで使えるようにする、効果音の試聴、BGM・音色・音量、ボタンを押したときの音
bindSound :: App -> Effect Unit
bindSound app = do
  -- 最初のタップかキーで音を使えるようにし、BGM を流し始める
  for_ [ "pointerdown", "keydown" ] \ev -> D.onDocCaptureUntil ev \_ -> do
    ok <- Snd.unlock app.sound
    when ok do
      has <- Snd.hasBgm app.sound
      s <- Ref.read app.snd
      when (not has && s.track /= "off") (Snd.setBgm app.sound s.track)
    pure ok
  -- 効果音の一覧（押すと試しに鳴る）
  putText "sfxSummary" (Tx.menu.sfxTitle (A.length Snd.sfxList))
  sfxGrid <- el "sfxGrid"
  D.setHtml sfxGrid (seg Snd.sfxList \x -> button (attr "class" "chip" <> attr "data-sfx" x.id) x.name)
  onPick "sfxGrid" "sfx" \id -> withSound app (Snd.play app.sound id true 0)
  -- BGM の曲・効果音の音色・音量：変えたらすぐ保存して、鳴っている音にも反映する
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
  for_ volumes \r -> do
    input <- el r.id
    D.on input "input" \_ -> do
      raw <- D.getValue input
      Ref.modify_ (r.set (numOf raw / 100.0)) app.snd
      putText r.out raw
      Snd.applyVolume app.sound
      saveSound app
  -- やわらかさ・効果音の音量を決めたら、試しに鳴らす
  for_ [ "softVol", "sfxVol" ] \id -> el id >>= \input -> D.on input "change" \_ ->
    withSound app (for_ previewSounds.volume \x -> Snd.play app.sound x true 0)
  -- メニューのボタンを押したときの音（スタート・再開・効果音の試聴は、それぞれの音を鳴らすので除く）
  overlay <- el "overlay"
  D.on overlay "click" \e -> do
    b <- closestN (D.target e) "button"
    for_ b \be -> do
      skip <- D.matches be "#startBtn, #resumeBtn, [data-sfx]"
      unless skip (sfx app "tap")
  renderSound app

-- ===== おじゃまの調整（遅れ・倍率は次のゲームから、自動せり上がりはすぐ効く） =====

-- | スライダーと −／＋ボタンの HTML（表から作る）
garbageHtml :: GarbageRule -> String
garbageHtml r =
  -- 1行目：名前（押すと説明が出る）と今の値、初期値に戻すボタン
  "<div class=\"vol\"><span>" <> button (attr "class" "vlabel" <> attr "data-tip" r.key) r.label <> "<output id=\"" <> r.id <> "Out\"></output>"
    <> button (attr "class" "rst" <> attr "data-reset" r.key) Tx.menu.reset <> "</span>"
    -- 説明（ふだんは隠しておく）
    <> "<div class=\"tip\" id=\"" <> r.id <> "Tip\" hidden>" <> r.desc <> "</div>"
    -- −ボタン・スライダー・＋ボタン
    <> "<div class=\"sl\">" <> btn (-r.fine) Tx.menu.minus Tx.menu.decrease
    <> "<input type=\"range\" id=\"" <> r.id <> "In\" min=\"" <> jsNum r.lo <> "\" max=\"" <> jsNum r.hi
    <> "\" step=\"" <> jsNum r.step <> "\" aria-label=\"" <> r.aria <> "\">"
    <> btn r.fine Tx.menu.plus Tx.menu.increase <> "</div></div>"
  where
  -- −／＋ボタン：data-d に、1回で変わる量（負なら減らす）を入れておく
  btn d sym word = button (attr "data-adj" r.key <> attr "data-d" (jsNum d) <> attr "aria-label" (r.fineName <> word)) sym

-- | おじゃま設定のスライダーと数字を、今の設定の値に合わせる。連続の倍率の説明には、今の値での例（2連続 +○…）を出す
renderGarbage :: App -> Effect Unit
renderGarbage app = do
  s <- Ref.read app.set
  for_ garbageRules \r -> do
    el (r.id <> "In") >>= flip D.setValue (jsNum (r.get s))
    putText (r.id <> "Out") (r.fmt (r.get s))
  let ex = Str.joinWith Tx.common.dot (map (\c -> Tx.menu.comboExample c (E.comboBonus s.comboRate c)) comboExamples)
  putText "comboTip" (comboRule.desc <> Tx.menu.comboNow ex)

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

-- | おじゃまの調整：Settings.garbageRules の表から、スライダーと −／＋ボタンの部品を作る
-- | （項目を足すときは、値を Blk.Data.Game に、設定の項目を Blk.Data.Ui の Settings と loadSettings に足して、表に1行足す）
bindGarbage :: App -> Effect Unit
bindGarbage app = do
  putHtml "garbageVols" (A.foldMap garbageHtml garbageRules)
  tipT <- Ref.new Nothing
  let
    -- 項目 r の説明だけを出し、少ししたら隠す（続けて触ったら、隠すまでの時間を測り直す）
    showTip r = do
      for_ garbageRules \q -> setHide (q.id <> "Tip") (q.key /= r.key)
      Ref.read tipT >>= traverse_ D.clearTimeout_
      t <- D.setTimeout_ tipMs (for_ garbageRules \q -> setHide (q.id <> "Tip") true)
      Ref.write (Just t) tipT
  -- スライダーを動かした・名前を押した（説明だけ）・初期値に戻した
  for_ garbageRules \r -> do
    el (r.id <> "In") >>= \input -> D.on input "input" \_ ->
      D.getValue input >>= \v -> setGarbage app r (numOf v) *> showTip r
    D.queryAll ("[data-tip=\"" <> r.key <> "\"]") >>= traverse_ \b -> D.on b "click" \_ -> showTip r
    D.queryAll ("[data-reset=\"" <> r.key <> "\"]") >>= traverse_ \b -> D.on b "click" \_ -> setGarbage app r r.def *> showTip r
  -- −／＋ボタン：押しっぱなしで続けて変わる（指とマウスのとき。キーで押したときは下の click）
  for_ garbageRules \r -> D.queryAll ("[data-adj=\"" <> r.key <> "\"]") >>= traverse_ \b -> do
    again <- newRepeater adjustRepeat
    before <- Ref.new 0.0 -- 押す前の値
    D.on b "pointerdown" \e -> when (D.mainButton e) do
      D.preventDefault e
      Ref.read app.set >>= \s -> Ref.write (r.get s) before
      d <- maybe 0.0 numOf <$> dataOf b "d"
      let go = adjust app r d *> showTip r
      go
      again.start go
    for_ [ "pointerup", "pointerleave" ] \ev -> D.on b ev \_ -> again.stop
    -- 指を置いたまま画面をスクロールした：押す前の値に戻す
    D.on b "pointercancel" \_ -> again.stop *> (Ref.read before >>= setGarbage app r)
    D.on b "contextmenu" D.preventDefault
    -- キー（Enter・Space）で押したときは pointerdown が来ないので、click で1回ぶん変える
    D.on b "click" \e -> when (D.clickCount e == 0) do
      d <- maybe 0.0 numOf <$> dataOf b "d"
      adjust app r d *> showTip r
  renderGarbage app

-- ===== 盤面の大きさ・5マスの割合 =====

-- | 盤面の大きさ：プレイ中は次のゲームから。ゲーム前ならすぐ見た目に反映
changeSize :: App -> Int -> Int -> Effect Unit
changeSize app cols rows = do
  save app "cols" (_ { cols = cols }) cols
  save app "rows" (_ { rows = rows }) rows
  -- スライダーの横の数字
  putText "colsOut" (show cols)
  putText "rowsOut" (show rows)
  -- ゲーム中でなければ、見えている盤面もすぐ作り直す
  game <- inGame app
  unless game do
    setSize app cols rows
    clearPlayers app
    layout app
  -- ゲーム中に、今の盤面と違う大きさを選んだら「最初から」で反映するという注意書きを出す。ベストはルールごとなので、記録の行も直す
  sz <- Ref.read app.size
  setHide "sizeNote" (not game || (cols == sz.cols && rows == sz.rows))
  renderRecord app

-- | 盤面の大きさのスライダーと、5マスの割合のスライダー。スライダーの範囲・刻みと「標準に戻す」の文字は、Engine の値から付ける
bindSizes :: App -> Effect Unit
bindSizes app = do
  -- スライダーの範囲は、index.html に書かずにここで付ける
  for_ [ "cols" /\ E.sizeLimits.cols, "rows" /\ E.sizeLimits.rows ] \(k /\ lim) -> do
    input <- el (k <> "In")
    D.setAttr input "min" (show lim.min)
    D.setAttr input "max" (show lim.max)
  el "ratioIn" >>= \input -> D.setAttr input "step" (show (100 / E.mixBagSize)) -- 1セット（mixBagSize 個）でぴったりの割合になる刻み
  putText "sizeReset" (Tx.menu.sizeReset E.defaultSize.cols E.defaultSize.rows)
  -- 横と縦：動かした向きだけ変えて、もう一方は今の設定のまま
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
    putText "ratioOut" (show v <> "%")
    renderRecord app
