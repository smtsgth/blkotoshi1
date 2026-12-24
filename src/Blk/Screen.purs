-- | 画面に出すもの：全体の状態（App）、いまの様子、レイアウト、拡大表示、画面の高さ、名前欄、描画。
-- | ゲームの進行は Blk.Main、メニューは Blk.Menu
module Blk.Screen where

import Prelude

import Data.Array as A
import Data.Foldable (for_, traverse_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.TraversableWithIndex (forWithIndex)
import Data.Int (ceil, floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Nullable (toMaybe, toNullable)
import Data.Number as N
import Data.String as Str
import Data.Traversable (for, traverse)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Blk.AIControl (AIParams, Ctl)
import Blk.AIControl as AC
import Blk.Dom as D
import Blk.Effects (Fx, FxOpts)
import Blk.Effects as F
import Blk.Engine (Game, Size)
import Blk.Engine as E
import Blk.Settings (Settings, closestN, dataOf, el, fixed2, intOf, jsNum, onClick, px, targetOf, upTo)
import Blk.Perf as Perf
import Blk.Look as Look
import Blk.Render as R
import Blk.Sound as Snd
import Blk.Stats (Rule)
import Blk.Stats as S
import Blk.Look (Theme)

-- ===== 調整できる値 =====

-- | 1フレームで AI が考えてよい時間(ms)。超えたら次のフレームに回す
aiBudget :: Number
aiBudget = 8.0

-- | 盤面どうしのすき間(px)
gap :: Number
gap = 10.0

-- | 盤面と HOLD・NEXT の帯の間(px)。CSS の .brow の gap と同じ
sideGap :: Number
sideGap = 6.0

-- | 1マスの大きさの下限(px)：ふつうの表示と拡大表示
minCell :: Number
minCell = 2.0

zoomMinCell :: Number
zoomMinCell = 8.0

-- | 盤面を置く枠の端の余白(px)。拡大表示の h は、名前欄などのぶんも引く
arenaPad :: { w :: Number, h :: Number }
arenaPad = { w: 24.0, h: 20.0 }

zoomPad :: { w :: Number, h :: Number }
zoomPad = { w: 24.0, h: 120.0 }

-- | 使える幅が高さのこの倍より大きいときは、名前欄を盤面の左に置く
wideRatio :: Number
wideRatio = 1.15

-- | 測った名前欄に足す余白(px)：盤面の左に置くとき（side）と、上に置くとき（top）
tagPad :: { side :: Number, top :: Number }
tagPad = { side: 10.0, top: 6.0 }

-- | 人がいるときの並べ方の選び方：ほかの盤面の大きさを P1 の lo〜hi 倍（step きざみ）で試して、
-- | P1 の1マス ×（1 + otherWeight × 倍率）がいちばん大きい並べ方にする
otherScale :: { lo :: Number, hi :: Number, step :: Number }
otherScale = { lo: 0.3, hi: 0.7, step: 0.05 }

otherWeight :: Number
otherWeight = 1.2

-- | HOLD・NEXT の帯の1単位（R.boxW）が、盤面の何マスぶんになるかの上限と、縦に残す余白（マス）
sideScale :: { max :: Number, spare :: Number }
sideScale = { max: 0.5, spare: 0.2 }

-- | HOLD・NEXT のキャンバスの下の余白(px)
sideExtra :: Number
sideExtra = 2.0

-- | HOLD・NEXT の下に「消去」「連続」の枠（約8マスぶん）が入る場所も残す
calloutUnits :: Number
calloutUnits = 8.2

-- | Firefox ではキャンバスの画素の倍率をここまでにする（スマホの Firefox はキャンバスを CPU で描いて画面へ写すので、
-- | 画素が多いと重い。ブロックの絵なので 2 倍でも見た目はほとんど変わらない）
firefoxMaxRatio :: Number
firefoxMaxRatio = 2.0

-- | 見えている範囲の高さは、min より大きく、窓の高さより slack より小さいときに使う(px)
visibleHeight :: { min :: Number, slack :: Number }
visibleHeight = { min: 120.0, slack: 2.0 }

-- | 画面の向きが変わってから、高さを測り直すまでの時間(ms)
orientationDelay :: Int
orientationDelay = 300

-- | 名前欄の文字の大きさ(px)：拡大表示（big）・小さな盤面（mini）・ふつう（normal）と、入らないときに縮める下限（min）
type FontSizes = { big :: Int, mini :: Int, normal :: Int, min :: Int }

whoFont :: FontSizes
whoFont = { big: 22, mini: 13, normal: 17, min: 9 }

subFont :: FontSizes
subFont = { big: 20, mini: 12, normal: 16, min: 10 }

-- | 観戦のとき、盤面がこの数以上なら名前欄を小さくする
watchMiniFrom :: Int
watchMiniFrom = 3

-- | 音の設定の初期値（保存してない項目はこの値）
defaultSound :: SoundSet
defaultSound = { sfx: 0.7, bgm: 0.4, soft: 0.6, track: "soyokaze", inst: "bell" }

-- | 消した行数ごとの振動
buzz :: Array (Array Int)
buzz = [ [ 0 ], [ 15 ], [ 30 ], [ 30, 40, 30 ], [ 40, 50, 40, 50, 90 ] ]

-- | そのほかの振動：おじゃまがせり上がったとき、勝ったとき、負けた（終わった）とき
vibes :: { garbage :: Array Int, win :: Array Int, lose :: Array Int }
vibes = { garbage: [ 40 ], win: [ 40, 60, 40 ], lose: [ 200 ] }

-- ===== 状態 =====

-- | 音の設定（soft：効果音のやわらかさ 0〜1）
type SoundSet = { sfx :: Number, bgm :: Number, soft :: Number, track :: String, inst :: String }

type Player = { i :: Int, game :: Ref Game, human :: Boolean, fx :: Fx, ai :: Ref (Maybe Ctl), rank :: Ref (Maybe Int) }

-- | 盤面ごとのキャンバス
-- | layer：盤面の止まっている部分の作り置き（R.drawBoard が使う）
type View = { cv :: D.Element, side :: D.Element, ctx :: Maybe D.Ctx, sctx :: Maybe D.Ctx, cell :: Number, u :: Number, layer :: Ref (Maybe R.Layer) }

type ZView = { ctx :: D.Ctx, sctx :: Maybe D.Ctx, cell :: Number, u :: Number, layer :: Ref (Maybe R.Layer) }

-- | 前に描いたときの様子。変わっていなければ描き直さない（描くのがいちばん重いため）
type Painted = { g :: Maybe Game, busy :: Boolean, tag :: String }

-- | いまのゲームの決まりごと（mode は1人のときだけ。対戦は "vs"）
type Match = { n :: Int, mode :: String, target :: Int, rule :: Rule }

-- | アプリ全体の状態。どれも Ref（あとから書き換えられる箱）で、Main・Menu・描画が同じものを共有する
type App =
  { set :: Ref Settings -- メニューの設定（人数・ブロックの種類・見た目など。localStorage に保存）
  , fxo :: Ref FxOpts -- 演出の設定
  , snd :: Ref SoundSet -- 音の設定
  , ais :: Ref (Array AIParams) -- 各 CPU の設定（P1 から順）
  , stats :: Ref S.Data -- 成績
  , theme :: Ref Theme -- 今の色のテーマ
  , sound :: Snd.Sound -- 音を鳴らす部品
  , attack :: F.AttackFx -- おじゃまを送る演出
  , players :: Ref (Array Player) -- 今のゲームのプレイヤー（ゲーム中以外は空）
  , views :: Ref (Array View) -- 盤面ごとのキャンバス（人数ぶん）
  , zoomIdx :: Ref (Maybe Int) -- 拡大表示している盤面の番号（出していなければ Nothing）
  , zoomViews :: Ref (Array ZView) -- 拡大表示用のキャンバス
  , painted :: Ref (Array (Maybe Painted)) -- 盤面ごとに、前に描いたときの様子（paint が変化の有無を見る）
  , zpainted :: Ref (Array (Maybe Painted)) -- 拡大表示用の同じもの
  , running :: Ref Boolean -- ゲーム中か（一時停止中も true）
  , paused :: Ref Boolean -- 一時停止中か
  , last :: Ref Number -- 前のフレームの時刻（経過時間を出すため）
  , editing :: Ref Int -- AI の調整画面で、どの CPU を編集中か
  , elapsed :: Ref Number -- 対戦の経過時間（自動せり上がりの判定用）
  , rushT :: Ref Number -- おじゃまタイム（自動せり上がり）の、前回のせり上がりからの時間（0 は、まだ始まっていない）
  , match :: Ref (Maybe Match) -- いまのゲームの決まりごと
  , playTime :: Ref Number -- プレイ時間(ms)（成績・タイム用）
  , size :: Ref Size -- 盤面の大きさ
  , clearArmed :: Ref Number -- 「成績をすべて消す」を1回押した時刻（3秒以内にもう一度押すと消える）
  , lastTag :: Ref String -- 前に測った P1 の名前欄の幅×高さ（変わったときだけ配置し直す）
  -- | 配置のために名前欄を測っている間は、文字を縮めずにいちばん大きい文字で入れる
  , measuring :: Ref Boolean
  -- | 窓の高さ（winH）と、見えている範囲の上の位置・高さ（アプリ内表示の調整用。applyAppHeight が読む）
  , vis :: Ref { winH :: Number, top :: Number, h :: Number }
  }

-- ===== いまの様子 =====

-- | i 番目の CPU の設定（なければ「ふつう」）
aiCfg :: App -> Int -> Effect AIParams
aiCfg app i = Ref.read app.ais <#> \a -> fromMaybe (AC.makeConfig AC.defaultPreset) (A.index a i)

-- | i 番目の CPU の強さの名前（プリセット名か「カスタム」）
aiLabel :: App -> Int -> Effect String
aiLabel app i = AC.presetName <$> aiCfg app i

-- | i 番目の枠が人か（P1 だけ人にできる）
isHumanSlot :: Settings -> Int -> Boolean
isHumanSlot s i = i == 0 && s.p1 == "human"

-- | ゲーム中か（一時停止中を含む）
inGame :: App -> Effect Boolean
inGame app = (||) <$> Ref.read app.running <*> Ref.read app.paused

-- | 画面に出す盤面の数（ゲーム中はそのゲームの人数、メニューのときは選んでいる人数）
shownCount :: App -> Effect Int
shownCount app = do
  g <- inGame app
  ps <- Ref.read app.players
  s <- Ref.read app.set
  pure if g && not (A.null ps) then A.length ps else s.count

-- | 人が操作する盤面があるか（なければ AI 観戦の画面にする）
hasHuman :: App -> Effect Boolean
hasHuman app = do
  g <- inGame app
  ps <- Ref.read app.players
  s <- Ref.read app.set
  pure case A.head ps of
    Just p | g -> p.human
    _ -> s.p1 == "human"

-- | i 番目のプレイヤーが人か
humanAt :: App -> Int -> Effect Boolean
humanAt app i = do
  ps <- Ref.read app.players
  s <- Ref.read app.set
  pure case A.index ps i of
    Just p -> p.human
    Nothing -> isHumanSlot s i

-- | 名前欄に出す名前（人は「あなた」、CPU は P1〜）
nameOf :: App -> Int -> Effect String
nameOf app i = humanAt app i <#> \h -> if h then "あなた" else "P" <> show (i + 1)

-- | HOLD の枠の数（ゲーム中はそのゲームの値、そうでなければ設定の値）
holdCount :: App -> Effect Int
holdCount app = do
  ps <- Ref.read app.players
  case A.head ps of
    Just p -> _.cfg.holdCount <$> Ref.read p.game
    Nothing -> _.hold <$> Ref.read app.set

-- | 今のブロックの見た目（4マス用）
skinNow :: App -> Effect Look.Skin
skinNow app = Look.skinById <<< _.skin <$> Ref.read app.set

-- | 5マスのブロックの見た目を、設定から反映する
applySkin5 :: App -> Effect Unit
applySkin5 app = do
  s <- Ref.read app.set
  Look.setPentoSkin (A.find (\k -> k.id == s.skin5) Look.skins)

-- | 効果音を鳴らす（間引きあり）
sfx :: App -> String -> Effect Unit
sfx app name = Snd.play app.sound name false 0

-- | 振動（設定でオンのときだけ）
vibrate :: App -> Array Int -> Effect Unit
vibrate app p = do
  o <- Ref.read app.fxo
  when o.vibe (D.vibrate p)

-- | 音を鳴らす相手：人が操作する盤面。全員 AI のときは拡大中の盤面（なければ P1）
heard :: App -> Player -> Effect Boolean
heard app p
  | p.human = pure true
  | otherwise = do
      ps <- Ref.read app.players
      z <- Ref.read app.zoomIdx
      pure (not (maybe false _.human (A.head ps)) && p.i == fromMaybe 0 z)

-- | 名前欄に出すモード（ゲーム中はそのゲームの決まり、始まる前はメニューで選んでいるもの）
viewMode :: App -> Effect { mode :: String, target :: Int }
viewMode app = do
  ps <- Ref.read app.players
  m <- Ref.read app.match
  s <- Ref.read app.set
  pure case m of
    Just x | not (A.null ps) -> { mode: x.mode, target: x.target }
    _ -> if s.count == 1 then { mode: s.mode, target: targetOf s s.mode } else { mode: "vs", target: 0 }

-- ===== レイアウト =====

-- | HOLD・NEXT の帯の幅を、盤面1マスの何倍にするか（縦に入りきるよう小さくする）
sideRatio :: App -> Number -> Effect Number
sideRatio app units = do
  sz <- Ref.read app.size
  pure (R.boxW * min sideScale.max ((toNumber sz.rows - sideScale.spare) / (units + calloutUnits)))

-- | 盤面の部品（名前欄・キャンバス・消去の枠）を、人数ぶんの数にそろえる。2人目以降は HTML を足して作る
buildPanes :: App -> Int -> Effect Unit
buildPanes app n = do
  vs <- Ref.read app.views
  unless (A.length vs == n) do
    D.queryAll ".pane.extra" >>= traverse_ D.remove
    arena <- el "arena"
    D.appendHtml arena $ A.foldMap
      ( \k ->
          let
            s = show (k + 1)
          in
            "\n    <section class=\"pane extra\" data-i=\"" <> s <> "\">\n"
              <> "      <div class=\"tag\"><div class=\"nm\"><span class=\"who\" id=\"who" <> s <> "\"></span><span class=\"lvb\" id=\"lv" <> s <> "\"></span></div><span class=\"sub\" id=\"sub" <> s <> "\"></span></div>\n"
              <> "      <div class=\"brow\"><canvas id=\"cv" <> s <> "\" aria-label=\"P" <> show (k + 2) <> "の盤面\"></canvas><canvas id=\"side" <> s <> "\" class=\"side\" hidden></canvas></div>\n"
              <> "      <div class=\"callout\" id=\"co" <> s <> "\" aria-live=\"polite\"></div>\n"
              <> "    </section>"
      )
      (upTo 0 (n - 2))
    views <- for (upTo 0 (n - 1)) \i -> do
      cv <- el (if i > 0 then "cv" <> show i else "p1")
      side <- el ("side" <> show i)
      layer <- Ref.new Nothing
      pure { cv, side, ctx: Nothing, sctx: Nothing, cell: 0.0, u: 0.0, layer }
    Ref.write views app.views

-- | 名前欄の大きさ。横長の画面では盤面の左に置くので幅（tw）を、そうでなければ上に置くので高さ（th）を使う（使わないほうは0）
type TagSize = { th :: Number, tw :: Number }

-- | 盤面の並べ方。kind は "side"（P1 を大きくして、ほかは右に縦並び）、"below"（下に横並び）、""（全員同じ大きさ）。
-- | m は P1 以外の盤面の数、cols は全員同じ大きさのときの列の数
type Plan = { kind :: String, m :: Int, cols :: Int }

-- | 並べ方の計算に使う値：盤面の数 n と人がいるか、使える広さ w×h、盤面の大きさ cols×rows（マス）、
-- | HOLD・NEXT の帯の幅 f（盤面1マスの何倍か。帯が無ければ0）と盤面との間 sg、名前欄の大きさ（P1 は big、ほかは small）
type Space =
  { n :: Int, human :: Boolean, w :: Number, h :: Number, cols :: Number, rows :: Number, f :: Number, sg :: Number
  , big :: TagSize, small :: TagSize }

-- | 盤面の並べ方を決める：全員を1画面に収め（スクロールしない）、盤面ごと（番号順）の1マスの大きさも出す（計算だけで、画面には触れない）
-- | 人が操作するとき：P1 を大きく、ほかは右に縦並び か 下に横並び（P1 が大きくなるほう）
-- | 全員 AI のとき　：全員を同じ大きさで、いちばん大きく映る列の数で並べる
choosePlan :: Space -> { plan :: Plan, cells :: Array Number }
choosePlan { n, human, w, h, cols, rows, f, sg, big, small } =
  if n == 1 then { plan: { kind: "", m: 0, cols: 1 }, cells: [ fitIn w h big ] }
  else if human then
    let
      b = fromMaybe { kind: "side", c: minCell, s: minCell, score: 0.0 } (search otherScale.lo Nothing)
    in
      { plan: { kind: b.kind, m, cols: 1 }, cells: A.cons b.c (A.replicate (n - 1) b.s) }
  else { plan: { kind: "", m: 0, cols: allAI.cols }, cells: A.replicate n allAI.s }
  where
  -- 盤面＋HOLD・NEXT＋名前欄が ww×hh に入る1マスの大きさ
  fitIn ww hh t = max minCell (min ((hh - t.th) / rows) ((ww - sg - t.tw) / (cols + f)))
  m = n - 1
  l = cols + f
  mf = toNumber m
  -- ほかの盤面の大きさを P1 の k 倍として、k を変えながら一番よい並べ方を探す（P1 を優先、ほかも見やすく）
  search k best
    | k > otherScale.hi + otherScale.step / 2.0 = best -- きざみの端数（0.7000000000000001 など）も含める
    | otherwise =
        let
          -- 案A：右に縦並び
          cA = min (min ((w - 2.0 * sg - big.tw - small.tw - gap) / ((1.0 + k) * l)) ((h - big.th) / rows))
            (((h - (mf - 1.0) * gap) / mf - small.th) / (k * rows))
          -- 案B：下に横並び
          cB = min (min ((w - big.tw - sg) / l) (((w - (mf - 1.0) * gap) / mf - small.tw - sg) / (k * l)))
            ((h - big.th - small.th - gap) / ((1.0 + k) * rows))
          -- P1 の大きさを主に、ほかの盤面も見える大きさになるよう評価する
          pick b (kind /\ c) =
            let
              score = c * (1.0 + otherWeight * k)
            in
              if c > 0.0 && maybe true (\x -> score > x.score) b then Just { kind, c, s: c * k, score } else b
        in
          search (k + otherScale.step) (A.foldl pick best [ "side" /\ cA, "below" /\ cB ])
  -- 全員 AI：列の数を1〜n で試し、いちばん大きく映るものを選ぶ
  allAI = A.foldl
    ( \b c ->
        let
          r = ceil (toNumber n / toNumber c)
          v = fitIn ((w - toNumber (c - 1) * gap) / toNumber c) ((h - toNumber (r - 1) * gap) / toNumber r) small
        in
          if v > b.s then { s: v, cols: c } else b
    )
    { s: 0.0, cols: 1 }
    (upTo 1 n)

-- | 盤面の部品の中の名前欄（.tag）の大きさを測る
tagSize :: Boolean -> Maybe D.Element -> Effect TagSize
tagSize wide pane = do
  tag <- maybe (pure Nothing) (\p -> toMaybe <$> D.queryIn p ".tag") pane
  case tag of
    Nothing -> pure { th: 0.0, tw: 0.0 }
    Just te
      | wide -> D.offsetWidth te <#> \x -> { th: 0.0, tw: x + tagPad.side }
      | otherwise -> D.offsetHeight te <#> \x -> { th: x + tagPad.top, tw: 0.0 }

-- | 決めた並べ方どおりに、盤面の部品を格子（arena の grid）に置く
placePanes :: D.Element -> Plan -> Array (Maybe D.Element) -> Effect Unit
placePanes arena plan panes = for_ (join (A.head panes)) \mainEl -> do
  let others = A.mapMaybe identity (A.drop 1 panes)
  case plan.kind of
    "side" -> do
      D.setStyle arena "gridTemplateColumns" "auto auto"
      D.setStyle mainEl "gridColumn" "1"
      D.setStyle mainEl "gridRow" ("1 / span " <> show plan.m)
      for_ others \p -> D.setStyle p "gridColumn" "2"
    "below" -> do
      D.setStyle arena "gridTemplateColumns" ("repeat(" <> show plan.m <> ", auto)")
      D.setStyle mainEl "gridColumn" "1 / -1"
      D.setStyle mainEl "gridRow" ""
      for_ others \p -> D.setStyle p "gridColumn" ""
    _ -> do
      D.setStyle arena "gridTemplateColumns" ("repeat(" <> show plan.cols <> ", auto)")
      D.setStyle mainEl "gridColumn" ""
      D.setStyle mainEl "gridRow" ""
      for_ others \p -> D.setStyle p "gridColumn" ""

-- | 画面の配置を決める。小さな盤面の名前欄は、文字を小さくした「mini」にして場所をとらないようにする。
-- | 流れ：①盤面の数・人の有無を調べる ②名前欄の大きさを測る（文字を最大にして測るので、前の配置に左右されない）
-- | ③使える幅 w×高さ h に入る並べ方と1マスの大きさを選ぶ（choosePlan） ④部品とキャンバスを置いて、画素にそろえて描き直す。
-- | 縦長の画面と横長の画面（wide）で、名前欄の置き場所（上／左）が変わる
layout :: App -> Effect Unit
layout app = do
  n <- shownCount app
  buildPanes app n
  human <- hasHuman app
  bodyEl <- D.body
  D.toggleClass bodyEl "watch" (not human)
  D.toggleClass bodyEl "multi" (n > 1)
  vm <- viewMode app
  subEl <- el "subtitle"
  D.setText subEl (if not human then "AI観戦中・盤面をタップで拡大" else if n > 1 then "相手の盤面をタップで拡大" else S.modeLabel vm.mode vm.target)
  arena <- el "arena"
  w <- (_ - arenaPad.w) <$> D.clientWidth arena -- 余白と枠線のぶんを引く
  h <- (_ - arenaPad.h) <$> D.clientHeight arena
  s <- Ref.read app.set
  sz <- Ref.read app.size
  hc <- holdCount app
  let
    cols = toNumber sz.cols
    rows = toNumber sz.rows
    units = R.sideUnits s.next hc
    hasSide = units /= 0.0
  f <- if hasSide then sideRatio app units else pure 0.0
  let
    sg = if hasSide then sideGap else 0.0
    -- 横に広く縦が短い画面（スマホの横向きなど）では、名前欄を盤面の左に置いて、縦を盤面に使う
    wide = w > h * wideRatio
  D.toggleClass bodyEl "wide" wide

  -- どの盤面を小さな名前欄にするか決めてから、名前欄の実際の大きさを測る（文字の大きさの設定で変わるため）
  views0 <- Ref.read app.views
  panes <- for views0 \v -> D.closest v.cv ".pane" <#> toMaybe
  let mini = isMini n human
  forWithIndex_ panes \i p -> for_ p \pe -> D.toggleClass pe "mini" (mini i)
  -- 中身を入れてから測る。文字はいちばん大きいままで測る（今の幅に合わせて縮めた大きさで測ると、
  -- 前の配置しだいで結果が変わり、盤面の幅が揺れるため）
  Ref.write true app.measuring
  forWithIndex_ views0 \i _ -> setTagFor app i false
  Ref.write false app.measuring
  big <- tagSize wide (join (A.index panes 0))
  small <- if n > 1 then tagSize wide (join (A.index panes 1)) else pure big
  let res = choosePlan { n, human, w, h, cols, rows, f, sg, big, small }
  placePanes arena res.plan panes

  dpr <- D.pixelRatio
  views <- for (A.mapWithIndex (\i v -> i /\ v) views0) \(i /\ v) -> do
    let
      -- 画面に入る大きさを優先。1マスは画素の整数倍にする（1.25倍などで、マスの境目が画素の途中にならないように）
      cell = max minCell (N.floor (fromMaybe minCell (A.index res.cells i) * dpr) / dpr)
      u = if hasSide then cell * f / R.boxW else 0.0
    ctx <- D.sizeOpaque (D.toCanvas v.cv) (cols * cell) (rows * cell)
    D.setHidden v.side (not hasSide)
    sctx <- if hasSide then Just <$> D.sizeCanvas (D.toCanvas v.side) (R.sideWidth u) (units * u + sideExtra) else pure Nothing
    -- 列の幅は「盤面＋HOLD・NEXT」に固定する（名前欄が長くても列が広がって画面からはみ出さないように）
    for_ (join (A.index panes i)) \p ->
      D.setStyle p "width" (if wide then "" else px (cols * cell + (if hasSide then sg + R.sideWidth u else 0.0)))
    co <- D.byIdN ("co" <> show i)
    placeCallout app (toMaybe co) cell u hasSide
    pure v { ctx = Just ctx, sctx = sctx, cell = cell, u = u }
  Ref.write views app.views
  -- キャンバスの位置が画素の途中（1.25倍で 784.32 など）にならないよう、ずれを打ち消す
  for_ views \v -> snapToPixel dpr v.cv *> when (isJust v.sctx) (snapToPixel dpr v.side)
  -- 枠が変わったので文字の大きさを測り直す
  D.queryAll "[data-fit]" >>= traverse_ \e -> D.setText e "" *> D.clearCache e *> D.setData e "shape" ""
  layoutZoom app
  draw app

-- | 枠の大きさや名前欄の高さが変わったら（画面の向き、文字の読み込みや文字の大きさの設定）配置し直す
watchLayout :: App -> Effect Unit
watchLayout app = do
  el "arena" >>= \arena -> D.onResizeObs arena (layout app)
  p1 <- el "p1"
  pane0 <- D.closest p1 ".pane"
  for_ (toMaybe pane0) \pe -> D.queryIn pe ".tag" >>= \tn -> for_ (toMaybe tn) \tag ->
    D.onResizeObs tag do
      w <- D.offsetWidth tag
      h <- D.offsetHeight tag
      let key = jsNum w <> "x" <> jsNum h
      lastKey <- Ref.read app.lastTag
      unless (key == lastKey) (Ref.write key app.lastTag *> layout app)
  D.fontsReady (F.clearTextCache *> R.clearLabelCache *> layout app)

-- | 要素の位置を画素に合わせる（ずれたまま重ねると、ブラウザが絵を半画素ずらして描き、文字や線がぼやける）
snapToPixel :: Number -> D.Element -> Effect Unit
snapToPixel dpr e = do
  D.setStyle e "translate" ""
  r <- D.rect e
  let
    snap x = N.round (x * dpr) / dpr - x
    dx = snap r.left
    dy = snap r.top
  when (dx /= 0.0 || dy /= 0.0) (D.setStyle e "translate" (jsNum dx <> "px " <> jsNum dy <> "px"))

-- ===== 拡大表示：全員の盤面を横に並べ、左右にスクロールして切り替える =====

buildZoom :: App -> Effect Unit
buildZoom app = do
  ps <- Ref.read app.players
  z <- el "zpages"
  D.setHtml z $ A.foldMap
    ( \p ->
        let
          s = show p.i
        in
          "\n    <section class=\"zpage\" data-i=\"" <> s <> "\">\n"
            <> "      <div class=\"tag\"><div class=\"nm\"><span class=\"who\" id=\"zwho" <> s <> "\"></span><span class=\"lvb\" id=\"zlv" <> s <> "\"></span></div><span class=\"sub\" id=\"zsub" <> s <> "\"></span></div>\n"
            <> "      <div class=\"brow\"><canvas id=\"zcv" <> s <> "\" aria-label=\"P" <> show (p.i + 1) <> "の盤面（拡大）\"></canvas><canvas id=\"zside" <> s <> "\" class=\"side\" hidden></canvas></div>\n"
            <> "      <div class=\"callout\" id=\"zco" <> s <> "\"></div>\n"
            <> "    </section>"
    )
    ps

layoutZoom :: App -> Effect Unit
layoutZoom app = Ref.read app.zoomIdx >>= case _ of
  Nothing -> pure unit
  Just zi -> do
    z <- el "zpages"
    s <- Ref.read app.set
    sz <- Ref.read app.size
    hc <- holdCount app
    let
      units = R.sideUnits s.next hc
      hasSide = units /= 0.0
      cols = toNumber sz.cols
      rows = toNumber sz.rows
    f <- if hasSide then sideRatio app units else pure 0.0
    w <- (_ - zoomPad.w) <$> D.clientWidth z
    h <- (_ - zoomPad.h) <$> D.clientHeight z
    let cell = max zoomMinCell (N.floor (min (h / rows) ((w - (if hasSide then sideGap else 0.0)) / (cols + f))))
    ps <- Ref.read app.players
    zv <- for ps \p -> do
      let u = cell * f / R.boxW
      cv <- el ("zcv" <> show p.i)
      ctx <- D.sizeOpaque (D.toCanvas cv) (cols * cell) (rows * cell)
      side <- el ("zside" <> show p.i)
      D.setHidden side (not hasSide)
      sctx <- if hasSide then Just <$> D.sizeCanvas (D.toCanvas side) (R.sideWidth u) (units * u + sideExtra) else pure Nothing
      co <- D.byIdN ("zco" <> show p.i)
      placeCallout app (toMaybe co) cell u hasSide
      layer <- Ref.new Nothing
      pure { ctx, sctx, cell, u, layer }
    Ref.write zv app.zoomViews
    cw <- D.clientWidth z
    D.setScrollLeft z (toNumber zi * cw)

-- | i 番目の盤面を拡大表示する（全員の盤面を横に並べ、i 番目が見える位置にする）
openZoom :: App -> Int -> Effect Unit
openZoom app i = do
  ps <- Ref.read app.players
  when (isJust (A.index ps i)) do
    Ref.write (Just i) app.zoomIdx
    buildZoom app
    el "zoom" >>= flip D.setHidden false
    layoutZoom app
    showZoomPos app
    draw app

-- | 拡大表示を閉じる（拡大用のキャンバスも捨てる）
closeZoom :: App -> Effect Unit
closeZoom app = do
  Ref.write Nothing app.zoomIdx
  el "zoom" >>= flip D.setHidden true
  Ref.write [] app.zoomViews
  el "zpages" >>= flip D.setHtml ""

-- | 拡大表示の「n / 人数」と、前へ・次への矢印の有効・無効を更新する
showZoomPos :: App -> Effect Unit
showZoomPos app = do
  zi <- fromMaybe 0 <$> Ref.read app.zoomIdx
  n <- A.length <$> Ref.read app.players
  el "zpos" >>= flip D.setText (show (zi + 1) <> " / " <> show n)
  el "zprev" >>= flip D.setDisabled (zi <= 0)
  el "znext" >>= flip D.setDisabled (zi >= n - 1)

-- | 拡大表示を d 枚ぶん左右に切り替える（横スクロールを動かす。動きを減らす設定のときはなめらかに動かさない）
goZoom :: App -> Int -> Effect Unit
goZoom app d = do
  zi <- fromMaybe 0 <$> Ref.read app.zoomIdx
  n <- A.length <$> Ref.read app.players
  z <- el "zpages"
  cw <- D.clientWidth z
  reduce <- D.reducedMotion
  let i = max 0 (min (n - 1) (zi + d))
  D.scrollToLeft z (toNumber i * cw) (not reduce)

-- | 拡大表示の操作：盤面のタップで開き（自分が操作している盤面は除く）、拡大中はタップで戻る。
-- | 前へ・次への矢印、横スクロール、左右キーと Esc で切り替える
bindZoom :: App -> Effect Unit
bindZoom app = do
  -- 盤面をタップすると拡大（観戦用。人が操作している盤面は拡大しない）
  arena <- el "arena"
  D.on arena "click" \e -> do
    let t = D.target e
    inZoom <- closestN t "#zoom"
    onSide <- closestN t ".side"
    pane <- closestN t ".pane"
    case inZoom, onSide, pane of
      Just _, _, _ -> closeZoom app
      _, Just _, _ -> pure unit -- HOLD・NEXT の帯は拡大しない
      _, _, Just pe -> do
        i <- maybe 0 intOf <$> dataOf pe "i"
        ps <- Ref.read app.players
        unless (maybe false _.human (A.index ps i)) (openZoom app i)
      _, _, _ -> pure unit
  zpages <- el "zpages"
  D.on zpages "click" \e -> closestN (D.target e) ".zpage" >>= \z -> when (isJust z) (closeZoom app) -- 盤面をタップで閉じる
  onClick "zclose" (closeZoom app)
  onClick "zprev" (goZoom app (-1))
  onClick "znext" (goZoom app 1)
  D.onPassive zpages "scroll" \_ -> do
    sl <- D.getScrollLeft zpages
    cw <- D.clientWidth zpages
    zi <- Ref.read app.zoomIdx
    ps <- Ref.read app.players
    let i = floor (N.round (sl / cw))
    case zi of
      Just z | i /= z && isJust (A.index ps i) -> Ref.write (Just i) app.zoomIdx *> showZoomPos app
      _ -> pure unit
  -- 拡大中、自分が操作していなければ左右キーで切り替え（ゲームのキーより先に受け取る）
  D.onDoc "keydown" \e -> do
    zi <- Ref.read app.zoomIdx
    ps <- Ref.read app.players
    when (isJust zi && not (maybe false _.human (A.head ps))) do
      case D.key e of
        "ArrowLeft" -> goZoom app (-1)
        "ArrowRight" -> goZoom app 1
        "Escape" -> closeZoom app *> D.stopImmediate e -- 一時停止まではしない
        _ -> pure unit

-- ===== 画面の高さ =====
-- | アプリの中の表示では、ページを入れる枠が「実際に見えている範囲」より高いことがある
-- | （窓の高さを測っても枠の高さしか分からない）。そこで、ページ全体を覆う見えない目印を置き、
-- | 画面に実際に映っている部分の大きさを調べて、ゲームをその範囲に収める
-- | 見えている範囲の高さ（--app-h）と上の位置（--app-top）を CSS の変数に入れる。画面の配置はこの変数で決まる
applyAppHeight :: App -> Effect Unit
applyAppHeight app = do
  v <- Ref.read app.vis
  let
    known = v.h > visibleHeight.min && v.h < v.winH - visibleHeight.slack -- 見えている範囲が分かればそちらを使う
    h = if known then v.h else v.winH
    top = if known then v.top else 0.0
  when (h > 0.0) (D.rootVar "--app-h" (show (floor (N.round h)) <> "px"))
  D.rootVar "--app-top" (show (floor (N.round top)) <> "px")

-- | 窓の高さを測り直して、applyAppHeight でゲームの高さを合わせ直す
fitAppHeight :: App -> Effect Unit
fitAppHeight app = do
  h <- D.viewportHeight
  Ref.modify_ (_ { winH = h }) app.vis
  applyAppHeight app

-- | 窓の大きさや向きが変わるたびに、ゲームの高さを合わせ直す
bindAppHeight :: App -> Effect Unit
bindAppHeight app = do
  fitAppHeight app
  D.onWindow "resize" (fitAppHeight app)
  D.onViewportResize (fitAppHeight app)
  D.onWindow "orientationchange" (void (D.setTimeout_ orientationDelay (fitAppHeight app)))
  D.watchVisible \top h -> do
    Ref.modify_ (_ { top = top, h = h }) app.vis
    applyAppHeight app

-- ===== 名前欄 =====

-- | 盤面の大きさ（big・mini）に合った文字の大きさ
fontFor :: FontSizes -> Boolean -> Boolean -> Int
fontFor f big mini = if big then f.big else if mini then f.mini else f.normal

-- | 数字が枠からはみ出すときは、入るまで文字を小さくする
fitText :: Boolean -> D.Element -> String -> Int -> Int -> Effect Unit
fitText measuring e text mx lo = do
  D.setData e "fit" "1"
  if measuring then D.setText e text *> D.setStyle e "fontSize" (show mx <> "px")
  else do
    cur <- D.getText e
    unless (cur == text) do
      D.setText e text
      shrink e mx lo

-- | 数字だけが変わったときは測り直さない（数字はどれも同じ幅（tabular-nums）なので、はみ出し方は変わらない。
-- | 測ると画面の配置計算が毎回走って重い。得点は落とすたびに変わるため）
fitHTML :: Boolean -> D.Element -> String -> Int -> Int -> Effect Unit
fitHTML measuring e html mx lo = do
  D.setData e "fit" "1"
  if measuring then D.clearCache e *> D.setData e "shape" "" *> D.setHtml e html *> D.setStyle e "fontSize" (show mx <> "px")
  else do
    changed <- D.setHtmlCached e html
    when changed do
      let shape = digitShape html
      old <- D.getData e "shape"
      unless (old == toNullable (Just shape)) do
        D.setData e "shape" shape
        shrink e mx lo

-- | 数字をすべて 0 にした形（幅が変わりうるかを見る）
digitShape :: String -> String
digitShape = Str.fromCodePointArray <<< map (\c -> if c >= Str.codePointFromChar '0' && c <= Str.codePointFromChar '9' then Str.codePointFromChar '0' else c) <<< Str.toCodePointArray

shrink :: D.Element -> Int -> Int -> Effect Unit
shrink e size lo = do
  D.setStyle e "fontSize" (show size <> "px")
  sw <- D.scrollWidth e
  cw <- D.clientWidth e
  when (sw > cw && size > lo) (shrink e (size - 1) lo)

setTagFor :: App -> Int -> Boolean -> Effect Unit
setTagFor app i big = do
  let pre = if big then "z" else ""
  who <- el (pre <> "who" <> show i)
  sub <- el (pre <> "sub" <> show i)
  lv <- el (pre <> "lv" <> show i)
  setTag app i who sub big lv

-- | 盤面の上の表示：1行目に名前と AI の強さ（右にレベルと落ちる速さ）、2行目に得点、3行目に行数（順位が決まったら得点の前に順位）
setTag :: App -> Int -> D.Element -> D.Element -> Boolean -> D.Element -> Effect Unit
setTag app i who sub big lvEl = do
  ps <- Ref.read app.players
  human <- humanAt app i
  pane <- toMaybe <$> D.closest who ".pane"
  mini <- if big then pure false else maybe (pure false) (\p -> D.hasClass p "mini") pane
  nm <- nameOf app i
  label <- aiLabel app i
  measuring <- Ref.read app.measuring
  fitText measuring who (if human then nm else nm <> "・" <> label) (fontFor whoFont big mini) whoFont.min
  g <- for (A.index ps i) \p -> Ref.read p.game
  rank <- maybe (pure Nothing) (\p -> Ref.read p.rank) (A.index ps i)
  pt <- Ref.read app.playTime
  m <- viewMode app
  -- 中身は数字と決まった文字だけ（入力された文字は入らない）。始まる前は 0 を出して、名前欄の高さを変えない
  -- 一人用のモードでは、ライン：タイムと残りの行数、時間：得点と残り時間
  let
    rk = maybe "" (\r -> "<b class=\"rank\">" <> show r <> "位</b>") rank
    score = "<div class=\"r\">" <> rk <> "<span>得点</span><b>" <> S.num (maybe 0 _.score g) <> "</b></div>"
    lines = "<div class=\"r\"><span>行数</span><b>" <> S.num (maybe 0 _.lines g) <> "</b></div>"
    time = if isJust g then pt else 0.0
    html = case m.mode of
      "sprint" -> "<div class=\"r\"><span>タイム</span><b>" <> S.fmtTime time 1 <> "</b></div>"
        <> "<div class=\"r\"><span>行数</span><b>" <> S.num (maybe 0 _.lines g) <> "<small>/" <> show m.target <> "</small></b></div>"
      "ultra" -> score <> "<div class=\"r\"><span>残り</span><b>" <> S.fmtTime (S.ultraLimit m.target - time) 1 <> "</b></div>"
      _ -> score <> lines
  fitHTML measuring sub html (fontFor subFont big mini) subFont.min
  -- 名前の行の右：レベルと、1段落ちるのにかかる時間（落ちる速さ）
  let lv = "Lv<b>" <> show (maybe 1 _.level g) <> "</b><small>" <> fixed2 (maybe (E.speedAt 1) E.speed g / 1000.0) <> "秒/段</small>"
  void (D.setHtmlCached lvEl lv)

-- | 盤面の画面上の位置（拡大表示中は、見えている拡大した盤面）
boardRect :: App -> Int -> Effect D.Rect
boardRect app i = do
  z <- Ref.read app.zoomIdx
  zc <- if isJust z then toMaybe <$> D.byIdN ("zcv" <> show i) else pure Nothing
  case zc of
    Just e -> D.rect e
    Nothing -> do
      vs <- Ref.read app.views
      maybe (pure { left: 0.0, top: 0.0, width: 0.0, height: 0.0 }) (\v -> D.rect v.cv) (A.index vs i)

-- ===== 消した行数と連続回数 =====
-- | 消したときだけ、盤面の右下（HOLD・NEXT と同じ列、同じ幅）に演出つきで出す。HOLD・NEXT が無いときは出さない

callout :: Int -> Int -> Int -> Effect Unit
callout i cleared combo = do
  let
    html = "<div class=\"lbl\">消去</div><div class=\"box" <> (if cleared >= E.tetrisLines then " hot" else "") <> "\"><b>×" <> show cleared <> "</b></div>"
      <> (if combo >= E.comboFrom then "<div class=\"lbl\">連続</div><div class=\"box hot\"><b>" <> show combo <> "</b></div>" else "")
  els <- A.mapMaybe toMaybe <$> traverse D.byIdN [ "co" <> show i, "zco" <> show i ]
  for_ els \e -> do
    hidden <- D.getHidden e
    unless hidden do
      D.setHtml e html
      -- アニメーションを最初からやり直す：同じ動きで名前だけ違う show と show2 を入れ替える
      -- （前は class を外して配置を計算させてから付け直していたが、消すたびに配置の計算が走って重かった）
      a <- D.hasClass e "show"
      D.toggleClass e "show" (not a)
      D.toggleClass e "show2" a

placeCallout :: App -> Maybe D.Element -> Number -> Number -> Boolean -> Effect Unit
placeCallout app me cell u hasSide = for_ me \e -> do
  par <- D.parent e
  row <- toMaybe <$> D.queryIn par ".brow" -- 盤面の位置を基準にする（拡大表示では中央寄せのため）
  D.setHidden e (not (hasSide && isJust row))
  for_ row \r -> when hasSide do
    sz <- Ref.read app.size
    D.setVar e "--u" (px u)
    ol <- D.offsetLeft r
    ot <- D.offsetTop r
    ph <- D.clientHeight par
    D.setStyle e "left" (px (ol + toNumber sz.cols * cell + sideGap))
    D.setStyle e "top" ""
    D.setStyle e "bottom" (px (ph - (ot + toNumber sz.rows * cell))) -- 盤面の下端にそろえる
    D.setStyle e "width" (px (R.sideWidth u))

resetCallouts :: Effect Unit
resetCallouts = D.queryAll ".callout" >>= traverse_ \e -> D.setHtml e "" *> D.toggleClass e "show" false *> D.toggleClass e "show2" false

-- ===== 描画 =====

-- | 全部を描き直す（設定や配置が変わったとき）
draw :: App -> Effect Unit
draw app = do
  Ref.write [] app.painted
  Ref.write [] app.zpainted
  -- 色や見た目が変わったかもしれないので、作り置きも作り直す
  Ref.read app.views >>= traverse_ \v -> Ref.write Nothing v.layer
  Ref.read app.zoomViews >>= traverse_ \v -> Ref.write Nothing v.layer
  paint app false

-- | 毎フレーム：前に描いたときから変わったところだけ描き直す
-- | （盤面：置かれたブロック・落ちているブロック・おじゃまの帯・演出、横の帯：HOLD と NEXT、名前欄：数字）
-- | skipMini：小さい盤面は、すでに描いてあれば今回は描かない
-- | （手順）各盤面について、①前に描いたときの様子（painted）と今の状態を比べる ②盤面・横の帯・名前欄の
-- | 変わった部分だけを描く ③今の様子を painted に残す。拡大表示は、見ている盤面と両隣だけ描く。
-- | Perf.flag "nodraw"／"notag" は、遅さの原因を切り分けるためのスイッチ
paint :: App -> Boolean -> Effect Unit
paint app skipMini = do
  vs <- Ref.read app.views
  ps <- Ref.read app.players
  th <- Ref.read app.theme
  sk <- skinNow app
  s <- Ref.read app.set
  sz <- Ref.read app.size
  hc <- holdCount app
  prev <- Ref.read app.painted
  now <- forWithIndex vs \i v -> for v.ctx \ctx -> do
    let p = A.index ps i
    g <- for p \q -> Ref.read q.game
    busy <- maybe (pure false) (\q -> F.busy q.fx) p
    tag <- tagKey app i g
    let old = join (A.index prev i)
    if skipMini && isMini (A.length ps) (maybe false _.human (A.head ps)) i && isJust old then pure (fromMaybe { g, busy, tag } old) else do
      unless (maybe false (\o -> not o.busy && not busy && sameBoard o.g g) old || (Perf.flag "nodraw" && isJust old)) do
        R.drawBoard ctx (toNullable g) sz.cols sz.rows v.cell th sk (maybe false _.human p) (toNullable (_.fx <$> p)) v.layer
      unless (maybe false (\o -> sameSide o.g g) old || (Perf.flag "nodraw" && isJust old)) do
        for_ v.sctx \sc -> R.drawSide sc (toNullable g) v.u th sk s.next hc (isNothing old)
      unless (maybe false (\o -> o.tag == tag) old || (Perf.flag "notag" && isJust old)) (setTagFor app i false)
      pure { g, busy, tag }
  Ref.write now app.painted
  -- 拡大表示は、見ている盤面と両隣だけ描く（描かなかった盤面は、次に見えたとき描き直す）
  zi <- Ref.read app.zoomIdx
  zv <- Ref.read app.zoomViews
  zprev <- Ref.read app.zpainted
  znow <- forWithIndex zv \i v -> case A.index ps i of
    Just p | maybe false (\z -> absI (i - z) <= 1) zi -> do
      g <- Ref.read p.game
      busy <- F.busy p.fx
      tag <- tagKey app i (Just g)
      let old = join (A.index zprev i)
      unless (maybe false (\o -> not o.busy && not busy && sameBoard o.g (Just g)) old) do
        R.drawBoard v.ctx (toNullable (Just g)) sz.cols sz.rows v.cell th sk false (toNullable (Just p.fx)) v.layer
      unless (maybe false (\o -> sameSide o.g (Just g)) old) do
        for_ v.sctx \sc -> R.drawSide sc (toNullable (Just g)) v.u th sk s.next g.cfg.holdCount (isNothing old)
      unless (maybe false (\o -> o.tag == tag) old) (setTagFor app i true)
      pure (Just { g: Just g, busy, tag })
    _ -> pure Nothing
  Ref.write znow app.zpainted
  where
  absI x = if x < 0 then -x else x

-- | 盤面の絵が同じか（置かれたブロック・落ちているブロック・おじゃまの帯・終わったか）
sameBoard :: Maybe Game -> Maybe Game -> Boolean
sameBoard (Just a) (Just b) =
  D.same a.board b.board && D.same a.piece b.piece && a.over == b.over
    && E.pending a == E.pending b && E.pendingReady a == E.pendingReady b
sameBoard Nothing Nothing = true
sameBoard _ _ = false

-- | HOLD・NEXT の帯が同じか
sameSide :: Maybe Game -> Maybe Game -> Boolean
sameSide (Just a) (Just b) = D.same a.queue b.queue && D.same a.holds b.holds && a.canHold == b.canHold
sameSide Nothing Nothing = true
sameSide _ _ = false

-- | 名前欄に出す数字（同じなら書き直さない）。名前・AI の強さ・モードは変わったら draw で全部描き直す
tagKey :: App -> Int -> Maybe Game -> Effect String
tagKey app i g = do
  ps <- Ref.read app.players
  rank <- maybe (pure Nothing) (\p -> Ref.read p.rank) (A.index ps i)
  pt <- Ref.read app.playTime
  m <- viewMode app
  let
    time = if isJust g then pt else 0.0
    shown = case m.mode of
      "sprint" -> S.fmtTime time 1
      "ultra" -> S.fmtTime (S.ultraLimit m.target - time) 1
      _ -> ""
  pure $ maybe "-" (\x -> show x.score <> "|" <> show x.lines <> "|" <> show x.level) g
    <> "|" <> maybe "" show rank <> "|" <> shown


-- | 前のゲームのプレイヤーを片づける（AI のワーカーも止める。止めないと残り続ける）
clearPlayers :: App -> Effect Unit
clearPlayers app = do
  ps <- Ref.read app.players
  for_ ps \p -> Ref.read p.ai >>= traverse_ AC.stop
  Ref.write [] app.players
  Ref.write Nothing app.match

setSize :: App -> Int -> Int -> Effect Unit
setSize app c r = Ref.write (E.clampSize c r) app.size

-- | 小さな盤面か（名前欄を小さくする盤面。自分が操作するときは自分以外、観戦のときは watchMiniFrom 人以上）
isMini :: Int -> Boolean -> Int -> Boolean
isMini n human i = n > 1 && (if human then i > 0 else n >= watchMiniFrom)

-- | 対戦画面の操作説明（#helpBar）を出す・隠す。高さが変わるので、配置をやり直す
applyHelp :: App -> Effect Unit
applyHelp app = do
  on <- _.help <$> Ref.read app.set
  bar <- el "helpBar"
  D.setHidden bar (not on)
  layout app
