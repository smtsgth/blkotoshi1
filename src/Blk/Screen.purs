-- | 画面に出すもの：全体の状態（App）、いまの様子、レイアウト、拡大表示、画面の高さ、名前欄、描画。
-- | ゲームの進行は Blk.Main、メニューは Blk.Menu。並べ方や文字の大きさの値は Blk.Data.Ui
module Blk.Screen where

import Blk.Data.Game (sprint, ultra)
import Prelude

import Data.Array as A
import Data.Foldable (for_, traverse_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.TraversableWithIndex (forWithIndex)
import Data.Int (ceil, floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Nullable (toMaybe, toNullable)
import Data.Number as N
import Data.Ord (abs)
import Data.String as Str
import Data.Traversable (for, traverse)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Blk.AIControl (AIParams, Ctl)
import Blk.AIControl as AC
import Blk.Dom as D
import Blk.Data.Text as Tx
import Blk.Data.Ui
  ( FontSizes, Settings, SoundSet, arenaPad, calloutMin, calloutShort, calloutUnits, gap, minCell, orientationDelay, otherScale, otherWeight, sideExtra, sideGap, sideScale, subFont
  , tagPad, timeDigits, visibleHeight, visibleSteps, watchMiniFrom, whoFont, wideRatio, zoomMinCell, zoomPad )
import Blk.Effects (Fx, FxOpts)
import Blk.Effects as F
import Blk.Engine (Game, Size)
import Blk.Engine as E
import Blk.Settings (closestN, dataOf, el, fixed2, intOf, jsNum, onClick, putHtml, putText, px, setHide, targetOf, upTo)
import Blk.Perf as Perf
import Blk.Replay as Rp
import Blk.Look as Look
import Blk.Render as R
import Blk.Sound as Snd
import Blk.Stats (Rule)
import Blk.Stats as S
import Blk.Look (Theme)

-- ===== 状態 =====

-- | 1人ぶん：番号 i（0 が P1）・盤面の状態・人か・演出・CPU の操作（人と、リプレイでは Nothing）・順位（決まるまで Nothing）・リプレイ用の記録
type Player = { i :: Int, game :: Ref Game, human :: Boolean, fx :: Fx, ai :: Ref (Maybe Ctl), rank :: Ref (Maybe Int), rec :: Ref Rp.Rec }

-- | 盤面ごとのキャンバス。cv・ctx：盤面、side・sctx：HOLD・NEXT の帯、cell：盤面の1マスの大きさ(px)、u：帯の寸法の単位(px)、
-- | layer：盤面の止まっている部分の作り置き（R.drawBoard が使う）
type View = { cv :: D.Element, side :: D.Element, ctx :: Maybe D.Ctx, sctx :: Maybe D.Ctx, cell :: Number, u :: Number, layer :: Ref (Maybe R.Layer) }

-- | 拡大表示用のキャンバス（中身は View と同じ。要素は持たない）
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
  , players :: Ref (Array Player) -- 今のゲームのプレイヤー（始める前は空。結果の画面では、終わったゲームのものが残っている）
  , views :: Ref (Array View) -- 盤面ごとのキャンバス（人数ぶん）
  , laid :: Ref { w :: Number, h :: Number } -- 前に配置したときの、盤面を並べる枠の大きさ
  , zoomIdx :: Ref (Maybe Int) -- 拡大表示している盤面の番号（出していなければ Nothing）
  , zoomViews :: Ref (Array ZView) -- 拡大表示用のキャンバス
  , painted :: Ref (Array (Maybe Painted)) -- 盤面ごとに、前に描いたときの様子（paint が変化の有無を見る）
  , zpainted :: Ref (Array (Maybe Painted)) -- 拡大表示用の同じもの
  , running :: Ref Boolean -- ゲーム中か（一時停止中も true）
  , paused :: Ref Boolean -- 一時停止中か
  , last :: Ref Number -- 前のフレームの時刻（経過時間を出すため）
  , editing :: Ref Int -- AI の調整画面で、どの CPU を編集中か
  , elapsed :: Ref Number -- 対戦の経過時間（自動せり上がりの判定用）
  , rushFrom :: Ref Number -- 自動せり上がりが始まったときの経過時間（段数はここから数えて増やす）
  , rushT :: Ref Number -- おじゃまタイム（自動せり上がり）の、前回のせり上がりからの時間（0 は、まだ始まっていない）
  , match :: Ref (Maybe Match) -- いまのゲームの決まりごと
  , playTime :: Ref Number -- プレイ時間(ms)（成績・タイム用）
  , size :: Ref Size -- 盤面の大きさ
  , clearArmed :: Ref Number -- 「成績をすべて消す」を1回押した時刻（confirmMs のうちにもう一度押すと消える）
  , lastTag :: Ref String -- 前に測った P1 の名前欄の幅×高さ（変わったときだけ配置し直す）
  -- | 配置のために名前欄を測っている間は、文字を縮めずにいちばん大きい文字で入れる
  , measuring :: Ref Boolean
  , stopped :: Ref (Maybe Number) -- 今のゲームを中断として記録した時刻（記録し直すときに置き換える）
  , replay :: Ref (Maybe Rp.Playback) -- リプレイを見ているときの状態
  , acc :: Ref Number -- 経った時間のうち、まだ盤面を進めていないぶん(ms)（stepMs ごとに進める）
  , loopGen :: Ref Int -- 毎フレームの処理の世代（動かし直すたびに増やして、古いくり返しを止める）
  -- | 窓の高さ（winH）と、見えている範囲の上の位置・高さ（アプリ内表示の調整用。applyAppHeight が読む）
  , vis :: Ref { winH :: Number, top :: Number, h :: Number }
  }

-- ===== いまの様子 =====

-- | i 番目の CPU の設定（なければ「ふつう」）
aiCfg :: App -> Int -> Effect AIParams
aiCfg app i = Ref.read app.ais <#> \a -> fromMaybe (AC.makeConfig AC.defaultPreset) (A.index a i)

-- | i 番目の CPU の強さの名前（プリセット名か「カスタム」）
aiLabel :: App -> Int -> Effect String
aiLabel app i = Ref.read app.replay >>= case _ of
  Just pb -> pure (maybe "" _.label (A.index pb.tape.boards i)) -- リプレイは、そのときの強さの名前
  Nothing -> AC.presetName <$> aiCfg app i

-- | i 番目の枠が人か（P1 だけ人にできる）
isHumanSlot :: Settings -> Int -> Boolean
isHumanSlot s i = i == 0 && s.p1 == "human"

-- | ゲーム中か（一時停止中を含む）
inGame :: App -> Effect Boolean
inGame app = (||) <$> Ref.read app.running <*> Ref.read app.paused

-- | ゲームが進んでいるか（一時停止中は進んでいない）
playing :: App -> Effect Boolean
playing app = (&&) <$> Ref.read app.running <*> (not <$> Ref.read app.paused)

-- | 画面に出す盤面の数（ゲーム中はそのゲームの人数、メニューのときは選んでいる人数）
shownCount :: App -> Effect Int
shownCount app = do
  g <- inGame app
  ps <- Ref.read app.players
  s <- Ref.read app.set
  pure if g && not (A.null ps) then A.length ps else s.count

-- | リプレイを見ているところか（止めているときや、最後まで見終わったあとも、閉じるまでは true）
isReplay :: App -> Effect Boolean
isReplay app = isJust <$> Ref.read app.replay

-- | 人が操作する盤面があるか（なければ AI 観戦の画面にする）
hasHuman :: App -> Effect Boolean
hasHuman app = do
  g <- inGame app
  ps <- Ref.read app.players
  s <- Ref.read app.set
  pure case A.head ps of
    Just p | g -> p.human
    _ -> s.p1 == "human"

-- | P1 が人か（ps が空なら false）
p1Human :: Array Player -> Boolean
p1Human ps = maybe false _.human (A.head ps)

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
nameOf app i = humanAt app i <#> \h -> if h then Tx.board.you else Tx.common.player i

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

-- | 振動（設定でオンのときだけ。リプレイでは震えない）
vibrate :: App -> Array Int -> Effect Unit
vibrate app p = do
  o <- Ref.read app.fxo
  watching <- isReplay app
  when (o.vibe && not watching) (D.vibrate p)

-- | 音を鳴らす相手：人が操作する盤面。全員 AI のときは拡大中の盤面（なければ P1）
heard :: App -> Player -> Effect Boolean
heard app p
  | p.human = pure true
  | otherwise = do
      ps <- Ref.read app.players
      z <- Ref.read app.zoomIdx
      pure (not (p1Human ps) && p.i == fromMaybe 0 z)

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

-- | HOLD・NEXT の帯の寸法。units：高さ（帯のマス）、has：帯を出すか、f：幅（盤面の1マスの何倍か）、gap：盤面との間(px)。
-- | 帯を出さないときは、has のほかはどれも 0（盤面の幅の計算に、そのまま足せる）
type SideSize = { units :: Number, has :: Boolean, f :: Number, gap :: Number }

-- | いまの NEXT・HOLD の数と盤面の高さでの、帯の寸法（遊んでいる間の HOLD は、そのゲームの数。holdCount）
sideSize :: App -> Effect SideSize
sideSize app = do
  s <- Ref.read app.set
  hc <- holdCount app
  let units = R.sideUnits s.next hc
  if units == 0.0 then pure { units, has: false, f: 0.0, gap: 0.0 }
  else sideRatio app units <#> \f -> { units, has: true, f, gap: sideGap }

-- | 帯のキャンバスを、帯の1マスが u の大きさにする（帯が無ければ隠して Nothing）
fitSide :: D.Element -> SideSize -> Number -> Effect (Maybe D.Ctx)
fitSide e side u = do
  D.setHidden e (not side.has)
  if side.has then Just <$> D.sizeCanvas (D.toCanvas e) (R.sideWidth u) (side.units * u + sideExtra) else pure Nothing

-- | 盤面1つぶんの HTML（ふつうの盤面と拡大表示で同じ作り）：名前欄（who 名前・lv レベルと落ちる速さ・sub 得点や行数）、
-- | 盤面 cv と HOLD・NEXT の帯 side、消した行数と連続回数の枠 co。
-- | cls：いちばん外の class、pre：id の頭（拡大表示は z）、i：番号、label：盤面の読み上げ、live：消した行数を読み上げるか
paneHtml :: { cls :: String, pre :: String, i :: Int, label :: String, live :: Boolean } -> String
paneHtml o =
  "\n    <section class=\"" <> o.cls <> "\" data-i=\"" <> show o.i <> "\">\n"
    <> "      <div class=\"tag\"><div class=\"nm\"><span class=\"who\"" <> id "who" <> "></span><span class=\"lvb\"" <> id "lv" <> "></span></div><span class=\"sub\"" <> id "sub" <> "></span></div>\n"
    <> "      <div class=\"brow\"><canvas" <> id "cv" <> " aria-label=\"" <> o.label <> "\"></canvas><canvas" <> id "side" <> " class=\"side\" hidden></canvas></div>\n"
    <> "      <div class=\"callout\"" <> id "co" <> (if o.live then " aria-live=\"polite\"" else "") <> "></div>\n"
    <> "    </section>"
  where
  id name = " id=\"" <> o.pre <> name <> show o.i <> "\""

-- | 盤面の部品（名前欄・キャンバス・消去の枠）を、人数ぶんの数にそろえる。2人目以降は HTML を足して作る
buildPanes :: App -> Int -> Effect Unit
buildPanes app n = do
  vs <- Ref.read app.views
  unless (A.length vs == n) do
    -- 2人目以降をいったん全部消して、作り直す（1人目は index.html にある）
    D.queryAll ".pane.extra" >>= traverse_ D.remove
    arena <- el "arena"
    -- 足す盤面の番号は 1 から（1人目が 0）
    D.appendHtml arena (A.foldMap (\i -> paneHtml { cls: "pane extra", pre: "", i, label: Tx.board.label (Tx.common.player i), live: true }) (upTo 1 (n - 1)))
    -- 盤面ごとの描く先。大きさ（cell・u）とキャンバスの描く道具は、あとで配置のときに決める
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
  -- mainEl：1人目の枠、others：ほかの人の枠
  let others = A.mapMaybe identity (A.drop 1 panes)
  case plan.kind of
    -- 自分の盤面を左に大きく、ほかの人を右に縦に並べる
    "side" -> do
      D.setStyle arena "gridTemplateColumns" "auto auto"
      D.setStyle mainEl "gridColumn" "1"
      D.setStyle mainEl "gridRow" ("1 / span " <> show plan.m)
      for_ others \p -> D.setStyle p "gridColumn" "2"
    -- 自分の盤面を上に大きく、ほかの人を下に横に並べる
    "below" -> do
      D.setStyle arena "gridTemplateColumns" ("repeat(" <> show plan.m <> ", auto)")
      D.setStyle mainEl "gridColumn" "1 / -1"
      D.setStyle mainEl "gridRow" ""
      for_ others \p -> D.setStyle p "gridColumn" ""
    -- 同じ大きさで、格子に並べる（前の並べ方の指定が残らないように消す）
    _ -> do
      D.setStyle arena "gridTemplateColumns" ("repeat(" <> show plan.cols <> ", auto)")
      D.setStyle mainEl "gridColumn" ""
      D.setStyle mainEl "gridRow" ""
      for_ others \p -> D.setStyle p "gridColumn" ""

-- | 画面の配置を決める。小さな盤面の名前欄は、文字を小さくした「mini」にして場所をとらないようにする。
-- | 流れ：①盤面の数・人の有無・HOLD の数を調べ、副題と HOLD のボタンを合わせる ②名前欄の大きさを測る（文字を最大にして測るので、前の配置に左右されない）
-- | ③使える幅 w×高さ h に入る並べ方と1マスの大きさを選ぶ（choosePlan） ④部品とキャンバスを置いて、画素にそろえて描き直す。
-- | 縦長の画面と横長の画面（wide）で、名前欄の置き場所（上／左）が変わる
layout :: App -> Effect Unit
layout app = do
  -- ①盤面の数だけ部品をそろえ、CSS の目印（watch：観戦、multi：複数の盤面）を付ける
  n <- shownCount app
  buildPanes app n
  human <- hasHuman app
  bodyEl <- D.body
  D.toggleClass bodyEl "watch" (not human)
  D.toggleClass bodyEl "multi" (n > 1)
  -- 副題：リプレイの印とモードの名前、観戦のときは操作の案内
  vm <- viewMode app
  subEl <- el "subtitle"
  watching <- isReplay app
  let modeName = if n > 1 then Tx.common.versus n else S.modeLabel vm.mode vm.target
  D.setText subEl (if watching then Tx.replay.title <> Tx.common.dot <> modeName else if not human then Tx.board.watchHint else modeName)
  -- HOLD ありなら、下に HOLD のボタンも並べる（遊んでいる間は、設定を変えてもそのゲームの数のまま。holdCount）
  hc <- holdCount app
  el "pads" >>= \pads -> D.toggleClass pads "withHold" (hc > 0)
  -- 使える大きさ（どの大きさで配置したかを覚えておき、watchLayout が見比べる）
  arena <- el "arena"
  room <- arenaSize arena
  Ref.write room app.laid
  sz <- Ref.read app.size
  side <- sideSize app
  let
    -- 余白と枠線のぶんを引く
    w = room.w - arenaPad.w
    h = room.h - arenaPad.h
    cols = toNumber sz.cols
    rows = toNumber sz.rows
    -- 横に広く縦が短い画面（スマホの横向きなど）では、名前欄を盤面の左に置いて、縦を盤面に使う
    wide = w > h * wideRatio
  D.toggleClass bodyEl "wide" wide

  views0 <- Ref.read app.views
  panes <- for views0 \v -> D.closest v.cv ".pane" <#> toMaybe
  fillTags app panes (isMini n human)
  -- ②1人目と2人目の名前欄で代表させる（2人目以降はどれも同じ大きさ） ③並べ方を選ぶ
  big <- tagSize wide (join (A.index panes 0))
  small <- if n > 1 then tagSize wide (join (A.index panes 1)) else pure big
  let res = choosePlan { n, human, w, h, cols, rows, f: side.f, sg: side.gap, big, small }
  placePanes arena res.plan panes

  -- ④選んだ大きさで、盤面ごとにキャンバスを作る
  dpr <- D.pixelRatio
  views <- for (A.mapWithIndex (\i v -> i /\ v) views0) \(i /\ v) ->
    makeView app { cells: res.cells, side, cols, rows, wide, dpr } (join (A.index panes i)) i v
  Ref.write views app.views
  -- キャンバスの位置が画素の途中（1.25倍で 784.32 など）にならないよう、ずれを打ち消す
  for_ views \v -> snapToPixel dpr v.cv *> when (isJust v.sctx) (snapToPixel dpr v.side)
  -- 枠が変わったので文字の大きさを測り直す
  D.queryAll "[data-fit]" >>= traverse_ \e -> D.setText e "" *> D.clearCache e *> D.setData e "shape" ""
  layoutZoom app
  draw app

-- | 名前欄に中身を入れて、大きさを測れるようにする。mini：小さな名前欄にする盤面。
-- | 文字はいちばん大きいままにする（今の幅に合わせて縮めた大きさで測ると、前の配置しだいで結果が変わり、盤面の幅が揺れるため）
fillTags :: App -> Array (Maybe D.Element) -> (Int -> Boolean) -> Effect Unit
fillTags app panes mini = do
  forWithIndex_ panes \i p -> for_ p \pe -> D.toggleClass pe "mini" (mini i)
  Ref.write true app.measuring
  forWithIndex_ panes \i _ -> setTagFor app i false
  Ref.write false app.measuring

-- | i 番目の盤面のキャンバスを、選んだ並べ方の大きさで作る。g：並べ方で決まった1マスの大きさ（cells）と寸法、pane：その盤面の枠。u：HOLD・NEXT の1マス
makeView
  :: App
  -> { cells :: Array Number, side :: SideSize, cols :: Number, rows :: Number, wide :: Boolean, dpr :: Number }
  -> Maybe D.Element
  -> Int
  -> View
  -> Effect View
makeView app g pane i v = do
  let
    -- 画面に入る大きさを優先。1マスは画素の整数倍にする（1.25倍などで、マスの境目が画素の途中にならないように）
    cell = max minCell (N.floor (fromMaybe minCell (A.index g.cells i) * g.dpr) / g.dpr)
    u = cell * g.side.f / R.boxW
  ctx <- D.sizeOpaque (D.toCanvas v.cv) (g.cols * cell) (g.rows * cell)
  sctx <- fitSide v.side g.side u
  -- 列の幅は「盤面＋HOLD・NEXT」に固定する（名前欄が長くても列が広がって画面からはみ出さないように）
  for_ pane \p ->
    D.setStyle p "width" (if g.wide then "" else px (g.cols * cell + g.side.gap + R.sideWidth u))
  -- 消した行数と連続回数の枠を、盤面の大きさに合わせる
  co <- D.byIdN ("co" <> show i)
  placeCallout app (toMaybe co) cell u g.side.has
  pure v { ctx = Just ctx, sctx = sctx, cell = cell, u = u }

-- | 盤面を並べる枠の大きさ（余白を含む）
arenaSize :: D.Element -> Effect { w :: Number, h :: Number }
arenaSize arena = do
  w <- D.clientWidth arena
  h <- D.clientHeight arena
  pure { w, h }

-- | 枠や名前欄の大きさ（画面の向き、文字の読み込みや文字の大きさの設定）か、画素の倍率（拡大率の違う画面へ動かしたとき）が変わったら配置し直す
watchLayout :: App -> Effect Unit
watchLayout app = do
  -- 見張り始めにも必ず1回知らせが来るので、前に配置したときの大きさのままなら何もしない
  el "arena" >>= \arena -> D.onResizeObs arena do
    now <- arenaSize arena
    before <- Ref.read app.laid
    unless (now == before) (layout app)
  D.onPixelRatio (layout app)
  -- P1 の名前欄を見張る。layout が中の文字を変えても知らせが来るので、大きさが本当に変わったときだけ配置し直す
  p1 <- el "p1"
  pane0 <- D.closest p1 ".pane"
  for_ (toMaybe pane0) \pe -> D.queryIn pe ".tag" >>= \tn -> for_ (toMaybe tn) \tag -> do
    sizeKey tag >>= flip Ref.write app.lastTag
    D.onResizeObs tag do
      key <- sizeKey tag
      lastKey <- Ref.read app.lastTag
      unless (key == lastKey) (Ref.write key app.lastTag *> layout app)
  -- 文字の読み込みが終わったら、仮の文字で作った絵と測った幅を捨てて、配置し直す
  D.fontsReady (F.clearTextCache *> R.clearLabelCache *> layout app)
  where
  -- 大きさを、比べやすい文字にする（"幅x高さ"）
  sizeKey tag = do
    w <- D.offsetWidth tag
    h <- D.offsetHeight tag
    pure (jsNum w <> "x" <> jsNum h)

-- | 要素の位置を画素に合わせる（ずれたまま重ねると、ブラウザが絵を半画素ずらして描き、文字や線がぼやける）
snapToPixel :: Number -> D.Element -> Effect Unit
snapToPixel dpr e = do
  D.setStyle e "translate" ""
  r <- D.rect e
  let
    snap x = N.round (x * dpr) / dpr - x
    dx = snap r.left
    dy = snap r.top
  when (dx /= 0.0 || dy /= 0.0) (D.setStyle e "translate" (px dx <> " " <> px dy))

-- ===== 拡大表示：全員の盤面を横に並べ、左右にスクロールして切り替える =====

-- | 拡大表示の中身（全員ぶんの盤面と名前欄）を HTML で作る。1人が1ページで、番号は p.i：
-- | zwho 名前（CPU は強さも）・zlv レベルと落ちる速さ・zsub 得点や行数、zcv 盤面・zside HOLD と NEXT の帯（使うときだけ出す）、zco 消した行数と連続回数の枠
buildZoom :: App -> Effect Unit
buildZoom app = do
  ps <- Ref.read app.players
  z <- el "zpages"
  D.setHtml z (A.foldMap (\p -> paneHtml { cls: "zpage", pre: "z", i: p.i, label: Tx.board.zoomLabel (Tx.common.player p.i), live: false }) ps)

-- | 拡大表示のキャンバスの大きさを決め、見ている盤面の位置まで横スクロールする（拡大表示を出していなければ何もしない）
layoutZoom :: App -> Effect Unit
layoutZoom app = Ref.read app.zoomIdx >>= case _ of
  Nothing -> pure unit
  Just zi -> do
    -- 対戦画面と同じように、盤面の大きさと HOLD・NEXT の帯の幅から決める（w・h は余白を引いた大きさ）
    z <- el "zpages"
    sz <- Ref.read app.size
    side <- sideSize app
    let
      cols = toNumber sz.cols
      rows = toNumber sz.rows
    w <- (_ - zoomPad.w) <$> D.clientWidth z
    h <- (_ - zoomPad.h) <$> D.clientHeight z
    -- 幅と高さの両方に入る、いちばん大きいマス
    let cell = max zoomMinCell (N.floor (min (h / rows) ((w - side.gap) / (cols + side.f))))
    ps <- Ref.read app.players
    -- 全員ぶんのキャンバスを同じ大きさにする（作り置きは空から始める）
    zv <- for ps \p -> do
      let u = cell * side.f / R.boxW
      cv <- el ("zcv" <> show p.i)
      -- 盤面・HOLD と NEXT のキャンバスと、消した行数などの枠
      ctx <- D.sizeOpaque (D.toCanvas cv) (cols * cell) (rows * cell)
      sctx <- el ("zside" <> show p.i) >>= \e -> fitSide e side u
      co <- D.byIdN ("zco" <> show p.i)
      placeCallout app (toMaybe co) cell u side.has
      layer <- Ref.new Nothing
      pure { ctx, sctx, cell, u, layer }
    Ref.write zv app.zoomViews
    -- 大きさが変わると横スクロールの位置がずれるので、見ていた盤面に合わせ直す
    cw <- D.clientWidth z
    D.setScrollLeft z (toNumber zi * cw)

-- | i 番目の盤面を拡大表示する（全員の盤面を横に並べ、i 番目が見える位置にする）
openZoom :: App -> Int -> Effect Unit
openZoom app i = do
  ps <- Ref.read app.players
  when (isJust (A.index ps i)) do
    Ref.write (Just i) app.zoomIdx
    buildZoom app
    setHide "zoom" false
    layoutZoom app
    showZoomPos app
    draw app

-- | 拡大表示を閉じる（拡大用のキャンバスも捨てる）
closeZoom :: App -> Effect Unit
closeZoom app = Ref.read app.zoomIdx >>= traverse_ \_ -> do
  Ref.write Nothing app.zoomIdx
  setHide "zoom" true
  Ref.write [] app.zoomViews
  putHtml "zpages" ""
  paint app false -- 拡大している間は止めていた、後ろの盤面

-- | 拡大表示の「n / 人数」と、前へ・次への矢印の有効・無効を更新する
showZoomPos :: App -> Effect Unit
showZoomPos app = do
  zi <- fromMaybe 0 <$> Ref.read app.zoomIdx
  n <- A.length <$> Ref.read app.players
  putText "zpos" (show (zi + 1) <> " / " <> show n)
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

-- | 拡大表示の操作：観戦のとき、盤面のタップで開き、拡大中はタップで戻る。
-- | 人が遊ぶゲームでは開かない（拡大すると自分の盤面が隠れたまま、ゲームが進むため）。
-- | 前へ・次への矢印、横スクロール、左右キーで切り替え、「閉じる」と Esc で戻る
bindZoom :: App -> Effect Unit
bindZoom app = do
  -- 盤面をタップすると拡大（観戦のときだけ）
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
        unless (p1Human ps) (openZoom app i)
      _, _, _ -> pure unit
  zpages <- el "zpages"
  D.on zpages "click" \e -> closestN (D.target e) ".zpage" >>= \z -> when (isJust z) (closeZoom app) -- 盤面をタップで閉じる
  onClick "zclose" (closeZoom app)
  onClick "zprev" (goZoom app (-1))
  onClick "znext" (goZoom app 1)
  -- 指で横にめくったとき：位置をページの幅で割って、いちばん近いページを見ている盤面にする
  D.onPassive zpages "scroll" \_ -> do
    sl <- D.getScrollLeft zpages
    cw <- D.clientWidth zpages
    zi <- Ref.read app.zoomIdx
    ps <- Ref.read app.players
    let i = floor (N.round (sl / cw))
    case zi of
      Just z | i /= z && isJust (A.index ps i) -> Ref.write (Just i) app.zoomIdx *> showZoomPos app
      _ -> pure unit
  -- 拡大中、自分が操作していなければ左右キーで切り替え（ブラウザの横スクロールは止める）。Esc は一時停止のキーより先に受け取る
  D.onDoc "keydown" \e -> do
    zi <- Ref.read app.zoomIdx
    ps <- Ref.read app.players
    when (isJust zi && not (D.withModifier e) && not (p1Human ps)) do
      case D.key e of
        "ArrowLeft" -> D.preventDefault e *> goZoom app (-1)
        "ArrowRight" -> D.preventDefault e *> goZoom app 1
        "Escape" -> closeZoom app *> D.stopImmediate e -- 一時停止まではしない
        _ -> pure unit

-- ===== 画面の高さ =====
-- アプリの中の表示では、ページを入れる枠が「実際に見えている範囲」より高いことがある
-- （窓の高さを測っても枠の高さしか分からない）。そこで、ページ全体を覆う見えない目印を置き（D.watchVisible）、
-- 画面に実際に映っている部分の大きさを調べて、ゲームをその範囲に収める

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
  D.watchVisible visibleSteps \top h -> do
    Ref.modify_ (_ { top = top, h = h }) app.vis
    applyAppHeight app

-- ===== 名前欄 =====

-- | 盤面の大きさ（big・mini）に合った文字の大きさ
fontFor :: FontSizes -> Boolean -> Boolean -> Int
fontFor f big mini = if big then f.big else if mini then f.mini else f.normal

-- | 文字の大きさを合わせた欄の印（data-fit）を付ける。配置をやり直すとき、この印の欄を空にして測り直す。
-- | 印は残るので、測り直すときにだけ付ける（同じ値でも、書くたびにブラウザが見た目を計算し直すため）
markFit :: D.Element -> Effect Unit
markFit e = D.setData e "fit" "1"

-- | 名前を入れる。枠からはみ出すときは、入るまで文字を小さくする（mx から lo まで。measuring のときは縮めず mx のまま）
fitText :: Boolean -> D.Element -> String -> Int -> Int -> Effect Unit
fitText measuring e text mx lo =
  if measuring then markFit e *> D.setText e text *> D.setStyle e "fontSize" (px (toNumber mx))
  else do
    cur <- D.getText e
    unless (cur == text) do
      markFit e
      D.setText e text
      shrink e mx lo

-- | 数字の欄の中身（HTML）を入れて、枠に入るまで文字を小さくする（mx・lo・measuring は fitText と同じ）。
-- | 数字だけが変わったときは測り直さない（数字はどれも同じ幅（tabular-nums）なので、はみ出し方は変わらない。
-- | 測ると画面の配置計算が毎回走って重い。得点は落とすたびに変わるため）
fitHTML :: Boolean -> D.Element -> String -> Int -> Int -> Effect Unit
fitHTML measuring e html mx lo =
  -- 配置を測っている間：いちばん大きい文字で入れるだけ。覚えていた中身と形は忘れる（次に、必ず測り直すように）
  if measuring then markFit e *> D.clearCache e *> D.setData e "shape" "" *> D.setHtml e html *> D.setStyle e "fontSize" (px (toNumber mx))
  else do
    -- 中身が前と同じなら、何もしない
    changed <- D.setHtmlCached e html
    when changed do
      -- 数字の並び方（桁の数など）が前と同じなら、測り直さない
      let shape = digitShape html
      old <- D.getData e "shape"
      unless (old == toNullable (Just shape)) do
        markFit e
        D.setData e "shape" shape
        shrink e mx lo

-- | 数字をすべて 0 にした形（幅が変わりうるかを見る）
digitShape :: String -> String
digitShape = Str.fromCodePointArray <<< map (\c -> if c >= Str.codePointFromChar '0' && c <= Str.codePointFromChar '9' then Str.codePointFromChar '0' else c) <<< Str.toCodePointArray

-- | 文字の大きさを size(px) から1ずつ下げて、枠に入る大きさにする（lo より小さくはしない）
shrink :: D.Element -> Int -> Int -> Effect Unit
shrink e size lo = do
  D.setStyle e "fontSize" (px (toNumber size))
  sw <- D.scrollWidth e
  cw <- D.clientWidth e
  when (sw > cw && size > lo) (shrink e (size - 1) lo)

-- | i 番目の名前欄を書き直す（big：拡大表示の名前欄のほう）
setTagFor :: App -> Int -> Boolean -> Effect Unit
setTagFor app i big = do
  let pre = if big then "z" else ""
  who <- el (pre <> "who" <> show i)
  sub <- el (pre <> "sub" <> show i)
  lv <- el (pre <> "lv" <> show i)
  setTag app i who sub big lv

-- | 盤面の上の表示：1行目に名前と AI の強さ（右にレベルと落ちる速さ）、2行目に得点、3行目に行数（順位が決まったら得点の前に順位）。
-- | 一人用のモードでは2・3行目が変わる（下の html）
setTag :: App -> Int -> D.Element -> D.Element -> Boolean -> D.Element -> Effect Unit
setTag app i who sub big lvEl = do
  -- human：この人は人が操作するか、mini：小さな名前欄か（拡大表示では使わない）
  ps <- Ref.read app.players
  human <- humanAt app i
  pane <- toMaybe <$> D.closest who ".pane"
  mini <- if big then pure false else maybe (pure false) (\p -> D.hasClass p "mini") pane
  -- 1行目の左：名前（CPU なら強さも）
  nm <- nameOf app i
  label <- aiLabel app i
  measuring <- Ref.read app.measuring
  fitText measuring who (if human then nm else nm <> Tx.common.dot <> label) (fontFor whoFont big mini) whoFont.min
  -- 得点などを出すための、いまの盤面・順位・遊んだ時間・モード
  g <- for (A.index ps i) \p -> Ref.read p.game
  rank <- rankAt ps i
  pt <- Ref.read app.playTime
  m <- viewMode app
  -- 中身は数字と決まった文字だけ（入力された文字は入らない）。始まる前は 0 を出して、名前欄の高さを変えない
  -- 一人用のモードでは、ライン消し：タイムと、消した行数／目標、時間制限：得点と残り時間
  let
    -- 1行：項目の名前と値（before は名前の前に置く順位）
    line before name v = "<div class=\"r\">" <> before <> "<span>" <> name <> "</span><b>" <> v <> "</b></div>"
    -- rk：順位（決まっていれば）、clock：モードに合わせた時計の文字
    rk = maybe "" (\r -> "<b class=\"rank\">" <> Tx.common.rank r <> "</b>") rank
    score = line rk Tx.common.score (S.num (maybe 0 _.score g))
    lines = S.num (maybe 0 _.lines g)
    clock = clockText m (if isJust g then pt else 0.0)
    html
      | m.mode == sprint.id = line "" Tx.common.time clock <> line "" Tx.common.lines (lines <> "<small>/" <> show m.target <> "</small>")
      | m.mode == ultra.id = score <> line "" Tx.board.timeLeft clock
      | otherwise = score <> line "" Tx.common.lines lines
  fitHTML measuring sub html (fontFor subFont big mini) subFont.min
  -- 名前の行の右：レベルと、1段落ちるのにかかる時間（落ちる速さ）
  let lv = Tx.board.level <> "<b>" <> show (maybe 1 _.level g) <> "</b><small>" <> Tx.board.perRow (fixed2 (maybe (E.speedAt 1) E.speed g / 1000.0)) <> "</small>"
  void (D.setHtmlCached lvEl lv)

-- | 名前欄に出す時間（ライン消し：かかった時間、時間制限：残り時間、ほかは出さないので空）。time は遊んだ時間(ms)
clockText :: forall r. { mode :: String, target :: Int | r } -> Number -> String
clockText m time
  | m.mode == sprint.id = S.fmtTime time timeDigits.live
  | m.mode == ultra.id = S.fmtTime (S.ultraLimit m.target - time) timeDigits.live
  | otherwise = ""

-- | i 番目の順位（まだ決まっていなければ Nothing）
rankAt :: Array Player -> Int -> Effect (Maybe Int)
rankAt ps i = maybe (pure Nothing) (\p -> Ref.read p.rank) (A.index ps i)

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

-- | 消した行数（cleared）と連続回数（combo）の枠を、盤面の右下（HOLD・NEXT の下。大きさと位置は placeCallout が決める）に演出つきで出す。
-- | 消したときだけ呼ばれる。HOLD・NEXT が無いときは出さない
callout :: Int -> Int -> Int -> Effect Unit
callout i cleared combo = do
  let
    html = "<div class=\"lbl\">" <> Tx.board.cleared <> "</div><div class=\"box" <> (if cleared >= E.tetrisLines then " hot" else "") <> "\"><b>" <> Tx.board.clearedCount cleared <> "</b></div>"
      <> (if combo >= E.comboFrom then "<div class=\"lbl\">" <> Tx.board.combo <> "</div><div class=\"box hot\"><b>" <> show combo <> "</b></div>" else "")
  -- ふつうの盤面と拡大表示の、両方の枠を書き換える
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

-- | 消した行数と連続回数の枠の、置き場所と大きさを決める（盤面の右下。HOLD・NEXT の帯が無いときは隠す）。
-- | 帯が狭くて文字が入らないときは calloutMin まで広げる。隣の盤面や画面の端に当たらないように、右へは盤面どうしの間の半分までにして、
-- | 残りは左（盤面の右下のすみ）に重ねる。とても低い盤面では、見出しを省く
placeCallout :: App -> Maybe D.Element -> Number -> Number -> Boolean -> Effect Unit
placeCallout app me cell u hasSide = for_ me \e -> do
  par <- D.parent e
  row <- toMaybe <$> D.queryIn par ".brow" -- 盤面の位置を基準にする（拡大表示では中央寄せのため）
  D.setHidden e (not (hasSide && isJust row))
  for_ row \r -> when hasSide do
    sz <- Ref.read app.size
    D.setVar e "--u" (px u)
    -- 位置は、盤面の行（.brow）の位置から計算する。幅は calloutMin より狭くしない
    ol <- D.offsetLeft r
    ot <- D.offsetTop r
    ph <- D.clientHeight par
    let w = max calloutMin (R.sideWidth u)
        extra = w - R.sideWidth u
    D.setStyle e "left" (px (ol + toNumber sz.cols * cell + sideGap - max 0.0 (extra - gap / 2.0)))
    D.setStyle e "top" ""
    D.setStyle e "bottom" (px (ph - (ot + toNumber sz.rows * cell))) -- 盤面の下端にそろえる
    D.setStyle e "width" (px w)
    D.toggleClass e "short" (toNumber sz.rows * cell < calloutShort)

-- | 消した行数と連続回数の表示を、全員ぶん消す（ゲームを始めるとき）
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
-- | skipMini：小さい盤面は、すでに描いてあれば今回は描かない。
-- | 拡大表示の間は、後ろの盤面はほとんど透けないので描かない（閉じたときに描く。closeZoom）
-- | （手順）各盤面について、①前に描いたときの様子（painted）と今の状態を比べる ②盤面・横の帯・名前欄の
-- | 変わった部分だけを描く ③今の様子を painted に残す。拡大表示は、見ている盤面と両隣だけ描く。
-- | Perf.flag "nodraw"／"notag" は、遅さの原因を切り分けるためのスイッチ
paint :: App -> Boolean -> Effect Unit
paint app skipMini = do
  vs <- Ref.read app.views
  ps <- Ref.read app.players
  prev <- Ref.read app.painted
  zi <- Ref.read app.zoomIdx
  -- ふつうの表示。前と比べるもの：盤面（g）、演出が動いているか（busy）、名前欄の中身（tag）
  now <- forWithIndex vs \i v -> for v.ctx \ctx -> do
    let p = A.index ps i
    g <- for p \q -> Ref.read q.game
    busy <- maybe (pure false) (\q -> F.busy q.fx) p
    tag <- tagKey app i g
    let old = join (A.index prev i)
    if (isJust zi || skipMini && isMini (A.length ps) (p1Human ps) i) && isJust old then pure (fromMaybe { g, busy, tag } old) else do
      redraw false i v ctx p old { g, busy, tag }
  Ref.write now app.painted
  -- 拡大表示は、見ている盤面と両隣だけ描く（描かなかった盤面は、次に見えたとき描き直す）
  zv <- Ref.read app.zoomViews
  zprev <- Ref.read app.zpainted
  znow <- forWithIndex zv \i v -> case A.index ps i of
    Just p | maybe false (\z -> abs (i - z) <= 1) zi -> do
      g <- Ref.read p.game
      busy <- F.busy p.fx
      tag <- tagKey app i (Just g)
      let old = join (A.index zprev i)
      Just <$> redraw true i v v.ctx (Just p) old { g: Just g, busy, tag }
    _ -> pure Nothing
  Ref.write znow app.zpainted
  where
  -- i 番目の人の盤面・横の帯・名前欄を、前（old）と今（new）で変わったところだけ描いて、new を返す。
  -- big：拡大表示のほうか、v：描く先の寸法と作り置き、ctx：盤面のキャンバス、p：その人（始まる前は Nothing）
  redraw :: forall r. Boolean -> Int -> { sctx :: Maybe D.Ctx, cell :: Number, u :: Number, layer :: Ref (Maybe R.Layer) | r } -> D.Ctx -> Maybe Player -> Maybe Painted -> Painted -> Effect Painted
  redraw big i v ctx p old new = do
    th <- Ref.read app.theme
    sk <- skinNow app
    s <- Ref.read app.set
    sz <- Ref.read app.size
    hc <- holdCount app
    let
      -- 前に描いたときの様子が f を満たすか（まだ描いていなければ false なので、必ず描く）
      same f = maybe false f old
      -- 計測用に止めているか（ふつうの表示だけ。1回目は描く）
      off flag = not big && isJust old && Perf.flag flag
    -- 盤面：演出が終わった次のフレームも、消すために1回描く
    unless (same (\o -> not o.busy && not new.busy && sameBoard o.g new.g) || off "nodraw") do
      R.drawBoard ctx (toNullable new.g) sz.cols sz.rows v.cell th sk (not big && maybe false _.human p) (toNullable (_.fx <$> p)) v.layer
    -- 横の帯
    unless (same (\o -> sameSide o.g new.g) || off "nodraw") do
      for_ v.sctx \sc -> R.drawSide sc (toNullable new.g) v.u th sk s.next hc (isNothing old)
    -- 名前欄
    unless (same (\o -> o.tag == new.tag) || off "notag") (setTagFor app i big)
    pure new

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
  rank <- rankAt ps i
  pt <- Ref.read app.playTime
  m <- viewMode app
  let shown = clockText m (if isJust g then pt else 0.0)
  pure $ maybe "-" (\x -> show x.score <> "|" <> show x.lines <> "|" <> show x.level) g
    <> "|" <> maybe "" show rank <> "|" <> shown

-- | 前のゲームのプレイヤーを片づける（AI のワーカーも止める。止めないと残り続ける）
clearPlayers :: App -> Effect Unit
clearPlayers app = do
  ps <- Ref.read app.players
  for_ ps \p -> Ref.read p.ai >>= traverse_ AC.stop
  Ref.write [] app.players
  Ref.write Nothing app.match

-- | 盤面の大きさを決める（選べる範囲に収める。画面に出すには、このあと layout を呼ぶ）
setSize :: App -> Int -> Int -> Effect Unit
setSize app c r = Ref.write (E.clampSize c r) app.size

-- | 小さな盤面か（名前欄を小さくする盤面。自分が操作するときは自分以外、観戦のときは watchMiniFrom 人以上）
isMini :: Int -> Boolean -> Int -> Boolean
isMini n human i = n > 1 && (if human then i > 0 else n >= watchMiniFrom)

-- | 対戦画面の操作説明（#helpBar）を出す・隠す。高さが変わるので、このあと配置（layout）をやり直すこと
applyHelp :: App -> Effect Unit
applyHelp app = do
  on <- _.help <$> Ref.read app.set
  bar <- el "helpBar"
  D.setHidden bar (not on)
