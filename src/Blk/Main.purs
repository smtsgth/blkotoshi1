-- | 全体のつなぎ役：メニュー、ゲーム進行、プレイヤー間の攻撃、順位、画面の配置と高さ
module Blk.Main (main) where

import Prelude

import Blk.AIControl (AIParams, Ctl, ParamKind(..))
import Blk.AIControl as AC
import Blk.AttackFx as AF
import Blk.Backgrounds as BG
import Blk.Canvas as C
import Blk.Dom as D
import Blk.Effects (Fx, FxOpts)
import Blk.Effects as F
import Blk.Engine (Event(..), Game, Size, Step)
import Blk.Engine as E
import Blk.Input as Input
import Blk.Perf as Perf
import Blk.Look as Look
import Blk.Render as R
import Blk.Skins as Sk
import Blk.Sound as Snd
import Blk.Stats (Rule)
import Blk.Stats as S
import Blk.Themes (Theme)
import Blk.Themes as T
import Data.Array as A
import Data.Foldable (all, for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.TraversableWithIndex (forWithIndex)
import Data.Int (ceil, floor, toNumber)
import Data.Int.Bits ((.|.))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Nullable (toMaybe, toNullable)
import Data.Number as N
import Data.Number.Format (fixed, toStringWith)
import Data.String as Str
import Data.Traversable (for)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Random (random)
import Effect.Unsafe (unsafePerformEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Foreign.Object as O

-- ===== 調整できる値 =====

maxPlayers :: Int
maxPlayers = 4

-- | 1フレームで AI が考えてよい時間(ms)。超えたら次のフレームに回す
aiBudget :: Number
aiBudget = 8.0

-- | 対戦開始から、全員にせり上がりが始まるまで(ms)
rushStart :: Number
rushStart = 90000.0

-- | せり上がりの間隔(ms)
rushEvery :: Number
rushEvery = 5000.0

-- | 盤面どうしのすき間
gap :: Number
gap = 10.0

-- | HOLD・NEXT の下に「消去」「連続」の枠（約8マスぶん）が入る場所も残す
calloutUnits :: Number
calloutUnits = 8.2

-- | Firefox ではキャンバスの画素の倍率をここまでにする（スマホの Firefox はキャンバスを CPU で描いて画面へ写すので、
-- | 画素が多いと重い。ブロックの絵なので 2 倍でも見た目はほとんど変わらない）
firefoxMaxRatio :: Number
firefoxMaxRatio = 2.0

-- | おじゃまのルールの調整。メニューのスライダーと −／＋ボタンはこの表から作る
-- | （key は保存のキー、id は画面の部品の名前の頭、fine は −／＋ボタン1回ぶん）
type GarbageRule =
  { key :: String, id :: String, label :: String, aria :: String
  , lo :: Number, hi :: Number, step :: Number, fine :: Number, fineName :: String
  , get :: Settings -> Number, set :: Number -> Settings -> Settings, fmt :: Number -> String
  }

garbageRules :: Array GarbageRule
garbageRules =
  [ { key: "garbageDelay", id: "delay", label: "遅れ", aria: "おじゃまの遅れ"
    , lo: 0.0, hi: 5000.0, step: 10.0, fine: 10.0, fineName: "0.01秒"
    , get: _.garbageDelay, set: \v s -> s { garbageDelay = v }, fmt: \v -> fixed2 (v / 1000.0) <> "秒"
    }
  , { key: "comboRate", id: "combo", label: "連続の倍率", aria: "連続消去の倍率"
    , lo: 0.0, hi: 3.0, step: 0.01, fine: 0.01, fineName: "0.01"
    , get: _.comboRate, set: \v s -> s { comboRate = v }, fmt: \v -> "×" <> fixed2 v
    }
  ]

-- | 消した行数ごとの振動
buzz :: Array (Array Int)
buzz = [ [ 0 ], [ 15 ], [ 30 ], [ 30, 40, 30 ], [ 40, 50, 40, 50, 90 ] ]

-- ===== 状態 =====

-- | メニューの設定（端末に「blk-」のキーで1つずつ保存する）
type Settings =
  { count :: Int, mode :: String, sprintLines :: Int, ultraMin :: Int
  , next :: Int, hold :: Int, pieces :: String, pentoRatio :: Int, pentoColor :: Boolean, skin5 :: String
  , garbageDelay :: Number, comboRate :: Number, cols :: Int, rows :: Int, p1 :: String
  , theme :: String, bg :: String, skin :: String, attackFx :: String
  }

-- | 音の設定（soft：効果音のやわらかさ 0〜1）
type SoundSet = { sfx :: Number, bgm :: Number, soft :: Number, track :: String }

type Player = { i :: Int, game :: Ref Game, human :: Boolean, fx :: Fx, ai :: Ref (Maybe Ctl), rank :: Ref (Maybe Int) }

-- | 盤面ごとのキャンバス
-- | layer：盤面の止まっている部分の作り置き（R.drawBoard が使う）
type View = { cv :: D.Element, side :: D.Element, ctx :: Maybe C.Ctx, sctx :: Maybe C.Ctx, cell :: Number, u :: Number, layer :: Ref (Maybe R.Layer) }

type ZView = { ctx :: C.Ctx, sctx :: Maybe C.Ctx, cell :: Number, u :: Number, layer :: Ref (Maybe R.Layer) }

-- | 前に描いたときの様子。変わっていなければ描き直さない（描くのがいちばん重いため）
type Painted = { g :: Maybe Game, busy :: Boolean, tag :: String }

-- | いまのゲームの決まりごと（mode は1人のときだけ。対戦は "vs"）
type Match = { n :: Int, mode :: String, target :: Int, rule :: Rule }

type App =
  { set :: Ref Settings
  , fxo :: Ref FxOpts
  , snd :: Ref SoundSet
  , ais :: Ref (Array AIParams)
  , stats :: Ref S.Data
  , theme :: Ref Theme
  , sound :: Snd.Sound
  , attack :: AF.AttackFx
  , players :: Ref (Array Player)
  , views :: Ref (Array View)
  , zoomIdx :: Ref (Maybe Int)
  , zoomViews :: Ref (Array ZView)
  , painted :: Ref (Array (Maybe Painted))
  , zpainted :: Ref (Array (Maybe Painted))
  , running :: Ref Boolean
  , paused :: Ref Boolean
  , last :: Ref Number
  , editing :: Ref Int
  , elapsed :: Ref Number
  , rushT :: Ref Number
  , match :: Ref (Maybe Match)
  , playTime :: Ref Number
  , size :: Ref Size
  , clearArmed :: Ref Number
  , lastTag :: Ref String
  -- | 配置のために名前欄を測っている間は、文字を縮めずにいちばん大きい文字で入れる
  , measuring :: Ref Boolean
  , vis :: Ref { winH :: Number, top :: Number, h :: Number }
  }

-- ===== 小さな道具 =====

el :: String -> Effect D.Element
el = D.byId

-- | 数を JavaScript と同じ書き方で（16.0 ではなく 16）
jsNum :: Number -> String
jsNum n = let s = show n in fromMaybe s (Str.stripSuffix (Str.Pattern ".0") s)

px :: Number -> String
px n = jsNum n <> "px"

fixed2 :: Number -> String
fixed2 = toStringWith (fixed 2)

idx :: forall a. Array a -> Int -> Maybe a
idx = A.index

upTo :: Int -> Int -> Array Int
upTo a b = if b < a then [] else A.range a b

attrBool :: Boolean -> String
attrBool b = if b then "true" else "false"

-- ===== 端末に保存 =====

getN :: String -> Number -> Effect Number
getN k d = D.storeGet k <#> \v -> fromMaybe d (v >>= D.asNumber)

getI :: String -> Int -> Effect Int
getI k d = getN k (toNumber d) <#> \n -> floor (n + 0.5)

getS :: String -> String -> Effect String
getS k d = D.storeGet k <#> \v -> fromMaybe d (v >>= D.asString)

getB :: String -> Boolean -> Effect Boolean
getB k d = D.storeGet k <#> \v -> fromMaybe d (v >>= D.asBool)

-- | AI 設定は4人分を持つ（P1 が AI のときは0番を使う）
loadAIs :: Effect (Array AIParams)
loadAIs = do
  saved <- D.storeGet "ais"
  let arr = fromMaybe [] (saved >>= D.asArray)
  pure $ map (one <<< idx arr) (upTo 0 (maxPlayers - 1))
  where
  has raw k = isJust (D.field raw k)
  one Nothing = AC.makeConfig "normal"
  one (Just raw) =
    let
      cfg0 = D.mergeTyped (AC.makeConfig "normal") (Just raw)
      -- 旧版の「先読みオン・オフ」を手数に置き換える
      cfg1 = case D.field raw "look" >>= D.asBool of
        Just look | not (has raw "depth") -> cfg0 { depth = if look then 1.0 else 0.0 }
        _ -> cfg0
      -- 後から増えた項目（4行・5行消しの加点）が無い古い設定は、元のプリセットに合わせた値を入れる（プリセット表示を保つため）
      added = A.filter (not <<< has raw) [ "wTetris", "wPenta" ]
      same p a b = case p.kind of
        Slider s -> s.get a == s.get b
        Toggle t -> t.get a == t.get b
      match = A.find (\pr -> all (\p -> A.elem p.key added || same p pr.cfg cfg1) AC.params) AC.presets
      fill c k = case k of
        "wTetris" -> c { wTetris = maybe 0.0 (_.cfg.wTetris) match }
        _ -> c { wPenta = maybe 0.0 (_.cfg.wPenta) match }
    in
      A.foldl fill cfg1 added
  maybe d f = case _ of
    Nothing -> d
    Just x -> f x

loadSettings :: Effect Settings
loadSettings = do
  count <- getI "count" 2
  mode0 <- getS "mode" "endless"
  sprint0 <- getI "sprintLines" (modeDef "sprint")
  ultra0 <- getI "ultraMin" (modeDef "ultra")
  next <- getI "next" 1
  hold <- getI "hold" 1
  pieces <- getS "pieces" "tetro"
  pentoRatio <- getI "pentoRatio" 50
  pentoColor <- getB "pentoColor" true
  skin5 <- getS "skin5" "retro"
  garbageDelay <- getN "garbageDelay" 0.0
  comboRate <- getN "comboRate" 0.5
  cols <- getI "cols" 10
  rows <- getI "rows" 20
  p1 <- getS "p1" "human"
  theme <- getS "theme" "soda"
  bg <- getS "bg" "plain"
  skin <- getS "skin" "gloss"
  attackFx <- getS "attackFx" "orb"
  -- 古い保存データや、表に無い値になっていたら初期値に戻す
  let
    mode = if A.any (\m -> m.id == mode0) S.modes then mode0 else "endless"
    sprintLines = if A.elem sprint0 (modeTargets "sprint") then sprint0 else modeDef "sprint"
    ultraMin = if A.elem ultra0 (modeTargets "ultra") then ultra0 else modeDef "ultra"
  pure { count, mode, sprintLines, ultraMin, next, hold, pieces, pentoRatio, pentoColor, skin5, garbageDelay, comboRate, cols, rows, p1, theme, bg, skin, attackFx }

modeOf :: String -> S.Mode
modeOf id = fromMaybe { id: "endless", name: "エンドレス", menu: "エンドレス", unit: "", targets: [], def: 0, hint: "" } (A.find (\m -> m.id == id) S.modes)

modeDef :: String -> Int
modeDef = _.def <<< modeOf

modeTargets :: String -> Array Int
modeTargets = _.targets <<< modeOf

-- ===== いまの様子 =====

-- | いま選んでいる一人用モードの目標（エンドレスは 0）
targetOf :: Settings -> String -> Int
targetOf s = case _ of
  "sprint" -> s.sprintLines
  "ultra" -> s.ultraMin
  _ -> 0

-- | ルール（記録を分ける単位）。5マスの棒（幅5）が入るよう、5マスを使うときは幅を5以上にする
ruleNow :: Settings -> Rule
ruleNow s = { cols: if s.pieces == "tetro" then s.cols else max 5 s.cols, rows: s.rows, pieces: s.pieces, pentoRatio: s.pentoRatio }

aiCfg :: App -> Int -> Effect AIParams
aiCfg app i = Ref.read app.ais <#> \a -> fromMaybe (AC.makeConfig "normal") (idx a i)

aiLabel :: App -> Int -> Effect String
aiLabel app i = AC.presetName <$> aiCfg app i

isHumanSlot :: Settings -> Int -> Boolean
isHumanSlot s i = i == 0 && s.p1 == "human"

inGame :: App -> Effect Boolean
inGame app = (||) <$> Ref.read app.running <*> Ref.read app.paused

shownCount :: App -> Effect Int
shownCount app = do
  g <- inGame app
  ps <- Ref.read app.players
  s <- Ref.read app.set
  pure if g && not (A.null ps) then A.length ps else s.count

hasHuman :: App -> Effect Boolean
hasHuman app = do
  g <- inGame app
  ps <- Ref.read app.players
  s <- Ref.read app.set
  pure case A.head ps of
    Just p | g -> p.human
    _ -> s.p1 == "human"

humanAt :: App -> Int -> Effect Boolean
humanAt app i = do
  ps <- Ref.read app.players
  s <- Ref.read app.set
  pure case idx ps i of
    Just p -> p.human
    Nothing -> isHumanSlot s i

nameOf :: App -> Int -> Effect String
nameOf app i = humanAt app i <#> \h -> if h then "あなた" else "P" <> show (i + 1)

holdCount :: App -> Effect Int
holdCount app = do
  ps <- Ref.read app.players
  case A.head ps of
    Just p -> _.cfg.holdCount <$> Ref.read p.game
    Nothing -> _.hold <$> Ref.read app.set

skinNow :: App -> Effect Sk.Skin
skinNow app = Sk.skinById <<< _.skin <$> Ref.read app.set

applySkin5 :: App -> Effect Unit
applySkin5 app = do
  s <- Ref.read app.set
  Look.setPentoSkin (A.find (\k -> k.id == s.skin5) Sk.skins)

sfx :: App -> String -> Effect Unit
sfx app name = Snd.play app.sound name false 0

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
      pure (not (maybe' false _.human (A.head ps)) && p.i == fromMaybe 0 z)

maybe' :: forall a b. b -> (a -> b) -> Maybe a -> b
maybe' d f = case _ of
  Nothing -> d
  Just x -> f x

-- | 名前欄に出すモード（ゲーム中はそのゲームの決まり、始まる前はメニューで選んでいるもの）
viewMode :: App -> Effect { mode :: String, target :: Int }
viewMode app = do
  ps <- Ref.read app.players
  m <- Ref.read app.match
  s <- Ref.read app.set
  pure case m of
    Just x | not (A.null ps) -> { mode: x.mode, target: x.target }
    _ -> if s.count == 1 then { mode: s.mode, target: targetOf s s.mode } else { mode: "vs", target: 0 }

-- ===== テーマ =====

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

unsafeHead :: forall a. Array a -> a
unsafeHead xs = case A.head xs of
  Just x -> x
  Nothing -> unsafeHead xs

-- ===== レイアウト =====

-- | HOLD・NEXT の帯の幅を、盤面1マスの何倍にするか（縦に入りきるよう小さくする）
sideRatio :: App -> Number -> Effect Number
sideRatio app units = do
  sz <- Ref.read app.size
  pure (4.6 * min 0.5 ((toNumber sz.rows - 0.2) / (units + calloutUnits)))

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

traverse_ :: forall a. (a -> Effect Unit) -> Array a -> Effect Unit
traverse_ = flip for_


type TagSize = { th :: Number, tw :: Number }

type Plan = { kind :: String, m :: Int, cols :: Int }

-- | 盤面の並べ方：全員を1画面に収める（スクロールしない）
-- | 人が操作するとき：P1 を大きく、ほかは右に縦並び か 下に横並び（P1 が大きくなるほう）
-- | 全員 AI のとき　：全員を同じ大きさで、いちばん大きく映る列の数で並べる
-- | 小さな盤面の名前欄は、文字を小さくした「mini」にして場所をとらないようにする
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
  w <- (_ - 24.0) <$> D.clientWidth arena -- 余白と枠線のぶんを引く
  h <- (_ - 20.0) <$> D.clientHeight arena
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
    sg = if hasSide then 6.0 else 0.0
    -- 横に広く縦が短い画面（スマホの横向きなど）では、名前欄を盤面の左に置いて、縦を盤面に使う
    wide = w > h * 1.15
  D.toggleClass bodyEl "wide" wide

  -- どの盤面を小さな名前欄にするか決めてから、名前欄の実際の大きさを測る（文字の大きさの設定で変わるため）
  views0 <- Ref.read app.views
  panes <- for views0 \v -> D.closest v.cv ".pane" <#> toMaybe
  let mini i = n > 1 && (if human then i > 0 else n >= 3)
  forWithIndex_ panes \i p -> for_ p \pe -> D.toggleClass pe "mini" (mini i)
  let
    measure mp = case mp of
      Nothing -> pure { th: 0.0, tw: 0.0 }
      Just p -> do
        t <- D.queryIn p ".tag"
        case toMaybe t of
          Nothing -> pure { th: 0.0, tw: 0.0 }
          Just te ->
            if wide then D.offsetWidth te <#> \x -> { th: 0.0, tw: x + 10.0 }
            else D.offsetHeight te <#> \x -> { th: x + 6.0, tw: 0.0 }
  -- 中身を入れてから測る。文字はいちばん大きいままで測る（今の幅に合わせて縮めた大きさで測ると、
  -- 前の配置しだいで結果が変わり、盤面の幅が揺れるため）
  Ref.write true app.measuring
  forWithIndex_ views0 \i _ -> setTagFor app i false
  Ref.write false app.measuring
  big <- measure (join (idx panes 0))
  small <- if n > 1 then measure (join (idx panes 1)) else pure big
  let
    -- 盤面＋HOLD・NEXT＋名前欄が w×h に入る1マスの大きさ
    fitIn ww hh t = max 2.0 (min ((hh - t.th) / rows) ((ww - sg - t.tw) / (cols + f)))
    m = n - 1
    l = cols + f
    mf = toNumber m
    -- ほかの盤面の大きさを P1 の k 倍として、k を変えながら一番よい並べ方を探す（P1 を優先、ほかも見やすく）
    search k best
      | k > 0.701 = best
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
                score = c * (1.0 + 1.2 * k)
              in
                if c > 0.0 && maybe' true (\x -> score > x.score) b then Just { kind, c, s: c * k, score } else b
          in
            search (k + 0.05) (A.foldl pick best [ "side" /\ cA, "below" /\ cB ])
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
    res :: { plan :: Plan, cells :: Array Number }
    res =
      if n == 1 then { plan: { kind: "", m: 0, cols: 1 }, cells: [ fitIn w h big ] }
      else if human then
        let
          b = fromMaybe { kind: "side", c: 2.0, s: 2.0, score: 0.0 } (search 0.3 Nothing)
        in
          { plan: { kind: b.kind, m, cols: 1 }, cells: A.cons b.c (A.replicate (n - 1) b.s) }
      else { plan: { kind: "", m: 0, cols: allAI.cols }, cells: A.replicate n allAI.s }

  let mainPane = join (idx panes 0)
  for_ mainPane \mainEl -> do
    let others = A.mapMaybe identity (A.drop 1 panes)
    case res.plan.kind of
      "side" -> do
        D.setStyle arena "gridTemplateColumns" "auto auto"
        D.setStyle mainEl "gridColumn" "1"
        D.setStyle mainEl "gridRow" ("1 / span " <> show res.plan.m)
        for_ others \p -> D.setStyle p "gridColumn" "2"
      "below" -> do
        D.setStyle arena "gridTemplateColumns" ("repeat(" <> show res.plan.m <> ", auto)")
        D.setStyle mainEl "gridColumn" "1 / -1"
        D.setStyle mainEl "gridRow" ""
        for_ others \p -> D.setStyle p "gridColumn" ""
      _ -> do
        D.setStyle arena "gridTemplateColumns" ("repeat(" <> show res.plan.cols <> ", auto)")
        D.setStyle mainEl "gridColumn" ""
        D.setStyle mainEl "gridRow" ""
        for_ others \p -> D.setStyle p "gridColumn" ""

  views <- for (A.mapWithIndex (\i v -> i /\ v) views0) \(i /\ v) -> do
    let
      cell = max 2.0 (N.floor (fromMaybe 2.0 (idx res.cells i))) -- 画面に入る大きさを優先
      u = if hasSide then cell * f / 4.6 else 0.0
    ctx <- C.sizeOpaque (D.toCanvas v.cv) (cols * cell) (rows * cell)
    D.setHidden v.side (not hasSide)
    sctx <- if hasSide then Just <$> C.sizeCanvas (D.toCanvas v.side) (R.sideWidth u) (units * u + 2.0) else pure Nothing
    -- 列の幅は「盤面＋HOLD・NEXT」に固定する（名前欄が長くても列が広がって画面からはみ出さないように）
    for_ (join (idx panes i)) \p ->
      D.setStyle p "width" (if wide then "" else px (cols * cell + (if hasSide then sg + R.sideWidth u else 0.0)))
    co <- D.byIdN ("co" <> show i)
    placeCallout app (toMaybe co) cell u hasSide
    pure v { ctx = Just ctx, sctx = sctx, cell = cell, u = u }
  Ref.write views app.views
  -- 枠が変わったので文字の大きさを測り直す
  D.queryAll "[data-fit]" >>= traverse_ \e -> D.setText e "" *> D.clearCache e *> D.setData e "shape" ""
  layoutZoom app
  draw app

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
    w <- (_ - 24.0) <$> D.clientWidth z
    h <- (_ - 120.0) <$> D.clientHeight z
    let cell = max 8.0 (N.floor (min (h / rows) ((w - (if hasSide then 6.0 else 0.0)) / (cols + f))))
    ps <- Ref.read app.players
    zv <- for ps \p -> do
      let u = cell * f / 4.6
      cv <- el ("zcv" <> show p.i)
      ctx <- C.sizeOpaque (D.toCanvas cv) (cols * cell) (rows * cell)
      side <- el ("zside" <> show p.i)
      D.setHidden side (not hasSide)
      sctx <- if hasSide then Just <$> C.sizeCanvas (D.toCanvas side) (R.sideWidth u) (units * u + 2.0) else pure Nothing
      co <- D.byIdN ("zco" <> show p.i)
      placeCallout app (toMaybe co) cell u hasSide
      layer <- Ref.new Nothing
      pure { ctx, sctx, cell, u, layer }
    Ref.write zv app.zoomViews
    cw <- D.clientWidth z
    D.setScrollLeft z (toNumber zi * cw)

openZoom :: App -> Int -> Effect Unit
openZoom app i = do
  ps <- Ref.read app.players
  when (isJust (idx ps i)) do
    Ref.write (Just i) app.zoomIdx
    buildZoom app
    el "zoom" >>= flip D.setHidden false
    layoutZoom app
    showZoomPos app
    draw app

closeZoom :: App -> Effect Unit
closeZoom app = do
  Ref.write Nothing app.zoomIdx
  el "zoom" >>= flip D.setHidden true
  Ref.write [] app.zoomViews
  el "zpages" >>= flip D.setHtml ""

showZoomPos :: App -> Effect Unit
showZoomPos app = do
  zi <- fromMaybe 0 <$> Ref.read app.zoomIdx
  n <- A.length <$> Ref.read app.players
  el "zpos" >>= flip D.setText (show (zi + 1) <> " / " <> show n)
  el "zprev" >>= flip D.setDisabled (zi <= 0)
  el "znext" >>= flip D.setDisabled (zi >= n - 1)

goZoom :: App -> Int -> Effect Unit
goZoom app d = do
  zi <- fromMaybe 0 <$> Ref.read app.zoomIdx
  n <- A.length <$> Ref.read app.players
  z <- el "zpages"
  cw <- D.clientWidth z
  reduce <- D.reducedMotion
  let i = max 0 (min (n - 1) (zi + d))
  D.scrollToLeft z (toNumber i * cw) (not reduce)

-- ===== 名前欄 =====

-- | 数字が枠からはみ出すときは、入るまで文字を小さくする
fitText :: Boolean -> D.Element -> String -> Int -> Effect Unit
fitText measuring e text mx = do
  D.setData e "fit" "1"
  if measuring then D.setText e text *> D.setStyle e "fontSize" (show mx <> "px")
  else do
    cur <- D.getText e
    unless (cur == text) do
      D.setText e text
      shrink e mx 9

-- | 数字だけが変わったときは測り直さない（数字はどれも同じ幅（tabular-nums）なので、はみ出し方は変わらない。
-- | 測ると画面の配置計算が毎回走って重い。得点は落とすたびに変わるため）
fitHTML :: Boolean -> D.Element -> String -> Int -> Effect Unit
fitHTML measuring e html mx = do
  D.setData e "fit" "1"
  if measuring then D.clearCache e *> D.setData e "shape" "" *> D.setHtml e html *> D.setStyle e "fontSize" (show mx <> "px")
  else do
    changed <- D.setHtmlCached e html
    when changed do
      let shape = digitShape html
      old <- D.getData e "shape"
      unless (old == toNullable (Just shape)) do
        D.setData e "shape" shape
        shrink e mx 10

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
  mini <- if big then pure false else maybe' (pure false) (\p -> D.hasClass p "mini") pane
  nm <- nameOf app i
  label <- aiLabel app i
  measuring <- Ref.read app.measuring
  fitText measuring who (if human then nm else nm <> "・" <> label) (if big then 22 else if mini then 13 else 17)
  g <- for (idx ps i) \p -> Ref.read p.game
  rank <- maybe' (pure Nothing) (\p -> Ref.read p.rank) (idx ps i)
  pt <- Ref.read app.playTime
  m <- viewMode app
  -- 中身は数字と決まった文字だけ（入力された文字は入らない）。始まる前は 0 を出して、名前欄の高さを変えない
  -- 一人用のモードでは、ライン：タイムと残りの行数、時間：得点と残り時間
  let
    rk = maybe' "" (\r -> "<b class=\"rank\">" <> show r <> "位</b>") rank
    score = "<div class=\"r\">" <> rk <> "<span>得点</span><b>" <> S.num (maybe' 0 _.score g) <> "</b></div>"
    lines = "<div class=\"r\"><span>行数</span><b>" <> S.num (maybe' 0 _.lines g) <> "</b></div>"
    time = if isJust g then pt else 0.0
    html = case m.mode of
      "sprint" -> "<div class=\"r\"><span>タイム</span><b>" <> S.fmtTime time 1 <> "</b></div>"
        <> "<div class=\"r\"><span>行数</span><b>" <> S.num (maybe' 0 _.lines g) <> "<small>/" <> show m.target <> "</small></b></div>"
      "ultra" -> score <> "<div class=\"r\"><span>残り</span><b>" <> S.fmtTime (toNumber m.target * 60000.0 - time) 1 <> "</b></div>"
      _ -> score <> lines
  fitHTML measuring sub html (if big then 20 else if mini then 12 else 16)
  -- 名前の行の右：レベルと、1段落ちるのにかかる時間（落ちる速さ）
  let lv = "Lv<b>" <> show (maybe' 1 _.level g) <> "</b><small>" <> fixed2 (maybe' 800.0 E.speed g / 1000.0) <> "秒/段</small>"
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
      maybe' (pure { left: 0.0, top: 0.0, width: 0.0, height: 0.0 }) (\v -> D.rect v.cv) (idx vs i)

-- ===== 消した行数と連続回数 =====
-- | 消したときだけ、盤面の右下（HOLD・NEXT と同じ列、同じ幅）に演出つきで出す。HOLD・NEXT が無いときは出さない

callout :: Int -> Int -> Int -> Effect Unit
callout i cleared combo = do
  let
    html = "<div class=\"lbl\">消去</div><div class=\"box" <> (if cleared >= 4 then " hot" else "") <> "\"><b>×" <> show cleared <> "</b></div>"
      <> (if combo >= 2 then "<div class=\"lbl\">連続</div><div class=\"box hot\"><b>" <> show combo <> "</b></div>" else "")
  els <- A.mapMaybe toMaybe <$> traverse' D.byIdN [ "co" <> show i, "zco" <> show i ]
  for_ els \e -> do
    hidden <- D.getHidden e
    unless hidden do
      D.setHtml e html
      -- アニメーションを最初からやり直す：同じ動きで名前だけ違う show と show2 を入れ替える
      -- （前は class を外して配置を計算させてから付け直していたが、消すたびに配置の計算が走って重かった）
      a <- D.hasClass e "show"
      D.toggleClass e "show" (not a)
      D.toggleClass e "show2" a

traverse' :: forall a b. (a -> Effect b) -> Array a -> Effect (Array b)
traverse' f xs = for xs f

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
    D.setStyle e "left" (px (ol + toNumber sz.cols * cell + 6.0))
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
  paint app

-- | 毎フレーム：前に描いたときから変わったところだけ描き直す
-- | （盤面：置かれたブロック・落ちているブロック・おじゃまの帯・演出、横の帯：HOLD と NEXT、名前欄：数字）
paint :: App -> Effect Unit
paint app = do
  vs <- Ref.read app.views
  ps <- Ref.read app.players
  th <- Ref.read app.theme
  sk <- skinNow app
  s <- Ref.read app.set
  sz <- Ref.read app.size
  hc <- holdCount app
  prev <- Ref.read app.painted
  now <- forWithIndex vs \i v -> for v.ctx \ctx -> do
    let p = idx ps i
    g <- for p \q -> Ref.read q.game
    busy <- maybe' (pure false) (\q -> F.busy q.fx) p
    tag <- tagKey app i g
    let old = join (idx prev i)
    unless (maybe' false (\o -> not o.busy && not busy && sameBoard o.g g) old || (Perf.flag "nodraw" && isJust old)) do
      R.drawBoard ctx (toNullable g) sz.cols sz.rows v.cell th sk (maybe' false _.human p) (toNullable (_.fx <$> p)) v.layer
    unless (maybe' false (\o -> sameSide o.g g) old || (Perf.flag "nodraw" && isJust old)) do
      for_ v.sctx \sc -> R.drawSide sc (toNullable g) v.u th sk s.next hc (isNothing old)
    unless (maybe' false (\o -> o.tag == tag) old || (Perf.flag "notag" && isJust old)) (setTagFor app i false)
    pure { g, busy, tag }
  Ref.write now app.painted
  -- 拡大表示は、見ている盤面と両隣だけ描く（描かなかった盤面は、次に見えたとき描き直す）
  zi <- Ref.read app.zoomIdx
  zv <- Ref.read app.zoomViews
  zprev <- Ref.read app.zpainted
  znow <- forWithIndex zv \i v -> case idx ps i of
    Just p | maybe' false (\z -> absI (i - z) <= 1) zi -> do
      g <- Ref.read p.game
      busy <- F.busy p.fx
      tag <- tagKey app i (Just g)
      let old = join (idx zprev i)
      unless (maybe' false (\o -> not o.busy && not busy && sameBoard o.g (Just g)) old) do
        R.drawBoard v.ctx (toNullable (Just g)) sz.cols sz.rows v.cell th sk false (toNullable (Just p.fx)) v.layer
      unless (maybe' false (\o -> sameSide o.g (Just g)) old) do
        for_ v.sctx \sc -> R.drawSide sc (toNullable (Just g)) v.u th sk s.next g.cfg.holdCount (isNothing old)
      unless (maybe' false (\o -> o.tag == tag) old) (setTagFor app i true)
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
  rank <- maybe' (pure Nothing) (\p -> Ref.read p.rank) (idx ps i)
  pt <- Ref.read app.playTime
  m <- viewMode app
  let
    time = if isJust g then pt else 0.0
    shown = case m.mode of
      "sprint" -> S.fmtTime time 1
      "ultra" -> S.fmtTime (toNumber m.target * 60000.0 - time) 1
      _ -> ""
  pure $ maybe' "-" (\x -> show x.score <> "|" <> show x.lines <> "|" <> show x.level) g
    <> "|" <> maybe' "" show rank <> "|" <> shown

-- ===== 進行 =====

-- | 前のゲームのプレイヤーを片づける（AI のワーカーも止める。止めないと残り続ける）
clearPlayers :: App -> Effect Unit
clearPlayers app = do
  ps <- Ref.read app.players
  for_ ps \p -> Ref.read p.ai >>= for_ <@> AC.stop
  Ref.write [] app.players
  Ref.write Nothing app.match

setSize :: App -> Int -> Int -> Effect Unit
setSize app c r = Ref.write (E.clampSize c r) app.size

-- | 新しい状態にしてから、起きたことを順に知らせる
runStep :: App -> Player -> Step -> Effect Unit
runStep app p st = do
  Ref.write st.game p.game
  for_ st.events (onEvent app p)

-- | 動けた・回せた・HOLD できたら true
tryStep :: Player -> (Game -> Maybe Game) -> Effect Boolean
tryStep p f = do
  g <- Ref.read p.game
  case f g of
    Just g' -> Ref.write g' p.game *> pure true
    Nothing -> pure false

onEvent :: App -> Player -> Event -> Effect Unit
onEvent app p = case _ of
  Locked info -> do
    F.onLock p.fx info
    when p.human (sfx app (if info.hard then "hard" else "lock"))
    hd <- heard app p
    when (info.cleared > 0 && hd) (sfx app ("clear" <> show (min info.cleared 4)))
    when (info.combo >= 2 && hd) (Snd.play app.sound "combo" false info.combo) -- 続くほど音が高くなる
  Garbage n -> do
    F.onGarbage p.fx n
    hd <- heard app p
    when hd (sfx app "garbage")
    when p.human (vibrate app [ 40 ])
  LevelUp _ -> when p.human (sfx app "levelup")
  -- 振動も消した行数で変える
  Cleared n -> when (p.human && p.i == 0) (vibrate app (fromMaybe [ 0 ] (idx buzz (min n 4))))
  Attack lines -> attack app p lines

-- | 攻撃は、まだ残っているほかのプレイヤーからランダムに1人へ
attack :: App -> Player -> Int -> Effect Unit
attack app p lines = do
  ps <- Ref.read app.players
  targets <- A.filterA (\q -> if q.i == p.i then pure false else not <<< _.over <$> Ref.read q.game) ps
  unless (A.null targets) do
    r <- random
    let t = fromMaybe p (idx targets (floor (r * toNumber (A.length targets))))
    Ref.modify_ (E.receive lines) t.game
    hd <- heard app p
    when hd (sfx app "attack")
    -- 送った演出：送った側に「P3へ +2」、受け取る盤面へ飛ばし、届いたら受け取った側がはじける
    s <- Ref.read app.set
    unless (s.attackFx == "none") do
      o <- Ref.read app.fxo
      when o.text (nameOf app t.i >>= F.sent p.fx lines)
      from <- boardRect app p.i
      to <- boardRect app t.i
      AF.send app.attack s.attackFx from to lines (F.hit t.fx lines)

-- | AI が盤面を動かすときの窓口（人の操作と違って音は鳴らさない）
handleOf :: App -> Player -> AC.Handle
handleOf app p =
  { game: Ref.read p.game
  , move: \dx -> tryStep p (E.move dx)
  , rotate: tryStep p E.rotate
  , hold: tryStep p (E.hold (-1))
  , hardDrop: Ref.read p.game >>= runStep app p <<< E.hardDrop
  , softDrop: Ref.read p.game >>= runStep app p <<< E.softDrop
  }

start :: App -> Effect Unit
start app = do
  clearPlayers app -- 前のゲームのワーカーを止める
  s <- Ref.read app.set
  let rule = ruleNow s
  setSize app rule.cols rule.rows
  sz <- Ref.read app.size
  let n = s.count
  Ref.write (Just { n, mode: if n == 1 then s.mode else "vs", target: if n == 1 then targetOf s s.mode else 0, rule }) app.match
  Ref.write 0.0 app.playTime
  let
    cfg =
      { cols: sz.cols, rows: sz.rows, holdCount: s.hold, garbageDelay: s.garbageDelay, comboRate: s.comboRate
      , pieces: if A.any (\x -> x.id == s.pieces) E.pieceSets then s.pieces else "tetro"
      , pentoRatio: max 0.0 (min 1.0 (toNumber s.pentoRatio / 100.0))
      }
  ps <- for (upTo 0 (n - 1)) \i -> do
    r <- random
    game <- Ref.new (E.newGame cfg (floor (r * 2147483648.0) .|. 1))
    fx <- F.newFx app.fxo
    ai <- Ref.new Nothing
    rank <- Ref.new Nothing
    let p = { i, game, human: isHumanSlot s i, fx, ai, rank }
    unless p.human do
      ctl <- AC.newCtl (handleOf app p) (aiCfg app i) true
      Ref.write (Just ctl) ai
    F.setOnCallout fx (callout i)
    pure p
  Ref.write ps app.players
  Ref.write true app.running
  Ref.write false app.paused
  Ref.write 0.0 app.elapsed
  Ref.write 0.0 app.rushT
  closeZoom app
  AF.clear app.attack
  resetCallouts
  sfx app "start"
  hideOverlay app
  pads <- el "pads"
  D.toggleClass pads "off" (not (maybe' false _.human (A.head ps)))
  layout app
  D.perfNow >>= flip Ref.write app.last
  D.raf (loop app)

halfCount :: Ref Int
halfCount = unsafePerformEffect (Ref.new 0)

loop :: App -> Number -> Effect Unit
loop app now = do
  running <- Ref.read app.running
  paused <- Ref.read app.paused
  when (running && not paused) do
    t0f <- D.perfNow
    last <- Ref.read app.last
    let dt = min 100.0 (now - last)
    Ref.write now app.last
    Ref.modify_ (_ + dt) app.playTime
    AF.update app.attack dt
    AF.draw app.attack
    -- AI は普段はワーカーで同時に考える。ワーカーが使えない環境では画面側で考え、
    -- 1フレームで考えすぎないよう、長く待っている AI から順に考える（必ず1人は考える）
    t0 <- D.perfNow
    thought <- Ref.new false
    ps <- Ref.read app.players
    keyed <- for ps \p -> do
      ai <- Ref.read p.ai
      ws <- maybe' (pure 0.0) AC.waitSince ai
      pure { p, k: if ws == 0.0 then infinity else ws }
    for_ (map _.p (A.sortBy (comparing _.k) keyed)) \p -> do
      F.update p.fx dt
      g <- Ref.read p.game
      unless g.over do
        Ref.read p.ai >>= for_ <@> \ai -> do
          w <- AC.hasWorker ai
          np <- AC.needsPlan ai
          th' <- Ref.read thought
          t1 <- D.perfNow
          let
            mustThink = not w && np
            canThink = not th' || t1 - t0 < aiBudget
          AC.update ai dt canThink
          when (mustThink && canThink) (Ref.write true thought)
        Ref.read p.game >>= runStep app p <<< E.update dt
    let n = A.length ps
    when (n > 1) (rush app dt)
    -- 脱落した人に順位をつける（同時なら同じ順位）
    alive <- A.filterA (\p -> isNothing <$> Ref.read p.rank) ps
    out <- A.filterA (\p -> _.over <$> Ref.read p.game) alive
    for_ out \p -> do
      Ref.write (Just (A.length alive - A.length out + 1)) p.rank
      unless p.human (sfx app "out")
    left <- A.filterA (\p -> isNothing <$> Ref.read p.rank) ps
    p0 <- D.perfNow
    -- 試し（?half）：描くのを2フレームに1回にする
    odd <- Ref.modify (_ + 1) halfCount
    unless (Perf.flag "half" && odd `mod` 2 == 1) (paint app)
    p1 <- D.perfNow
    Perf.frame (now - last) (p1 - t0f) (p1 - p0)
    m <- Ref.read app.match
    pt <- Ref.read app.playTime
    me <- for (A.head ps) \p -> { p, g: _, r: _ } <$> Ref.read p.game <*> Ref.read p.rank
    let
      meOver = maybe' false _.g.over me
      -- 一人用のモード：目標の行数を消した、または時間になったら終わり
      solo = case m, me of
        Just x, Just q | n == 1 && not q.g.over ->
          if x.mode == "sprint" && q.g.lines >= x.target then Just (pure unit)
          else if x.mode == "ultra" && pt >= toNumber x.target * 60000.0 then Just (Ref.write (toNumber x.target * 60000.0) app.playTime)
          else Nothing
        _, _ -> Nothing
    case solo of
      Just fix -> fix *> finish app true
      Nothing ->
        if (n == 1 && meOver) || (n > 1 && A.length left <= 1) || (n > 1 && maybe' false (\q -> q.p.human && isJust q.r) me) then finish app false
        else D.raf (loop app)
  where
  infinity = N.infinity

-- | 長引いた対戦の決着用：一定時間後、全員の下から定期的にせり上がる。段数はだんだん増える
rush :: App -> Number -> Effect Unit
rush app dt = do
  Ref.modify_ (_ + dt) app.elapsed
  elapsed <- Ref.read app.elapsed
  unless (elapsed < rushStart) do
    ps <- Ref.read app.players
    r0 <- Ref.read app.rushT
    when (r0 == 0.0) do
      for_ ps \p -> F.say p.fx "おじゃまタイム！" true 1.0 false
      sfx app "rush"
    Ref.modify_ (_ + dt) app.rushT
    r <- Ref.read app.rushT
    when (r >= rushEvery) do
      Ref.write 1.0 app.rushT
      let rows = 1 + floor ((elapsed - rushStart) / 20000.0)
      for_ ps \p -> do
        g <- Ref.read p.game
        unless g.over (Ref.write (E.receive rows g) p.game)

gameInfo :: Game -> S.GameInfo
gameInfo g =
  { score: g.score, lines: g.lines, placed: g.placed, maxCombo: g.maxCombo
  , quads: fromMaybe 0 (idx g.clearCounts 4), pentas: fromMaybe 0 (idx g.clearCounts 5) }

saveStats :: App -> Effect Unit
saveStats app = Ref.read app.stats >>= D.storeSet "stats"

-- | done：一人用のモードで目標まで遊びきったか（ラインを消しきった・時間になった）
finish :: App -> Boolean -> Effect Unit
finish app done = do
  Ref.write false app.running
  ps <- Ref.read app.players
  let n = A.length ps
  left <- A.filterA (\p -> isNothing <$> Ref.read p.rank) ps
  when (n > 1 && A.length left == 1) (for_ left \p -> Ref.write (Just 1) p.rank)
  draw app
  for_ (A.head ps) \me ->
    if n == 1 then finishSolo app me done
    else do
      ranks <- for ps \p -> Ref.read p.rank
      myRank <- fromMaybe 0 <$> Ref.read me.rank
      g <- Ref.read me.game
      -- 最後の2人が同時に詰まったときは引き分け（1位が2人以上）
      let tie = A.length (A.filter (_ == Just 1) ranks) > 1
      title <-
        if me.human then do
          m <- Ref.read app.match
          pt <- Ref.read app.playTime
          now <- D.dateNow
          for_ m \x -> do
            Ref.modify_ (S.recordVs now { n, rank: myRank, tie: tie && myRank == 1, game: gameInfo g, ms: pt, rule: x.rule }) app.stats
            saveStats app
          vibrate app (if myRank == 1 then [ 40, 60, 40 ] else [ 200 ])
          sfx app (if myRank == 1 then "win" else "lose")
          pure if myRank == 1 then (if tie then "引き分け" else "あなたの優勝！") else "あなたは " <> show myRank <> "位"
        else do
          let w = A.findIndex (_ == Just 1) ranks
          sfx app "win"
          pure case w of
            Just wi | not tie -> "P" <> show (wi + 1) <> " の優勝"
            _ -> "引き分け"
      showOverlay app "result" title ""
      showRanking app
      showResultStats app me false Nothing

finishSolo :: App -> Player -> Boolean -> Effect Unit
finishSolo app me done = do
  g <- Ref.read me.game
  m <- Ref.read app.match
  pt <- Ref.read app.playTime
  let
    mode = maybe' "endless" _.mode m
    target = maybe' 0 _.target m
    label = S.modeLabel mode target
    title = case mode of
      "sprint" -> if done then "クリア！" else "ゲームオーバー"
      "ultra" -> if done then "タイムアップ！" else "ゲームオーバー"
      _ -> "ゲームオーバー"
  res <-
    if me.human then case m of
      Just x -> do
        now <- D.dateNow
        d <- Ref.read app.stats
        let r = S.recordSolo now { mode, target, rule: x.rule, game: gameInfo g, ms: pt, done } d
        Ref.write r.data app.stats
        saveStats app
        pure (Just { isNew: r.isNew, best: toMaybe r.rec.best })
      Nothing -> pure Nothing
    else pure Nothing
  let isNew = maybe' false _.isNew res
  showOverlay app "result" title ((if me.human then "" else "AI・") <> label <> (if isNew then "　★新記録！" else ""))
  showResultStats app me true res
  vibrate app (if done then [ 40, 60, 40 ] else [ 200 ])
  sfx app (if done || isNew then "win" else "lose")

-- | 結果の数字（数字と決まった文字だけ）
showResultStats :: App -> Player -> Boolean -> Maybe { isNew :: Boolean, best :: Maybe Number } -> Effect Unit
showResultStats app p solo res = do
  g <- Ref.read p.game
  m <- Ref.read app.match
  pt <- Ref.read app.playTime
  let
    mode = maybe' "vs" _.mode m
    isNew = maybe' false _.isNew res
    row k v hot = "<div class=\"srow" <> (if hot then " hot" else "") <> "\"><span>" <> k <> "</span><b>" <> v <> "</b></div>"
    rows =
      (if solo && mode == "sprint" then [ row "タイム" (S.fmtTime pt 2) isNew ] else [])
        <> [ row "得点" (S.num g.score) (solo && mode /= "sprint" && isNew), row "行数" (S.num g.lines) false ]
        <> (if not solo || mode == "endless" then [ row "時間" (S.fmtTime pt 1) false ] else [])
        <> [ row "置いたブロック" (S.num g.placed <> "<small>（1秒に" <> fixed2 (toNumber g.placed / max 1.0 (pt / 1000.0)) <> "個）</small>") false
           , row "4行消し" (show (fromMaybe 0 (idx g.clearCounts 4)) <> "回") false
           ]
        <> (if g.cfg.pieces /= "tetro" then [ row "5行消し" (show (fromMaybe 0 (idx g.clearCounts 5)) <> "回") false ] else [])
        <> [ row "最大の連続" (show g.maxCombo <> "連続") false ]
        <> case res of
          Just r -> [ row "ベスト" (maybe' "—" (\b -> if mode == "sprint" then S.fmtTime b 2 else S.num (floor (b + 0.5)) <> "点") r.best) false ]
          Nothing -> []
  e <- el "resultStats"
  D.setHtml e ((if p.human then "" else "<p class=\"hint\">AIの結果は記録しません</p>") <> Str.joinWith "" rows)
  D.setHidden e false

showRanking :: App -> Effect Unit
showRanking app = do
  ps <- Ref.read app.players
  rows <- for ps \p -> do
    r <- Ref.read p.rank
    g <- Ref.read p.game
    nm <- nameOf app p.i
    lb <- aiLabel app p.i
    pure { k: fromMaybe 0 r, html: "\n    <li><b>" <> maybe' "残り" (\x -> show x <> "位") r <> "</b><span>" <> nm <> (if p.human then "" else "（" <> lb <> "）") <> "</span><span class=\"num\">" <> show g.lines <> "ライン</span></li>" }
  e <- el "ranking"
  D.setHtml e (A.foldMap _.html (A.sortBy (comparing _.k) rows))
  D.setHidden e false

pause :: App -> Effect Unit
pause app = do
  running <- Ref.read app.running
  paused <- Ref.read app.paused
  when (running && not paused) do
    Ref.write true app.paused
    sfx app "pause"
    showOverlay app "pause" "一時停止" "AIの調整はそのまま反映されます。人数や1人めの変更は「最初から」で反映されます。"

resume :: App -> Effect Unit
resume app = do
  running <- Ref.read app.running
  paused <- Ref.read app.paused
  when (running && paused) do
    Ref.write false app.paused
    sfx app "resume"
    hideOverlay app
    D.perfNow >>= flip Ref.write app.last
    D.raf (loop app)

-- | 人の操作。slot は HOLD の枠（-1 なら空いている枠か先頭）
act :: App -> String -> Int -> Effect Unit
act app a slot = do
  running <- Ref.read app.running
  paused <- Ref.read app.paused
  ps <- Ref.read app.players
  for_ (A.head ps) \me -> do
    g <- Ref.read me.game
    when (running && not paused && me.human && not g.over) do
      case a of
        "left" -> tryStep me (E.move (-1)) >>= flip when (sfx app "move")
        "right" -> tryStep me (E.move 1) >>= flip when (sfx app "move")
        "down" -> do
          runStep app me (E.softDrop g)
          g' <- Ref.read me.game
          when (g'.pieceId == g.pieceId && g'.piece.y > g.piece.y) (sfx app "soft")
        "rotate" -> tryStep me E.rotate >>= flip when (sfx app "rotate")
        "drop" -> runStep app me (E.hardDrop g)
        "hold" -> tryStep me (E.hold slot) >>= flip when (sfx app "hold")
        _ -> pure unit
      -- 描くのは毎フレームの paint に任せる（キャンバスは次のフレームで画面に出るので、ここで描いても早くならない。
      -- 前はここで全部描き直していて、ソフトドロップの連打などで重かった）

-- ===== メニュー =====

seg :: forall a. Array a -> (a -> String) -> String
seg xs f = A.foldMap f xs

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
  el "perfSeg" >>= flip D.setHtml ("<button type=\"button\" class=\"chip\" data-perf=\"1\" aria-pressed=\"" <> attrBool pf <> "\">" <> (if pf then "出している" else "出さない") <> "</button>")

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

fmtParam :: Number -> String -> Number -> String
fmtParam step unit v =
  let
    n = if step < 1.0 then fixed2 v else jsNum v
  in
    if unit == "" then n else n <> " " <> unit

renderPresets :: App -> Effect Unit
renderPresets app = do
  e <- Ref.read app.editing
  c <- aiCfg app e
  let cur = AC.presetOf c
  el "presetSeg" >>= flip D.setHtml (seg AC.presets (\p ->
    "<button type=\"button\" data-preset=\"" <> p.id <> "\" aria-pressed=\"" <> attrBool (Just p.id == cur) <> "\">" <> p.name <> "</button>")
    <> "<button type=\"button\" disabled aria-pressed=\"" <> attrBool (isNothing cur) <> "\">カスタム</button>")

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

openAI :: App -> Int -> Effect Unit
openAI app i = do
  Ref.write i app.editing
  renderAI app
  el "menuView" >>= flip D.setHidden true
  el "aiView" >>= flip D.setHidden false
  el "aiView" >>= flip D.setScrollTop 0.0

closeAI :: App -> Effect Unit
closeAI app = do
  el "aiView" >>= flip D.setHidden true
  el "menuView" >>= flip D.setHidden false
  renderMenu app
  draw app

saveAIs :: App -> Effect Unit
saveAIs app = Ref.read app.ais >>= D.storeSet "ais"

modifyAI :: App -> Int -> (AIParams -> AIParams) -> Effect Unit
modifyAI app i f = Ref.modify_ (\a -> fromMaybe a (A.modifyAt i f a)) app.ais

-- ===== 音 =====

saveSound :: App -> Effect Unit
saveSound app = Ref.read app.snd >>= D.storeSet "sound"

renderSound :: App -> Effect Unit
renderSound app = do
  s <- Ref.read app.snd
  el "bgmSeg" >>= flip D.setHtml (seg (map (\t -> { id: t.id, name: t.name }) Snd.tracks <> [ { id: "off", name: "オフ" } ]) \k ->
    "<button type=\"button\" class=\"chip\" data-track=\"" <> k.id <> "\" aria-pressed=\"" <> attrBool (k.id == s.track) <> "\">" <> k.name <> "</button>")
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
  "<div class=\"vol\"><span>" <> r.label <> "<output id=\"" <> r.id <> "Out\"></output></span>"
    <> "<input type=\"range\" id=\"" <> r.id <> "In\" min=\"" <> jsNum r.lo <> "\" max=\"" <> jsNum r.hi
    <> "\" step=\"" <> jsNum r.step <> "\" aria-label=\"" <> r.aria <> "\">"
    <> "<div class=\"fine\">" <> btn (-r.fine) "−" "へらす" <> btn r.fine "＋" "ふやす" <> "</div></div>"
  where
  btn d sym word = "<button type=\"button\" data-adj=\"" <> r.key <> "\" data-d=\"" <> jsNum d
    <> "\" aria-label=\"" <> r.fineName <> word <> "\">" <> sym <> "</button>"

renderGarbage :: App -> Effect Unit
renderGarbage app = do
  s <- Ref.read app.set
  for_ garbageRules \r -> do
    el (r.id <> "In") >>= flip D.setValue (jsNum (r.get s))
    el (r.id <> "Out") >>= flip D.setText (r.fmt (r.get s))
  let ex = Str.joinWith "・" (map (\c -> show c <> "連続 +" <> show (floor (s.comboRate * toNumber (c - 1) + 1.0e-9))) [ 2, 3, 4, 5 ])
  el "comboEx" >>= flip D.setText ("消した行のぶんに加えて送る段数：" <> ex)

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

-- ===== 画面の高さ =====
-- | アプリの中の表示では、ページを入れる枠が「実際に見えている範囲」より高いことがある
-- | （窓の高さを測っても枠の高さしか分からない）。そこで、ページ全体を覆う見えない目印を置き、
-- | 画面に実際に映っている部分の大きさを調べて、ゲームをその範囲に収める
applyAppHeight :: App -> Effect Unit
applyAppHeight app = do
  v <- Ref.read app.vis
  let
    known = v.h > 120.0 && v.h < v.winH - 2.0 -- 見えている範囲が分かればそちらを使う
    h = if known then v.h else v.winH
    top = if known then v.top else 0.0
  when (h > 0.0) (D.rootVar "--app-h" (show (N.round h # floor') <> "px"))
  D.rootVar "--app-top" (show (N.round top # floor') <> "px")
  where
  floor' = floor

fitAppHeight :: App -> Effect Unit
fitAppHeight app = do
  h <- D.viewportHeight
  Ref.modify_ (_ { winH = h }) app.vis
  applyAppHeight app

-- ===== 起動 =====

-- | ボタンの data-○○ を読む（無ければ Nothing）
dataOf :: D.Element -> String -> Effect (Maybe String)
dataOf e k = D.getData e k <#> \v -> case toMaybe v of
  Just "" -> Nothing
  x -> x

numOf :: String -> Number
numOf s = fromMaybe 0.0 (N.fromString s)

intOf :: String -> Int
intOf s = floor (numOf s)

closestN :: D.Element -> String -> Effect (Maybe D.Element)
closestN e sel = toMaybe <$> D.closest e sel

main :: Effect Unit
main = do
  ua <- D.userAgent
  when (Str.contains (Str.Pattern "Firefox/") ua) (C.setMaxRatio firefoxMaxRatio *> Perf.setBitmap true)
  Perf.init -- ?perf で計測表示、?dpr=数 で倍率の上限
  getB "perf" false >>= \on -> unless (not on) (Perf.setShown true)
  set <- loadSettings >>= Ref.new
  reduce <- D.reducedMotion
  fxo <- (D.mergeTyped (F.defaultFx reduce) <$> D.storeGet "fx") >>= Ref.new
  snd <- (D.mergeTyped { sfx: 0.7, bgm: 0.4, soft: 0.6, track: "soyokaze" } <$> D.storeGet "sound") >>= Ref.new
  ais <- loadAIs >>= Ref.new
  -- 前の版の記録（一人用のベスト・対戦の勝敗）も引き継ぐ
  rawStats <- D.storeGet "stats"
  oldBest <- getN "best" 0.0
  oldWin <- getI "win" 0
  oldGames <- getI "games" 0
  stats <- Ref.new (S.load (D.fromJson rawStats) { best: oldBest, win: oldWin, games: oldGames })
  theme <- Ref.new (unsafeHead T.themes)
  sound <- Snd.newSound (Ref.read snd <#> \s -> { sfx: s.sfx, bgm: s.bgm, soft: s.soft })
  attackEl <- el "fxLayer"
  attackFx <- AF.newAttackFx attackEl
  players <- Ref.new []
  views <- Ref.new []
  zoomIdx <- Ref.new Nothing
  zoomViews <- Ref.new []
  painted <- Ref.new []
  zpainted <- Ref.new []
  running <- Ref.new false
  paused <- Ref.new false
  last <- Ref.new 0.0
  editing <- Ref.new 0
  elapsed <- Ref.new 0.0
  rushT <- Ref.new 0.0
  match <- Ref.new Nothing
  playTime <- Ref.new 0.0
  s0 <- Ref.read set
  size <- Ref.new (E.clampSize s0.cols s0.rows)
  clearArmed <- Ref.new 0.0
  lastTag <- Ref.new ""
  measuring <- Ref.new false
  vis <- Ref.new { winH: 0.0, top: 0.0, h: 0.0 }
  let
    app =
      { set, fxo, snd, ais, stats, theme, sound, attack: attackFx, players, views, zoomIdx, zoomViews, painted, zpainted, running, paused, last
      , editing, elapsed, rushT, match, playTime, size, clearArmed, lastTag, measuring, vis }
    whenIdle f = do
      game <- inGame app
      unless game f

  -- AI の調整画面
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
  presetSeg <- el "presetSeg"
  D.on presetSeg "click" \e -> do
    b <- closestN (D.target e) "[data-preset]"
    k <- maybe' (pure Nothing) (\x -> dataOf x "preset") b
    for_ k \id -> do
      i <- Ref.read app.editing
      modifyAI app i (const (AC.makeConfig id))
      saveAIs app
      renderAI app
  copyAll <- el "copyAll"
  D.on copyAll "click" \_ -> do
    i <- Ref.read app.editing
    src <- aiCfg app i
    Ref.modify_ (map (const src)) app.ais
    saveAIs app
    D.setText copyAll "全AIに反映しました"
    void (D.setTimeout_ 1400 (D.setText copyAll "全AIにこの設定を使う"))
  el "aiBack" >>= \b -> D.on b "click" \_ -> closeAI app
  el "aiDone" >>= \b -> D.on b "click" \_ -> closeAI app

  -- メニューのボタン
  menuView <- el "menuView"
  D.on menuView "click" \e -> do
    mb <- closestN (D.target e) "button"
    for_ mb \b -> do
      let d = dataOf b
      count <- d "count"
      mode <- d "mode"
      target <- d "target"
      pcol <- d "pcol"
      pieces <- d "pieces"
      next <- d "next"
      hold <- d "hold"
      p1 <- d "p1"
      tune <- d "tune"
      themeId <- d "themeId"
      bg <- d "bg"
      skin5 <- d "skin5"
      skin <- d "skin"
      atkShake <- d "atkShake"
      atk <- d "atk"
      fx <- d "fx"
      perf <- d "perf"
      let
        restart = whenIdle (clearPlayers app *> layout app)
      case unit of
        _
          | Just v <- count -> do
              Ref.modify_ (_ { count = intOf v }) app.set
              D.storeSet "count" (intOf v)
              renderMenu app
              restart
          | Just v <- mode -> do
              Ref.modify_ (_ { mode = v }) app.set -- モードは次のゲームから
              D.storeSet "mode" v
              renderMenu app
              restart
          | Just v <- target -> do
              s <- Ref.read app.set
              if s.mode == "sprint" then do
                Ref.write s { sprintLines = intOf v } app.set
                D.storeSet "sprintLines" (intOf v)
              else do
                Ref.write s { ultraMin = intOf v } app.set
                D.storeSet "ultraMin" (intOf v)
              renderMenu app
              restart
          | Just v <- pcol -> do
              let on = v == "true" -- 色はすぐ変わる
              Ref.modify_ (_ { pentoColor = on }) app.set
              D.storeSet "pentoColor" on
              Look.setPentoColors on
              applySkin5 app
              renderMenu app
              draw app
          | Just v <- pieces -> do
              Ref.modify_ (_ { pieces = v }) app.set -- 次のゲームから
              D.storeSet "pieces" v
              renderMenu app
          | Just v <- next -> do
              Ref.modify_ (_ { next = intOf v }) app.set -- 表示数はプレイ中でもすぐ変わる
              D.storeSet "next" (intOf v)
              renderMenu app
              layout app
          | Just v <- hold -> do
              Ref.modify_ (_ { hold = intOf v }) app.set -- HOLD の数は次のゲームから
              D.storeSet "hold" (intOf v)
              renderMenu app
              restart
          | Just v <- p1 -> do
              Ref.modify_ (_ { p1 = v }) app.set
              D.storeSet "p1" v
              renderMenu app
              restart
          | Just v <- tune -> openAI app (intOf v)
          | Just v <- themeId -> applyTheme app v
          | Just v <- bg -> do
              bodyEl <- D.body
              b' <- BG.applyBackground v bodyEl 1.0
              Ref.modify_ (_ { bg = b'.id }) app.set
              D.storeSet "bg" b'.id
              renderMenu app
          | Just v <- skin5 -> do
              Ref.modify_ (_ { skin5 = v }) app.set
              D.storeSet "skin5" v
              applySkin5 app
              renderMenu app
              draw app
          | Just v <- skin -> do
              Ref.modify_ (_ { skin = v }) app.set
              D.storeSet "skin" v
              renderMenu app
              draw app
          | Just v <- atkShake -> do
              Ref.modify_ (_ { atkShake = numOf v }) app.fxo -- プレイ中でもすぐ反映
              Ref.read app.fxo >>= D.storeSet "fx"
              renderMenu app
          | Just v <- atk -> do
              Ref.modify_ (_ { attackFx = v }) app.set
              D.storeSet "attackFx" v
              renderMenu app
          | Just _ <- perf -> do
              on <- not <$> Perf.shown
              Perf.setShown on
              D.storeSet "perf" on
              renderMenu app
          | Just v <- fx -> do
              o <- Ref.read app.fxo
              let
                o' =
                  if v == "*" then
                    let on = not (all (\x -> F.getOpt x.key o) F.fxOptions) in A.foldl (\acc x -> F.setOpt x.key on acc) o F.fxOptions
                  else F.setOpt v (not (F.getOpt v o)) o
              Ref.write o' app.fxo
              D.storeSet "fx" o'
              renderMenu app
          | otherwise -> pure unit
  el "startBtn" >>= \b -> D.on b "click" \_ -> start app
  -- 成績：開いたときに中身を作る。「すべて消す」は押し間違えないよう2回押しで
  statsBox <- el "statsBox"
  D.on statsBox "toggle" \_ -> do
    open <- D.isOpen statsBox
    when open do
      s <- Ref.read app.set
      d <- Ref.read app.stats
      el "statsBody" >>= flip D.setHtml (S.html d (ruleNow s))
  statsClear <- el "statsClear"
  D.on statsClear "click" \_ -> do
    now <- D.dateNow
    armed <- Ref.read app.clearArmed
    if now - armed > 3000.0 then do
      Ref.write now app.clearArmed
      D.setText statsClear "もう一度押すと消えます"
      void $ D.setTimeout_ 3100 do
        t <- D.dateNow
        a <- Ref.read app.clearArmed
        when (t - a >= 3000.0) (D.setText statsClear "成績をすべて消す")
    else do
      Ref.write 0.0 app.clearArmed
      Ref.write S.empty app.stats
      saveStats app
      D.setText statsClear "消しました"
      void (D.setTimeout_ 1400 (D.setText statsClear "成績をすべて消す"))
      renderMenu app
  -- 盤面をタップすると拡大（自分が操作している盤面は除く）。拡大中はタップで戻る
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
        i <- maybe' 0 intOf <$> dataOf pe "i"
        ps <- Ref.read app.players
        unless (maybe' false _.human (idx ps i)) (openZoom app i)
      _, _, _ -> pure unit
  el "resumeBtn" >>= \b -> D.on b "click" \_ -> resume app
  el "pauseBtn" >>= \b -> D.on b "click" \_ -> pause app
  D.onDoc "visibilitychange" \_ -> do
    hidden <- D.docHidden
    if hidden then pause app *> Snd.suspend sound else Snd.resume sound

  -- 最初のタップで音を使えるようにし、BGM を流し始める
  D.onDocCaptureUntil "pointerdown" \_ -> do
    ok <- Snd.unlock sound
    when ok do
      has <- Snd.hasBgm sound
      s <- Ref.read app.snd
      when (not has && s.track /= "off") (Snd.setBgm sound s.track)
    pure ok
  sfxGrid <- el "sfxGrid"
  D.setHtml sfxGrid (seg Snd.sfxList \x -> "<button type=\"button\" class=\"chip\" data-sfx=\"" <> x.id <> "\">" <> x.name <> "</button>")
  D.on sfxGrid "click" \e -> do
    b <- closestN (D.target e) "[data-sfx]"
    k <- maybe' (pure Nothing) (\x -> dataOf x "sfx") b
    for_ k \id -> do
      ok <- Snd.unlock sound
      when ok (Snd.play sound id true 0)
  bgmSeg <- el "bgmSeg"
  D.on bgmSeg "click" \e -> do
    b <- closestN (D.target e) "[data-track]"
    k <- maybe' (pure Nothing) (\x -> dataOf x "track") b
    for_ k \id -> do
      Ref.modify_ (_ { track = id }) app.snd
      saveSound app
      renderSound app
      ok <- Snd.unlock sound
      when ok (Snd.setBgm sound id) -- "off" なら止まる
  for_ [ "bgmVol" /\ "bgm", "sfxVol" /\ "sfx", "softVol" /\ "soft" ] \(id /\ k) -> do
    input <- el id
    D.on input "input" \_ -> do
      raw <- D.getValue input
      let v = numOf raw / 100.0
      Ref.modify_ (\s -> if k == "bgm" then s { bgm = v } else if k == "sfx" then s { sfx = v } else s { soft = v }) app.snd
      el (k <> "Out") >>= flip D.setText raw
      Snd.applyVolume sound
      saveSound app
  -- やわらかさ・効果音の音量を決めたら、試しに鳴らす
  for_ [ "softVol", "sfxVol" ] \id -> el id >>= \input -> D.on input "change" \_ -> do
    ok <- Snd.unlock sound
    when ok (Snd.play sound "clear2" true 0 *> Snd.play sound "hard" true 0)
  -- メニューのボタンを押したときの音（スタート・再開はそれぞれの音を鳴らす）
  overlay <- el "overlay"
  D.on overlay "click" \e -> do
    b <- closestN (D.target e) "button"
    for_ b \be -> do
      skip <- D.matches be "#startBtn, #resumeBtn, [data-sfx]"
      unless skip (sfx app "tap")
  renderSound app

  -- HOLD の枠をタップすると、その枠と入れ替える
  side0 <- el "side0"
  D.on side0 "pointerdown" \e -> do
    vs <- Ref.read app.views
    ps <- Ref.read app.players
    for_ (idx vs 0) \v -> when (isJust v.sctx && maybe' false _.human (A.head ps)) do
      r <- D.rect side0
      hc <- holdCount app
      let slot = R.holdSlotAt (D.clientY e - r.top) v.u hc
      when (slot >= 0) (D.preventDefault e *> act app "hold" slot)

  -- おじゃまのルール（表から部品を作る）
  el "garbageVols" >>= flip D.setHtml (A.foldMap garbageHtml garbageRules)
  for_ garbageRules \r -> el (r.id <> "In") >>= \input -> D.on input "input" \_ ->
    D.getValue input >>= setGarbage app r <<< numOf
  -- −／＋ボタン：押しっぱなしで続けて変わる
  for_ garbageRules \r -> D.queryAll ("[data-adj=\"" <> r.key <> "\"]") >>= traverse_ \b -> do
    t1 <- Ref.new Nothing
    t2 <- Ref.new Nothing
    let
      stopRep = do
        Ref.read t1 >>= for_ <@> D.clearTimeout_
        Ref.read t2 >>= for_ <@> D.clearInterval_
    D.on b "pointerdown" \e -> do
      D.preventDefault e
      d <- maybe' 0.0 numOf <$> dataOf b "d"
      let go = adjust app r d
      go
      t <- D.setTimeout_ 400 (D.setInterval_ 60 go >>= \i -> Ref.write (Just i) t2)
      Ref.write (Just t) t1
    for_ [ "pointerup", "pointerleave", "pointercancel" ] \ev -> D.on b ev \_ -> stopRep
  renderGarbage app

  -- 盤面の大きさ
  el "colsIn" >>= \input -> D.on input "input" \_ -> do
    v <- intOf <$> D.getValue input
    s <- Ref.read app.set
    changeSize app v s.rows
  el "rowsIn" >>= \input -> D.on input "input" \_ -> do
    v <- intOf <$> D.getValue input
    s <- Ref.read app.set
    changeSize app s.cols v
  el "sizeReset" >>= \b -> D.on b "click" \_ -> changeSize app 10 20 *> renderMenu app
  zpages <- el "zpages"
  D.on zpages "click" \e -> closestN (D.target e) ".zpage" >>= \z -> when (isJust z) (closeZoom app) -- 盤面をタップで閉じる
  el "zclose" >>= \b -> D.on b "click" \_ -> closeZoom app
  el "zprev" >>= \b -> D.on b "click" \_ -> goZoom app (-1)
  el "znext" >>= \b -> D.on b "click" \_ -> goZoom app 1
  D.onPassive zpages "scroll" \_ -> do
    sl <- D.getScrollLeft zpages
    cw <- D.clientWidth zpages
    zi <- Ref.read app.zoomIdx
    ps <- Ref.read app.players
    let i = floor (N.round (sl / cw))
    case zi of
      Just z | i /= z && isJust (idx ps i) -> Ref.write (Just i) app.zoomIdx *> showZoomPos app
      _ -> pure unit
  -- 拡大中、自分が操作していなければ左右キーで切り替え（ゲームのキーより先に受け取る）
  D.onDoc "keydown" \e -> do
    zi <- Ref.read app.zoomIdx
    ps <- Ref.read app.players
    when (isJust zi && not (maybe' false _.human (A.head ps))) do
      case D.key e of
        "ArrowLeft" -> goZoom app (-1)
        "ArrowRight" -> goZoom app 1
        "Escape" -> closeZoom app *> D.stopImmediate e -- 一時停止まではしない
        _ -> pure unit

  buttons <- D.queryAll "[data-act]"
  p1 <- el "p1"
  Input.bindControls
    { buttons
    , surface: p1
    , cellSize: Ref.read app.views <#> \vs -> maybe' 20.0 (\v -> if v.cell == 0.0 then 20.0 else v.cell) (A.head vs)
    , act: \a -> act app a (-1)
    , pause: Ref.read app.paused >>= \p -> if p then resume app else pause app
    -- メニューが開いている間は、キーをゲームに使わない（スライダーやボタンをキーで操作できるように）
    , active: not <$> D.hasClass overlay "on"
    }

  -- 5マスの割合（4マス＋5マスのとき、次のゲームから）
  el "ratioIn" >>= \input -> D.on input "input" \_ -> do
    v <- intOf <$> D.getValue input
    Ref.modify_ (_ { pentoRatio = v }) app.set
    D.storeSet "pentoRatio" v
    el "ratioOut" >>= flip D.setText (show v <> "%")
    renderRecord app

  -- 画面の高さ
  fitAppHeight app
  D.onWindow "resize" (fitAppHeight app)
  D.onViewportResize (fitAppHeight app)
  D.onWindow "orientationchange" (void (D.setTimeout_ 300 (fitAppHeight app)))
  D.watchVisible \top h -> do
    Ref.modify_ (_ { top = top, h = h }) app.vis
    applyAppHeight app

  -- 起動
  s1 <- Ref.read app.set
  Look.setPentoColors s1.pentoColor
  applySkin5 app
  setSize app s1.cols s1.rows
  bodyEl <- D.body
  b0 <- BG.applyBackground s1.bg bodyEl 1.0 -- 表に無い id なら無地に戻す
  Ref.modify_ (_ { bg = b0.id }) app.set
  applyTheme app s1.theme
  showOverlay app "menu" "ブロック落とし" ""
  layout app
  D.onResizeObs arena (layout app)
  -- 名前欄の高さが変わったら（文字の読み込みや文字の大きさの設定）配置し直す
  pane0 <- D.closest p1 ".pane"
  for_ (toMaybe pane0) \pe -> D.queryIn pe ".tag" >>= \tn -> for_ (toMaybe tn) \tag ->
    D.onResizeObs tag do
      w <- D.offsetWidth tag
      h <- D.offsetHeight tag
      let key = jsNum w <> "x" <> jsNum h
      lastKey <- Ref.read app.lastTag
      unless (key == lastKey) (Ref.write key app.lastTag *> layout app)
  D.fontsReady (F.clearTextCache *> R.clearLabelCache *> layout app)
