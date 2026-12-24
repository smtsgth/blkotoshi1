-- | CPU の設定（調整画面の表とプリセット）と、決めた場所まで動かす操作。
-- | 置き場所を考える中身は Blk.AI。ワーカー（dist/aiworker.js）があればそちらで考える
module Blk.AIControl
  ( AIParams
  , Param
  , ParamKind(..)
  , params
  , Preset
  , presets
  , tetrisBonus
  , pentaBonus
  , defaultPreset
  , makeConfig
  , presetOf
  , presetName
  , Handle
  , Ctl
  , CtlState
  , Worker
  , newCtl
  , needsPlan
  , hasWorker
  , waitSince
  , update
  , stop
  , request
  , died
  ) where

import Prelude

import Blk.AI as AI
import Blk.Bits as Bits
import Blk.Dom as D
import Blk.Engine (Game)
import Blk.Engine as E
import Blk.Net as N
import Blk.Perf as Perf
import Data.Array as A
import Data.Foldable (all, for_)
import Data.Int (floor)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Nullable (Nullable, toMaybe, toNullable)
import Effect (Effect)
import Effect.Ref as Ref

-- | 調整できる値（端末に「blk-ais」として保存する形と同じ）
type AIParams =
  { step :: Number, think :: Number, noise :: Number, depth :: Number, width :: Number
  , useHold :: Boolean, drop :: Boolean, useNet :: Boolean
  , wHeight :: Number, wLines :: Number, wTetris :: Number, wPenta :: Number, wHoles :: Number, wBump :: Number
  }

-- | 調整項目の種類：スイッチ（Toggle）かスライダー（Slider）
data ParamKind
  = Slider { min :: Number, max :: Number, step :: Number, unit :: String, get :: AIParams -> Number, set :: Number -> AIParams -> AIParams }
  | Toggle { get :: AIParams -> Boolean, set :: Boolean -> AIParams -> AIParams }

-- | 調整画面の1行。group があれば見出しの下にまとめる
type Param = { key :: String, label :: String, hint :: String, group :: String, kind :: ParamKind }

-- | スライダーの項目を作る（最小・最大・刻み・単位・説明・見出し・読み書きの関数）
slider :: String -> String -> Number -> Number -> Number -> String -> String -> String -> (AIParams -> Number) -> (Number -> AIParams -> AIParams) -> Param
slider key label min max stp unit hint group get set = { key, label, hint, group, kind: Slider { min, max, step: stp, unit, get, set } }

-- | 調整できる項目の一覧。画面のスライダーはこの表から作る
params :: Array Param
params =
  [ slider "step" "操作の速さ" 0.0 400.0 5.0 "ms" "移動・回転1回ごとの間隔。0にすると考えた瞬間に置く。落下が速くて間に合わないときは急ぐ" "" _.step (\v c -> c { step = v })
  , slider "think" "考える時間" 0.0 1500.0 10.0 "ms" "ブロックが出てから動き始めるまで" "" _.think (\v c -> c { think = v })
  , slider "noise" "ミスのしやすさ" 0.0 3.0 0.05 "" "大きいほど最善ではない場所に置きやすい" "" _.noise (\v c -> c { noise = v })
  , slider "depth" "先読み" 0.0 32.0 1.0 "手" "この先に来るブロックを何個まで考えるか。0は今のブロックだけ" "" _.depth (\v c -> c { depth = v })
  , slider "width" "先読みの幅" 1.0 32.0 1.0 "" "1手ごとに残す候補の数。大きいほど強いが計算が重くなる。先読みを深くするときは幅も大きくしないと、かえって弱くなることがある" "" _.width (\v c -> c { width = v })
  , { key: "useHold", label: "HOLDを使う", hint: "HOLDしたほうが良い形になるときはHOLDする（HOLDありのルールのとき）", group: "", kind: Toggle { get: _.useHold, set: \v c -> c { useHold = v } } }
  , { key: "drop", label: "最後は一気に落とす", hint: "オフだと1段ずつ下ろす", group: "", kind: Toggle { get: _.drop, set: \v c -> c { drop = v } } }
  , { key: "useNet", label: "ニューラルネットで評価", hint: "盤面の良さをニューラルネット（学習した重み）で決める。オンのとき、下の「置き方の好み」は使わない。学習はメニューの「ニューラルCPUの学習」で", group: "", kind: Toggle { get: _.useNet, set: \v c -> c { useNet = v } } }
  , slider "wHeight" "高く積むのを嫌う" 0.0 1.5 0.01 "" "盤面全体の高さへの減点" g _.wHeight (\v c -> c { wHeight = v })
  , slider "wLines" "ライン消しを狙う" 0.0 1.5 0.01 "" "消したライン数への加点" g _.wLines (\v c -> c { wLines = v })
  , slider "wTetris" "4行消しを狙う" 0.0 15.0 0.5 "" "4行まとめて消すと加点。大きいほど1列あけて積み、4行消しを狙う" g _.wTetris (\v c -> c { wTetris = v })
  , slider "wPenta" "5行消しを狙う" 0.0 15.0 0.5 "" "5行まとめて消すと加点（5マスの棒で消せる）。5マスが出るルールのときに効く" g _.wPenta (\v c -> c { wPenta = v })
  , slider "wHoles" "穴を嫌う" 0.0 1.5 0.01 "" "ブロックの下にできるすき間への減点" g _.wHoles (\v c -> c { wHoles = v })
  , slider "wBump" "でこぼこを嫌う" 0.0 1.5 0.01 "" "隣の列との高さの差への減点" g _.wBump (\v c -> c { wBump = v })
  ]
  where
  g = "置き方の好み"

-- | 強さのプリセット：id・名前・設定
type Preset = { id :: String, name :: String, cfg :: AIParams }

-- | 4行消しの加点は強さごとに変える（先読みのない AI は大きくすると詰まりやすい）
tetrisBonus :: { easy :: Number, normal :: Number, hard :: Number, max :: Number }
tetrisBonus = { easy: 0.0, normal: 2.0, hard: 5.0, max: 10.0 }

-- | 5行消しは4行消しより少し大きく
pentaBonus :: { easy :: Number, normal :: Number, hard :: Number, max :: Number }
pentaBonus = { easy: 0.0, normal: 2.0, hard: 6.0, max: 12.0 }

-- | プリセットの土台になる設定
base :: AIParams
base =
  { step: 170.0, think: 170.0, noise: 0.15, depth: 0.0, width: 4.0, useHold: true, drop: true, useNet: false
  , wHeight: 0.51, wLines: 0.76, wHoles: 0.36, wBump: 0.18, wTetris: 0.0, wPenta: 0.0
  }

-- | 「ふつう」の設定
normalCfg :: AIParams
normalCfg = base { wTetris = tetrisBonus.normal, wPenta = pentaBonus.normal }

-- | 設定が無い・読めないときに使うプリセット
defaultPreset :: String
defaultPreset = "normal"

-- | 強さのプリセットの表
presets :: Array Preset
presets =
  [ { id: "easy", name: "よわい", cfg: base { step = 230.0, think = 300.0, noise = 1.0, useHold = false, wTetris = tetrisBonus.easy, wPenta = pentaBonus.easy } }
  , { id: defaultPreset, name: "ふつう", cfg: normalCfg }
  , { id: "hard", name: "つよい", cfg: base { step = 50.0, think = 40.0, noise = 0.0, depth = 2.0, width = 6.0, wTetris = tetrisBonus.hard, wPenta = pentaBonus.hard } }
  , { id: "max", name: "さいきょう", cfg: base { step = 0.0, think = 0.0, noise = 0.0, depth = 6.0, width = 8.0, wTetris = tetrisBonus.max, wPenta = pentaBonus.max } }
  , { id: "neural", name: "ニューラルネット", cfg: base { step = 0.0, think = 0.0, noise = 0.0, depth = 3.0, width = 6.0, useNet = true } }
  ]

-- | id のプリセットの設定（なければ「ふつう」）
makeConfig :: String -> AIParams
makeConfig id = fromMaybe normalCfg (_.cfg <$> A.find (\p -> p.id == id) presets)

-- | 調整項目 p について、a と b が同じ値か
sameParam :: AIParams -> AIParams -> Param -> Boolean
sameParam a b p = case p.kind of
  Slider s -> s.get a == s.get b
  Toggle t -> t.get a == t.get b

-- | 設定がどのプリセットと同じか（どれとも違えば Nothing ＝カスタム）
presetOf :: AIParams -> Maybe String
presetOf c = _.id <$> A.find (\p -> all (sameParam p.cfg c) params) presets

-- | 設定に当てはまるプリセットの名前（なければ「カスタム」）
presetName :: AIParams -> String
presetName c = fromMaybe "カスタム" (presetOf c >>= \id -> _.name <$> A.find (\p -> p.id == id) presets)

-- ===== 操作 =====

-- | AI が盤面を動かすための窓口（画面側が用意する。動かすと演出や音もつく）
type Handle =
  { game :: Effect Game
  , move :: Int -> Effect Boolean
  , rotate :: Effect Boolean
  , hold :: Effect Boolean
  , hardDrop :: Effect Unit
  , softDrop :: Effect Unit
  }

foreign import data Worker :: Type
foreign import newWorker :: Effect (Nullable Worker)
foreign import postAsk :: Worker -> Int -> AI.Request -> Effect Unit
foreign import onAnswer :: Worker -> (Int -> AI.Result -> Effect Unit) -> Effect Unit -> Effect Unit
foreign import terminate :: Worker -> Effect Unit

-- | forId：置き場所を決め終えたブロック、asked：ワーカーに問い合わせ中のブロック、
-- | waitSince：画面側で考える場合の順番待ち（公平に回すため）、pace：このブロックで急ぐ倍率（1＝いつもの速さ）
type CtlState =
  { forId :: Int, asked :: Int, askedAt :: Number, plan :: Maybe { r :: Int, x :: Int }
  , t :: Number, steps :: Int, waitSince :: Number, pace :: Number
  , prev :: Maybe (Array Number) } -- prev：遊びながら学習するとき、前に置いたあとの盤面の特徴

-- | cfg はそのつど読むので、プレイ中に設定を変えてもすぐ反映される
type Ctl = { h :: Handle, cfg :: Effect AIParams, worker :: Ref.Ref (Maybe Worker), st :: Ref.Ref CtlState }

-- | AI を1人ぶん作る。useWorker なら専用のワーカーで考える（作れなければ画面側で考える）
newCtl :: Handle -> Effect AIParams -> Boolean -> Effect Ctl
newCtl h cfg useWorker = do
  st <- Ref.new { forId: -1, asked: -1, askedAt: 0.0, plan: Nothing, t: 0.0, steps: 0, waitSince: 0.0, pace: 1.0, prev: Nothing }
  w <- if useWorker then toMaybe <$> newWorker else pure Nothing
  worker <- Ref.new w
  let ctl = { h, cfg, worker, st }
  for_ w \wk -> onAnswer wk (receive ctl) do -- 失敗したら画面側で考える
    Ref.write Nothing worker
    Ref.modify_ (_ { asked = -1 }) st
  pure ctl

-- | AI のワーカーが動いているか
hasWorker :: Ctl -> Effect Boolean
hasWorker ctl = isJust <$> Ref.read ctl.worker

-- | 画面側で考える場合に、順番待ちを始めた時刻（0 なら待っていない）
waitSince :: Ctl -> Effect Number
waitSince ctl = _.waitSince <$> Ref.read ctl.st

-- | 今のブロックの手を、まだ求めていない・頼んでもいないか（＝新しく頼むべきか。終わったゲームでは false）
needsPlan :: Ctl -> Effect Boolean
needsPlan ctl = do
  g <- ctl.h.game
  s <- Ref.read ctl.st
  pure (not g.over && s.forId /= g.pieceId && s.asked /= g.pieceId)

-- | 高く積むのを許す度合い（0〜1）。出てくるブロックの組み合わせごとで、5マスだけのときは許さない
riskFor :: String -> Number
riskFor = case _ of
  "mix" -> 0.6
  "pento" -> 0.0
  _ -> 1.0

-- | 5マスの棒が「もうすぐ」来るかを見るとき、先読みの手数（AI.soon まで）より余分に見る NEXT の数
soonMargin :: Int
soonMargin = 2

-- | 考えてもらうときに渡すもの
request :: Maybe N.Weights -> Game -> AIParams -> AI.Request
request net g c =
  let
    hp = E.holdPreview g
    alt = if c.useHold && g.cfg.holdCount > 0 && g.canHold && hp.kind /= "" then Just (A.cons hp.kind hp.rest) else Nothing
    depth = floor c.depth
    -- 5マスだけのときは形がそろいにくく、4行消しを狙うと詰まりやすいので狙わない
    wTetris = if g.cfg.pieces == "pento" then 0.0 else c.wTetris
    -- 5行消しは、5マスの棒（I5）がもうすぐ来るとき（先読みの範囲か HOLD にあるとき）だけ狙う
    soon = A.elem "I5" ([ g.piece.kind ] <> A.take (min depth AI.soon + soonMargin) g.queue <> g.holds)
    wPenta = if g.cfg.pieces /= "tetro" && soon then c.wPenta else 0.0
  in
    { bits: Bits.toBits g.board
    , queue: A.cons g.piece.kind g.queue
    , alt: toNullable alt
    , hold: fromMaybe "" (A.find (_ /= "") g.holds)
    , altHold: fromMaybe "" (A.find (_ /= "") hp.holds)
    , cfg:
        { wHeight: c.wHeight, wLines: c.wLines, wHoles: c.wHoles, wBump: c.wBump, noise: c.noise
        , depth, width: floor c.width, pending: E.pending g, wTetris, wPenta, risk: riskFor g.cfg.pieces, net: toNullable net }
    , cols: g.cfg.cols
    , rows: g.cfg.rows
    }

-- | 判断の結果を受け取る。考えている間にブロックが変わっていたら捨てる
receive :: Ctl -> Int -> AI.Result -> Effect Unit
receive ctl id res = do
  D.perfNow >>= \now -> Ref.read ctl.st >>= \s -> Perf.aiAnswer (now - s.askedAt)
  Ref.modify_ (\s -> if s.asked == id then s { asked = -1 } else s) ctl.st
  g <- ctl.h.game
  unless (g.over || id /= g.pieceId) do
    if res.hold && g.canHold then void ctl.h.hold -- HOLDして、次のブロックで考え直す
    else do
      c <- ctl.cfg
      learnFrom ctl c res
      now <- D.perfNow
      askedAt <- _.askedAt <$> Ref.read ctl.st
      let
        plan = (\p -> { r: p.r, x: p.x }) <$> toMaybe res.plan
        t = c.step - c.think + (now - askedAt) -- 考えるのにかかった時間は「考える時間」に含める
        pace = maybe 1.0 (paceFor c.step t g) plan
      Ref.modify_ (_ { forId = id, plan = plan, steps = 0, t = t, pace = pace }) ctl.st

-- | 遊びながらの学習：置いたあとの盤面の価値を、前の盤面の価値の目標にする（Blk.Train と同じ TD 学習）
learnFrom :: Ctl -> AIParams -> AI.Result -> Effect Unit
learnFrom ctl c res = do
  on <- Ref.read N.learnOn
  when (on && c.useNet) do
    case toMaybe res.plan >>= \p -> toMaybe p.feat <#> \f -> { f, rew: p.rew } of
      Just next -> do
        w <- N.current
        s <- Ref.read ctl.st
        for_ s.prev \pf -> do
          void (N.learn w pf (next.rew + N.gamma * N.value w next.f) onlineRate)
          Ref.modify_ (_ + 1) N.updates
        Ref.modify_ (_ { prev = Just next.f }) ctl.st
      Nothing -> pure unit

-- | 遊びながら学習するときの学習の細かさ（自己対戦より小さく、動きが急に変わらないように）
onlineRate :: Number
onlineRate = 0.0007

-- | この人のゲームが終わった（負けた）。前の盤面の価値を「ゲームオーバー」に近づける
died :: Ctl -> Effect Unit
died ctl = do
  on <- Ref.read N.learnOn
  s <- Ref.read ctl.st
  for_ s.prev \pf -> when on do
    w <- N.current
    void (N.learn w pf N.deathValue onlineRate)
    Ref.modify_ (_ + 1) N.updates
  Ref.modify_ (_ { prev = Nothing }) ctl.st

-- | 時間を進める。canThink=false（画面側で考える場合の順番待ち）のときは、次のフレームに回す
update :: Ctl -> Number -> Boolean -> Effect Unit
update ctl dt canThink = do
  g <- ctl.h.game
  c <- ctl.cfg
  s <- Ref.read ctl.st
  unless g.over do
    go <-
      if s.forId /= g.pieceId then
        if s.asked == g.pieceId then pure false -- ワーカーの返事待ち
        else do
          let id = g.pieceId
          now <- D.perfNow
          Ref.modify_ (_ { askedAt = now }) ctl.st
          net <- if c.useNet then Just <$> N.current else pure Nothing
          w <- Ref.read ctl.worker
          case w of
            Just wk -> do
              Ref.modify_ (_ { asked = id }) ctl.st
              postAsk wk id (request net g c)
              pure false
            Nothing
              | not canThink -> do
                  when (s.waitSince == 0.0) (Ref.modify_ (_ { waitSince = now }) ctl.st)
                  pure false
              | otherwise -> do
                  Ref.modify_ (_ { waitSince = 0.0 }) ctl.st
                  AI.decide (request net g c) >>= receive ctl id
                  g' <- ctl.h.game
                  s' <- Ref.read ctl.st
                  if s'.forId /= g'.pieceId then pure false
                  else Ref.modify_ (\x -> x { t = x.t - dt * x.pace }) ctl.st *> pure true
      else pure true
    when go do
      Ref.modify_ (\x -> x { t = x.t + dt * x.pace }) ctl.st
      if c.step <= 0.0 then do
        -- 0ms：考える時間が過ぎたら、そのフレームのうちに置き終える
        t <- _.t <$> Ref.read ctl.st
        unless (t < 0.0) (fast instantSteps)
      else slow c.step
  where
  planned = do
    g <- ctl.h.game
    s <- Ref.read ctl.st
    pure (s.forId == g.pieceId && not g.over)
  fast n = when (n > 0) do
    ok <- planned
    when ok (step ctl *> fast (n - 1))
  slow stepMs = do
    s <- Ref.read ctl.st
    ok <- planned
    when (s.t >= stepMs && ok) do
      Ref.modify_ (_ { t = s.t - stepMs }) ctl.st
      step ctl
      slow stepMs

-- | AI のワーカーを止める（残さないため、ゲームの終わりに必ず呼ぶ）
stop :: Ctl -> Effect Unit
stop ctl = do
  Ref.read ctl.worker >>= for_ <@> terminate
  Ref.write Nothing ctl.worker

-- ===== 操作の順番と、落下が速いときの急ぎ方 =====

-- | 次にする操作：回転・横移動（1マス）・落下
data Op = Turn | Shift Int | Drop

-- | 向き r・列 x へ向かう次の操作。回転 → 横移動 → 落下の順（本番の操作と、下の試し動かしで共通）
nextOp :: Game -> { r :: Int, x :: Int } -> Op
nextOp g plan
  | g.piece.rot /= plan.r = Turn
  | g.piece.x < plan.x = Shift 1
  | g.piece.x > plan.x = Shift (-1)
  | otherwise = Drop

-- | 操作の速さが0のとき、1フレームでまとめて操作する回数の上限
instantSteps :: Int
instantSteps = 100

-- | 1つのブロックの操作の回数の上限（これを超えたら、そこで落とす）
maxSteps :: Int
maxSteps = 80

-- | 試し動かしのフレーム数の上限
rehearseFrames :: Int
rehearseFrames = 600

-- | 時間がほとんど進まないほど速い倍率（届くかを比べる基準にする）
instantPace :: Number
instantPace = 1.0e6

-- | 急ぐ倍率の候補（小さい順に試す）と、いちばん速い倍率（最初のフレームで全部操作するのと同じ）
paces :: Array Number
paces = [ 1.0, 1.25, 1.5, 2.0, 2.5, 3.0, 4.0, 6.0, 10.0 ]

fastest :: Number
fastest = 100.0

-- | 試し動かしの1フレーム(ms)。遅めの端末（30fps）でも間に合うように長めにする
rehearseFrame :: Number
rehearseFrame = 33.0

-- | 試し動かしは、落下をこの倍率それぞれにして行う。全部で届く速さを選ぶ
-- | （本番はフレームの区切りがずれ、ぎりぎりだと1段ずれて届かないため）
rehearseFalls :: Array Number
rehearseFalls = [ 1.0, 1.25, 1.5 ]

-- | ゲームの写し（エンジンの状態は値なので、本物を動かさずに試せる）を、pace 倍の速さで操作する。
-- | 固定される前に向きと列がそろえば、そこから落としたときの段。そろわなければ Nothing。
-- | 本番より不利になるように、時間（落下は fallRate 倍）を先に進めてから、そのぶんの持ち時間で操作する。
-- | t0：持ち時間の初めの値（CtlState の t と同じ）
rehearse :: Number -> Number -> Number -> Number -> Game -> { r :: Int, x :: Int } -> Maybe Int
rehearse fallRate stepMs pace t0 g0 plan = act g0 t0 0
  where
  act g t n = case nextOp g plan of
    Drop -> Just (E.ghostY g)
    op
      | t >= stepMs -> case apply op g of
          Just g' -> act g' (t - stepMs) n
          Nothing -> Nothing
      | otherwise ->
          let
            g' = (E.update (rehearseFrame * fallRate) g).game
          in
            if n > rehearseFrames || g'.over || g'.pieceId /= g0.pieceId then Nothing else act g' (t + rehearseFrame * pace) (n + 1)
  apply op g = case op of
    Turn -> E.rotate g
    Shift d -> E.move d g
    Drop -> Just g

-- | 落ちるのが速くて、いつもの速さ（stepMs ごとの操作）では狙いの場所に届かないときは、届くぶんだけ急ぐ。
-- | 届いたかは、時間をほとんど進めずに操作した結果と同じになるかで見る。確実に届く速さがないときは、いちばん速くする
paceFor :: Number -> Number -> Game -> { r :: Int, x :: Int } -> Number
paceFor stepMs t0 g plan =
  let
    goal = rehearse 1.0 stepMs instantPace t0 g plan
    arrives k = all (\f -> rehearse f stepMs k t0 g plan == goal) rehearseFalls
  in
    fromMaybe fastest (A.find arrives paces)

-- | 人間と同じ操作で1つ進める（HOLD→回転→横移動→落下）
step :: Ctl -> Effect Unit
step ctl = do
  Ref.modify_ (\s -> s { steps = s.steps + 1 }) ctl.st
  s <- Ref.read ctl.st
  g <- ctl.h.game
  c <- ctl.cfg
  let p = g.piece
  case s.plan of
    Just plan | s.steps <= maxSteps -> case nextOp g plan of
      Turn -> do
        ok <- ctl.h.rotate
        unless ok (setPlan plan { r = p.rot })
      Shift d -> do
        ok <- ctl.h.move d
        unless ok (setPlan plan { x = p.x })
      Drop
        | c.drop -> ctl.h.hardDrop
        | otherwise -> ctl.h.softDrop
    _ -> ctl.h.hardDrop
  where
  setPlan pl = Ref.modify_ (_ { plan = Just pl }) ctl.st
