-- | CPU の設定（調整画面の表とプリセット。値は Blk.Data.AI）と、決めた場所まで動かす操作。
-- | 置き場所を考える中身は Blk.AI。ワーカー（dist/aiworker.js）があればそちらで考える
module Blk.AIControl
  ( module Blk.Data.AI
  , Param
  , ParamKind(..)
  , params
  , makeConfig
  , presetOf
  , presetName
  , sameParam
  , Handle
  , Ctl
  , CtlState
  , newCtl
  , needsPlan
  , hasWorker
  , waitSince
  , update
  , stop
  , died
  ) where

import Prelude

import Blk.AI as AI
import Blk.Bits as Bits
import Blk.Data.AI
  ( AIParams, Preset, defaultPreset, fastest, instantPace, instantSteps, maxSteps, normalCfg, onlineRate, paces, pentaBonus, presets
  , rehearseFalls, rehearseFrame, rehearseFrames, soon, soonMargin, tetrisBonus )
import Blk.Data.AI as AD
import Blk.Data.Text as Tx
import Blk.Dom as D
import Blk.Engine (Game)
import Blk.Engine as E
import Blk.Net as N
import Blk.Perf as Perf
import Data.Array as A
import Data.Foldable (all, for_)
import Data.Int (floor)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Nullable (toMaybe, toNullable)
import Effect (Effect)
import Effect.Ref as Ref

-- | 調整項目の種類：スイッチ（Toggle）かスライダー（Slider）
data ParamKind
  = Slider { min :: Number, max :: Number, step :: Number, unit :: String, get :: AIParams -> Number, set :: Number -> AIParams -> AIParams }
  | Toggle { get :: AIParams -> Boolean, set :: Boolean -> AIParams -> AIParams }

-- | 調整画面の1行。group があれば見出しの下にまとめる
type Param = { key :: String, label :: String, hint :: String, group :: String, kind :: ParamKind }

-- | Blk.Data.AI の値に、読み書きする関数を足してスライダーの項目にする
slider :: AD.SliderSpec -> (AIParams -> Number) -> (Number -> AIParams -> AIParams) -> Param
slider s get set = { key: s.key, label: s.label, hint: s.hint, group: s.group, kind: Slider { min: s.min, max: s.max, step: s.step, unit: s.unit, get, set } }

-- | 同じく、スイッチの項目
toggle :: AD.ToggleSpec -> (AIParams -> Boolean) -> (Boolean -> AIParams -> AIParams) -> Param
toggle s get set = { key: s.key, label: s.label, hint: s.hint, group: s.group, kind: Toggle { get, set } }

-- | 調整できる項目の一覧（名前や範囲は Blk.Data.AI）。画面のスライダーとスイッチはこの表から作る
params :: Array Param
params =
  -- 表の順に画面に並ぶ。それぞれ：項目の値（Data/AI）、設定から読む関数、設定に書く関数。はじめは動き方と考え方
  [ slider AD.stepSpec _.step (\v c -> c { step = v })
  , slider AD.thinkSpec _.think (\v c -> c { think = v })
  , slider AD.noiseSpec _.noise (\v c -> c { noise = v })
  , slider AD.depthSpec _.depth (\v c -> c { depth = v })
  , slider AD.widthSpec _.width (\v c -> c { width = v })
  , toggle AD.useHoldSpec _.useHold (\v c -> c { useHold = v })
  , toggle AD.dropSpec _.drop (\v c -> c { drop = v })
  , toggle AD.useNetSpec _.useNet (\v c -> c { useNet = v })
  -- ここから「置き方の好み」（手で決めた評価の式の重み。ニューラルネットで評価するときは使わない）
  , slider AD.wHeightSpec _.wHeight (\v c -> c { wHeight = v })
  , slider AD.wLinesSpec _.wLines (\v c -> c { wLines = v })
  , slider AD.wTetrisSpec _.wTetris (\v c -> c { wTetris = v })
  , slider AD.wPentaSpec _.wPenta (\v c -> c { wPenta = v })
  , slider AD.wHolesSpec _.wHoles (\v c -> c { wHoles = v })
  , slider AD.wBumpSpec _.wBump (\v c -> c { wBump = v })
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
presetName c = fromMaybe Tx.common.custom (presetOf c >>= \id -> _.name <$> A.find (\p -> p.id == id) presets)

-- ===== 操作 =====

-- | AI が盤面を動かすための窓口（画面側が用意する：Blk.Main の handleOf。置いたあとの演出や音は画面側がつける）
type Handle =
  { game :: Effect Game
  , move :: Int -> Effect Boolean
  , rotate :: Effect Boolean
  , hold :: Effect Boolean
  , hardDrop :: Effect Unit
  , softDrop :: Effect Unit
  }

-- | forId：置き場所を決め終えたブロック、asked：ワーカーに問い合わせ中のブロック、askedAt：考え始めた時刻、
-- | plan：決めた置き場所（r：向き、x：列）、t：次の操作までにたまった時間(ms)、steps：このブロックで操作した回数、
-- | waitSince：画面側で考える場合の順番待ち（公平に回すため）、pace：このブロックで急ぐ倍率（1＝いつもの速さ）
type CtlState =
  { forId :: Int, asked :: Int, askedAt :: Number, plan :: Maybe { r :: Int, x :: Int }
  , t :: Number, steps :: Int, waitSince :: Number, pace :: Number
  , prev :: Maybe (Array Number) } -- prev：遊びながら学習するとき、前に置いたあとの盤面の特徴

-- | cfg はそのつど読むので、プレイ中に設定を変えてもすぐ反映される
type Ctl = { h :: Handle, cfg :: Effect AIParams, worker :: Ref.Ref (Maybe D.Worker), st :: Ref.Ref CtlState }

-- | AI を1人ぶん作る。useWorker なら専用のワーカーで考える（作れなければ画面側で考える）
newCtl :: Handle -> Effect AIParams -> Boolean -> Effect Ctl
newCtl h cfg useWorker = do
  st <- Ref.new { forId: -1, asked: -1, askedAt: 0.0, plan: Nothing, t: 0.0, steps: 0, waitSince: 0.0, pace: 1.0, prev: Nothing }
  w <- if useWorker then toMaybe <$> D.newAiWorker else pure Nothing
  worker <- Ref.new w
  let ctl = { h, cfg, worker, st }
  for_ w \wk -> D.onAnswer wk (receive ctl) do -- 失敗したら画面側で考える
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

-- | 高く積むのを許す度合い（0〜1。値は AD.risk）
riskFor :: String -> Number
riskFor = case _ of
  "mix" -> AD.risk.mix
  "pento" -> AD.risk.pento
  _ -> AD.risk.tetro

-- | 考えてもらうときに渡すもの
request :: Maybe N.Weights -> Game -> AIParams -> AI.Request
request net g c =
  let
    -- hp：HOLD したら何が出るか。alt：HOLD した場合の、置くブロックと次からの並び（HOLD を使えないときは無し）
    hp = E.holdPreview g
    alt = if c.useHold && g.cfg.holdCount > 0 && g.canHold && hp.kind /= "" then Just (A.cons hp.kind hp.rest) else Nothing
    depth = floor c.depth
    -- 5マスだけのときは形がそろいにくく、4行消しを狙うと詰まりやすいので狙わない
    wTetris = if g.cfg.pieces == "pento" then 0.0 else c.wTetris
    -- 5行消しは、5マスの棒（I5）がもうすぐ来るとき（先読みの範囲か HOLD にあるとき）だけ狙う
    stickSoon = A.elem "I5" ([ g.piece.kind ] <> A.take (min depth soon + soonMargin) g.queue <> g.holds)
    wPenta = if g.cfg.pieces /= "tetro" && stickSoon then c.wPenta else 0.0
  in
    -- 盤面は1行を1つの整数にして渡す（Bits）。queue は、今のブロックを先頭にした NEXT の並び
    { bits: Bits.toBits g.board
    , queue: A.cons g.piece.kind g.queue
    , alt: toNullable alt
    -- 今の HOLD のブロック（枠がいくつあっても、入っている最初の1つ）と、HOLD したあとのもの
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
  -- 返事までの時間を計測に記録して、返事待ちを解く
  D.perfNow >>= \now -> Ref.read ctl.st >>= \s -> Perf.aiAnswer (now - s.askedAt)
  Ref.modify_ (\s -> if s.asked == id then s { asked = -1 } else s) ctl.st
  g <- ctl.h.game
  -- 待っている間にブロックが変わっていたら、この返事は使わない
  unless (g.over || id /= g.pieceId) do
    if res.hold && g.canHold then void ctl.h.hold -- HOLDして、次のブロックで考え直す
    else do
      c <- ctl.cfg
      learnFrom ctl c res
      now <- D.perfNow
      askedAt <- _.askedAt <$> Ref.read ctl.st
      let
        plan = (\p -> { r: p.r, x: p.x }) <$> toMaybe res.plan
        -- t：操作に使える時間のたまり。pace：間に合わないときに操作を速くする倍率
        t = c.step - c.think + (now - askedAt) -- 考えるのにかかった時間は「考える時間」に含める
        pace = maybe 1.0 (paceFor c.step t g) plan
      Ref.modify_ (_ { forId = id, plan = plan, steps = 0, t = t, pace = pace }) ctl.st

-- | 遊びながらの学習：置いたあとの盤面の価値を、前の盤面の価値の目標にする（Blk.Train と同じ TD 学習）
learnFrom :: Ctl -> AIParams -> AI.Result -> Effect Unit
learnFrom ctl c res = do
  on <- Ref.read N.learnOn
  when (on && c.useNet) do
    -- 置き場所が決まっていて、盤面の特徴も付いているときだけ（ネットで考えたときに付く）
    case toMaybe res.plan >>= \p -> toMaybe p.feat <#> \f -> { f, rew: p.rew } of
      Just next -> do
        w <- N.current
        s <- Ref.read ctl.st
        -- 1手前の盤面の目標＝この手の加点＋割引×この手のあとの盤面の価値。1手目は前が無いので、覚えるだけ
        for_ s.prev \pf -> do
          void (N.learn w pf (next.rew + N.gamma * N.value w next.f) onlineRate)
          Ref.modify_ (_ + 1) N.updates
        -- この手のあとの盤面を、次の手での「前の盤面」として覚えておく
        Ref.modify_ (_ { prev = Just next.f }) ctl.st
      Nothing -> pure unit

-- | この CPU のゲームが終わった（負けた）。遊びながら学習しているときは、前の盤面の価値を「ゲームオーバー」に近づける
died :: Ctl -> Effect Unit
died ctl = do
  on <- Ref.read N.learnOn
  s <- Ref.read ctl.st
  for_ s.prev \pf -> when on do
    w <- N.current
    void (N.learn w pf N.deathValue onlineRate)
    Ref.modify_ (_ + 1) N.updates
  Ref.modify_ (_ { prev = Nothing }) ctl.st

-- | 今のブロックの置き方を用意する。戻り値は、操作を進めてよいか（ワーカーの返事待ちや、順番待ちの間は false）。
-- | canThink：このフレームに画面側で考えてよいか。dt はこのフレームの時間で、ここで考え終えたときは数えない
prepare :: Ctl -> Game -> AIParams -> Number -> Boolean -> Effect Boolean
prepare ctl g c dt canThink = do
  s <- Ref.read ctl.st
  if s.forId /= g.pieceId then
    if s.asked == g.pieceId then pure false -- ワーカーの返事待ち
    else do
      let id = g.pieceId
      now <- D.perfNow
      Ref.modify_ (_ { askedAt = now }) ctl.st
      net <- if c.useNet then Just <$> N.current else pure Nothing
      w <- Ref.read ctl.worker
      case w of
        -- ワーカーに聞く。返事は receive が受け取り、次からのフレームで操作を始める
        Just wk -> do
          Ref.modify_ (_ { asked = id }) ctl.st
          D.postAsk wk id (request net g c)
          pure false
        Nothing
          -- ほかの AI が考えたフレーム。待ち始めた時刻を覚えて、次は優先してもらう
          | not canThink -> do
              when (s.waitSince == 0.0) (Ref.modify_ (_ { waitSince = now }) ctl.st)
              pure false
          -- 画面側で、その場で考える
          | otherwise -> do
              Ref.modify_ (_ { waitSince = 0.0 }) ctl.st
              AI.decide (request net g c) >>= receive ctl id
              g' <- ctl.h.game
              s' <- Ref.read ctl.st
              -- HOLD をしたときなど、もう次のブロックに変わっていれば、また考え直す
              if s'.forId /= g'.pieceId then pure false
              -- dt は手が決まる前の時間なので数えない（すぐ下で足すぶんを、先に引いておく）
              else Ref.modify_ (\x -> x { t = x.t - dt * x.pace }) ctl.st *> pure true
  else pure true

-- | 時間を進める。canThink=false（画面側で考える場合の順番待ち）のときは、次のフレームに回す
update :: Ctl -> Number -> Boolean -> Effect Unit
update ctl dt canThink = do
  g <- ctl.h.game
  c <- ctl.cfg
  unless g.over do
    go <- prepare ctl g c dt canThink
    when go do
      Ref.modify_ (\x -> x { t = x.t + dt * x.pace }) ctl.st
      if c.step <= 0.0 then do
        -- 0ms：考える時間が過ぎたら、そのフレームのうちに置き終える
        t <- _.t <$> Ref.read ctl.st
        unless (t < 0.0) (fast instantSteps)
      else slow c.step
  where
  -- 今のブロックの置き方が、もう決まっているか
  planned = do
    g <- ctl.h.game
    s <- Ref.read ctl.st
    pure (s.forId == g.pieceId && not g.over)
  -- step を、置き終えるまで（最大 n 回）続ける
  fast n = when (n > 0) do
    ok <- planned
    when ok (step ctl *> fast (n - 1))
  -- たまった時間のぶんだけ、stepMs ごとに1つずつ操作する
  slow stepMs = do
    s <- Ref.read ctl.st
    ok <- planned
    when (s.t >= stepMs && ok) do
      Ref.modify_ (_ { t = s.t - stepMs }) ctl.st
      step ctl
      slow stepMs

-- | AI のワーカーを止める（止めないと残り続ける。前のゲームを片づけるときに、Blk.Screen の clearPlayers が呼ぶ）
stop :: Ctl -> Effect Unit
stop ctl = do
  Ref.read ctl.worker >>= for_ <@> D.terminate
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

-- | ゲームの写し（エンジンの状態は値なので、本物を動かさずに試せる）を、pace 倍の速さで操作する。
-- | 固定される前に向きと列がそろえば、そこから落としたときの段。そろわなければ Nothing。
-- | 本番より不利になるように、時間（落下は fallRate 倍）を先に進めてから、そのぶんの持ち時間で操作する。
-- | t0：持ち時間の初めの値（CtlState の t と同じ）
rehearse :: Number -> Number -> Number -> Number -> Game -> { r :: Int, x :: Int } -> Maybe Int
rehearse fallRate stepMs pace t0 g0 plan = act g0 t0 0
  where
  -- g：写しの盤面、t：操作に使える持ち時間、n：時間を進めた回数
  act g t n = case nextOp g plan of
    Drop -> Just (E.ghostY g)
    op
      -- 持ち時間があれば1つ操作する。回せない・動けないなら、この置き方はあきらめる
      | t >= stepMs -> case apply op g of
          Just g' -> act g' (t - stepMs) n
          Nothing -> Nothing
      -- 足りなければ時間を進める。固定されて次のブロックになったら、間に合わなかったということ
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

-- | 人間と同じ操作で1つ進める（回転→横移動→落下。HOLD は、手が決まったときに receive がする）。
-- | 回せない・動けないときは、いまの向き・列のままでよいことにして進む。操作が maxSteps 回を超えたら、そこで落とす
step :: Ctl -> Effect Unit
step ctl = do
  Ref.modify_ (\s -> s { steps = s.steps + 1 }) ctl.st
  s <- Ref.read ctl.st
  g <- ctl.h.game
  c <- ctl.cfg
  let p = g.piece
  case s.plan of
    -- 次の操作は、今の向き・列と置き方の差から決まる（nextOp）
    Just plan | s.steps <= maxSteps -> case nextOp g plan of
      -- 回せない・動けないとき（壁やブロックに当たる）は、今の向き・列であきらめて、次の操作へ進む
      Turn -> do
        ok <- ctl.h.rotate
        unless ok (setPlan plan { r = p.rot })
      Shift d -> do
        ok <- ctl.h.move d
        unless ok (setPlan plan { x = p.x })
      Drop
        -- 向きも列もそろった：一気に落とすか、1段ずつ下ろすか
        | c.drop -> ctl.h.hardDrop
        | otherwise -> ctl.h.softDrop
    -- 置き方が無い、または操作が多すぎる
    _ -> ctl.h.hardDrop
  where
  setPlan pl = Ref.modify_ (_ { plan = Just pl }) ctl.st
