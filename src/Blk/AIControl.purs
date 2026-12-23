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
import Data.Maybe (Maybe(..), fromMaybe, isJust)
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
  [ slider "step" "操作の速さ" 0.0 400.0 5.0 "ms" "移動・回転1回ごとの間隔。0にすると考えた瞬間に置く" "" _.step (\v c -> c { step = v })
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

-- | 強さのプリセットの表
presets :: Array Preset
presets =
  [ { id: "easy", name: "よわい", cfg: base { step = 230.0, think = 300.0, noise = 1.0, useHold = false, wTetris = tetrisBonus.easy, wPenta = pentaBonus.easy } }
  , { id: "normal", name: "ふつう", cfg: base { wTetris = tetrisBonus.normal, wPenta = pentaBonus.normal } }
  , { id: "hard", name: "つよい", cfg: base { step = 50.0, think = 40.0, noise = 0.0, depth = 2.0, width = 6.0, wTetris = tetrisBonus.hard, wPenta = pentaBonus.hard } }
  , { id: "max", name: "さいきょう", cfg: base { step = 0.0, think = 0.0, noise = 0.0, depth = 6.0, width = 8.0, wTetris = tetrisBonus.max, wPenta = pentaBonus.max } }
  , { id: "neural", name: "ニューラルネット", cfg: base { step = 0.0, think = 0.0, noise = 0.0, depth = 3.0, width = 6.0, useNet = true } }
  ]

-- | id のプリセットの設定（なければ「ふつう」）
makeConfig :: String -> AIParams
makeConfig id = fromMaybe base { wTetris = tetrisBonus.normal, wPenta = pentaBonus.normal } (_.cfg <$> A.find (\p -> p.id == id) presets)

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
-- | waitSince：画面側で考える場合の順番待ち（公平に回すため）
type CtlState =
  { forId :: Int, asked :: Int, askedAt :: Number, plan :: Maybe { r :: Int, x :: Int }
  , t :: Number, steps :: Int, waitSince :: Number
  , prev :: Maybe (Array Number) } -- prev：遊びながら学習するとき、前に置いたあとの盤面の特徴

-- | cfg はそのつど読むので、プレイ中に設定を変えてもすぐ反映される
type Ctl = { h :: Handle, cfg :: Effect AIParams, worker :: Ref.Ref (Maybe Worker), st :: Ref.Ref CtlState }

-- | AI を1人ぶん作る。useWorker なら専用のワーカーで考える（作れなければ画面側で考える）
newCtl :: Handle -> Effect AIParams -> Boolean -> Effect Ctl
newCtl h cfg useWorker = do
  st <- Ref.new { forId: -1, asked: -1, askedAt: 0.0, plan: Nothing, t: 0.0, steps: 0, waitSince: 0.0, prev: Nothing }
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
    soon = A.elem "I5" ([ g.piece.kind ] <> A.take (min depth AI.soon + 2) g.queue <> g.holds)
    wPenta = if g.cfg.pieces /= "tetro" && soon then c.wPenta else 0.0
    -- 5マスだけのときは高く積むのを許さない
    risk = case g.cfg.pieces of
      "mix" -> 0.6
      "pento" -> 0.0
      _ -> 1.0
  in
    { bits: Bits.toBits g.board
    , queue: A.cons g.piece.kind g.queue
    , alt: toNullable alt
    , hold: fromMaybe "" (A.find (_ /= "") g.holds)
    , altHold: fromMaybe "" (A.find (_ /= "") hp.holds)
    , cfg:
        { wHeight: c.wHeight, wLines: c.wLines, wHoles: c.wHoles, wBump: c.wBump, noise: c.noise
        , depth, width: floor c.width, pending: E.pending g, wTetris, wPenta, risk, net: toNullable net }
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
      -- 考えるのにかかった時間は「考える時間」に含める
      Ref.modify_ (\s -> s { forId = id, plan = (\p -> { r: p.r, x: p.x }) <$> toMaybe res.plan, steps = 0, t = c.step - c.think + (now - s.askedAt) }) ctl.st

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
                  else Ref.modify_ (\x -> x { t = x.t - dt }) ctl.st *> pure true
      else pure true
    when go do
      Ref.modify_ (\x -> x { t = x.t + dt }) ctl.st
      if c.step <= 0.0 then do
        -- 0ms：考える時間が過ぎたら、そのフレームのうちに置き終える
        t <- _.t <$> Ref.read ctl.st
        unless (t < 0.0) (fast 100)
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

-- | 人間と同じ操作で1つ進める（HOLD→回転→横移動→落下）
step :: Ctl -> Effect Unit
step ctl = do
  Ref.modify_ (\s -> s { steps = s.steps + 1 }) ctl.st
  s <- Ref.read ctl.st
  g <- ctl.h.game
  c <- ctl.cfg
  let p = g.piece
  case s.plan of
    Just plan | s.steps <= 80 ->
      if p.rot /= plan.r then do
        ok <- ctl.h.rotate
        unless ok (setPlan plan { r = p.rot })
      else if p.x < plan.x then do
        ok <- ctl.h.move 1
        unless ok (setPlan plan { x = p.x })
      else if p.x > plan.x then do
        ok <- ctl.h.move (-1)
        unless ok (setPlan plan { x = p.x })
      else if c.drop then ctl.h.hardDrop
      else ctl.h.softDrop
    _ -> ctl.h.hardDrop
  where
  setPlan pl = Ref.modify_ (_ { plan = Just pl }) ctl.st
