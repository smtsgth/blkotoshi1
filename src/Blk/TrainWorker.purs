-- | ニューラルネットの学習を、画面とは別の処理（ワーカー）で続ける。画面には何も描かない。
-- | 少しずつ（1回60msほど）自己対戦を進めては、1秒ごとに進み具合と重みを画面側へ知らせる。
-- | 画面側からの命令：start（重みと設定を受け取って始める）、stop（止めて重みを返す）、bench（腕前を測る）
module Blk.TrainWorker (main) where

import Prelude

import Data.Int (toNumber)
import Data.Number (pow)
import Effect (Effect)
import Effect.Ref as Ref
import Blk.Net (Weights)
import Blk.Train as T

-- | cmd のほか、start のときだけ w（重み）と cfg（設定）が入る。
-- | 並列で学習するときは、画面側が各ワーカーの重みを平均して setw で配り直す。
-- | periodic：学習中に腕前を測るか（並列のうち1つだけ）、k：並列の数（ためしの割合を下げる速さをそろえる）
type Cmd = { cmd :: String, w :: Weights, cfg :: T.Config, periodic :: Boolean, k :: Int }

foreign import onMsg :: (Cmd -> Effect Unit) -> Effect Unit
foreign import post :: forall a. a -> Effect Unit
foreign import later :: Effect Unit -> Effect Unit
foreign import now :: Effect Number

-- | 学習ワーカーの状態
type St =
  { running :: Boolean, w :: Weights, cfg :: T.Config, games :: Int, moves :: Int
  , avgMoves :: Number, avgLines :: Number, wins1 :: Number, errAvg :: Number
  , lastPost :: Number, lastBench :: Number, gen :: Int, periodic :: Boolean, k :: Int }

-- | 1回に続けて遊ぶ時間（ms）。この間は止める命令に答えられない
slice :: Number
slice = 60.0

-- | 学習中に腕前を測る間隔（ms）と、測るゲーム数
benchEvery :: Number
benchEvery = 45000.0

-- | 腕前の測定で遊ぶゲームの数
benchGames :: Int
benchGames = 6

-- | ためしにランダムに置く割合は、遊んだゲーム数とともに下げる（下限 0.02）
epsFor :: T.Config -> Int -> Number
epsFor c games = max 0.02 (c.eps * pow 0.9985 (toNumber games))

-- | 学習ワーカーの入口：start・stop・setw・bench を受けて、60ms ずつ学習し、1秒ごとに知らせる
main :: Effect Unit
main = do
  st <- Ref.new
    { running: false, w: [], cfg: T.defaultConfig, games: 0, moves: 0, avgMoves: 0.0, avgLines: 0.0, wins1: 0.5, errAvg: 0.0
    , lastPost: 0.0, lastBench: 0.0, gen: 0, periodic: true, k: 1 }
  onMsg \m -> case m.cmd of
    "start" -> do
      t <- now
      Ref.modify_ (\s -> s { running = true, w = m.w, cfg = m.cfg, games = 0, moves = 0, avgMoves = 0.0, avgLines = 0.0, wins1 = 0.5, errAvg = 0.0, lastPost = t, lastBench = t, gen = s.gen + 1, periodic = m.periodic, k = max 1 m.k }) st
      s <- Ref.read st
      measure s.cfg s.w
      run st s.gen
    "stop" -> do
      Ref.modify_ (_ { running = false }) st
      s <- Ref.read st
      post { type: "stopped", w: s.w, games: s.games, moves: s.moves }
    "setw" -> Ref.modify_ (_ { w = m.w }) st -- 平均した重みに置き換える
    "bench" -> do
      -- 動いていないときに、渡された重みの腕前だけ測る
      measure m.cfg m.w
    _ -> pure unit

-- 腕前（1人で積み上げて、平均のライン数・手数・最後まで生き残った割合）を測って知らせる
measure :: T.Config -> Weights -> Effect Unit
measure cfg w = do
  b <- T.benchmark cfg w benchGames
  post { type: "bench", avgLines: b.avgLines, avgMoves: b.avgMoves, survived: b.survived, games: b.games }

-- 少し遊んで、知らせて、また続ける（止められたら終わり。世代 gen が変わったら古い続きは捨てる）
run :: Ref.Ref St -> Int -> Effect Unit
run st gen = do
  s0 <- Ref.read st
  when (s0.running && s0.gen == gen) do
    t0 <- now
    go t0
    s <- Ref.read st
    t <- now
    when (t - s.lastPost >= 1000.0) do
      Ref.modify_ (_ { lastPost = t }) st
      post { type: "progress", w: s.w, games: s.games, moves: s.moves, avgMoves: s.avgMoves, avgLines: s.avgLines, err: s.errAvg, win1: s.wins1 }
    t2 <- now
    when (s.periodic && t2 - s.lastBench >= benchEvery) do
      Ref.modify_ (_ { lastBench = t2 }) st
      measure s.cfg s.w
    later (run st gen)
  where
  go t0 = do
    s <- Ref.read st
    r <- T.playGame (s.cfg { eps = epsFor s.cfg (s.games * s.k) }) s.w
    let
      k = 0.05
      ema old x = old + (x - old) * k
    Ref.modify_
      ( \x -> x
          { games = x.games + 1, moves = x.moves + r.moves
          , avgMoves = if x.games == 0 then toNumber r.moves else ema x.avgMoves (toNumber r.moves)
          , avgLines = if x.games == 0 then toNumber r.lines else ema x.avgLines (toNumber r.lines)
          , wins1 = ema x.wins1 (if r.winner == 1 then 1.0 else if r.winner == 2 then 0.0 else 0.5)
          , errAvg = ema x.errAvg r.err
          }
      )
      st
    t <- now
    when (t - t0 < slice) (go t0)
