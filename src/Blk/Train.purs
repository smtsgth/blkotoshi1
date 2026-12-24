-- | ニューラルネットの学習用の自己対戦。画面には何も描かず、盤面をビットの並びで持って、
-- | 置き場所を選んでは「置いたあとの盤面の価値」を学習する（TD 学習／Q 学習）。
-- | 2人が同じ重みで対戦し、消したラインで相手におじゃまを送る（本番のルールと同じ表・同じせり上がり）。
-- | 1人だけで積み上げる練習もできる。重みは配列のままその場で書き換える
-- | 後半は学習ワーカー（js/trainworker.js → workerMain。メッセージの橋渡しは Train.js）
module Blk.Train
  ( Config
  , defaultConfig
  , GameStat
  , playGame
  , Bench
  , benchmark
  , survival
  , workerMain
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (foldM, foldl, sum)
import Data.Int (floor, round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Random (random, randomInt)
import Data.Number (pow)
import Effect.Ref as Ref
import Blk.Bits (Env, mkEnvDedup, placements, riseGarbage)
import Blk.Engine (attackTable, pento, tetro)
import Blk.Net (Weights)
import Blk.Net as N

-- ===== 自己対戦と腕前の測定 =====

-- | pieces：出てくるブロック（tetro／mix／pento。any ならゲームごとにどれかにする）、pentoRatio：mix のときの5マスの割合（0〜1）
-- | players：自己対戦の人数（1なら1人で積み上げる。2〜4人は最後の1人まで）、delay：おじゃまがせり上がれるまでの手数
-- | lr：学習の細かさ、eps：ためしにランダムに置く割合、maxPieces：1人あたりの最大手数（それ以上は引き分け）
-- | selfGarbage：1人のときだけ、この手数ごとに自分におじゃまを selfGarbageLines 段降らせる（0 ならなし。腕前の測定用）
type Config =
  { cols :: Int, rows :: Int, pieces :: String, pentoRatio :: Number
  , players :: Int, delay :: Int, comboRate :: Number
  , lr :: Number, eps :: Number, maxPieces :: Int
  , selfGarbage :: Int, selfGarbageLines :: Int, useHold :: Boolean
  }

-- | 学習の既定の条件
defaultConfig :: Config
defaultConfig =
  { cols: 10, rows: 20, pieces: "tetro", pentoRatio: 0.3
  , players: 2, delay: 2, comboRate: 1.0
  , lr: 0.002, eps: 0.05, maxPieces: 400
  , selfGarbage: 0, selfGarbageLines: 1, useHold: true
  }

-- | 待機中のおじゃま：n＝段数、age＝何手待ったか（delay 手たつとせり上がれる）
type Garb = { n :: Int, age :: Int }

-- | 自己対戦の1人ぶんの状態。bits＝盤面、bag＝これから出るブロック（先頭が今のブロック）、hold＝HOLD のブロック、
-- | incoming＝待機中のおじゃま、combo＝連続消去の数、prev＝1手前の盤面の特徴（TD 学習の「前の状態」）
type Side =
  { bits :: Array Int, bag :: Array String, hold :: String, incoming :: Array Garb, combo :: Int
  , prev :: Maybe (Array Number), alive :: Boolean, lines :: Int, moves :: Int }

-- | 自己対戦の1人ぶんの新しい状態
newSide :: Env -> Side
newSide env = { bits: A.replicate env.rows 0, bag: [], hold: "", incoming: [], combo: 0, prev: Nothing, alive: true, lines: 0, moves: 0 }

-- ===== ブロックの袋 =====

-- | 配列をランダムに並べ替える
shuffle :: forall a. Array a -> Effect (Array a)
shuffle xs = do
  keyed <- foldM (\acc x -> random <#> \u -> A.snoc acc (Tuple u x)) [] xs
  pure (map (\(Tuple _ x) -> x) (A.sortBy (\(Tuple a _) (Tuple b _) -> compare a b) keyed))

-- 1袋ぶん（エンジンと同じ：4マスは7個、5マスは18個、混ぜるときは20個のうち割合ぶんを5マス）
newBag :: Config -> Effect (Array String)
newBag c = case c.pieces of
  "pento" -> shuffle pento
  "mix" -> do
    let n5 = round (20.0 * c.pentoRatio)
    a <- shuffle (pento <> pento)
    b <- shuffle (tetro <> tetro <> tetro)
    shuffle (A.take n5 a <> A.take (20 - n5) b)
  _ -> shuffle tetro

-- | 袋を、先読みに足りる（3個以上）まで補う。bag の先頭が今のブロック、そのあとが次のブロック
fill :: Config -> Side -> Effect Side
fill c s
  | A.length s.bag >= 3 = pure s
  | otherwise = do
      more <- newBag c
      fill c s { bag = s.bag <> more }

-- ===== 攻撃とおじゃま =====

-- | 消した行数と連続回数から、送る段数を出す（本番と同じ計算）
attackOf :: Config -> Int -> Int -> Int
attackOf c cleared combo =
  if cleared <= 0 then 0
  else fromMaybe 0 (A.index attackTable (min cleared 5)) + floor (c.comboRate * toNumber (combo - 1) + 1.0e-9)

-- 攻撃で、溜まったおじゃまを古い順に打ち消す。残りの攻撃を返す
offsetBy :: Int -> Array Garb -> { left :: Int, incoming :: Array Garb }
offsetBy a xs = case A.uncons xs of
  Just { head, tail } | a > 0 ->
    let k = min a head.n
    in if head.n - k == 0 then offsetBy (a - k) tail else { left: a - k, incoming: A.cons (head { n = head.n - k }) tail }
  _ -> { left: a, incoming: xs }

-- | 溜まっているおじゃまの合計段数
pendingOf :: Array Garb -> Int
pendingOf = foldl (\t g -> t + g.n) 0

-- せり上がれるおじゃまを、古い順に8段まで取り出す
takeReady :: Int -> Array Garb -> { n :: Int, rest :: Array Garb }
takeReady delay xs = go 0 xs
  where
  go m ys = case A.uncons ys of
    Just { head, tail } | m < 8 && head.age >= delay ->
      let k = min (8 - m) head.n
      in if head.n - k == 0 then go (m + k) tail else { n: m + k, rest: A.cons (head { n = head.n - k }) tail }
    _ -> { n: m, rest: ys }

-- ===== 1手 =====


-- | 1手：置き場所を選んで、前の盤面の価値を学習する。戻り値は（自分、相手に送る段数、学習した誤差の大きさ）
-- | 1手：①今のブロック（と、HOLD できるなら HOLD した場合）の全置き方について「その手の加点 + 割引×盤面の価値」を出し、いちばん高いものを選ぶ
-- | ②前の盤面の価値を、その値を目標にして学習する（TD 学習：1手先の見積もりで、今の見積もりを直す）
-- | ③eps の確率でランダムに置く（いろいろな盤面を経験するため）④攻撃・おじゃまのせり上がりを反映する。
-- | 置ける場所がなければ負け：前の盤面の目標を deathValue にして学習する
move :: Config -> Env -> Weights -> Side -> Effect { me :: Side, send :: Int, err :: Number }
move c env w s0 = do
  s <- fill c s0
  let
    cur = fromMaybe "I" (A.index s.bag 0)
    nxt = fromMaybe "" (A.index s.bag 1)
    nxt2 = fromMaybe "" (A.index s.bag 2)
    pend = pendingOf s.incoming
    -- 置き方：そのまま置く（HOLD は変わらない）／HOLD して置く（HOLD が空なら次のブロックを置く）
    options =
      [ { kind: cur, next: nxt, hold: s.hold, used: 1 } ]
        <> if c.useHold then [ if s.hold == "" then { kind: nxt, next: nxt2, hold: cur, used: 2 } else { kind: s.hold, next: nxt, hold: cur, used: 1 } ] else []
    candsOf o = map
      ( \p ->
          let
            combo' = if p.cleared > 0 then s.combo + 1 else 0
            atk = attackOf c p.cleared combo'
            pendAfter = max 0 (pend - atk)
            f = N.features env p.b pendAfter o.next o.hold
          in
            { p, atk, f, q: N.moveReward p.cleared atk + N.gamma * N.value w f, o }
      )
      (placements env s.bits o.kind)
    cands = A.concatMap candsOf options
  if A.null cands then do
    -- 置ける場所がない：前の盤面は負けにつながった
    e <- learnPrev s N.deathValue
    pure { me: s { alive = false }, send: 0, err: e }
  else do
    let
      best = foldl (\b x -> if x.q > b.q then x else b) (fromMaybe (unsafeHead cands) (A.head cands)) cands
    e <- learnPrev s best.q
    -- ときどきランダムに置く（いろいろな盤面を経験するため）
    u <- random
    chosen <- if u < c.eps then (\i -> fromMaybe best (A.index cands i)) <$> randomInt 0 (A.length cands - 1) else pure best
    let
      combo' = if chosen.p.cleared > 0 then s.combo + 1 else 0
      cancel = offsetBy chosen.atk s.incoming
      ready = takeReady c.delay cancel.incoming
    -- 消せなかったときは、せり上がれるおじゃまがせり上がる
    rising <-
      if chosen.p.cleared == 0 && ready.n > 0 then do
        hole <- randomInt 0 (c.cols - 1)
        pure (Tuple ready.n (riseGarbage env chosen.p.b ready.n hole))
      else pure (Tuple 0 (Just chosen.p.b))
    let
      incoming' = map (\g -> g { age = g.age + 1 }) (if chosen.p.cleared == 0 && ready.n > 0 then ready.rest else cancel.incoming)
      base = s { combo = combo', incoming = incoming', lines = s.lines + chosen.p.cleared, moves = s.moves + 1, prev = Just chosen.f
               , bag = A.drop chosen.o.used s.bag, hold = chosen.o.hold }
    case rising of
      Tuple _ Nothing -> do
        -- せり上がりで積み上がりきった
        e2 <- learnPrev base N.deathValue
        pure { me: base { bits = chosen.p.b, alive = false }, send: cancel.left, err: e + e2 }
      Tuple _ (Just b') -> pure { me: base { bits = b' }, send: cancel.left, err: e }
  where
  unsafeHead xs = case A.head xs of
    Just x -> x
    Nothing -> { p: { r: 0, x: 0, b: [], cleared: 0 }, atk: 0, f: [], q: 0.0, o: { kind: "I", next: "", hold: "", used: 1 } }
  learnPrev s target = case s.prev of
    Just pf -> abs' <$> N.learn w pf target c.lr
    Nothing -> pure 0.0
  abs' x = if x < 0.0 then -x else x

-- | 1回の対戦（1人なら積み上げ）の結果。moves・lines は全員の合計
type GameStat = { moves :: Int, lines :: Int, winner :: Int, err :: Number }

-- | 1ゲーム遊んで学習する。winner：勝った人の番号（1〜）、0は引き分け（手数の上限）か1人用
-- | 全員が同じ重みで、順番に1手ずつ打つ。おじゃまは生き残っている相手の1人にランダムに送る
playGame :: Config -> Weights -> Effect GameStat
playGame c0 w = do
  c <- resolve c0
  let
    env = mkEnvDedup c.cols c.rows
    np = max 1 c.players
    stat sides winner err n = { moves: sum (map _.moves sides), lines: sum (map _.lines sides), winner, err: err / toNumber (max 1 n) }
    -- 1人のとき、決まった手数ごとにおじゃまを降らせる（n：いまの手の前までの手数）
    rain sides = case A.index sides 0 of
      Just me | c.selfGarbage > 0 && (me.moves `mod` c.selfGarbage) == 0 && me.moves > 0 ->
        fromMaybe sides (A.updateAt 0 (me { incoming = A.snoc me.incoming { n: c.selfGarbageLines, age: 0 } }) sides)
      _ -> sides
    -- i 番目の人の手。n：これまでの手数
    turn sides i err n
      | n >= c.maxPieces * np = pure (stat sides 0 err n)
      | otherwise = case A.index sides i of
          Nothing -> turn sides 0 err n
          Just me
            | not me.alive -> turn sides ((i + 1) `mod` np) err n
            | otherwise -> do
                r <- move c env w me
                let
                  sides1 = fromMaybe sides (A.updateAt i r.me sides)
                  others = A.filter (\k -> k /= i && maybe false _.alive (A.index sides1 k)) (A.range 0 (np - 1))
                target <- if r.send > 0 && not (A.null others) then (\k -> A.index others k) <$> randomInt 0 (A.length others - 1) else pure Nothing
                let
                  sides2 = case target of
                    Just t -> fromMaybe sides1 (A.modifyAt t (\x -> x { incoming = A.snoc x.incoming { n: r.send, age: 0 } }) sides1)
                    Nothing -> sides1
                  alive = A.filter _.alive sides2
                  err' = err + r.err
                if np == 1 then
                  if r.me.alive then turn (rain sides2) i err' (n + 1) else pure (stat sides2 0 err' (n + 1))
                else if A.length alive <= 1 then
                  pure (stat sides2 (fromMaybe 0 (map (_ + 1) (A.findIndex _.alive sides2))) err' (n + 1))
                else turn sides2 ((i + 1) `mod` np) err' (n + 1)
  turn (A.replicate np (newSide env)) 0 0.0 0

-- 出てくるブロックが "any" のときは、ゲームごとに4マス・4＋5マス・5マスのどれかにする（どれでも通じる重みにするため）
resolve :: Config -> Effect Config
resolve c
  | c.pieces == "any" = do
      i <- randomInt 0 2
      r <- randomInt 2 8
      pure c { pieces = fromMaybe "tetro" (A.index [ "tetro", "mix", "pento" ] i), pentoRatio = toNumber r / 10.0 }
  -- any5：any より5マスを多めにする（5マスだけ 1/2、4＋5マス 3/10、4マスだけ 1/5）
  | c.pieces == "any5" = do
      i <- randomInt 0 9
      r <- randomInt 4 9
      let kind = if i < 5 then "pento" else if i < 8 then "mix" else "tetro"
      pure c { pieces = kind, pentoRatio = toNumber r / 10.0 }
  | otherwise = pure c

-- ===== 腕前の測定 =====

-- | 腕前の測定結果：ゲーム数・平均ライン・平均手数・最大手数（maxPieces）まで積み続けたゲームの割合
type Bench = { games :: Int, avgLines :: Number, avgMoves :: Number, survived :: Number }

-- | 学習なし・ランダムなし・おじゃまなしで1人で積み上げて、平均の消したライン数と手数を測る
benchmark :: Config -> Weights -> Int -> Effect Bench
benchmark c0 w games = do
  let c = c0 { eps = 0.0, lr = 0.0, players = 1, maxPieces = c0.maxPieces }
  rs <- foldM (\acc _ -> A.snoc acc <$> playGame c w) [] (A.range 1 games)
  let
    n = toNumber games
    surv = toNumber (A.length (A.filter (\r -> r.moves >= c.maxPieces) rs)) / n
  pure { games, avgLines: toNumber (sum (map _.lines rs)) / n, avgMoves: toNumber (sum (map _.moves rs)) / n, survived: surv }

-- | おじゃまを降らせながら1人で積んで、生き残った平均の手数を測る（学習なし・ランダムなし）。
-- | 4マス・5マスで腕前が頭打ちになりにくい測り方。every 手ごとに lines 段、最大 maxPieces 手
survival :: Config -> Weights -> Int -> Int -> Int -> Effect { games :: Int, avgMoves :: Number, survived :: Number }
survival c0 w games every lines = do
  let c = c0 { eps = 0.0, lr = 0.0, players = 1, selfGarbage = every, selfGarbageLines = lines }
  rs <- foldM (\acc _ -> A.snoc acc <$> playGame c w) [] (A.range 1 games)
  let n = toNumber games
  pure { games, avgMoves: toNumber (sum (map _.moves rs)) / n, survived: toNumber (A.length (A.filter (\r -> r.moves >= c.maxPieces) rs)) / n }

-- ===== 学習ワーカー =====

-- | ニューラルネットの学習を、画面とは別の処理（ワーカー）で続ける。画面には何も描かない。
-- | 少しずつ（1回60msほど）自己対戦を進めては、1秒ごとに進み具合と重みを画面側へ知らせる。
-- | 画面側からの命令：start（重みと設定を受け取って始める）、stop（止めて重みを返す）、bench（腕前を測る）

-- | cmd のほか、start のときだけ w（重み）と cfg（設定）が入る。
-- | 並列で学習するときは、画面側が各ワーカーの重みを平均して setw で配り直す。
-- | periodic：学習中に腕前を測るか（並列のうち1つだけ）、k：並列の数（ためしの割合を下げる速さをそろえる）
type Cmd = { cmd :: String, w :: Weights, cfg :: Config, periodic :: Boolean, k :: Int }

foreign import onCommand :: (Cmd -> Effect Unit) -> Effect Unit
foreign import postToPage :: forall a. a -> Effect Unit
foreign import later :: Effect Unit -> Effect Unit
foreign import now :: Effect Number

-- | 学習ワーカーの状態
type St =
  { running :: Boolean, w :: Weights, cfg :: Config, games :: Int, moves :: Int
  , avgMoves :: Number, avgLines :: Number, wins1 :: Number, errAvg :: Number
  , lastPost :: Number, lastBench :: Number, gen :: Int, periodic :: Boolean, k :: Int }

-- | 1回に続けて遊ぶ時間（ms）。この間は止める命令に答えられない
sliceMs :: Number
sliceMs = 60.0

-- | 学習中に腕前を測る間隔（ms）と、測るゲーム数
benchEvery :: Number
benchEvery = 45000.0

-- | 腕前の測定で遊ぶゲームの数
benchGames :: Int
benchGames = 6

-- | ためしにランダムに置く割合は、遊んだゲーム数とともに下げる（下限 0.02）
epsFor :: Config -> Int -> Number
epsFor c games = max 0.02 (c.eps * pow 0.9985 (toNumber games))

-- | 学習ワーカーの入口：start・stop・setw・bench を受けて、60ms ずつ学習し、1秒ごとに知らせる
workerMain :: Effect Unit
workerMain = do
  st <- Ref.new
    { running: false, w: [], cfg: defaultConfig, games: 0, moves: 0, avgMoves: 0.0, avgLines: 0.0, wins1: 0.5, errAvg: 0.0
    , lastPost: 0.0, lastBench: 0.0, gen: 0, periodic: true, k: 1 }
  onCommand \m -> case m.cmd of
    "start" -> do
      t <- now
      Ref.modify_ (\s -> s { running = true, w = m.w, cfg = m.cfg, games = 0, moves = 0, avgMoves = 0.0, avgLines = 0.0, wins1 = 0.5, errAvg = 0.0, lastPost = t, lastBench = t, gen = s.gen + 1, periodic = m.periodic, k = max 1 m.k }) st
      s <- Ref.read st
      postBench s.cfg s.w
      trainLoop st s.gen
    "stop" -> do
      Ref.modify_ (_ { running = false }) st
      s <- Ref.read st
      postToPage { type: "stopped", w: s.w, games: s.games, moves: s.moves }
    "setw" -> Ref.modify_ (_ { w = m.w }) st -- 平均した重みに置き換える
    "bench" -> do
      -- 動いていないときに、渡された重みの腕前だけ測る
      postBench m.cfg m.w
    _ -> pure unit

-- 腕前（1人で積み上げて、平均のライン数・手数・最後まで生き残った割合）を測って知らせる
postBench :: Config -> Weights -> Effect Unit
postBench cfg w = do
  b <- benchmark cfg w benchGames
  postToPage { type: "bench", avgLines: b.avgLines, avgMoves: b.avgMoves, survived: b.survived, games: b.games }

-- 少し遊んで、知らせて、また続ける（止められたら終わり。世代 gen が変わったら古い続きは捨てる）
trainLoop :: Ref.Ref St -> Int -> Effect Unit
trainLoop st gen = do
  s0 <- Ref.read st
  when (s0.running && s0.gen == gen) do
    t0 <- now
    go t0
    s <- Ref.read st
    t <- now
    when (t - s.lastPost >= 1000.0) do
      Ref.modify_ (_ { lastPost = t }) st
      postToPage { type: "progress", w: s.w, games: s.games, moves: s.moves, avgMoves: s.avgMoves, avgLines: s.avgLines, err: s.errAvg, win1: s.wins1 }
    t2 <- now
    when (s.periodic && t2 - s.lastBench >= benchEvery) do
      Ref.modify_ (_ { lastBench = t2 }) st
      postBench s.cfg s.w
    later (trainLoop st gen)
  where
  go t0 = do
    s <- Ref.read st
    r <- playGame (s.cfg { eps = epsFor s.cfg (s.games * s.k) }) s.w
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
    when (t - t0 < sliceMs) (go t0)
