-- | ニューラルネットの学習用の自己対戦。画面には何も描かず、盤面をビットの並びで持って、
-- | 置き場所を選んでは「置いたあとの盤面の価値」を学習する（TD 学習／Q 学習）。
-- | 1〜4人が順番に打ち（P1 が学習する重み。ほかの席は、同じ重み・別の重み・CPU のどれか。重みで打つ席は、学習させる指定ならその重みを学習する）、消したラインでほかの1人におじゃまを送る（本番のルールと同じ表・同じせり上がり）。
-- | 1人のときは、ただ積み上げる練習になる。重みは配列のままその場で書き換える
-- | 後半は学習ワーカー（js/trainworker.js → workerMain。メッセージの橋渡しは Dom.js）
module Blk.Train
  ( module Blk.Data.AI -- 学習の条件（Config・defaultConfig）など
  , GameStat
  , playGame
  , playWith
  , Bench
  , benchmark
  , survival
  , epsFor
  , evenRate
  , workerMain
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (foldM, foldl, for_, sum)
import Data.Int (round, toNumber)
import Data.Map (Map)
import Data.Map as M
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Nullable (toMaybe, toNullable)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Random (random, randomInt)
import Effect.Unsafe (unsafePerformEffect)
import Data.Number (exp, log, pow, sqrt)
import Effect.Ref as Ref
import Blk.AI as AI
import Blk.Bits (Env, mkEnv, mkEnvDedup, placements, riseGarbage)
import Blk.Data.Game (queueLen)
import Blk.Data.AI (AIParams, Config, any5Mix, any5Ratio, anyRatio, benchEvery, benchGames, defaultConfig, emaRate, epsDecay, epsMin, ppoClip, ppoEntropy, ppoEpochs, ppoLambda, ppoRate, ppoTemperature, ppoWidth, progressEvery, replaySize, replayStart, replaySync, replayWidth, sliceMs, soon, soonMargin)
import Blk.Engine (attackFor, mixBagSize, offsetGarbage, pento, takeGarbage, tetro, totalGarbage) -- 攻撃とおじゃまは本番と同じ計算
import Blk.Net (Weights)
import Blk.Net as N
import Blk.Dom as D

-- ===== 自己対戦の状態 =====

-- | 待機中のおじゃま：n＝段数、age＝何手待ったか（delay 手たつとせり上がれる）
type Garb = { n :: Int, age :: Int }

-- | 自己対戦の1人ぶんの状態。bits＝盤面、bag＝これから出るブロック（先頭が今のブロック）、hold＝HOLD のブロック、
-- | incoming＝待機中のおじゃま、combo＝連続消去の数、prev＝前の手を置いたあとの盤面の特徴（TD 学習の「前の状態」）、
-- | picks＝PPO で学ぶための、このゲームの手の記録、alive＝まだ負けていないか、lines・moves＝消したラインと置いた手の数
type Side =
  { bits :: Array Int, bag :: Array String, hold :: String, incoming :: Array Garb, combo :: Int
  , prev :: Maybe (Array Number), picks :: Array Pick, alive :: Boolean, lines :: Int, moves :: Int }

-- | 自己対戦の1人ぶんの新しい状態
newSide :: Env -> Side
newSide env = { bits: A.replicate env.rows 0, bag: [], hold: "", incoming: [], combo: 0, prev: Nothing, picks: [], alive: true, lines: 0, moves: 0 }

-- ===== ブロックの袋 =====

-- | 配列をランダムに並べ替える
shuffle :: forall a. Array a -> Effect (Array a)
shuffle xs = do
  keyed <- foldM (\acc x -> random <#> \u -> A.snoc acc (Tuple u x)) [] xs
  pure (map (\(Tuple _ x) -> x) (A.sortBy (\(Tuple a _) (Tuple b _) -> compare a b) keyed))

-- | 1袋ぶん（エンジンと同じ：4マスは7個、5マスは18個、混ぜるときは mixBagSize 個のうち割合ぶんを5マス）
newBag :: Config -> Effect (Array String)
newBag c = case c.pieces of
  "pento" -> shuffle pento
  -- 混ぜ：5マスを n5 個、残りを4マスから取って並べ替える（Engine の refill と同じ割合）
  "mix" -> do
    let
      n5 = round (toNumber mixBagSize * c.pentoRatio)
      -- 並べ替える前に、mixBagSize 個以上になるまで同じ種類の組をつなげる
      copies xs = A.concat (A.replicate ((mixBagSize + A.length xs - 1) / A.length xs) xs)
    a <- shuffle (copies pento)
    b <- shuffle (copies tetro)
    shuffle (A.take n5 a <> A.take (mixBagSize - n5) b)
  _ -> shuffle tetro

-- | 袋を n 個以上まで補う。bag の先頭が今のブロック、そのあとが次のブロック。
-- | 学習でも対戦（Engine）と同じく、queueLen+1 個（今のブロックと、その先）を作っておく
fill :: Config -> Int -> Side -> Effect Side
fill c n s
  | A.length s.bag >= n = pure s
  | otherwise = do
      more <- newBag c
      fill c n s { bag = s.bag <> more }

-- | 1つをランダムに選ぶ（空なら Nothing）
randomOf :: forall a. Array a -> Effect (Maybe a)
randomOf xs = if A.null xs then pure Nothing else A.index xs <$> randomInt 0 (A.length xs - 1)

-- ===== 経験の再利用（DQN の工夫） =====

-- | 次の置き方の1つ：その手の加点と、置いたあとの盤面の特徴
type Option = { r :: Number, f :: Array Number }

-- | ためておく手：net 番の重みの、盤面の特徴 x と、その次の手で選べた置き方（無ければ負け）
type Step = { net :: Int, x :: Array Number, next :: Array Option }

-- | ためた手（古いものから上書きする。put：次に書く番号）と、重みごとの目標用の写し（age：写してから学び直した回数）
-- | PPO の批評役（critics：重みごとの、局面の価値を見積もる別の重み）と、まとめて学ぶのを待つ手 batch も持つ
type Memory =
  { steps :: Map Int Step, put :: Int, targets :: Map Int { w :: Weights, age :: Int }
  , critics :: Map Int Weights, batch :: Array Sample }

emptyMemory :: Memory
emptyMemory = { steps: M.empty, put: 0, targets: M.empty, critics: M.empty, batch: [] }

-- | このワーカー（Node ならこの実行）でためている手
memory :: Ref.Ref Memory
memory = unsafePerformEffect (Ref.new emptyMemory)

-- | 手を1つためて、ためた中からランダムに batch 個を学び直す。
-- | 目標は、次の置き方のうち今の重みでいちばん高いものを選び、値は固定した写しで出す（Double DQN）
replay :: Int -> Number -> Array Weights -> Step -> Effect Unit
replay batch lr nets step = do
  Ref.modify_ (\m -> m { steps = M.insert m.put step m.steps, put = (m.put + 1) `mod` replaySize }) memory
  m <- Ref.read memory
  let size = M.size m.steps
  when (size >= replayStart) do
    for_ (A.range 1 batch) \_ -> do
      i <- randomInt 0 (size - 1)
      for_ (M.lookup i m.steps) \s -> for_ (A.index nets s.net) \w -> do
        t <- targetOf s.net w
        let
          score v o = o.r + N.gamma * N.value v o.f
          pick = foldl (\acc o -> let q = score w o in if maybe true (\a -> q > a.q) acc then Just { q, o } else acc) Nothing s.next
        void (N.learn w s.x (maybe N.deathValue (score t <<< _.o) pick) lr)

-- | n 番の重みの目標用の写し（無いか、replaySync 回使ったら、今の重みから取り直す）
targetOf :: Int -> Weights -> Effect Weights
targetOf n w = do
  m <- Ref.read memory
  let
    t = case M.lookup n m.targets of
      Just old | old.age < replaySync -> old
      _ -> { w: N.copyOf w, age: 0 }
  Ref.write (m { targets = M.insert n (t { age = t.age + 1 }) m.targets }) memory
  pure t.w

-- ===== PPO =====
-- 手を選ぶ役は、今の重みそのもの（置き方の点数「加点 + 割引×価値」を温度で割り、確率にする）。保存する重みの形も打ち方も変わらない。
-- 局面の価値を見積もる批評役は別の重みで、学習の間だけ持つ（始めは手を選ぶ役の写し）。

-- | 打った手の記録：x＝打つ前の局面（前の手を置いたあとの特徴）、opts＝候補、a＝選んだ番号、p＝そのときの確率、dead＝この手で負けた
type Pick = { x :: Array Number, opts :: Array Option, a :: Int, p :: Number, dead :: Boolean }

-- | 学ぶ1手：net 番の重みの手の記録に、adv＝見込みより良かった分、ret＝批評役の目標を足したもの
type Sample = { net :: Int, pick :: Pick, adv :: Number, ret :: Number }

-- | 候補を選ぶ確率（点数を温度で割った softmax）
policy :: Weights -> Array Option -> Array Number
policy w opts =
  let
    z = map (\o -> (o.r + N.gamma * N.value w o.f) / ppoTemperature) opts
    top = foldl max (fromMaybe 0.0 (A.head z)) z
    e = map (\v -> exp (v - top)) z
    total = sum e
  in map (_ / total) e

-- | 確率 ps に従って番号を1つ選ぶ（u は 0〜1 の乱数）
sampleIndex :: Number -> Array Number -> Int
sampleIndex u ps = go 0 u
  where
  go i rest = case A.index ps i of
    Just q | rest > q && i + 1 < A.length ps -> go (i + 1) (rest - q)
    _ -> i

-- | n 番の重みの批評役（まだ無ければ、今の重みの写しから始める）
criticOf :: Int -> Weights -> Effect Weights
criticOf n w = do
  m <- Ref.read memory
  case M.lookup n m.critics of
    Just v -> pure v
    Nothing -> do
      let v = N.copyOf w
      Ref.write (m { critics = M.insert n v m.critics }) memory
      pure v

-- | 1ゲームぶんの記録から adv と ret を出して（GAE）、待ちの手に足す。batch 手たまったら学ぶ
finishPicks :: Config -> Array Weights -> Int -> Array Pick -> Effect Unit
finishPicks c nets n picks = for_ (A.index nets n) \w -> unless (A.null picks) do
  v <- criticOf n w
  let
    back acc k =
      let
        before = N.value v k.x
        after = case A.index k.opts k.a of
          Just o -> o.r + N.gamma * (if k.dead then N.deathValue else N.value v o.f)
          Nothing -> N.deathValue
        adv = after - before + N.gamma * ppoLambda * acc.adv
      in { adv, out: A.snoc acc.out { net: n, pick: k, adv, ret: adv + before } }
  Ref.modify_ (\m -> m { batch = m.batch <> (foldl back { adv: 0.0, out: [] } (A.reverse picks)).out }) memory
  m <- Ref.read memory
  when (A.length m.batch >= c.ppo) do
    Ref.write (m { batch = [] }) memory
    ppoUpdate c.lr nets m.batch

-- | ためた手を、順番を混ぜながら ppoEpochs 回学ぶ。adv は平均0・ばらつき1にそろえる
ppoUpdate :: Number -> Array Weights -> Array Sample -> Effect Unit
ppoUpdate lr nets batch = do
  let
    size = toNumber (A.length batch)
    mean = sum (map _.adv batch) / size
    dev = sqrt (sum (map (\s -> (s.adv - mean) * (s.adv - mean)) batch) / size)
    normal = map (\s -> s { adv = (s.adv - mean) / (dev + 1.0e-6) }) batch
  for_ (A.range 1 ppoEpochs) \_ -> do
    order <- shuffle normal
    for_ order \s -> for_ (A.index nets s.net) \w -> do
      v <- criticOf s.net w
      void (N.learn v s.pick.x s.ret lr)
      let
        ps = policy w s.pick.opts
        ratio = fromMaybe 0.0 (A.index ps s.pick.a) / max 1.0e-8 s.pick.p
        -- 良い方（悪い方）へ、もう幅いっぱいまで変わっていたら、それ以上は動かさない
        active = not ((ratio > 1.0 + ppoClip && s.adv > 0.0) || (ratio < 1.0 - ppoClip && s.adv < 0.0))
        entropy = negate (sum (map (\q -> q * log (max 1.0e-8 q)) ps))
      for_ (A.mapWithIndex Tuple s.pick.opts) \(Tuple i o) -> do
        let
          q = fromMaybe 0.0 (A.index ps i)
          gain = if active then s.adv * ratio * ((if i == s.pick.a then 1.0 else 0.0) - q) else 0.0
          spread = ppoEntropy * negate (q * (log (max 1.0e-8 q) + entropy))
          -- この候補の価値をどちらへ動かすか。learn は「目標 − 今の値」の向きに動かすので、目標を今の値 + g にする
          g = (gain + spread) * N.gamma / ppoTemperature
        void (N.learn w o.f (N.value w o.f + g) ppoRate)

-- ===== 1手 =====

-- | 打った手：置いたあとの盤面、消した行数、送れる段数、連続消去の数、袋から使ったブロックの数、そのあとの HOLD
type Done = { b :: Array Int, cleared :: Int, atk :: Int, combo :: Int, used :: Int, hold :: String }

-- | 打った手を反映する：攻撃で自分のおじゃまを打ち消し、消せなかったらせり上がる。send：相手に送る段数
settle :: Config -> Env -> Side -> Done -> Effect { me :: Side, send :: Int }
settle c env s d = do
  let
    -- 残った攻撃が相手に送る分。ready：待つ手数が過ぎて、せり上がれるおじゃま
    cancel = offsetGarbage d.atk s.incoming
    ready = takeGarbage (\g -> g.age >= c.delay) cancel.incoming
    rises = d.cleared == 0 && ready.n > 0
  risen <-
    if rises then do
      hole <- randomInt 0 (c.cols - 1)
      pure (riseGarbage env d.b ready.n hole)
    else pure (Just d.b)
  let
    -- 待っているおじゃまは、1手ごとに1つ古くなる（age）
    incoming' = map (\g -> g { age = g.age + 1 }) (if rises then ready.rest else cancel.incoming)
    me = s { bits = fromMaybe d.b risen, combo = d.combo, incoming = incoming', lines = s.lines + d.cleared, moves = s.moves + 1
           , bag = A.drop d.used s.bag, hold = d.hold, alive = risen /= Nothing }
  pure { me, send: cancel.left }

-- | CPU の相手の1手。考え方は本番の CPU と同じ（Blk.AI）。plain は、同じ盤面をまとめない形の表（答えの向きと列で引くため）
cpuMove :: Config -> Env -> AIParams -> Side -> Effect { me :: Side, send :: Int }
cpuMove c plain p s0 = do
  let depth = round p.depth
  s <- fill c (max (queueLen + 1) (depth + 2)) s0
  let
    cur = fromMaybe "I" (A.index s.bag 0)
    queue = A.take (max 2 (depth + 1)) s.bag
    rest = A.drop 1 queue
    -- HOLD したときに置くブロック（HOLD が空なら次のブロック）
    held = if s.hold == "" then fromMaybe "" (A.head rest) else s.hold
    alt = if c.useHold && p.useHold then Just (if s.hold == "" then rest else A.cons s.hold rest) else Nothing
    cfg = AI.configFor p
      { pieces: c.pieces, upcoming: A.take (min depth soon + soonMargin + 1) s.bag <> [ s.hold ], pending: totalGarbage s.incoming, net: Nothing }
  res <- AI.decide { bits: s.bits, queue, alt: toNullable alt, hold: s.hold, altHold: cur, cfg, cols: c.cols, rows: c.rows }
  let
    kind = if res.hold then held else cur
    found = do
      plan <- toMaybe res.plan
      A.find (\q -> q.r == plan.r && q.x == plan.x) (placements plain s.bits kind)
  case found of
    Nothing -> pure { me: s { alive = false }, send: 0 }
    Just q -> do
      let combo = if q.cleared > 0 then s.combo + 1 else 0
      settle c plain s
        { b: q.b, cleared: q.cleared, atk: attackFor c.comboRate q.cleared combo, combo
        , used: if res.hold && s.hold == "" then 2 else 1, hold: if res.hold then cur else s.hold }

-- | 1手：①今のブロック（と、HOLD を使う設定なら HOLD した場合）の全置き方について「その手の加点 + 割引×盤面の価値」を出し、いちばん高いものを選ぶ
-- | ②前の盤面の価値を、その値を目標にして学習する（TD 学習：1手先の見積もりで、今の見積もりを直す）
-- | ③eps の確率でランダムに置く（いろいろな盤面を経験するため）④攻撃・おじゃまのせり上がりを反映する。
-- | 置ける場所がないか、せり上がりで積み上がりきったら負け：最後に置いたあとの盤面の目標を deathValue にして学習する。
-- | nets は重みの並びで、seat はその席の重みの番号。learns が false なら打つだけで学習しない。戻り値は自分の次の状態と、相手に送る段数
move :: Config -> Env -> Array Weights -> Int -> Boolean -> Side -> Effect { me :: Side, send :: Int }
move c env nets seat learns s0 = do
  s <- fill c (queueLen + 1) s0
  let
    -- cur：今のブロック、nxt・nxt2：次とその次（ネットの入力と、HOLD が空のときに使う）、pend：待っているおじゃまの段数
    cur = fromMaybe "I" (A.index s.bag 0)
    nxt = fromMaybe "" (A.index s.bag 1)
    nxt2 = fromMaybe "" (A.index s.bag 2)
    pend = totalGarbage s.incoming
    -- 置き方：そのまま置く（HOLD は変わらない）／HOLD して置く（HOLD が空なら次のブロックを置く）
    options =
      [ { kind: cur, next: nxt, hold: s.hold, used: 1 } ]
        <> if c.useHold then [ if s.hold == "" then { kind: nxt, next: nxt2, hold: cur, used: 2 } else { kind: s.hold, next: nxt, hold: cur, used: 1 } ] else []
    -- 置き方1つずつの点数 q。atk：送れる段数、f：置いたあとの盤面の特徴、o：HOLD したかどうか（used：袋から使ったブロックの数）
    candsOf o = map
      ( \p ->
          let
            combo' = if p.cleared > 0 then s.combo + 1 else 0
            atk = attackFor c.comboRate p.cleared combo'
            pendAfter = max 0 (pend - atk)
            f = N.features env p.b pendAfter o.next o.hold
          in
            { p, atk, combo: combo', f, q: N.moveReward p.cleared atk + N.gamma * N.value w f, o }
      )
      (placements env s.bits o.kind)
    cands = A.concatMap candsOf options
  case A.uncons cands of
    Nothing -> do
      -- 置ける場所がない：前の盤面は負けにつながった
      learnPrev s N.deathValue []
      let picks = fromMaybe s.picks (A.modifyAt (A.length s.picks - 1) (_ { dead = true }) s.picks)
      pure { me: s { alive = false, picks = picks }, send: 0 }
    Just { head } -> do
      -- いちばん良い手の点数を目標に、前の盤面の価値を直す（実際に打つ手がランダムでも、目標は最善の手のもの）
      -- 探索つきなら、点数の高い手だけを次のブロックまで読み直して、その中から選ぶ
      let
        top =
          if c.search <= 0 then cands
          else map (deepen s.bag) (A.take c.search (A.sortBy (\a b -> compare b.q a.q) cands))
        best = foldl (\b x -> if x.q > b.q then x else b) (fromMaybe head (A.head top)) top
      -- 経験の再利用では、次の置き方（点数の高い replayWidth 個）を控えておく
      learnPrev s best.q
        (if c.replay <= 0 then [] else map (\x -> { r: N.moveReward x.p.cleared x.atk, f: x.f }) (A.take replayWidth (A.sortBy (\a b -> compare b.q a.q) cands)))
      -- ときどきランダムに置く（いろいろな盤面を経験するため）
      u <- random
      -- わざと違う手を打つときは、絞る前の全部の手から選ぶ
      -- PPO で学ぶ席は、点数の高い ppoWidth 手から、確率に従って選ぶ
      let
        learning = learns && c.ppo > 0
        shortlist = if learning then A.take ppoWidth (A.sortBy (\a b -> compare b.q a.q) cands) else []
        opts = map (\x -> { r: N.moveReward x.p.cleared x.atk, f: x.f }) shortlist
        probs = policy w opts
        picked = sampleIndex u probs
      chosen <-
        if learning then pure (fromMaybe best (A.index shortlist picked))
        else if u < c.eps then fromMaybe best <$> randomOf cands
        else pure best
      r <- settle c env s
        { b: chosen.p.b, cleared: chosen.p.cleared, atk: chosen.atk, combo: chosen.combo, used: chosen.o.used, hold: chosen.o.hold }
      let
        note = case s.prev of
          Just pf | learning -> A.snoc s.picks { x: pf, opts, a: picked, p: fromMaybe 1.0 (A.index probs picked), dead: not r.me.alive }
          _ -> s.picks
        me = r.me { prev = Just chosen.f, picks = note }
      -- せり上がりで積み上がりきった
      unless me.alive (learnPrev me N.deathValue [])
      pure { me, send: r.send }
  where
  w = fromMaybe [] (A.index nets seat)
  -- 手 x の点数を、次のブロック（x.o.next。HOLD にブロックがあれば、それも）を置いた先まで読んで出し直す。
  -- 置ける場所がなければ負け。3つめに来るブロックは、ネットの入力に使う
  deepen bag x =
    let
      o = x.o
      -- x を打ったあとの、袋の残りと待っているおじゃま（せり上がりは、ここでは数えない）
      after = A.drop (o.used + 1) bag
      third = fromMaybe "" (A.head after)
      pend = max 0 (totalGarbage s0.incoming - x.atk)
      seconds =
        [ { kind: o.next, hold: o.hold } ]
          <> if c.useHold && o.hold /= "" && o.hold /= o.next then [ { kind: o.hold, hold: o.next } ] else []
      scoreOf h p =
        let
          combo' = if p.cleared > 0 then x.combo + 1 else 0
          atk = attackFor c.comboRate p.cleared combo'
        in N.moveReward p.cleared atk + N.gamma * N.value w (N.features env p.b (max 0 (pend - atk)) third h)
      scores = A.concatMap (\k -> map (scoreOf k.hold) (placements env x.p.b k.kind)) seconds
      ahead = fromMaybe N.deathValue (A.head (A.reverse (A.sort scores)))
    in x { q = N.moveReward x.p.cleared x.atk + N.gamma * ahead }
  -- 前の盤面の価値を target に近づける。経験の再利用では、次の置き方 next と一緒にためて、ためた中から学ぶ
  learnPrev s target next = when (learns && c.ppo <= 0) (for_ s.prev \pf ->
    if c.replay > 0 then replay c.replay c.lr nets { net: seat, x: pf, next }
    else void (N.learn w pf target c.lr))

-- | 1回の対戦（1人なら積み上げ）の結果。moves・lines は全員の合計
type GameStat = { moves :: Int, lines :: Int, winner :: Int }

-- | 1ゲーム遊んで学習する。winner：勝った人の番号（1〜）、0は引き分け（手数の上限）か1人用
-- | 順番に1手ずつ打つ（全員が w で打って学ぶ）。おじゃまは生き残っている相手の1人にランダムに送る
playGame :: Config -> Weights -> Effect GameStat
playGame c w = playWith c [ w ]

-- | playGame の、席ごとに重みや CPU を分けられる形（相手は c.foes）。nets：重みの並び（0番が P1 のもの）
playWith :: Config -> Array Weights -> Effect GameStat
playWith c0 nets = do
  c1 <- resolve c0
  -- 無作為の席（net が負）には、ゲームごとに候補から1つ引く（候補が無ければ P1 の重み）
  foes <- foldM (\acc f -> A.snoc acc <$> if f.net >= 0 then pure f else fromMaybe { cpu: toNullable Nothing, net: 0, learns: f.learns } <$> randomOf (if f.learns then c1.pool else c1.poolFixed)) [] c1.foes
  let c = c1 { foes = foes }
  let
    env = mkEnvDedup c.cols c.rows
    np = max 1 c.players
    plain = mkEnv c.cols c.rows
    foe i = if i > 0 then A.index c.foes (i - 1) else Nothing
    -- i 番目の人が、学習しない相手（CPU か、固定の重み）か
    idle i = maybe false (\f -> isJust (toMaybe f.cpu) || not f.learns) (foe i)
    -- i 番目の人の1手
    act i me = case foe i of
      Just f | Just p <- toMaybe f.cpu -> cpuMove c plain p me
      Just f -> move c env nets f.net f.learns me
      Nothing -> move c env nets 0 true me
    -- ゲームの終わり。PPO は、席ごとの記録をここで学ぶ分に回す
    stat sides winner = do
      when (c.ppo > 0) (for_ (A.mapWithIndex Tuple sides) \(Tuple i me) ->
        finishPicks c nets (maybe 0 _.net (foe i)) me.picks)
      pure { moves: sum (map _.moves sides), lines: sum (map _.lines sides), winner }
    -- 1人のとき、selfGarbage 手ごとに selfGarbageLines 段のおじゃまを降らせる（腕前の測定用）
    rain sides = case A.index sides 0 of
      Just me | c.selfGarbage > 0 && (me.moves `mod` c.selfGarbage) == 0 && me.moves > 0 ->
        fromMaybe sides (A.updateAt 0 (me { incoming = A.snoc me.incoming { n: c.selfGarbageLines, age: 0 } }) sides)
      _ -> sides
    -- i 番目の人の手。n：これまでの手数（全員の合計）
    turn sides i n
      | n >= c.maxPieces * np = stat sides 0
      | otherwise = case A.index sides i of
          Nothing -> turn sides 0 n
          Just me
            | not me.alive -> turn sides ((i + 1) `mod` np) n
            | otherwise -> do
                r <- act i me
                let
                  -- 自分の手のあとの盤面と、おじゃまを送れる相手（生き残っているほかの人）
                  sides1 = fromMaybe sides (A.updateAt i r.me sides)
                  others = A.filter (\k -> k /= i && maybe false _.alive (A.index sides1 k)) (A.range 0 (np - 1))
                target <- if r.send > 0 then randomOf others else pure Nothing
                let
                  -- 送り先の待ち（incoming）に足す。せり上がるのは、その人の手番のとき
                  sides2 = case target of
                    Just t -> fromMaybe sides1 (A.modifyAt t (\x -> x { incoming = A.snoc x.incoming { n: r.send, age: 0 } }) sides1)
                    Nothing -> sides1
                  alive = A.filter _.alive sides2
                -- 1人用は、詰まるまで続ける
                if np == 1 then
                  if r.me.alive then turn (rain sides2) i (n + 1) else stat sides2 0
                -- 残り1人になったら、その人の勝ち
                -- 学習する席が残っていなければ（CPU や固定の重みどうしだけ）、そこで終わる
                else if A.length alive <= 1 || A.all idle (A.filter (\k -> maybe false _.alive (A.index sides2 k)) (A.range 0 (np - 1))) then
                  stat sides2 (fromMaybe 0 (map (_ + 1) (A.findIndex _.alive sides2)))
                else turn sides2 ((i + 1) `mod` np) (n + 1)
  turn (A.replicate np (newSide env)) 0 0

-- | 出てくるブロックが "any" のときは、4マス・4＋5マス・5マスのどれかと、5マスの割合を、ゲームごとに引く（どれでも通じる重みにするため）
resolve :: Config -> Effect Config
resolve c
  | c.pieces == "any" = do
      -- any：対戦ごとに、ブロックの種類と5マスの割合を変える
      kind <- randomOf [ "tetro", "mix", "pento" ]
      r <- randomInt anyRatio.lo anyRatio.hi
      pure c { pieces = fromMaybe "tetro" kind, pentoRatio = toNumber r / 10.0 }
  -- any5：any より5マスを多めにする
  | c.pieces == "any5" = do
      i <- randomInt 0 9
      r <- randomInt any5Ratio.lo any5Ratio.hi
      let kind = if i < any5Mix.pento then "pento" else if i < any5Mix.pento + any5Mix.mix then "mix" else "tetro"
      pure c { pieces = kind, pentoRatio = toNumber r / 10.0 }
  | otherwise = pure c

-- ===== 腕前の測定 =====

-- | 腕前の測定結果：ゲーム数・平均ライン・平均手数・最大手数（maxPieces）まで積み続けたゲームの割合
type Bench = { games :: Int, avgLines :: Number, avgMoves :: Number, survived :: Number }

-- | 学習なし・ランダムなしで1人で積み上げて、平均の消したライン数と手数を測る（条件の selfGarbage が 0 なら、おじゃまも降らない）
benchmark :: Config -> Weights -> Int -> Effect Bench
benchmark c0 w games = do
  -- 腕前は、学習の方法によらず、1手先の打ち方で測る（比べられるように）
  let c = c0 { eps = 0.0, lr = 0.0, players = 1, search = 0, replay = 0, ppo = 0 }
  rs <- foldM (\acc _ -> A.snoc acc <$> playGame c w) [] (A.range 1 games)
  let
    n = toNumber games
    surv = toNumber (A.length (A.filter (\r -> r.moves >= c.maxPieces) rs)) / n
  pure { games, avgLines: toNumber (sum (map _.lines rs)) / n, avgMoves: toNumber (sum (map _.moves rs)) / n, survived: surv }

-- | おじゃまを降らせながら1人で積んで、生き残った平均の手数を測る（学習なし・ランダムなし）。
-- | benchmark は、強い重みだと上限の手数まで積み続けて差が出ないので、比べるときはこちらを使う。
-- | every 手ごとに lines 段、最大 maxPieces 手。おじゃまを降らせるほかは benchmark と同じで、結果の形も同じ
survival :: Config -> Weights -> Int -> Int -> Int -> Effect Bench
survival c w games every lines = benchmark (c { selfGarbage = every, selfGarbageLines = lines }) w games

-- ===== 学習ワーカー =====
-- ニューラルネットの学習を、画面とは別の処理（ワーカー）で続ける。画面には何も描かない。
-- 少しずつ（1回 sliceMs ほど）自己対戦を進めては、progressEvery ごとに進み具合と重みを画面側へ知らせる。

-- | 画面側からの命令。cmd：start（重みの並び nets と条件 cfg を受け取って始める）、setw（重みを nets に置き換える）、
-- | stop（止めて重みを返す）、bench（渡された重みと cfg で腕前だけ測る）。それぞれ、要る項目だけが入る。
-- | 並列で学習するときは、画面側が各ワーカーの重みを平均して setw で配り直す。
-- | periodic：学習中に腕前を測るか（並列のうち1つだけ）、k：並列の数（ためしの割合を下げる速さをそろえる）
type Cmd = { cmd :: String, nets :: Array Weights, cfg :: Config, periodic :: Boolean, k :: Int }

-- | 学習ワーカーの状態。avg○○・wins1：1ゲームごとの値をならした平均（emaRate）、lastPost・lastBench：前に知らせた・測った時刻、
-- | gen：start のたびに増える番号（止めてすぐ始めたとき、前の続きを捨てるため）
type St =
  { running :: Boolean, nets :: Array Weights, cfg :: Config, games :: Int, moves :: Int
  , avgMoves :: Number, avgLines :: Number, wins1 :: Number
  , lastPost :: Number, lastBench :: Number, gen :: Int, periodic :: Boolean, k :: Int }

-- | ためしにランダムに置く割合は、遊んだゲーム数とともに下げる（値は Blk.Data.AI の epsDecay・epsMin）
epsFor :: Config -> Int -> Number
epsFor c games = max epsMin (c.eps * pow epsDecay (toNumber games))

-- | P1 の勝率が五分のときの値（人数ぶんの1）。勝率の初めの値と、引き分けの数え方に使う
evenRate :: Int -> Number
evenRate players = 1.0 / toNumber (max 1 players)

-- | 学習ワーカーの入口：start・stop・setw・bench を受けて、sliceMs ずつ学習し、progressEvery ごとに知らせる
workerMain :: Effect Unit
workerMain = do
  -- 学習の状態（start で全部入れ直す）
  st <- Ref.new
    { running: false, nets: [], cfg: defaultConfig, games: 0, moves: 0, avgMoves: 0.0, avgLines: 0.0, wins1: evenRate defaultConfig.players
    , lastPost: 0.0, lastBench: 0.0, gen: 0, periodic: true, k: 1 }
  D.onCommand \(m :: Cmd) -> case m.cmd of
    -- 始める：数を 0 に戻し、世代（gen）を進める（前の学習の続きが残っていても、世代が違うので止まる）。まず、始めの重みの腕前を測る
    "start" -> do
      t <- D.perfNow
      Ref.write emptyMemory memory
      Ref.modify_ (\s -> s { running = true, nets = m.nets, cfg = m.cfg, games = 0, moves = 0, avgMoves = 0.0, avgLines = 0.0, wins1 = evenRate m.cfg.players, lastPost = t, lastBench = t, gen = s.gen + 1, periodic = m.periodic, k = max 1 m.k }) st
      s <- Ref.read st
      postBench s.cfg s.nets
      trainLoop st s.gen
    -- 止める：最後の重みと数を返す
    "stop" -> do
      Ref.modify_ (_ { running = false }) st
      s <- Ref.read st
      D.postToPage { type: "stopped", nets: s.nets, games: s.games, moves: s.moves }
    "setw" -> Ref.modify_ (_ { nets = m.nets }) st -- 平均した重みに置き換える
    "bench" -> do
      -- 動いていないときに、渡された重みの腕前だけ測る
      postBench m.cfg m.nets
    _ -> pure unit

-- | 腕前（1人で積み上げて、平均のライン数・手数・最後まで生き残った割合）を測って知らせる
postBench :: Config -> Array Weights -> Effect Unit
postBench cfg nets = do
  let w = fromMaybe [] (A.head nets)
  b <- benchmark cfg w benchGames
  D.postToPage { type: "bench", nets: [ w ], avgLines: b.avgLines, avgMoves: b.avgMoves, survived: b.survived, games: b.games }

-- | 少し遊んで、知らせて、また続ける（止められたら終わり。世代 gen が変わったら古い続きは捨てる）
trainLoop :: Ref.Ref St -> Int -> Effect Unit
trainLoop st gen = do
  s0 <- Ref.read st
  when (s0.running && s0.gen == gen) do
    t0 <- D.perfNow
    go t0
    s <- Ref.read st
    t <- D.perfNow
    -- progressEvery ごとに、重みと数字を画面側へ知らせる
    when (t - s.lastPost >= progressEvery) do
      Ref.modify_ (_ { lastPost = t }) st
      D.postToPage { type: "progress", nets: s.nets, games: s.games, moves: s.moves, avgMoves: s.avgMoves, avgLines: s.avgLines, win1: s.wins1 }
    t2 <- D.perfNow
    -- ときどき腕前を測る（測る間は学習が止まる）
    when (s.periodic && t2 - s.lastBench >= benchEvery) do
      Ref.modify_ (_ { lastBench = t2 }) st
      postBench s.cfg s.nets
    -- いったん戻って、画面側からの頼み（止める・重みの配り直し）を受け取れるようにする
    D.later (trainLoop st gen)
  where
  -- sliceMs が過ぎるまで、1ゲームずつ学習する。eps は、わざと違う手を選ぶ割合（ゲーム数で減らす）
  go t0 = do
    s <- Ref.read st
    r <- playWith (s.cfg { eps = epsFor s.cfg (s.games * s.k) }) s.nets
    -- ema：新しい値を少しずつ混ぜる平均
    let ema old x = old + (x - old) * emaRate
    Ref.modify_
      ( \x -> x
          { games = x.games + 1, moves = x.moves + r.moves
          , avgMoves = if x.games == 0 then toNumber r.moves else ema x.avgMoves (toNumber r.moves)
          , avgLines = if x.games == 0 then toNumber r.lines else ema x.avgLines (toNumber r.lines)
          -- 引き分けは、全員で分け合ったことにする
          , wins1 = ema x.wins1 (if r.winner == 1 then 1.0 else if r.winner == 0 then evenRate x.cfg.players else 0.0)
          }
      )
      st
    t <- D.perfNow
    when (t - t0 < sliceMs) (go t0)
