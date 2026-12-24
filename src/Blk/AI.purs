-- | CPUの思考：置ける場所を全部試して、盤面の「良さ」が最も高い場所を選ぶ。
-- | 速く計算するため、盤面を「1行＝ビットの数」の並びに置き換えて調べる。
-- | 先読みはビームサーチ：各手で評価の高い候補を width 個だけ残して、depth 手先まで進める
-- | 重い先読みでも画面が止まらないように、ワーカー（js/aiworker.js → workerMain）でも動く。問い合わせの形は AIControl の postAsk / onAnswer と対になる
module Blk.AI
  ( AICfg
  , Request
  , Plan
  , Result
  , soon
  , decide
  , workerMain
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (all, foldM, foldl)
import Data.Function.Uncurried (Fn7, mkFn7, runFn2, runFn7)
import Data.Int (toNumber)
import Data.Map as M
import Data.Set as Set
import Data.String as Str
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Nullable (Nullable, toMaybe, toNullable)
import Data.Ord (abs)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Random (random)
import Blk.Engine (attackTable, pentaLines, tetrisLines)
import Blk.Net as N
import Blk.Bits (Env, Place, bumpFrom, colHeight, holesFrom, ix, maxFrom, mkEnv, placements, sumFrom, topFrom, wellFrom)

-- | 考えるときの設定（AI の調整画面の値と、そのときの状況）
-- | pending: 受け取ったまま、まだせり上がっていないおじゃまの段数
-- | risk: 5マスが出るルールでは形がそろいにくいので小さくし、積む高さを抑える（0〜1）
type AICfg =
  { wHeight :: Number
  , wLines :: Number
  , wHoles :: Number
  , wBump :: Number
  , wTetris :: Number
  , wPenta :: Number
  , noise :: Number
  , depth :: Int
  , width :: Int
  , pending :: Int
  , risk :: Number
  , net :: Nullable (Array Number) -- ニューラルネットの重み。あれば、盤面の評価にこちらを使う
  }

-- | queue[0] が今のブロック、queue[1..] が次以降。alt は HOLD した場合の並び
type Request =
  { bits :: Array Int
  , queue :: Array String
  , alt :: Nullable (Array String)
  , hold :: String -- いまHOLDにあるブロック（空なら ""）。そのまま置くときの HOLD
  , altHold :: String -- HOLDしたあとの HOLD（hold と同じく、いちばん前の埋まった枠。枠が1つなら今のブロック）
  , cfg :: AICfg
  , cols :: Int
  , rows :: Int
  }

-- | feat・rew：ニューラルネットのとき、置いたあとの盤面の特徴とその手の加点（遊びながらの学習に使う）
type Plan = { r :: Int, x :: Int, s :: Number, feat :: Nullable (Array Number), rew :: Number }

-- | 考えた結果：手（plan）と、HOLD してから置くか
type Result = { plan :: Nullable Plan, hold :: Boolean }

-- | 5行消しを狙うのは、5マスの棒がこの手数以内に来るときだけ（先読みを深くしても遠い先の棒はあてにしない）
soon :: Int
soon = 6

-- | 4行・5行消しを狙うとき（k ＝ 4行消しと5行消しの加点の大きいほう）の評価の係数
goalWeights ::
  { smallClear :: Number -- 小さな消し（4行未満）の行数あたりの減点（×k）
  , well :: Number -- 井戸の深さ1段あたりの加点（×k）
  , safeMin :: Number -- 安全な高さ（段）の下限
  , safeBase :: Number -- 安全な高さ（盤面の高さに対する割合）
  , safeRisk :: Number -- risk が1のときに、安全な高さに足す割合
  , lenient :: Number -- 高さの減点をゆるめる割合（×k）
  , lenientMax :: Number -- ゆるめる割合の上限
  , tooHigh :: Number -- 安全な高さを超えた段数の2乗にかける減点
  }
goalWeights = { smallClear: 0.2, well: 0.1, safeMin: 2.0, safeBase: 0.3, safeRisk: 0.2, lenient: 0.12, lenientMax: 0.7, tooHigh: 0.5 }

-- | 盤面の良さ（手で決めた式。ニューラルネットを使わないときの評価）。
-- | 高さ・穴・でこぼこを減点し、消した行を加点する。4行消し・5行消しを狙う設定のときは、井戸（1列だけ空けた深い溝）を加点し、
-- | 積み上がりすぎ（盤面の半分より高い）を強く減点する。
-- | small：小さな消し（4行・5行未満）の行数（減点に使う）
evaluate :: Fn7 Env AICfg (Array Int) Int Int Int Int Number
evaluate = mkFn7 \env c b lines tetrises pentas small ->
  let
    cols = env.cols
    rows = env.rows
    top = topFrom rows b 0
    h = map (\bit -> colHeight rows b bit top) env.colBits
    hx x = runFn2 ix h x
    holes = holesFrom rows env.full b top 0 0
    total = sumFrom h 0 0
    bump0 = bumpFrom h 1 0
    base = -c.wHeight * toNumber total + c.wLines * toNumber lines - c.wHoles * toNumber holes
    k4 = c.wTetris
    k5 = c.wPenta
    k = if k4 > k5 then k4 else k5
  in
    if k == 0.0 then base - c.wBump * toNumber bump0
    else
      let
        -- 4行・5行消しねらい：1列だけ深い「井戸」を残すと加点、小さな消しは少し減点、4行・5行消しは大きく加点。
        -- 5行消しを狙うときは井戸を5段まで深くする
        w = wellFrom rows h 0 0 (-1)
        bump =
          if w.wx >= 0 then bump0 - ((if w.wx > 0 then abs (hx w.wx - hx (w.wx - 1)) else 0) + (if w.wx < cols - 1 then abs (hx (w.wx + 1) - hx w.wx) else 0))
          else bump0
        s1 = base + k4 * toNumber tetrises + k5 * toNumber pentas - k * goalWeights.smallClear * toNumber small + k * goalWeights.well * toNumber (min w.well (if k5 > k4 then pentaLines else tetrisLines))
        -- 下半分に積むのは許し（高さの減点をゆるめる）、半分より高くなったら強く減点して詰まりを防ぐ
        -- 受け取ったせり上がり（pending）があるときは、そのぶん安全な高さを下げる
        maxH = toNumber (maxFrom h 0 0)
        safe = max goalWeights.safeMin (toNumber rows * (goalWeights.safeBase + goalWeights.safeRisk * c.risk) - toNumber c.pending)
        s2 = s1 + c.wHeight * toNumber total * min goalWeights.lenientMax (k * goalWeights.lenient) * c.risk
        s3 = if maxH > safe then s2 - (maxH - safe) * (maxH - safe) * goalWeights.tooHigh else s2
      in
        s3 - c.wBump * toNumber bump

-- | ビームサーチの1つの候補（先読みの途中の盤面）。
-- |  root：最初の1手が何番目の置き方か（最後に、どの最初の1手を選ぶかに使う）、b：その盤面、
-- |  lines／tet／pen／small：ここまでに消した行数・4行消し・5行消し・小さな消し、rew：ここまでの加点の合計、s：この候補の点数
type Node = { root :: Int, b :: Array Int, lines :: Int, tet :: Int, pen :: Int, small :: Int, rew :: Number, s :: Number }

-- | 最初の置き方ごとに一番良い結果（ぶれはまだ足していない）
type Best = { roots :: Array Place, scores :: M.Map Int Number }

-- | いまのブロック（queue の先頭）の置き方ごとに点数を出す。
-- | やり方（ビームサーチ）：①最初の1手の全候補を評価 ②点数の高い width 個だけ残す ③それぞれに次のブロックを置く全候補を作って評価
-- | ④これを depth 手先まで繰り返す ⑤最後に、各「最初の1手」から出発した候補の最高点を、その1手の点数とする。
-- | 点数は、ニューラルネットなら「ここまでの加点 + 盤面の価値」、そうでなければ手で決めた式（evaluate）。
-- | hold：HOLD にあるブロック（ネットの入力に使う）
bestMove :: Env -> AICfg -> Array Int -> Array String -> String -> Maybe Best
bestMove env c bits queue hold =
  let
    first = placements env bits (fromMaybe "" (A.head queue))
    net = toMaybe c.net
    -- ニューラルネットのときは「ここまでの加点 + 盤面の価値」、そうでなければ手で決めた評価
    score b lines tet pen small rew nextK = case net of
      Just w -> rew + N.value w (N.features env b c.pending nextK hold)
      Nothing -> runFn7 evaluate env c b lines tet pen small
    reward cleared = N.moveReward cleared (fromMaybe 0 (A.index attackTable (min cleared pentaLines)))
    nextOf d = fromMaybe "" (A.index queue (d + 1))
    depth = min c.depth (A.length queue - 1)
    width = max 1 c.width
    start = A.mapWithIndex
      ( \i p ->
          let
            tet = if p.cleared == tetrisLines then 1 else 0
            pen = if p.cleared >= pentaLines then 1 else 0
            small = if tet > 0 || pen > 0 then 0 else p.cleared
          in
            { root: i, b: p.b, lines: p.cleared, tet, pen, small, rew: reward p.cleared, s: score p.b p.cleared tet pen small (reward p.cleared) (nextOf 0) }
      )
      first
    -- 1段先に進める：今の候補から点数の高い width 個を残し、それぞれに queue の d 番目のブロックを置く全候補を作る
    grow beam d =
      let
        kept = A.take width (A.sortBy (\a b -> compare b.s a.s) beam)
        t = fromMaybe "" (A.index queue d)
        next = A.concatMap
          ( \n -> map
              ( \q ->
                  let
                    lines = n.lines + q.cleared
                    tet = n.tet + (if q.cleared == tetrisLines then 1 else 0)
                    -- 5行消しの加点と小さな消しの減点は近い先（soon 手まで）だけ数える。
                    -- 先読みが深いと何十手ぶんも積み重なり、消すのを避けて詰まるため
                    pen = n.pen + (if q.cleared >= pentaLines && d <= soon then 1 else 0)
                    small = n.small + (if d <= soon && q.cleared < tetrisLines then q.cleared else 0)
                    rew = n.rew + reward q.cleared
                  in
                    { root: n.root, b: q.b, lines, tet, pen, small, rew, s: score q.b lines tet pen small rew (nextOf d) }
              )
              (uniqBoards (placements env n.b t))
          )
          kept
      in
        -- 置ける場所がなければ（詰み）、そこまでの候補で決める
        if A.null next then beam else next -- 先で詰むなら、そこまでの結果で決める
    final = if depth >= 1 then foldl grow start (A.range 1 depth) else start
    scores = foldl (\m n -> M.insertWith max n.root n.s m) M.empty (if depth >= 1 then final else start)
  in
    if A.null first then Nothing else Just { roots: first, scores }

-- | 同じ盤面になる置き方（I・S・Z・O を回した形など）は1つにする。先読みの途中では置き方そのものは要らず、
-- | 同じ盤面を何度も評価するのは無駄で、ビームの幅も同じ盤面で埋まってしまうため
uniqBoards :: Array Place -> Array Place
uniqBoards ps = (foldl step { seen: Set.empty, out: [] } ps).out
  where
  step acc p =
    let k = Str.joinWith "," (map show p.b)
    in if Set.member k acc.seen then acc else { seen: Set.insert k acc.seen, out: A.snoc acc.out p }

-- | 点数にぶれ（noise。弱い CPU ほど大きい）を足して、いちばん高い置き方を1つ選ぶ。
-- | ネットのとき、選んだ置き方の盤面の特徴（feat）と加点（rew）も返す（遊びながらの学習で使う）。
-- | nextK・hold：そのあとの次のブロックと HOLD のブロック（ネットの入力）
choose :: Env -> AICfg -> String -> String -> Best -> Effect (Maybe Plan)
choose env c nextK hold r = do
  picked <- foldM
    (\best (Tuple i s) -> do
        u <- random
        let s' = s + (u - 0.5) * c.noise
        pure case best of
          Just bst | bst.s >= s' -> best
          _ -> map (\p -> planOf p s') (A.index r.roots i)
    )
    Nothing
    (M.toUnfoldable r.scores :: Array (Tuple Int Number))
  pure picked
  where
  planOf p s =
    let
      atk = fromMaybe 0 (A.index attackTable (min p.cleared pentaLines))
    in
      { r: p.r, x: p.x, s
      , feat: toNullable (toMaybe c.net <#> \_ -> N.features env p.b (max 0 (c.pending - atk)) nextK hold)
      , rew: N.moveReward p.cleared atk
      }

-- | 1手ぶんの判断。まずそのまま置く場合を調べ、HOLD できるなら HOLD した場合（alt）も調べて、
-- | 置き場所（plan）と、HOLD したほうが良いか（HOLD したときの最善の点数のほうが高ければ hold = true）を返す。ワーカーでも画面側でも同じ関数を使う
decide :: Request -> Effect Result
decide req = do
  let env = mkEnv req.cols req.rows
  plan <- maybe (pure Nothing) (choose env req.cfg nextOf req.hold) (bestMove env req.cfg req.bits req.queue req.hold)
  other <- case toMaybe req.alt of
    Just alt -> maybe (pure Nothing) (choose env req.cfg (fromMaybe "" (A.index alt 1)) req.altHold) (bestMove env req.cfg req.bits alt req.altHold)
    Nothing -> pure Nothing
  pure case other of
    Just o | all (\p -> o.s > p.s) plan -> { plan: toNullable plan, hold: true }
    _ -> { plan: toNullable plan, hold: false }
  where
  nextOf = fromMaybe "" (A.index req.queue 1)

-- ===== ワーカーの入口 =====

foreign import onAsk :: (Int -> Request -> Effect Unit) -> Effect Unit
foreign import answer :: Int -> Result -> Effect Unit

-- | ワーカーの入口：問い合わせ（盤面）を受けて AI に考えさせ、答えを返す
workerMain :: Effect Unit
workerMain = onAsk \id req -> decide req >>= answer id
