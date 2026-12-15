-- | CPUの思考：置ける場所を全部試して、盤面の「良さ」が最も高い場所を選ぶ。
-- | 速く計算するため、盤面を「1行＝ビットの数」の並びに置き換えて調べる。
-- | 先読みはビームサーチ：各手で評価の高い候補を width 個だけ残して、depth 手先まで進める
module Blk.AI
  ( AICfg
  , Request
  , Plan
  , Result
  , soon
  , toBits
  , decide
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as A
import Data.Array.ST as STA
import Data.Foldable (all, foldM, foldl, maximum, minimum)
import Data.Function.Uncurried (Fn2, Fn4, Fn5, Fn7, mkFn2, mkFn4, mkFn5, mkFn7, runFn2, runFn4, runFn5, runFn7)
import Data.Int (toNumber)
import Data.Int.Bits (complement, shl, shr, (.&.), (.|.))
import Data.Map as M
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (Nullable, toMaybe, toNullable)
import Data.Ord (abs)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Random (random)
import Foreign.Object as O
import Blk.Shapes (Pt, cellsOf, rotateCells, types)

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
  }

-- | queue[0] が今のブロック、queue[1..] が次以降。alt は HOLD した場合の並び
type Request =
  { bits :: Array Int
  , queue :: Array String
  , alt :: Nullable (Array String)
  , cfg :: AICfg
  , cols :: Int
  , rows :: Int
  }

type Plan = { r :: Int, x :: Int, s :: Number }

type Result = { plan :: Nullable Plan, hold :: Boolean }

-- | 5行消しを狙うのは、5マスの棒がこの手数以内に来るときだけ（先読みを深くしても遠い先の棒はあてにしない）
soon :: Int
soon = 6

-- ===== ビット盤面 =====
type Form = { r :: Int, minX :: Int, maxX :: Int, dys :: Array Int, masks :: Array Int }

type Env = { cols :: Int, rows :: Int, full :: Int, colBits :: Array Int, forms :: O.Object (Array Form) }

-- | 盤面の大きさに合わせて、形の表を作る
mkEnv :: Int -> Int -> Env
mkEnv cols rows = { cols, rows, full: (1 `shl` cols) - 1, colBits: map (1 `shl` _) (A.range 0 (cols - 1)), forms: O.fromFoldable (map (\t -> Tuple t (formsOf t)) types) }
  where
  formsOf t = A.mapWithIndex (\r cs -> mkForm r cs) (rotations t)
  -- 回した形を順に（O は回しても同じなので1つだけ）
  rotations t =
    let
      c0 = cellsOf t
      c1 = rotateCells t c0
      c2 = rotateCells t c1
      c3 = rotateCells t c2
    in
      if t == "O" then [ c0 ] else [ c0, c1, c2, c3 ]
  mkForm :: Int -> Array Pt -> Form
  mkForm r cells =
    let
      xs = map _.x cells
      ys = map _.y cells
      y0 = fromMaybe 0 (minimum ys)
      y1 = fromMaybe 0 (maximum ys)
      dys = A.range y0 y1
      masks = map (\dy -> foldl (\m c -> if c.y == dy then m .|. (1 `shl` c.x) else m) 0 cells) dys
    in
      { r, minX: -(fromMaybe 0 (minimum xs)), maxX: cols - 1 - fromMaybe 0 (maximum xs), dys, masks }

-- | 盤面（文字の2次元配列。空きは ""）をビットの並びにする
toBits :: Array (Array String) -> Array Int
toBits = map (\row -> A.foldr (\c m -> (m `shl` 1) .|. (if c == "" then 0 else 1)) 0 row)

shifted :: Fn2 Int Int Int
shifted = mkFn2 \m x -> if x >= 0 then m `shl` x else m `shr` (-x)

-- 範囲内と分かっているところで使う（配列をそのまま読む）
foreign import ix :: Fn2 (Array Int) Int Int

-- ===== 速さのため =====
-- よく呼ぶ処理は、ループを関数の外に出し（呼ぶたびに関数を作らないように）、
-- 引数をまとめて渡す形（FnN）にしている。考えている中身は JavaScript 版と同じ

-- 形の i 段目以降が、盤面と重なるか、底を抜けるか
hitsFrom :: Int -> Array Int -> Form -> Int -> Int -> Int -> Boolean
hitsFrom rows b form x y i
  | i >= A.length form.dys = false
  | otherwise =
      let
        py = y + runFn2 ix form.dys i
      in
        if py >= rows then true
        else if py >= 0 && (runFn2 ix b py .&. runFn2 shifted (runFn2 ix form.masks i) x) /= 0 then true
        else hitsFrom rows b form x y (i + 1)

hits :: Fn5 Env (Array Int) Form Int Int Boolean
hits = mkFn5 \env b form x y -> hitsFrom env.rows b form x y 0

-- まっすぐ落とせるところまで落とす
fallFrom :: Env -> Array Int -> Form -> Int -> Int -> Int
fallFrom env b form x y = if hitsFrom env.rows b form x (y + 1) 0 then y else fallFrom env b form x (y + 1)

-- | いちばん上の埋まっている行（空なら rows）
topFrom :: Int -> Array Int -> Int -> Int
topFrom rows b y = if y >= rows || runFn2 ix b y /= 0 then y else topFrom rows b (y + 1)

topRow :: Env -> Array Int -> Int
topRow env b = topFrom env.rows b 0

-- | 置いて、そろった行を消した盤面を返す（はみ出すなら Nothing）
dropAt :: Fn5 Env (Array Int) Form Int Int (Maybe { b :: Array Int, cleared :: Int })
dropAt = mkFn5 \env b form x top ->
  if top <= 5 && runFn5 hits env b form x 0 then Nothing
  else
    let
      -- 積まれた山より上は当たらないので、そこから調べる（5マスのブロックは高さ5まで）
      y = fallFrom env b form x (max 0 (top - 5))
    in
      if y + runFn2 ix form.dys 0 < 0 then Nothing
      else
        let
          nb = runFn4 placeBits b form x y
          cleared = countFull env.full nb 0 0
        in
          Just
            { b: if cleared > 0 then A.replicate cleared 0 <> A.filter (_ /= env.full) nb else nb
            , cleared
            }

-- 盤面に形を書き込んだ新しい盤面
placeBits :: Fn4 (Array Int) Form Int Int (Array Int)
placeBits = mkFn4 \b form x y -> ST.run (STA.withArray (put form x y) b)
  where
  put :: forall r. Form -> Int -> Int -> STA.STArray r Int -> ST r Unit
  put form x y arr = ST.for 0 (A.length form.dys) \i -> do
    let row = y + runFn2 ix form.dys i
    void (STA.modify row (_ .|. runFn2 shifted (runFn2 ix form.masks i) x) arr)

countFull :: Int -> Array Int -> Int -> Int -> Int
countFull full b i k = if i >= A.length b then k else countFull full b (i + 1) (if runFn2 ix b i == full then k + 1 else k)

bitCountFrom :: Int -> Int -> Int
bitCountFrom m n = if m == 0 then n else bitCountFrom (m .&. (m - 1)) (n + 1)

-- 列の高さ：上から見て、その列に初めてブロックがある段
colHeight :: Int -> Array Int -> Int -> Int -> Int
colHeight rows b bit y = if y >= rows then 0 else if (runFn2 ix b y .&. bit) /= 0 then rows - y else colHeight rows b bit (y + 1)

-- 穴：上にブロックがある空きマス
holesFrom :: Int -> Int -> Array Int -> Int -> Int -> Int -> Int
holesFrom rows full b y covered n =
  if y >= rows then n
  else
    let
      row = runFn2 ix b y
    in
      holesFrom rows full b (y + 1) (covered .|. row) (n + bitCountFrom ((complement row) .&. covered .&. full) 0)

sumFrom :: Array Int -> Int -> Int -> Int
sumFrom h x t = if x >= A.length h then t else sumFrom h (x + 1) (t + runFn2 ix h x)

bumpFrom :: Array Int -> Int -> Int -> Int
bumpFrom h x t = if x >= A.length h then t else bumpFrom h (x + 1) (t + abs (runFn2 ix h x - runFn2 ix h (x - 1)))

maxFrom :: Array Int -> Int -> Int -> Int
maxFrom h x m = if x >= A.length h then m else maxFrom h (x + 1) (if runFn2 ix h x > m then runFn2 ix h x else m)

-- 1列だけ深い「井戸」：両隣より何段低いか。一番深い列とその深さ
wellFrom :: Int -> Array Int -> Int -> Int -> Int -> { well :: Int, wx :: Int }
wellFrom rows h x well wx =
  let
    cols = A.length h
  in
    if x >= cols then { well, wx }
    else
      let
        l = if x > 0 then runFn2 ix h (x - 1) else rows
        r = if x < cols - 1 then runFn2 ix h (x + 1) else rows
        d = (if l < r then l else r) - runFn2 ix h x
      in
        if d > well then wellFrom rows h (x + 1) d x else wellFrom rows h (x + 1) well wx

-- | 盤面の良さ。small：小さな消し（4行・5行未満）の行数（減点に使う）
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
        s1 = base + k4 * toNumber tetrises + k5 * toNumber pentas - k * 0.2 * toNumber small + k * 0.1 * toNumber (min w.well (if k5 > k4 then 5 else 4))
        -- 下半分に積むのは許し（高さの減点をゆるめる）、半分より高くなったら強く減点して詰まりを防ぐ
        -- 受け取ったせり上がり（pending）があるときは、そのぶん安全な高さを下げる
        maxH = toNumber (maxFrom h 0 0)
        safe = max 2.0 (toNumber rows * (0.3 + 0.2 * c.risk) - toNumber c.pending)
        s2 = s1 + c.wHeight * toNumber total * min 0.7 (k * 0.12) * c.risk
        s3 = if maxH > safe then s2 - (maxH - safe) * (maxH - safe) * 0.5 else s2
      in
        s3 - c.wBump * toNumber bump

type Place = { r :: Int, x :: Int, b :: Array Int, cleared :: Int }

placements :: Env -> Array Int -> String -> Array Place
placements env b t =
  let
    top = topRow env b
    forms = fromMaybe [] (O.lookup t env.forms)
  in
    -- 速さのため、置ける場所を1つの配列に順に足していく
    ST.run do
      out <- STA.new
      ST.foreach forms \form ->
        ST.for form.minX (form.maxX + 1) \x ->
          case runFn5 dropAt env b form x top of
            Just res -> void (STA.push { r: form.r, x, b: res.b, cleared: res.cleared } out)
            Nothing -> pure unit
      STA.unsafeFreeze out

type Node = { root :: Int, b :: Array Int, lines :: Int, tet :: Int, pen :: Int, small :: Int, s :: Number }

-- | 最初の置き方ごとに一番良い結果（ぶれはまだ足していない）
bestMove :: Env -> AICfg -> Array Int -> Array String -> Maybe { roots :: Array Place, scores :: M.Map Int Number }
bestMove env c bits queue =
  let
    first = placements env bits (fromMaybe "" (A.head queue))
    depth = min c.depth (A.length queue - 1)
    width = max 1 c.width
    start = A.mapWithIndex
      ( \i p ->
          let
            tet = if p.cleared == 4 then 1 else 0
            pen = if p.cleared >= 5 then 1 else 0
            small = if tet > 0 || pen > 0 then 0 else p.cleared
          in
            { root: i, b: p.b, lines: p.cleared, tet, pen, small, s: runFn7 evaluate env c p.b p.cleared tet pen small }
      )
      first
    grow beam d =
      let
        kept = A.take width (A.sortBy (\a b -> compare b.s a.s) beam)
        t = fromMaybe "" (A.index queue d)
        next = A.concatMap
          ( \n -> map
              ( \q ->
                  let
                    lines = n.lines + q.cleared
                    tet = n.tet + (if q.cleared == 4 then 1 else 0)
                    -- 5行消しの加点と小さな消しの減点は近い先（soon 手まで）だけ数える。
                    -- 先読みが深いと何十手ぶんも積み重なり、消すのを避けて詰まるため
                    pen = n.pen + (if q.cleared >= 5 && d <= soon then 1 else 0)
                    small = n.small + (if d <= soon && q.cleared < 4 then q.cleared else 0)
                  in
                    { root: n.root, b: q.b, lines, tet, pen, small, s: runFn7 evaluate env c q.b lines tet pen small }
              )
              (placements env n.b t)
          )
          kept
      in
        if A.null next then beam else next -- 先で詰むなら、そこまでの結果で決める
    final = if depth >= 1 then foldl grow start (A.range 1 depth) else start
    scores = foldl (\m n -> M.insertWith max n.root n.s m) M.empty (if depth >= 1 then final else start)
  in
    if A.null first then Nothing else Just { roots: first, scores }

-- | ぶれ（noise）を足して1つ選ぶ
choose :: AICfg -> { roots :: Array Place, scores :: M.Map Int Number } -> Effect (Maybe Plan)
choose c r = do
  picked <- foldM
    (\best (Tuple i s) -> do
        u <- random
        let s' = s + (u - 0.5) * c.noise
        pure case best of
          Just bst | bst.s >= s' -> best
          _ -> map (\p -> { r: p.r, x: p.x, s: s' }) (A.index r.roots i)
    )
    Nothing
    (M.toUnfoldable r.scores :: Array (Tuple Int Number))
  pure picked

-- | 1手ぶんの判断：置き場所と、HOLDしたほうが良いか。ワーカーでも画面側でも同じ関数を使う
decide :: Request -> Effect Result
decide req = do
  let env = mkEnv req.cols req.rows
  plan <- maybe' (bestMove env req.cfg req.bits req.queue) (choose req.cfg)
  other <- case toMaybe req.alt of
    Just alt -> maybe' (bestMove env req.cfg req.bits alt) (choose req.cfg)
    Nothing -> pure Nothing
  pure case other of
    Just o | all (\p -> o.s > p.s) plan -> { plan: toNullable plan, hold: true }
    _ -> { plan: toNullable plan, hold: false }
  where
  maybe' m f = case m of
    Just v -> f v
    Nothing -> pure Nothing
