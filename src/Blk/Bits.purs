-- | ビット盤面の部品：盤面を「1行＝ビットの並び」にして、置く・消す・高さや穴を数える。
-- | AI の思考（Blk.AI）とニューラルネット（Blk.Net）、学習用の自己対戦（Blk.Train）が使う。
-- | 速さのため、よく呼ぶ処理はループを関数の外に出し、引数をまとめて渡す形（FnN）にしている
module Blk.Bits
  ( Form
  , Env
  , Place
  , mkEnv
  , mkEnvDedup
  , toBits
  , ix
  , dropAt
  , placements
  , topFrom
  , topRow
  , colHeight
  , bitCountFrom
  , holesFrom
  , sumFrom
  , bumpFrom
  , maxFrom
  , wellFrom
  , garbageRow
  , riseGarbage
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Data.Array as A
import Data.Array.ST as STA
import Data.Foldable (foldl, maximum, minimum)
import Data.Function.Uncurried (Fn2, Fn4, Fn5, mkFn2, mkFn4, mkFn5, runFn2, runFn4, runFn5)
import Data.Int.Bits (complement, shl, shr, (.&.), (.|.))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Ord (abs)
import Data.Tuple (Tuple(..))
import Foreign.Object as O
import Blk.Shapes (Pt, cellsOf, rotateCells, types)

-- ===== ビット盤面 =====
type Form = { r :: Int, minX :: Int, maxX :: Int, dys :: Array Int, masks :: Array Int }

type Env = { cols :: Int, rows :: Int, full :: Int, colBits :: Array Int, forms :: O.Object (Array Form) }

-- | 盤面の大きさに合わせて、形の表を作る
mkEnv :: Int -> Int -> Env
mkEnv = mkEnvWith false

-- | 置き場所の重複（回しても同じ形）をなくした表。学習用（置き場所が減って速い。AI の動きは変えないよう、AI は使わない）
mkEnvDedup :: Int -> Int -> Env
mkEnvDedup = mkEnvWith true

mkEnvWith :: Boolean -> Int -> Int -> Env
mkEnvWith dedup cols rows = { cols, rows, full: (1 `shl` cols) - 1, colBits: map (1 `shl` _) (A.range 0 (cols - 1)), forms: O.fromFoldable (map (\t -> Tuple t (formsOf t)) types) }
  where
  -- dedup のとき、回した形が前と同じ（回転しても重なる形。I・S・Z など）なら、置き場所が重複するので1つにする
  formsOf t = (if dedup then A.nubByEq (\a b -> norm a == norm b) else identity) (A.mapWithIndex (\r cs -> mkForm r cs) (rotations t))
  norm f = map (\m -> m `shr` (-f.minX)) f.masks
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


-- | おじゃまの1段：1か所だけ空き（hole は空きの列）
garbageRow :: Env -> Int -> Int
garbageRow env hole = env.full .&. complement (1 `shl` hole)

-- | おじゃまを n 段せり上げる（上の n 段が消える）。はみ出す（上の段に何かある）なら Nothing
riseGarbage :: Env -> Array Int -> Int -> Int -> Maybe (Array Int)
riseGarbage env b n hole
  | n <= 0 = Just b
  | A.any (_ /= 0) (A.take n b) = Nothing
  | otherwise = Just (A.drop n b <> A.replicate n (garbageRow env hole))
