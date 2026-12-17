-- | ニューラルネットによる盤面の評価。盤面（置いたあと）から13個の数（特徴）を作り、
-- | 全結合2層（13→24→12→1、ReLU）で「この盤面のこれからの見込み」を1つの数で返す。
-- | 特徴は盤面の大きさに左右されない（割合）ので、1つの重みでどの大きさの盤面にも使える。
-- | 学習は TD 学習（置いたあとの盤面の価値を、次の手の見込みに近づける）。Blk.Train と、遊びながらの学習が使う。
-- | 重みは1本の配列（並びは下の o〜 の位置）。学習では配列をその場で書き換える
module Blk.Net
  ( Weights
  , nIn
  , nW
  , gamma
  , deathValue
  , attackWeight
  , lineReward
  , moveReward
  , features
  , value
  , learn
  , fresh
  , current
  , replace
  , copyOf
  , updates
  , learnOn
  ) where

import Prelude

import Data.Array as A
import Data.Function.Uncurried (Fn2, runFn2)
import Data.Int (toNumber)
import Data.Int.Bits (shl, shr, (.&.), (.|.), xor)
import Data.Maybe (fromMaybe)
import Data.Number (sqrt)
import Data.Ord (abs)
import Effect (Effect)
import Effect.Random (random)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn3, runEffectFn3)
import Effect.Unsafe (unsafePerformEffect)
import Blk.Bits (Env, bitCountFrom, bumpFrom, colHeight, ix, sumFrom, topFrom, wellFrom)

type Weights = Array Number

foreign import getN :: Fn2 (Array Number) Int Number
foreign import setN :: EffectFn3 (Array Number) Int Number Unit
foreign import newN :: Int -> Array Number

-- ===== 形と、調整できる値 =====

nIn :: Int
nIn = 13

nH1 :: Int
nH1 = 24

nH2 :: Int
nH2 = 12

-- 重みの並び：第1層の重み → 第1層の偏り → 第2層の重み → 第2層の偏り → 出力の重み → 出力の偏り
oB1 :: Int
oB1 = nH1 * nIn

oW2 :: Int
oW2 = oB1 + nH1

oB2 :: Int
oB2 = oW2 + nH2 * nH1

oW3 :: Int
oW3 = oB2 + nH2

oB3 :: Int
oB3 = oW3 + nH2

-- | 重みの数
nW :: Int
nW = oB3 + 1

-- | 先の見込みの割引（1手先は gamma 倍）
gamma :: Number
gamma = 0.98

-- | ゲームオーバーになる盤面の価値
deathValue :: Number
deathValue = -2.0

-- | 攻撃（おじゃまを送る・打ち消す）1段あたりの加点
attackWeight :: Number
attackWeight = 0.15

-- | 消した行数ごとの加点（4行消し＝1）
lineRewards :: Array Number
lineRewards = [ 0.0, 0.1, 0.3, 0.55, 1.0, 1.6 ]

lineReward :: Int -> Number
lineReward n = fromMaybe 0.0 (A.index lineRewards (min n 5))

-- | 1手の加点：消した行数と、攻撃の段数
moveReward :: Int -> Int -> Number
moveReward cleared atk = lineReward cleared + attackWeight * toNumber atk

-- ===== 盤面の特徴 =====

-- | 置いたあとの盤面（bits）から特徴を作る。pending：受け取ったまま、まだせり上がっていないおじゃまの段数
features :: Env -> Array Int -> Int -> Array Number
features env b pending =
  let
    rows = env.rows
    cols = env.cols
    top = topFrom rows b 0
    h = map (\bit -> colHeight rows b bit top) env.colBits
    total = sumFrom h 0 0
    maxH = maxOf h
    minH = A.foldl min rows h
    fr = toNumber rows
    fc = toNumber cols
    scan = scanRows env b top
    w = wellFrom rows h 0 0 (-1)
    maxHn = toNumber maxH / fr
  in
    [ toNumber total / (fc * fr) -- 平均の高さ
    , maxHn -- いちばん高い列
    , toNumber (maxH - minH) / fr -- 高さのばらつき
    , toNumber scan.holes / fc -- 穴
    , toNumber scan.holeRows / fr -- 穴のある行
    , toNumber scan.rowTrans / (fr * 4.0) -- 横の埋まり／空きの切り替わり
    , toNumber scan.colTrans / (fc * 4.0) -- 縦の切り替わり
    , toNumber (bumpFrom h 1 0) / (fc * 3.0) -- でこぼこ
    , toNumber (max 0 w.well) / fr -- いちばん深い井戸
    , if w.wx == 0 || w.wx == cols - 1 then 1.0 else 0.0 -- 井戸が端にあるか
    , max 0.0 (maxHn - 0.5) * 2.0 -- 半分より高いところ
    , toNumber scan.cells / (fc * fr) -- 埋まっているマス
    , toNumber pending / fr -- 待っているおじゃま
    ]
  where
  maxOf = A.foldl max 0

-- 上から順に行を見て、穴・穴のある行・横と縦の切り替わり・埋まったマスを数える
scanRows :: Env -> Array Int -> Int -> { holes :: Int, holeRows :: Int, rowTrans :: Int, colTrans :: Int, cells :: Int }
scanRows env b top = go top 0 0 0 0 0 0
  where
  rows = env.rows
  cols = env.cols
  full = env.full
  wall = (1 `shl` (cols + 1)) - 1
  go y covered holes holeRows rowTrans colTrans cells
    | y >= rows =
        -- 床：空きの列は「切り替わり」
        { holes, holeRows, rowTrans, colTrans: colTrans + (if top < rows then bitCountFrom (full `xor` runFn2 ix b (rows - 1)) 0 else 0), cells }
    | otherwise =
        let
          row = runFn2 ix b y
          hc = bitCountFrom ((full `xor` row) .&. covered) 0
          -- 左右の壁は埋まっているものとして、横の切り替わりを数える
          ext = (row `shl` 1) .|. 1 .|. (1 `shl` (cols + 1))
          rt = bitCountFrom ((ext `xor` (ext `shr` 1)) .&. wall) 0
          -- 上の行との縦の切り替わり（いちばん上は、何もない空から）
          ct = bitCountFrom (row `xor` (if y == top then 0 else runFn2 ix b (y - 1))) 0
        in
          go (y + 1) (covered .|. row) (holes + hc) (holeRows + (if hc > 0 then 1 else 0)) (rowTrans + rt) (colTrans + ct) (cells + bitCountFrom row 0)

-- ===== 計算 =====

relu :: Number -> Number
relu x = if x > 0.0 then x else 0.0

-- 1つの出力：重み w の o から n 個と入力 x の積の和 + 偏り
dot :: Array Number -> Array Number -> Int -> Int -> Int -> Number -> Number
dot w x o i n acc = if i >= n then acc else dot w x o (i + 1) n (acc + runFn2 getN w (o + i) * runFn2 getN x i)

layer :: Array Number -> Array Number -> Int -> Int -> Int -> Int -> Array Number
layer w x oW oB nOut nInp = A.mapWithIndex (\k _ -> relu (dot w x (oW + k * nInp) 0 nInp (runFn2 getN w (oB + k)))) (A.replicate nOut 0.0)

-- | 盤面の価値（これからの見込み）
value :: Weights -> Array Number -> Number
value w x =
  let
    h1 = layer w x 0 oB1 nH1 nIn
    h2 = layer w h1 oW2 oB2 nH2 nH1
  in
    dot w h2 oW3 0 nH2 (runFn2 getN w oB3)

-- | 学習を1回：盤面の特徴 x の価値を target に近づける。誤差（target − 今の価値）を返す
learn :: Weights -> Array Number -> Number -> Number -> Effect Number
learn w x target lr = do
  let
    h1 = layer w x 0 oB1 nH1 nIn
    h2 = layer w h1 oW2 oB2 nH2 nH1
    v = dot w h2 oW3 0 nH2 (runFn2 getN w oB3)
    -- 誤差は ±1.5 で切る（急に大きく動かさない）
    err = max (-1.5) (min 1.5 (target - v))
    -- 各素子の誤差（ReLU が0なら伝わらない）。更新の前の重みで、出力側から順に求める
    d2 = A.mapWithIndex (\k h -> if h > 0.0 then err * runFn2 getN w (oW3 + k) else 0.0) h2
    d1 = A.mapWithIndex (\j h -> if h > 0.0 then back j 0 0.0 else 0.0) h1
    back j k acc = if k >= nH2 then acc else back j (k + 1) (acc + runFn2 getN d2 k * runFn2 getN w (oW2 + k * nH1 + j))
  upd oB3 (lr * err)
  each nH2 \k -> do
    upd (oW3 + k) (lr * err * runFn2 getN h2 k)
    let g = lr * runFn2 getN d2 k
    when (g /= 0.0) do
      upd (oB2 + k) g
      each nH1 \j -> upd (oW2 + k * nH1 + j) (g * runFn2 getN h1 j)
  each nH1 \j -> do
    let g = lr * runFn2 getN d1 j
    when (g /= 0.0) do
      upd (oB1 + j) g
      each nIn \i -> upd (j * nIn + i) (g * runFn2 getN x i)
  pure (target - v)
  where
  upd i d = runEffectFn3 setN w i (runFn2 getN w i + d)
  each n f = A.foldl (\acc i -> acc *> f i) (pure unit) (A.range 0 (n - 1))

-- ===== 重みの用意 =====

-- | 小さな乱数の重み（He の初期値）
fresh :: Effect Weights
fresh = do
  let
    w = newN nW
    fill o n fanIn = A.foldl (\acc i -> acc *> one o fanIn i) (pure unit) (A.range 0 (n - 1))
    one o fanIn i = do
      u <- random
      v <- random
      -- 一様乱数2つから、ほぼ正規分布の数を作る
      let g = (u + v - 1.0) * sqrt 6.0 * sqrt (2.0 / toNumber fanIn)
      runEffectFn3 setN w (o + i) g
  fill 0 (nH1 * nIn) nIn
  fill oW2 (nH2 * nH1) nH1
  fill oW3 nH2 nH2
  pure w

-- | 今使っている重み（遊びながらの学習・AI の判断・学習用のワーカーとの受け渡し）
shared :: Ref.Ref Weights
shared = unsafePerformEffect (Ref.new (newN nW))

current :: Effect Weights
current = Ref.read shared

-- | 重みを入れ替える（数が合わなければ何もしない。入れ替えたら true）
replace :: Array Number -> Effect Boolean
replace w
  | A.length w /= nW = pure false
  | otherwise = Ref.write (A.mapWithIndex (\_ x -> if x == x && abs x < 1.0e6 then x else 0.0) w) shared *> pure true

copyOf :: Weights -> Weights
copyOf = A.mapWithIndex (\_ x -> x)

-- | 遊びながら学習した回数（保存するかの目安）
updates :: Ref.Ref Int
updates = unsafePerformEffect (Ref.new 0)

-- | 遊びながら学習するか
learnOn :: Ref.Ref Boolean
learnOn = unsafePerformEffect (Ref.new false)
