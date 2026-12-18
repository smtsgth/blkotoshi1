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
import Data.Function.Uncurried (Fn2, Fn5, Fn6, runFn2, runFn5, runFn6)
import Data.Int (toNumber)
import Data.Maybe (fromMaybe)
import Data.Number (sqrt)
import Data.Ord (abs)
import Effect (Effect)
import Effect.Random (random)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn3, EffectFn5, runEffectFn3, runEffectFn5)
import Effect.Unsafe (unsafePerformEffect)
import Blk.Bits (Env)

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
    fr = toNumber env.rows
    fc = toNumber env.cols
    st = runFn5 statsImpl b env.rows env.cols env.full env.colBits
    at i = runFn2 getN st i
    maxHn = at 1 / fr
  in
    [ at 0 / (fc * fr) -- 平均の高さ
    , maxHn -- いちばん高い列
    , (at 1 - at 2) / fr -- 高さのばらつき
    , at 3 / fc -- 穴
    , at 4 / fr -- 穴のある行
    , at 5 / (fr * 4.0) -- 横の埋まり／空きの切り替わり
    , at 6 / (fc * 4.0) -- 縦の切り替わり
    , at 7 / (fc * 3.0) -- でこぼこ
    , max 0.0 (at 8) / fr -- いちばん深い井戸
    , if at 9 == 0.0 || at 9 == fc - 1.0 then 1.0 else 0.0 -- 井戸が端にあるか
    , max 0.0 (maxHn - 0.5) * 2.0 -- 半分より高いところ
    , at 10 / (fc * fr) -- 埋まっているマス
    , toNumber pending / fr -- 待っているおじゃま
    ]

-- 盤面から特徴のもとになる数を数える（高さの合計・いちばん高い列・いちばん低い列・穴・穴のある行・横と縦の切り替わり・でこぼこ・井戸の深さと場所・埋まったマス。計算は Net.js の statsImpl）
foreign import statsImpl :: Fn5 (Array Int) Int Int Int (Array Int) (Array Number)

-- ===== 計算 =====

-- 1つの出力：重み w の o から n 個と入力 x の積の和 + 偏り b
foreign import dotImpl :: Fn5 (Array Number) (Array Number) Int Int Number Number

dot :: Fn5 (Array Number) (Array Number) Int Int Number Number
dot = dotImpl

-- 1つの層：nOut 個の出力を ReLU で作る（oW：重みの位置、oB：偏りの位置、nInp：入力の数）
foreign import denseImpl :: Fn6 (Array Number) (Array Number) Int Int Int Int (Array Number)

-- | 盤面の価値（これからの見込み）
value :: Weights -> Array Number -> Number
value w x =
  let
    h1 = runFn6 denseImpl w x 0 oB1 nH1 nIn
    h2 = runFn6 denseImpl w h1 oW2 oB2 nH2 nH1
  in
    runFn5 dot w h2 oW3 nH2 (runFn2 getN w oB3)

foreign import learnImpl :: EffectFn5 (Array Number) (Array Number) Number Number (Array Int) Number

-- 層の大きさと重みの並びの位置（learnImpl に渡す）
dims :: Array Int
dims = [ nIn, nH1, nH2, oB1, oW2, oB2, oW3, oB3 ]

-- | 学習を1回：盤面の特徴 x の価値を target に近づける。誤差（target − 今の価値）を返す
-- | （誤差を ±1.5 で切って出力側から戻し、重みをその場で書き換える。計算は Net.js の learnImpl）
learn :: Weights -> Array Number -> Number -> Number -> Effect Number
learn w x target lr = runEffectFn5 learnImpl w x target lr dims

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
