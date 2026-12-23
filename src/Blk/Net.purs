-- | ニューラルネットによる盤面の評価。盤面（置いたあと）から13個の数（特徴）を作り、
-- | 全結合2層（13→24→12→1、ReLU）で「この盤面のこれからの見込み」を1つの数で返す。
-- | 特徴は盤面の大きさに左右されない（割合）ので、1つの重みでどの大きさの盤面にも使える。
-- | 学習は TD 学習（置いたあとの盤面の価値を、次の手の見込みに近づける）。Blk.Train と、遊びながらの学習が使う。
-- | 重みは1本の配列（並びは下の o〜 の位置）。学習では配列をその場で書き換える
module Blk.Net
  ( Weights
  , nIn
  , nH1
  , nH2
  , nW
  , upgrade
  , legacyShapes
  , curShape
  , Shape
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
import Data.Function.Uncurried (Fn2, Fn3, Fn5, runFn2, runFn3, runFn5)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (sin, sqrt)
import Data.Ord (abs)
import Effect (Effect)
import Effect.Random (random)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn3, EffectFn5, runEffectFn3, runEffectFn5)
import Effect.Unsafe (unsafePerformEffect)
import Blk.Bits (Env)
import Blk.Shapes (types)

-- | 重み全部を1本にした配列
type Weights = Array Number

foreign import getN :: Fn2 (Array Number) Int Number
foreign import setN :: EffectFn3 (Array Number) Int Number Unit
foreign import newN :: Int -> Array Number

-- ===== 形と、調整できる値 =====

-- 盤面の特徴17個＋次のブロック（種類ごとに1つ）＋HOLD のブロック（同じ）
nBoard :: Int
nBoard = 17

-- | 入力の数（盤面の特徴＋次のブロック＋HOLD のブロック）
nIn :: Int
nIn = nBoard + 2 * A.length types

-- | 1つ目の隠れ層の数
nH1 :: Int
nH1 = 48

-- | 2つ目の隠れ層の数
nH2 :: Int
nH2 = 24

-- 重みの並び：第1層の重み → 第1層の偏り → 第2層の重み → 第2層の偏り → 出力の重み → 出力の偏り
oB1 :: Int
oB1 = nH1 * nIn

-- | 重み配列の中の、2層目の重みの始まり
oW2 :: Int
oW2 = oB1 + nH1

-- | 2層目の偏りの始まり
oB2 :: Int
oB2 = oW2 + nH2 * nH1

-- | 出力の重みの始まり
oW3 :: Int
oW3 = oB2 + nH2

-- | 出力の偏りの位置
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

-- | ライン n 行消したときの報酬（学習用）
lineReward :: Int -> Number
lineReward n = fromMaybe 0.0 (A.index lineRewards (min n 5))

-- | 1手の加点：消した行数と、攻撃の段数
moveReward :: Int -> Int -> Number
moveReward cleared atk = lineReward cleared + attackWeight * toNumber atk

-- ===== 盤面の特徴 =====

-- | ネットへの入力（67個）を作る：盤面の特徴17個（0〜1ほどに割った値）＋次のブロックの種類（1つだけ 1）＋HOLD のブロックの種類（同じ）。
-- | 置いたあとの盤面（bits）から特徴を作る。pending：受け取ったまま、まだせり上がっていないおじゃまの段数
features :: Env -> Array Int -> Int -> String -> String -> Array Number
features env b pending next hold =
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
    , at 11 / fr -- あと1〜2マスで消える行
    , at 12 / fc -- 溝（深さ1以上）の数
    , at 13 / fc -- 深さ2以上の溝
    , at 14 / fc -- 深さ3以上の溝
    ] <> pieceHot next <> pieceHot hold

-- | ブロックの種類を1つだけ 1 にした並び（空の文字や知らない名前は全部 0）
pieceHot :: String -> Array Number
pieceHot k = map (\t -> if t == k then 1.0 else 0.0) types

-- 盤面から特徴のもとになる15個の数を数える（高さの合計・いちばん高い列・いちばん低い列・穴・穴のある行・横の切り替わり・縦の切り替わり・でこぼこ・いちばん深い井戸の深さと列（なければ -1）・埋まったマス・あと1〜2マスで消える行の数・深さ1以上・2以上・3以上の溝の数。計算は Net.js の statsImpl）
foreign import statsImpl :: Fn5 (Array Int) Int Int Int (Array Int) (Array Number)

-- ===== 計算 =====

-- | 盤面の価値（これからの見込み）
value :: Weights -> Array Number -> Number
value w x = runFn3 valueImpl w x dims

foreign import valueImpl :: Fn3 (Array Number) (Array Number) (Array Int) Number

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

-- | いま使っている重み
current :: Effect Weights
current = Ref.read shared

-- | ネットの形（入力 i・隠れ a・b）
type Shape = { i :: Int, a :: Int, b :: Int }

-- | 今の形
curShape :: Shape
curShape = { i: nIn, a: nH1, b: nH2 }

-- | 昔の形（入力の数・第1層・第2層）。新しい順
legacyShapes :: Array Shape
legacyShapes = [ { i: 67, a: 24, b: 12 }, { i: nBoard, a: 24, b: 12 }, { i: 13, a: 24, b: 12 } ]

-- | 形から重みの数を出す
weightsFor :: Shape -> Int
weightsFor s = s.a * s.i + s.a + s.b * s.a + s.b + s.b + 1

-- | 昔の形の重みを、今の形にする（足した入力は0。足した隠れのユニットは、出力側を0にして、いまの出力が変わらないようにする）。今の形ならそのまま。合わなければ Nothing
upgrade :: Array Number -> Maybe (Array Number)
upgrade w
  | A.length w == nW = Just w
  | otherwise = do
      s <- A.find (\k -> A.length w == weightsFor k) legacyShapes
      let
        o2 = s.a * s.i + s.a
        o2b = o2 + s.b * s.a
        o3 = o2b + s.b
        -- 新しいユニットの入ってくる重み：小さな決まった値（0だと学習が進まないため）
        seed j n = map (\i -> 0.05 * sin (toNumber (j * 1000 + i) * 12.9898)) (A.range 0 (n - 1))
        l1 = A.concatMap (\j -> if j < s.a then A.slice (j * s.i) ((j + 1) * s.i) w <> A.replicate (nIn - s.i) 0.0 else seed j nIn) (A.range 0 (nH1 - 1))
        b1 = A.slice (s.a * s.i) o2 w <> A.replicate (nH1 - s.a) 0.0
        l2 = A.concatMap (\k -> if k < s.b then A.slice (o2 + k * s.a) (o2 + (k + 1) * s.a) w <> A.replicate (nH1 - s.a) 0.0 else seed (500 + k) nH1) (A.range 0 (nH2 - 1))
        b2 = A.slice o2b o3 w <> A.replicate (nH2 - s.b) 0.0
        l3 = A.slice o3 (o3 + s.b) w <> A.replicate (nH2 - s.b) 0.0
        b3 = A.slice (o3 + s.b) (o3 + s.b + 1) w
      Just (l1 <> b1 <> l2 <> b2 <> l3 <> b3)

-- | 重みを入れ替える（今の形か、13個だったころの形なら入れ替えて true。合わなければ何もしない）
replace :: Array Number -> Effect Boolean
replace w0 = case upgrade w0 of
  Nothing -> pure false
  Just w -> do
    Ref.write (A.mapWithIndex (\_ x -> if x == x && abs x < 1.0e6 then x else 0.0) w) shared
    pure true

-- | 重みを写し取る（元と別の配列にする）
copyOf :: Weights -> Weights
copyOf = A.mapWithIndex (\_ x -> x)

-- | 遊びながら学習した回数（保存するかの目安）
updates :: Ref.Ref Int
updates = unsafePerformEffect (Ref.new 0)

-- | 遊びながら学習するか
learnOn :: Ref.Ref Boolean
learnOn = unsafePerformEffect (Ref.new false)
