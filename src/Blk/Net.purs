-- | ニューラルネットによる盤面の評価。盤面（置いたあと）と、次のブロック・HOLD のブロックから nIn 個の数（特徴）を作り、
-- | 全結合2層（nIn→nH1→nH2→1、ReLU）で「この盤面のこれからの見込み」を1つの数で返す。
-- | 特徴は盤面の大きさに左右されない（割合）ので、1つの重みでどの大きさの盤面にも使える。
-- | 学習は TD 学習（置いたあとの盤面の価値を、次の手の見込みに近づける）。Blk.Train と、遊びながらの学習が使う。
-- | 重みは1本の配列（並びは下の o〜 の位置）。学習では配列をその場で書き換える
-- | 重みはファイル（JSON・safetensors・base64）にして書き出し・読み込みできる（形式は下の「重みのファイル」）
module Blk.Net
  ( Weights
  , nIn
  , upgrade
  , curShape
  , module Blk.Data.AI -- 学習の加点（gamma・deathValue・attackWeight・lineRewards）と、ネットの形・ファイルの形式（nH1・nH2・legacyShapes・fileFormat など）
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
  , toFile
  , toSafetensors
  , fromBytes
  , toBase64
  , fromBase64Text
  ) where

import Prelude

import Control.Alternative (guard)
import Data.Array as A
import Data.Function.Uncurried (Fn2, Fn3, Fn5, runFn2, runFn3, runFn5)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (isFinite, sin, sqrt)
import Data.Ord (abs)
import Effect (Effect)
import Effect.Random (random)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn3, EffectFn7, runEffectFn3, runEffectFn7)
import Effect.Unsafe (unsafePerformEffect)
import Data.Int as Int
import Data.Nullable (Nullable, toMaybe)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Foreign.Object as O
import Unsafe.Coerce (unsafeCoerce)
import Blk.Bits (Env)
import Blk.Data.AI
  ( Shape, attackWeight, deathValue, errorClip, featureScale, fileFormat, fileVersion, gamma, legacyShapes, lineRewards, maxWeight, nH1, nH2, newWeightScale, outputScale, stepLimit )
import Blk.Engine (pentaLines, types)
import Blk.Dom as D
import Blk.Dom (Bytes)

-- ===== ネット =====

-- | 重み全部を1本にした配列
type Weights = Array Number

-- | 配列の i 番目を読む（getN）・書き換える（setN）、0 で埋めた n 個の配列を作る（newN）。速さのため、範囲は確かめない
foreign import getN :: Fn2 (Array Number) Int Number
foreign import setN :: EffectFn3 (Array Number) Int Number Unit
foreign import newN :: Int -> Array Number

-- ===== 形（隠れ層の大きさと昔の形は Blk.Data.AI） =====

-- | 盤面の特徴（features の前半）の数。そのあとに、次のブロック（種類ごとに1つ）と HOLD のブロック（同じ）が続く
nBoard :: Int
nBoard = 17

-- | 入力の数（盤面の特徴＋次のブロック＋HOLD のブロック）
nIn :: Int
nIn = nBoard + 2 * A.length types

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

-- | ライン n 行消したときの報酬（学習用）
lineReward :: Int -> Number
lineReward n = fromMaybe 0.0 (A.index lineRewards (min n pentaLines))

-- | 1手の加点：消した行数と、攻撃の段数
moveReward :: Int -> Int -> Number
moveReward cleared atk = lineReward cleared + attackWeight * toNumber atk

-- ===== 盤面の特徴 =====

-- | ネットへの入力（nIn 個）を作る：盤面の特徴 nBoard 個（0〜1ほどに割った値）＋次のブロックの種類（1つだけ 1）＋HOLD のブロックの種類（同じ）。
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
    A.concat [ [ at 0 / (fc * fr) -- 平均の高さ
    , maxHn -- いちばん高い列
    , (at 1 - at 2) / fr -- 高さのばらつき
    , at 3 / fc -- 穴
    , at 4 / fr -- 穴のある行
    , at 5 / (fr * featureScale.rowTurns) -- 横の埋まり／空きの切り替わり
    , at 6 / (fc * featureScale.colTurns) -- 縦の切り替わり
    , at 7 / (fc * featureScale.bumps) -- でこぼこ
    , max 0.0 (at 8) / fr -- いちばん深い井戸
    , if at 9 == 0.0 || at 9 == fc - 1.0 then 1.0 else 0.0 -- 井戸が端にあるか
    , max 0.0 (maxHn - featureScale.tall) / (1.0 - featureScale.tall) -- 高すぎるところ
    , at 10 / (fc * fr) -- 埋まっているマス
    , toNumber pending / fr -- 待っているおじゃま
    , at 11 / fr -- あと1〜2マスで消える行
    , at 12 / fc -- 溝（深さ1以上）の数
    , at 13 / fc -- 深さ2以上の溝
    , at 14 / fc -- 深さ3以上の溝
    ], pieceHot next, pieceHot hold ]

-- | ブロックの種類を1つだけ 1 にした並び（空の文字や知らない名前は全部 0）
pieceHot :: String -> Array Number
pieceHot k = fromMaybe noPiece (O.lookup k pieceHots)

-- 種類ごとの並びは決まっているので、先に全部作っておく（学習では、置き方の候補ごとに2回ずつ要る）
pieceHots :: O.Object (Array Number)
pieceHots = O.fromFoldable (map (\k -> Tuple k (map (\t -> if t == k then 1.0 else 0.0) types)) types)

-- どの種類でもないとき（全部 0）
noPiece :: Array Number
noPiece = map (const 0.0) types

-- 盤面から特徴のもとになる15個の数を数える（高さの合計・いちばん高い列・いちばん低い列・穴・穴のある行・横の切り替わり・縦の切り替わり・でこぼこ・いちばん深い井戸の深さと列（なければ -1）・埋まったマス・あと1〜2マスで消える行の数・深さ1以上・2以上・3以上の溝の数。計算は Net.js の statsImpl）
foreign import statsImpl :: Fn5 (Array Int) Int Int Int (Array Int) (Array Number)

-- ===== 計算 =====

-- | 盤面の価値（これからの見込み）
value :: Weights -> Array Number -> Number
value w x = runFn3 valueImpl w x dims

-- | 重み・入力・層の大きさから、ネットの出力（盤面の価値）を計算する
foreign import valueImpl :: Fn3 (Array Number) (Array Number) Dims Number

-- 学習1回ぶんの計算（引数：重み・入力・目標・学習の細かさ・層の大きさ・誤差の上限・刻みの上限）。下の learn から使う
foreign import learnImpl :: EffectFn7 (Array Number) (Array Number) Number Number Dims Number Number Number

-- 層の大きさと重みの並びの位置（valueImpl・learnImpl に渡す）
type Dims = { nIn :: Int, nH1 :: Int, nH2 :: Int, oB1 :: Int, oW2 :: Int, oB2 :: Int, oW3 :: Int, oB3 :: Int }

-- 今の形の Dims
dims :: Dims
dims = { nIn, nH1, nH2, oB1, oW2, oB2, oW3, oB3 }

-- | 学習を1回：盤面の特徴 x の価値を target に近づける。誤差（target − 今の価値）を返す
-- | （誤差を ±errorClip で切って出力側から戻し、重みをその場で書き換える。刻みは stepLimit までに抑える。計算は Net.js の learnImpl）
learn :: Weights -> Array Number -> Number -> Number -> Effect Number
learn w x target lr = runEffectFn7 learnImpl w x target lr dims errorClip stepLimit

-- ===== 重みの用意 =====

-- | 小さな乱数の重み（He の初期値）
fresh :: Effect Weights
fresh = do
  let
    w = newN nW
    -- o から n 個を乱数にする。fanIn（そのユニットの入力の数）が多いほど小さい値にする（He の初期値）
    fill scale o n fanIn = A.foldl (\acc i -> acc *> one scale o fanIn i) (pure unit) (A.range 0 (n - 1))
    one scale o fanIn i = do
      u <- random
      v <- random
      -- 一様乱数2つから、ほぼ正規分布の数を作る
      let g = (u + v - 1.0) * sqrt 6.0 * sqrt (2.0 / toNumber fanIn) * scale
      runEffectFn3 setN w (o + i) g
  -- 偏りは 0 のまま、重みだけを乱数にする
  fill 1.0 0 (nH1 * nIn) nIn
  fill 1.0 oW2 (nH2 * nH1) nH1
  fill outputScale oW3 nH2 nH2
  pure w

-- | 今使っている重み（遊びながらの学習・AI の判断・学習用のワーカーとの受け渡し）
shared :: Ref.Ref Weights
shared = unsafePerformEffect (Ref.new (newN nW))

-- | いま使っている重み
current :: Effect Weights
current = Ref.read shared

-- | 今の形
curShape :: Shape
curShape = { i: nIn, a: nH1, b: nH2 }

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
        -- 昔の並びの中の位置：o2＝2層目の重みの始まり、o2b＝2層目の足す値、o3＝3層目の重み
        o2 = s.a * s.i + s.a
        o2b = o2 + s.b * s.a
        o3 = o2b + s.b
        -- 新しいユニットの入ってくる重み：小さな決まった値（0だと学習が進まないため）
        seed j n = map (\i -> newWeightScale * sin (toNumber (j * 1000 + i) * 12.9898)) (A.range 0 (n - 1))
        -- l1〜l3：各層の重み、b1〜b3：各層の足す値。昔のユニットは写して、足した入力のぶんを 0 で埋める
        l1 = A.concatMap (\j -> if j < s.a then A.slice (j * s.i) ((j + 1) * s.i) w <> A.replicate (nIn - s.i) 0.0 else seed j nIn) (A.range 0 (nH1 - 1))
        b1 = A.slice (s.a * s.i) o2 w <> A.replicate (nH1 - s.a) 0.0
        l2 = A.concatMap (\k -> if k < s.b then A.slice (o2 + k * s.a) (o2 + (k + 1) * s.a) w <> A.replicate (nH1 - s.a) 0.0 else seed (500 + k) nH1) (A.range 0 (nH2 - 1))
        b2 = A.slice o2b o3 w <> A.replicate (nH2 - s.b) 0.0
        l3 = A.slice o3 (o3 + s.b) w <> A.replicate (nH2 - s.b) 0.0
        b3 = A.slice (o3 + s.b) (o3 + s.b + 1) w
      Just (l1 <> b1 <> l2 <> b2 <> l3 <> b3)

-- | 重みを入れ替える（今の形か昔の形なら入れ替えて true。合わなければ何もしない）。数でないものや、maxWeight 以上に大きいものは 0 にする
replace :: Array Number -> Effect Boolean
replace w0 = case upgrade w0 of
  Nothing -> pure false
  Just w -> do
    Ref.write (A.mapWithIndex (\_ x -> if x == x && abs x < maxWeight then x else 0.0) w) shared
    pure true

-- | 重みを写し取る（元と別の配列にする）
copyOf :: Weights -> Weights
copyOf = A.mapWithIndex (\_ x -> x)

-- | 遊びながら学習した回数（保存するかの目安）
updates :: Ref.Ref Int
updates = unsafePerformEffect (Ref.new 0)

-- | 遊びながら学習するか（画面なしの学習中は、設定がオンでも false にしてある）
learnOn :: Ref.Ref Boolean
learnOn = unsafePerformEffect (Ref.new false)

-- ===== 重みのファイル =====

-- 重みをファイル（JSON）にする・ファイルから読む
-- 形式（blk-net、version 1）は層ごとの行列で、他の道具でも読める：
--   { "format": "blk-net", "version": 1, "name": "名前", "shape": [67,48,24,1], "activation": "relu",
--     "layers": [ { "W": [[…67個]×48行], "b": [48個] }, { "W": [[…48個]×24行], "b": [24個] }, { "W": [[…24個]×1行], "b": [1個] } ] }
-- W は「出力ごとの行 × 入力の列」（出力 = ReLU(W·入力 + b)。最後の層だけ ReLU なし）。
-- 数の並びだけの JSON（tools/train.mjs の出力）も読める。

-- | safetensors のファイル：見出しの JSON と重みからバイト列を作る・見出しと中身の始まる位置に分ける・
-- | 数の型の1個のバイト数（知らない型は 0）・型に合わせて数を読む
foreign import encodeSafetensors :: String -> Array Number -> Bytes
foreign import safetensorsParts :: Bytes -> Nullable { header :: String, base :: Int }
foreign import dtypeSize :: String -> Int
foreign import readTensor :: Bytes -> Int -> String -> Int -> Int -> Array Number
-- | バイト列の長さ、文字（UTF-8）として読む、base64 の文字との行き来（読めなければ null）
foreign import bytesLength :: Bytes -> Int
foreign import bytesToText :: Bytes -> String
foreign import toBase64 :: Bytes -> String
foreign import fromBase64 :: String -> Nullable Bytes

-- | 出力 n 行 × 入力 k 列の行列を、重みの並びの o 番目から取り出す
rows :: Int -> Int -> Int -> Weights -> Array (Array Number)
rows n k o w = map (\j -> A.slice (o + j * k) (o + (j + 1) * k) w) (A.range 0 (n - 1))

-- | 重みをファイルの文字（JSON）にする
toFile :: String -> Weights -> String
toFile name w =
  D.stringify
    -- ほかの道具でも読めるように、形（shape）と活性化の種類も書く
    { format: fileFormat
    , version: fileVersion
    , name
    , shape: [ nIn, nH1, nH2, 1 ]
    , activation: "relu"
    , layers:
        -- 層ごとに、W：重みの行列（1行がユニット1つぶん）、b：偏り
        [ { "W": rows nH1 nIn 0 w, b: A.slice oB1 (oB1 + nH1) w }
        , { "W": rows nH2 nH1 oW2 w, b: A.slice oB2 (oB2 + nH2) w }
        , { "W": rows 1 nH2 oW3 w, b: A.slice oB3 (oB3 + 1) w }
        ]
    }

-- | ファイルの文字から重みを読む。（名前, 重み）。形が合わないか、数でないものがあれば Nothing
fromFile :: String -> Maybe { name :: String, w :: Weights }
fromFile text = do
  v <- toMaybe (D.parseJson text)
  case D.asArray v of
    -- 数の並びだけ
    Just xs -> do
      w <- traverse D.asNumber xs
      upgrade w <#> \w' -> { name: "", w: w' }
    Nothing -> do
      -- 層ごとの行列の形式：形式の名前が合い、層がちょうど3つあるものだけ読む
      fmt <- D.field v "format" >>= D.asString
      if fmt /= fileFormat then Nothing
      else do
        layers <- D.field v "layers" >>= D.asArray
        case layers of
          [ l1, l2, l3 ] -> do
            -- 今の形（入力は今の個数）を先に、だめなら昔の形（legacyShapes）で読む
            w <- A.findMap (\k -> layersOf k l1 l2 l3) ([ curShape ] <> legacyShapes) >>= upgrade
            let name = case D.field v "name" >>= D.asString of
                  Just s' -> s'
                  Nothing -> ""
            Just { name, w }
          _ -> Nothing
  where
  -- 3つの層を、形 s（i：入力の数、a・b：第1・第2層のユニットの数）で読んでつなげる。1つでも合わなければ Nothing
  layersOf s l1 l2 l3 = do
    a <- layer s.a s.i l1
    b <- layer s.b s.a l2
    c <- layer 1 s.b l3
    Just (a <> b <> c)
  -- 1層分：W（n行×k列）と b（n個）を、行ごとにつなげた並びにする（W のあとに b）
  layer n k l = do
    wr <- D.field l "W" >>= D.asArray >>= traverse (\r -> D.asArray r >>= traverse D.asNumber)
    b <- D.field l "b" >>= D.asArray >>= traverse D.asNumber
    if A.length wr == n && A.all (\r -> A.length r == k) wr && A.length b == n then Just (A.concat wr <> b) else Nothing

-- ===== safetensors =====

-- | 今の形のテンソルの名前と形
tensors :: Array { name :: String, shape :: Array Int }
tensors = tensorsOf curShape

-- テンソルの名前と形（PyTorch の nn.Linear と同じ：weight は [出力, 入力]）。データはこの順に float32 で並べる
tensorsOf :: Shape -> Array { name :: String, shape :: Array Int }
tensorsOf s =
  [ { name: "fc1.weight", shape: [ s.a, s.i ] }, { name: "fc1.bias", shape: [ s.a ] }
  , { name: "fc2.weight", shape: [ s.b, s.a ] }, { name: "fc2.bias", shape: [ s.b ] }
  , { name: "fc3.weight", shape: [ 1, s.b ] }, { name: "fc3.bias", shape: [ 1 ] }
  ]

-- | 形（各次元の大きさ）から要素の数を出す
count :: Array Int -> Int
count = A.foldl (*) 1

-- | 重みを safetensors のファイルの中身にする（float32）
toSafetensors :: String -> Weights -> Bytes
toSafetensors name w = encodeSafetensors header w
  where
  header = D.stringify (O.fromFoldable (A.cons (Tuple "__metadata__" (unsafeCoerce { format: fileFormat, name })) entries))
  entries = (A.foldl step { off: 0, acc: [] } tensors).acc
  step st t =
    let end = st.off + 4 * count t.shape
    in { off: end, acc: A.snoc st.acc (Tuple t.name (unsafeCoerce { dtype: "F32", shape: t.shape, data_offsets: [ st.off, end ] })) }

-- | ファイルの中身から重みを読む。safetensors（float32／float64／float16／bfloat16）か、JSON の文字か、safetensors を base64 にした文字
fromBytes :: Bytes -> Maybe { name :: String, w :: Weights }
fromBytes bytes = case fromSafetensorsBytes bytes of
  Just r -> Just r
  -- safetensors でなければ、JSON の文字、それも違えば base64 の文字（中身は safetensors）として読む
  Nothing -> case fromFile (bytesToText bytes) of
    Just r -> Just r
    Nothing -> fromBase64Text (bytesToText bytes)

-- | safetensors のバイト列から重みを読む（float32／float64／float16／bfloat16）。形が合わないか、数でないものがあれば Nothing
fromSafetensorsBytes :: Bytes -> Maybe { name :: String, w :: Weights }
fromSafetensorsBytes bytes = do
  -- ヘッダ（JSON）と、データの始まる位置 p.base
  p <- toMaybe (safetensorsParts bytes)
  h <- toMaybe (D.parseJson p.header)
  -- 今の形を先に、だめなら昔の形（legacyShapes）で読む
  w <- A.findMap (\k -> A.concat <$> traverse (tensor p.base h) (tensorsOf k)) ([ curShape ] <> legacyShapes) >>= upgrade
  -- 数でないもの（NaN・無限）があれば壊れている（保存すると、読み直したときに枠ごと消える）
  guard (A.all isFinite w)
  let name = case D.field h "__metadata__" >>= \m -> D.field m "name" >>= D.asString of
        Just n -> n
        Nothing -> ""
  Just { name, w }
  where
  -- テンソル t を1つ読む。ヘッダにある型・形・データの範囲を確かめてから
  tensor base h t = do
    d <- D.field h t.name
    dtype <- D.field d "dtype" >>= D.asString
    shape <- D.field d "shape" >>= D.asArray >>= traverse (\x -> D.asNumber x <#> Int.round)
    offs <- D.field d "data_offsets" >>= D.asArray >>= traverse (\x -> D.asNumber x <#> Int.round)
    case offs of
      -- データの範囲がファイルの中に収まっていることも確かめる（途中で切れたファイルを読むと、範囲の外で例外になる）
      [ a, b ]
        | shape == t.shape, dtypeSize dtype > 0
        , a >= 0, a <= b, b <= bytesLength bytes - base, b - a == dtypeSize dtype * count t.shape ->
            Just (readTensor bytes base dtype a b)
      _ -> Nothing

-- | base64 の文字（中身は safetensors）から重みを読む
fromBase64Text :: String -> Maybe { name :: String, w :: Weights }
fromBase64Text text = do
  bytes <- toMaybe (fromBase64 text)
  case toMaybe (safetensorsParts bytes) of
    Just _ -> fromSafetensorsBytes bytes
    Nothing -> Nothing
