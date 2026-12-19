-- | 重みをファイル（JSON）にする・ファイルから読む。
-- | 形式（blk-net、version 1）は層ごとの行列で、他の道具でも読める：
-- |   { "format": "blk-net", "version": 1, "name": "名前", "shape": [13,24,12,1], "activation": "relu",
-- |     "layers": [ { "W": [[…13個]×24行], "b": [24個] }, { "W": [[…24個]×12行], "b": [12個] }, { "W": [[…12個]×1行], "b": [1個] } ] }
-- | W は「出力ごとの行 × 入力の列」（出力 = ReLU(W·入力 + b)。最後の層だけ ReLU なし）。
-- | 数の並びだけの JSON（tools/train.mjs の出力）も読める。
module Blk.NetFile (Bytes, toFile, fromFile, toSafetensors, fromBytes, toBase64, fromBase64Text) where

import Prelude

import Data.Array as A
import Data.Int as Int
import Control.Alt ((<|>))
import Data.Maybe (Maybe(..))
import Data.Nullable (Nullable, toMaybe)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Foreign.Object as O
import Unsafe.Coerce (unsafeCoerce)
import Blk.Dom as D
import Blk.Net (Weights, legacyIns, nH1, nH2, nIn, upgrade)

foreign import stringify :: forall a. a -> String
foreign import parseJson :: String -> Nullable D.Json

-- | ファイルの中身（バイト列）
foreign import data Bytes :: Type
foreign import encodeSafetensors :: String -> Array Number -> Bytes
foreign import safetensorsParts :: Bytes -> Nullable { header :: String, base :: Int }
foreign import dtypeSize :: String -> Int
foreign import readTensor :: Bytes -> Int -> String -> Int -> Int -> Array Number
foreign import bytesToText :: Bytes -> String
foreign import toBase64 :: Bytes -> String
foreign import fromBase64 :: String -> Nullable Bytes

-- | 出力 n 行 × 入力 k 列の行列を、重みの並びの o 番目から取り出す
rows :: Int -> Int -> Int -> Weights -> Array (Array Number)
rows n k o w = map (\j -> A.slice (o + j * k) (o + (j + 1) * k) w) (A.range 0 (n - 1))

-- | 重みをファイルの文字（JSON）にする
toFile :: String -> Weights -> String
toFile name w =
  stringify
    { format: "blk-net"
    , version: 1
    , name
    , shape: [ nIn, nH1, nH2, 1 ]
    , activation: "relu"
    , layers:
        [ { "W": rows nH1 nIn 0 w, b: A.slice oB1 (oB1 + nH1) w }
        , { "W": rows nH2 nH1 oW2 w, b: A.slice oB2 (oB2 + nH2) w }
        , { "W": rows 1 nH2 oW3 w, b: A.slice oB3 (oB3 + 1) w }
        ]
    }
  where
  oB1 = nH1 * nIn
  oW2 = oB1 + nH1
  oB2 = oW2 + nH2 * nH1
  oW3 = oB2 + nH2
  oB3 = oW3 + nH2

-- | ファイルの文字から重みを読む。（名前, 重み）。形が合わなければ Nothing
fromFile :: String -> Maybe { name :: String, w :: Weights }
fromFile text = do
  v <- toMaybe (parseJson text)
  case D.asArray v of
    -- 数の並びだけ
    Just xs -> do
      w <- traverse D.asNumber xs
      upgrade w <#> \w' -> { name: "", w: w' }
    Nothing -> do
      fmt <- D.field v "format" >>= D.asString
      if fmt /= "blk-net" then Nothing
      else do
        layers <- D.field v "layers" >>= D.asArray
        case layers of
          [ l1, l2, l3 ] -> do
            -- 今の形（入力は今の個数）を先に、だめなら入力が少なかったころの形で読む
            w <- layersOf nIn l1 l2 l3 <|> (A.findMap (\k -> layersOf k l1 l2 l3) legacyIns >>= upgrade)
            let name = case D.field v "name" >>= D.asString of
                  Just s' -> s'
                  Nothing -> ""
            Just { name, w }
          _ -> Nothing
  where
  layersOf k0 l1 l2 l3 = do
    a <- layer nH1 k0 l1
    b <- layer nH2 nH1 l2
    c <- layer 1 nH2 l3
    Just (a <> b <> c)
  -- 1層分：W（n行×k列）と b（n個）を、行ごとにつなげた並びにする（W のあとに b）
  layer n k l = do
    wr <- D.field l "W" >>= D.asArray >>= traverse (\r -> D.asArray r >>= traverse D.asNumber)
    b <- D.field l "b" >>= D.asArray >>= traverse D.asNumber
    if A.length wr == n && A.all (\r -> A.length r == k) wr && A.length b == n then Just (A.concat wr <> b) else Nothing

-- ===== safetensors =====
tensors :: Array { name :: String, shape :: Array Int }
tensors = tensorsOf nIn

-- テンソルの名前と形（PyTorch の nn.Linear と同じ：weight は [出力, 入力]）。データはこの順に float32 で並べる
tensorsOf :: Int -> Array { name :: String, shape :: Array Int }
tensorsOf k =
  [ { name: "fc1.weight", shape: [ nH1, k ] }, { name: "fc1.bias", shape: [ nH1 ] }
  , { name: "fc2.weight", shape: [ nH2, nH1 ] }, { name: "fc2.bias", shape: [ nH2 ] }
  , { name: "fc3.weight", shape: [ 1, nH2 ] }, { name: "fc3.bias", shape: [ 1 ] }
  ]

count :: Array Int -> Int
count = A.foldl (*) 1

-- | 重みを safetensors のファイルの中身にする（float32）
toSafetensors :: String -> Weights -> Bytes
toSafetensors name w = encodeSafetensors header w
  where
  header = stringify (O.fromFoldable (A.cons (Tuple "__metadata__" (unsafeCoerce { format: "blk-net", name })) entries))
  entries = (A.foldl step { off: 0, acc: [] } tensors).acc
  step st t =
    let end = st.off + 4 * count t.shape
    in { off: end, acc: A.snoc st.acc (Tuple t.name (unsafeCoerce { dtype: "F32", shape: t.shape, data_offsets: [ st.off, end ] })) }

-- | ファイルの中身から重みを読む。safetensors（float32／float64／float16／bfloat16）か、JSON の文字
fromBytes :: Bytes -> Maybe { name :: String, w :: Weights }
fromBytes bytes = case fromSafetensorsBytes bytes of
  Just r -> Just r
  -- safetensors でなければ、JSON の文字、それも違えば base64 の文字（中身は safetensors）として読む
  Nothing -> case fromFile (bytesToText bytes) of
    Just r -> Just r
    Nothing -> fromBase64Text (bytesToText bytes)

-- | safetensors のバイト列から重みを読む（float32／float64／float16／bfloat16）
fromSafetensorsBytes :: Bytes -> Maybe { name :: String, w :: Weights }
fromSafetensorsBytes bytes = do
  p <- toMaybe (safetensorsParts bytes)
  h <- toMaybe (parseJson p.header)
  -- 今の形を先に、だめなら入力が少なかったころの形で読む
  w <- (A.concat <$> traverse (tensor p.base h) tensors) <|> (A.findMap (\k -> A.concat <$> traverse (tensor p.base h) (tensorsOf k)) legacyIns >>= upgrade)
  let name = case D.field h "__metadata__" >>= \m -> D.field m "name" >>= D.asString of
        Just n -> n
        Nothing -> ""
  Just { name, w }
  where
  tensor base h t = do
    d <- D.field h t.name
    dtype <- D.field d "dtype" >>= D.asString
    shape <- D.field d "shape" >>= D.asArray >>= traverse (\x -> D.asNumber x <#> Int.round)
    offs <- D.field d "data_offsets" >>= D.asArray >>= traverse (\x -> D.asNumber x <#> Int.round)
    case offs of
      [ a, b ] | shape == t.shape, dtypeSize dtype > 0, b - a == dtypeSize dtype * count t.shape -> Just (readTensor bytes base dtype a b)
      _ -> Nothing

-- | base64 の文字（中身は safetensors）から重みを読む
fromBase64Text :: String -> Maybe { name :: String, w :: Weights }
fromBase64Text text = do
  bytes <- toMaybe (fromBase64 text)
  case toMaybe (safetensorsParts bytes) of
    Just _ -> fromSafetensorsBytes bytes
    Nothing -> Nothing
