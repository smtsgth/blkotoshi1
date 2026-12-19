-- | 重みをファイル（JSON）にする・ファイルから読む。
-- | 形式（blk-net、version 1）は層ごとの行列で、他の道具でも読める：
-- |   { "format": "blk-net", "version": 1, "name": "名前", "shape": [13,24,12,1], "activation": "relu",
-- |     "layers": [ { "W": [[…13個]×24行], "b": [24個] }, { "W": [[…24個]×12行], "b": [12個] }, { "W": [[…12個]×1行], "b": [1個] } ] }
-- | W は「出力ごとの行 × 入力の列」（出力 = ReLU(W·入力 + b)。最後の層だけ ReLU なし）。
-- | 数の並びだけの JSON（tools/train.mjs の出力）も読める。
module Blk.NetFile (toFile, fromFile) where

import Prelude

import Data.Array as A
import Data.Maybe (Maybe(..))
import Data.Nullable (Nullable, toMaybe)
import Data.Traversable (traverse)
import Blk.Dom as D
import Blk.Net (Weights, nH1, nH2, nIn, nW)

foreign import stringify :: forall a. a -> String
foreign import parseJson :: String -> Nullable D.Json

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
      if A.length w == nW then Just { name: "", w } else Nothing
    Nothing -> do
      fmt <- D.field v "format" >>= D.asString
      if fmt /= "blk-net" then Nothing
      else do
        layers <- D.field v "layers" >>= D.asArray
        case layers of
          [ l1, l2, l3 ] -> do
            a <- layer nH1 nIn l1
            b <- layer nH2 nH1 l2
            c <- layer 1 nH2 l3
            let name = case D.field v "name" >>= D.asString of
                  Just s -> s
                  Nothing -> ""
            Just { name, w: a <> b <> c }
          _ -> Nothing
  where
  -- 1層分：W（n行×k列）と b（n個）を、行ごとにつなげた並びにする（W のあとに b）
  layer n k l = do
    wr <- D.field l "W" >>= D.asArray >>= traverse (\r -> D.asArray r >>= traverse D.asNumber)
    b <- D.field l "b" >>= D.asArray >>= traverse D.asNumber
    if A.length wr == n && A.all (\r -> A.length r == k) wr && A.length b == n then Just (A.concat wr <> b) else Nothing
