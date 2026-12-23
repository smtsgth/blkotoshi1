-- | ブロックの形・色・回転（ルールの土台になるデータ）
module Blk.Shapes
  ( Pt
  , shapeList
  , tetro
  , pento
  , types
  , cellsOf
  , boxOf
  , colorKey
  , rotateCells
  , kicks
  , spawnAt
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (maximum, minimum)
import Data.Maybe (fromMaybe)
import Data.Tuple (Tuple(..))
import Foreign.Object as O

-- | マスの位置（左上を原点）
type Pt = { x :: Int, y :: Int }

-- | 点を作る
p :: Int -> Int -> Pt
p x y = { x, y }

-- | ブロックの形はデータで定義（左上を原点にした座標）
-- | 4マス（テトロミノ）7種と、5マス（ペントミノ）18種。回転だけでは重ならない鏡写しの形（○m）も入れている
shapeList :: Array { name :: String, cells :: Array Pt }
shapeList =
  [ { name: "I", cells: [ p 0 1, p 1 1, p 2 1, p 3 1 ] }
  , { name: "O", cells: [ p 1 0, p 2 0, p 1 1, p 2 1 ] }
  , { name: "T", cells: [ p 1 0, p 0 1, p 1 1, p 2 1 ] }
  , { name: "S", cells: [ p 1 0, p 2 0, p 0 1, p 1 1 ] }
  , { name: "Z", cells: [ p 0 0, p 1 0, p 1 1, p 2 1 ] }
  , { name: "J", cells: [ p 0 0, p 0 1, p 1 1, p 2 1 ] }
  , { name: "L", cells: [ p 2 0, p 0 1, p 1 1, p 2 1 ] }
  , { name: "F", cells: [ p 1 0, p 2 0, p 0 1, p 1 1, p 1 2 ] }
  , { name: "Fm", cells: [ p 0 0, p 1 0, p 1 1, p 2 1, p 1 2 ] }
  , { name: "I5", cells: [ p 0 2, p 1 2, p 2 2, p 3 2, p 4 2 ] }
  , { name: "L5", cells: [ p 3 0, p 0 1, p 1 1, p 2 1, p 3 1 ] }
  , { name: "J5", cells: [ p 0 0, p 0 1, p 1 1, p 2 1, p 3 1 ] }
  , { name: "N5", cells: [ p 0 0, p 1 0, p 1 1, p 2 1, p 3 1 ] }
  , { name: "N5m", cells: [ p 2 0, p 3 0, p 0 1, p 1 1, p 2 1 ] }
  , { name: "P", cells: [ p 0 0, p 1 0, p 0 1, p 1 1, p 0 2 ] }
  , { name: "Pm", cells: [ p 0 0, p 1 0, p 0 1, p 1 1, p 1 2 ] }
  , { name: "T5", cells: [ p 0 0, p 1 0, p 2 0, p 1 1, p 1 2 ] }
  , { name: "U", cells: [ p 0 0, p 2 0, p 0 1, p 1 1, p 2 1 ] }
  , { name: "V", cells: [ p 0 0, p 0 1, p 0 2, p 1 2, p 2 2 ] }
  , { name: "W", cells: [ p 0 0, p 0 1, p 1 1, p 1 2, p 2 2 ] }
  , { name: "X", cells: [ p 1 0, p 0 1, p 1 1, p 2 1, p 1 2 ] }
  , { name: "Y", cells: [ p 1 0, p 0 1, p 1 1, p 2 1, p 3 1 ] }
  , { name: "Ym", cells: [ p 2 0, p 0 1, p 1 1, p 2 1, p 3 1 ] }
  , { name: "Z5", cells: [ p 0 0, p 1 0, p 1 1, p 1 2, p 2 2 ] }
  , { name: "S5", cells: [ p 1 0, p 2 0, p 1 1, p 0 2, p 1 2 ] }
  ]

-- | ブロックの名前から、マスの並びを引く表
shapes :: O.Object (Array Pt)
shapes = O.fromFoldable (map (\s -> Tuple s.name s.cells) shapeList)

-- | 4マスのブロックの名前
tetro :: Array String
tetro = [ "I", "O", "T", "S", "Z", "J", "L" ]

-- | 全部のブロックの名前（4マス7種＋5マス18種）
types :: Array String
types = map _.name shapeList

-- | 5マスのブロックの名前
pento :: Array String
pento = A.filter (\t -> not (A.elem t tetro)) types

-- | ブロックのマスの並び（知らない名前なら空）
cellsOf :: String -> Array Pt
cellsOf t = fromMaybe [] (O.lookup t shapes)

-- | 回転の基準にする四角の大きさ（形が入る正方形の一辺）
boxOf :: String -> Int
boxOf t = 1 + fromMaybe 0 (maximum (A.concatMap (\c -> [ c.x, c.y ]) (cellsOf t)))

-- | 5マスのブロックの色は、テーマにある7色から借りる
colorKey :: String -> String
colorKey t = fromMaybe t (O.lookup t base)
  where
  base = O.fromHomogeneous
    { "F": "T", "Fm": "L", "I5": "I", "L5": "L", "J5": "J", "N5": "S", "N5m": "Z", "P": "O", "Pm": "O"
    , "T5": "T", "U": "J", "V": "L", "W": "S", "X": "Z", "Y": "I", "Ym": "T", "Z5": "Z", "S5": "S"
    }

-- | 時計回りに回す: (x, y) → (n-1-y, x)
rotateCells :: String -> Array Pt -> Array Pt
rotateCells t cells
  | t == "O" = cells
  | otherwise = let n = boxOf t in map (\c -> { x: n - 1 - c.y, y: c.x }) cells

-- | 回した形が重なるとき、ずらして入るかを試す順（エンジンの回転と、AI が届くかを確かめるときに使う）
kicks :: Array { kx :: Int, ky :: Int }
kicks = [ { kx: 0, ky: 0 }, { kx: -1, ky: 0 }, { kx: 1, ky: 0 }, { kx: -2, ky: 0 }, { kx: 2, ky: 0 }, { kx: 0, ky: -1 } ]

-- | 出てくる位置（左右は形の入る四角で中央にそろえ、上は形のいちばん上の段を盤面の上端に合わせる）
spawnAt :: Int -> String -> Pt
spawnAt cols t = { x: (cols - max (boxOf t) 3) / 2, y: -(fromMaybe 0 (minimum (map _.y (cellsOf t)))) }
