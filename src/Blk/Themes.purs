-- | 見た目のテーマ。色を変えたいときはここだけ直せばよい
-- | bg=背景 panel=枠 board=盤面 ink=文字 dim=薄い文字 acc=強調 btn=ボタン garbage=せり上がり
-- | blocks=4マスの7色、pento=5マスの18色（7色から自動で作る）
module Blk.Themes (Theme, themes) where

import Prelude

import Data.Array as A
import Data.Foldable (sum)
import Data.Int (toNumber)
import Data.Tuple (Tuple(..))
import Foreign.Object as O
import Blk.Color (hexToSL, hslToHex)
import Blk.Shapes (pento)

type Theme =
  { id :: String
  , name :: String
  , bg :: String
  , panel :: String
  , board :: String
  , ink :: String
  , dim :: String
  , acc :: String
  , btn :: String
  , garbage :: String
  , blocks :: O.Object String
  , pento :: O.Object String
  }

themes :: Array Theme
themes =
  [ mk "soda" "ソーダ" { bg: "#d6f1ff", panel: "#ffffff", board: "#f2faff", ink: "#16324f", dim: "#5b7590", acc: "#ff5d8f", btn: "#bfe6ff", garbage: "#b3c3d3" }
      (O.fromHomogeneous { "I": "#1ec6f0", "O": "#ffc93c", "T": "#a66bff", "S": "#35d68a", "Z": "#ff5d73", "J": "#3d7bff", "L": "#ff9640" })
  , mk "strawberry" "いちごミルク" { bg: "#ffdde8", panel: "#ffffff", board: "#fff5f8", ink: "#4a1d2e", dim: "#9a6578", acc: "#ff3d7f", btn: "#ffc4d7", garbage: "#dcbac6" }
      (O.fromHomogeneous { "I": "#ff8fb8", "O": "#ffcf5c", "T": "#cf78ff", "S": "#6fd690", "Z": "#ff5072", "J": "#8a9dff", "L": "#ffa057" })
  , mk "lemon" "レモン" { bg: "#fff1a8", panel: "#fffdf0", board: "#fffbe3", ink: "#3d3200", dim: "#857532", acc: "#ff7a00", btn: "#ffe377", garbage: "#d4ca9c" }
      (O.fromHomogeneous { "I": "#26c0d4", "O": "#ffcc00", "T": "#9b6bff", "S": "#63c93a", "Z": "#ff584c", "J": "#3a88ff", "L": "#ff9419" })
  , mk "mint" "ミント" { bg: "#ccf5e2", panel: "#fbfffd", board: "#effcf6", ink: "#0f3b2c", dim: "#4c7b69", acc: "#00a873", btn: "#a3ecca", garbage: "#a9c9bb" }
      (O.fromHomogeneous { "I": "#22c2c9", "O": "#f9c846", "T": "#8e7bff", "S": "#2fcf7f", "Z": "#ff6b6b", "J": "#4a8cff", "L": "#ff9a4a" })
  , mk "lavender" "ラベンダー" { bg: "#e6dfff", panel: "#fdfcff", board: "#f6f3ff", ink: "#2a1f55", dim: "#6c64a0", acc: "#7a4dff", btn: "#d3c7ff", garbage: "#c0b9da" }
      (O.fromHomogeneous { "I": "#4fc3f7", "O": "#ffd166", "T": "#b277ff", "S": "#5fd39b", "Z": "#ff6f91", "J": "#6d7cff", "L": "#ffa26b" })
  ]

mk :: String -> String -> { bg :: String, panel :: String, board :: String, ink :: String, dim :: String, acc :: String, btn :: String, garbage :: String } -> O.Object String -> Theme
mk id name c blocks =
  { id, name, bg: c.bg, panel: c.panel, board: c.board, ink: c.ink, dim: c.dim, acc: c.acc, btn: c.btn, garbage: c.garbage, blocks, pento: pentoColors id blocks }

-- | 5マスのブロック専用の色。
-- | テーマの7色の明るさ・鮮やかさの平均に合わせて、色相を少しずつずらした18色を作る。
-- | 4マスの色と見分けやすいよう、少し深め（暗め）にする
pentoColors :: String -> O.Object String -> O.Object String
pentoColors id blocks =
  let
    hs = map hexToSL (O.values blocks)
    n = toNumber (A.length hs)
    s = min 0.7 (sum (map _.s hs) / n * 0.85)
    l = max 0.5 (sum (map _.l hs) / n - 0.06)
    off = offset id
    step = 360.0 / toNumber (A.length pento)
  in
    O.fromFoldable (A.mapWithIndex (\i t -> Tuple t (hslToHex (off + toNumber i * step) s l)) pento)

-- | テーマごとに色の並びの始まりを変える
offset :: String -> Number
offset = case _ of
  "soda" -> 8.0
  "strawberry" -> 330.0
  "lemon" -> 40.0
  "mint" -> 150.0
  "lavender" -> 260.0
  _ -> 0.0
