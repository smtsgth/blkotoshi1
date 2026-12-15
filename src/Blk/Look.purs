-- | ブロックの色と見た目の選び方（描画と演出の両方で使う）
module Blk.Look (setPentoColors, setPentoSkin, colorOf, skinFor) where

import Prelude

import Data.Array as A
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object as O
import Blk.Shapes (colorKey, pento)
import Blk.Skins (Skin)
import Blk.Themes (Theme)

-- 設定：5マスに専用の色を使うか、5マスだけ別の見た目にするか（null なら4マスと同じ）
pentoColorsRef :: Ref.Ref Boolean
pentoColorsRef = unsafePerformEffect (Ref.new true)

pentoSkinRef :: Ref.Ref (Maybe Skin)
pentoSkinRef = unsafePerformEffect (Ref.new Nothing)

setPentoColors :: Boolean -> Effect Unit
setPentoColors on = Ref.write on pentoColorsRef

setPentoSkin :: Maybe Skin -> Effect Unit
setPentoSkin s = Ref.write s pentoSkinRef

-- | 色：せり上がりは灰色、5マスは専用の色（設定で4マスと同じ色にもできる）、4マスはテーマの7色
colorOf :: Theme -> String -> Effect String
colorOf theme t
  | t == "G" = pure theme.garbage
  | otherwise = do
      own <- Ref.read pentoColorsRef
      let base = fromMaybe "#888888" (O.lookup (colorKey t) theme.blocks)
      pure if own then fromMaybe base (O.lookup t theme.pento) else base

-- | 5マスのブロックは、別の見た目（スキン）で描ける
skinFor :: Skin -> String -> Effect Skin
skinFor skin t = do
  ps <- Ref.read pentoSkinRef
  pure case ps of
    Just p | A.elem t pento -> p
    _ -> skin
