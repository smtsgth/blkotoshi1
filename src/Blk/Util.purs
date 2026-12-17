-- | 画面まわりの小さな道具（数の書き方、配列の読み方、ボタンの data-○○ の読み方など）
module Blk.Util where

import Prelude

import Blk.Dom as D
import Data.Array as A
import Data.Int (floor)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (toMaybe)
import Data.Number as N
import Data.Number.Format (fixed, toStringWith)
import Data.String as Str
import Effect (Effect)

-- ===== 小さな道具 =====

el :: String -> Effect D.Element
el = D.byId

-- | 数を JavaScript と同じ書き方で（16.0 ではなく 16）
jsNum :: Number -> String
jsNum n = let s = show n in fromMaybe s (Str.stripSuffix (Str.Pattern ".0") s)

px :: Number -> String
px n = jsNum n <> "px"

fixed2 :: Number -> String
fixed2 = toStringWith (fixed 2)

idx :: forall a. Array a -> Int -> Maybe a
idx = A.index

upTo :: Int -> Int -> Array Int
upTo a b = if b < a then [] else A.range a b

attrBool :: Boolean -> String
attrBool b = if b then "true" else "false"


-- | ボタンの data-○○ を読む（無ければ Nothing）
dataOf :: D.Element -> String -> Effect (Maybe String)
dataOf e k = D.getData e k <#> \v -> case toMaybe v of
  Just "" -> Nothing
  x -> x

numOf :: String -> Number
numOf s = fromMaybe 0.0 (N.fromString s)

intOf :: String -> Int
intOf s = floor (numOf s)

closestN :: D.Element -> String -> Effect (Maybe D.Element)
closestN e sel = toMaybe <$> D.closest e sel
