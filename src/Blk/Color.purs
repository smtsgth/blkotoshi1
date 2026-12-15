-- | 色の計算（明るく・暗く、色相と明るさの変換）
module Blk.Color (shade, hexToSL, hslToHex) where

import Prelude

import Data.Int (fromStringAs, hexadecimal, round, toNumber, toStringAs)
import Data.Int.Bits (shr, (.&.))
import Data.Maybe (fromMaybe)
import Data.Number (abs)
import Data.String (drop)
import Data.String as Str

parseHex :: String -> Int
parseHex hex = fromMaybe 0 (fromStringAs hexadecimal (drop 1 hex))

-- | 色を明るく(amt>0)・暗く(amt<0)する。"#rrggbb" を受け取り "rgb(r,g,b)" を返す
shade :: String -> Number -> String
shade hex amt =
  let
    n = parseHex hex
    t = if amt < 0.0 then 0.0 else 255.0
    k = abs amt
    mix v = show (round ((t - toNumber v) * k + toNumber v))
  in
    "rgb(" <> mix (n `shr` 16) <> "," <> mix ((n `shr` 8) .&. 255) <> "," <> mix (n .&. 255) <> ")"

-- | 鮮やかさと明るさ（0〜1）
hexToSL :: String -> { s :: Number, l :: Number }
hexToSL hex =
  let
    n = parseHex hex
    r = toNumber (n `shr` 16) / 255.0
    g = toNumber ((n `shr` 8) .&. 255) / 255.0
    b = toNumber (n .&. 255) / 255.0
    mx = max r (max g b)
    mn = min r (min g b)
    l = (mx + mn) / 2.0
    d = mx - mn
  in
    { s: if d == 0.0 then 0.0 else d / (1.0 - abs (2.0 * l - 1.0)), l }

-- | 色相(度)・鮮やかさ・明るさから "#rrggbb"
hslToHex :: Number -> Number -> Number -> String
hslToHex h s l =
  let
    k n = fmod (n + h / 30.0) 12.0
    a = s * min l (1.0 - l)
    f n =
      let
        v = round (255.0 * (l - a * max (-1.0) (min (k n - 3.0) (min (9.0 - k n) 1.0))))
        str = toStringAs hexadecimal v
      in
        if Str.length str < 2 then "0" <> str else str
  in
    "#" <> f 0.0 <> f 8.0 <> f 4.0
  where
  fmod x m = x - m * toNumber (floorInt (x / m))
  floorInt x = let r = round x in if toNumber r > x then r - 1 else r
