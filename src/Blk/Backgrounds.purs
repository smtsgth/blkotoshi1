-- | 画面の背景の模様。色はテーマの CSS 変数（--bg 背景、--btn ボタン、--acc 強調、--panel 枠）から作るので、
-- | テーマを変えると模様の色も変わる。文字が読みにくくならないよう、どれも薄く。
-- | image：background-image、size：background-size（空で auto）、position：background-position
module Blk.Backgrounds
  ( Background
  , backgrounds
  , findBackground
  , applyBackground
  ) where

import Prelude

import Blk.Dom as D
import Data.Array as A
import Data.Maybe (fromMaybe)
import Data.Number as N
import Data.String as S
import Data.String.Regex (replace') as R
import Data.String.Regex.Flags (global) as R
import Data.String.Regex.Unsafe (unsafeRegex) as R
import Effect (Effect)

type Background = { id :: String, name :: String, image :: String, size :: String, position :: String }

mix :: String -> Int -> String
mix c p = "color-mix(in srgb, " <> c <> " " <> show p <> "%, var(--bg))"

bg :: String -> String -> String -> Background
bg id name image = { id, name, image, size: "", position: "" }

backgrounds :: Array Background
backgrounds =
  [ bg "plain" "無地" "none"
  , (bg "dots" "水玉" ("radial-gradient(circle, " <> mix "var(--btn)" 75 <> " 22%, transparent 24%), radial-gradient(circle, " <> mix "var(--panel)" 55 <> " 22%, transparent 24%)"))
      { size = "32px 32px", position = "0 0, 16px 16px" }
  , bg "stripe" "ストライプ" ("repeating-linear-gradient(135deg, transparent 0 16px, " <> mix "var(--btn)" 40 <> " 16px 32px)")
  , (bg "check" "チェック" ("conic-gradient(" <> mix "var(--btn)" 38 <> " 25%, transparent 0 50%, " <> mix "var(--btn)" 38 <> " 0 75%, transparent 0)"))
      { size = "44px 44px" }
  , bg "fuwari" "ふんわり" $ S.joinWith ", "
      [ "radial-gradient(circle at 12% 18%, " <> mix "var(--acc)" 22 <> " 0, transparent 34%)"
      , "radial-gradient(circle at 88% 30%, " <> mix "var(--btn)" 90 <> " 0, transparent 38%)"
      , "radial-gradient(circle at 25% 85%, " <> mix "var(--btn)" 80 <> " 0, transparent 36%)"
      , "radial-gradient(circle at 80% 90%, " <> mix "var(--acc)" 16 <> " 0, transparent 32%)"
      , "linear-gradient(180deg, " <> mix "var(--panel)" 35 <> ", var(--bg))"
      ]
  , (bg "kirakira" "きらきら" $ S.joinWith ", "
      [ "radial-gradient(circle at 20% 30%, " <> mix "var(--panel)" 90 <> " 0 2px, transparent 3px)"
      , "radial-gradient(circle at 70% 15%, " <> mix "var(--acc)" 45 <> " 0 1.5px, transparent 2.5px)"
      , "radial-gradient(circle at 55% 65%, " <> mix "var(--panel)" 90 <> " 0 1.5px, transparent 2.5px)"
      , "radial-gradient(circle at 85% 80%, " <> mix "var(--btn)" 100 <> " 0 3px, transparent 4px)"
      , "radial-gradient(circle at 10% 85%, " <> mix "var(--acc)" 35 <> " 0 2px, transparent 3px)"
      , "radial-gradient(circle at 35% 50%, " <> mix "var(--btn)" 100 <> " 0 2.5px, transparent 3.5px)"
      ]) { size = "120px 120px" }
  ]

-- | 表に無い id なら無地
findBackground :: String -> Background
findBackground id = fromMaybe (bg "plain" "無地" "none") (A.find (\b -> b.id == id) backgrounds)

-- | 背景を要素に当てる（画面全体なら body、メニューの見本ならその枠）。
-- | scale：模様の大きさの倍率（見本は小さな枠なので、模様も小さくして柄が分かるように）
applyBackground :: String -> D.Element -> Number -> Effect Background
applyBackground id el scale = do
  let
    b = findBackground id
    sc = R.replace' (R.unsafeRegex "([\\d.]+)px" R.global) \_ groups -> case groups of
      [ g ] -> show' (fromMaybe 0.0 (N.fromString (fromMaybe "0" g)) * scale) <> "px"
      _ -> ""
  D.setStyle el "backgroundImage" b.image
  D.setStyle el "backgroundSize" (sc b.size)
  D.setStyle el "backgroundPosition" (sc b.position)
  pure b
  where
  -- 16.0 ではなく 16 と書く（JavaScript の数の書き方と同じに）
  show' n = let s = show n in fromMaybe s (S.stripSuffix (S.Pattern ".0") s)
