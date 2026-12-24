-- | 見た目まわり：色の計算、色のテーマ（themes）、ブロックの見た目（skins）、画面の背景の模様（backgrounds）、5マスの色・見た目の切り替え。
-- | 色を変えたいときはテーマの表、ブロックの見た目は skins、背景は backgrounds を直す
module Blk.Look
  ( shade
  , hexToSL
  , hslToHex
  , Theme
  , sodaTheme
  , themes
  , Skin
  , Draw
  , skins
  , skinById
  , Background
  , backgrounds
  , findBackground
  , applyBackground
  , setPentoColors
  , setPentoSkin
  , colorOf
  , skinFor
  , unknownColor
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (sum)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int (fromStringAs, hexadecimal, round, toNumber, toStringAs)
import Data.Int.Bits (shr, (.&.))
import Data.Maybe (fromMaybe, Maybe(..))
import Data.Number (abs)
import Data.Number as N
import Data.String (drop)
import Data.String as Str
import Data.String as S
import Data.String.Regex (replace') as R
import Data.String.Regex.Flags (global) as R
import Data.String.Regex.Unsafe (unsafeRegex) as R
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object as O
import Blk.Dom as D
import Blk.Engine (colorKey, garbageMark, pento)

-- | "#rrggbb" を数にする
parseHex :: String -> Int
parseHex hex = fromMaybe 0 (fromStringAs hexadecimal (drop 1 hex))

-- | 色を明るく(amt>0)・暗く(amt<0)する。"#rrggbb" を受け取り "rgb(r,g,b)" を返す
shade :: String -> Number -> String
shade hex amt =
  let
    n = parseHex hex
    t = if amt < 0.0 then 0.0 else 255.0
    k = abs amt
    blend v = show (round ((t - toNumber v) * k + toNumber v))
  in
    "rgb(" <> blend (n `shr` 16) <> "," <> blend ((n `shr` 8) .&. 255) <> "," <> blend (n .&. 255) <> ")"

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

-- | 色のテーマ：背景・パネル・盤面・文字・弱い文字・強調・ボタン・おじゃま、各ブロックの色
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

-- | ソーダ（初めの色。表に無い id が保存されていたときもこれ）
sodaTheme :: Theme
sodaTheme =
  mk "soda" "ソーダ" 8.0 { bg: "#d6f1ff", panel: "#ffffff", board: "#f2faff", ink: "#16324f", dim: "#5b7590", acc: "#ff5d8f", btn: "#bfe6ff", garbage: "#b3c3d3" }
    (O.fromHomogeneous { "I": "#1ec6f0", "O": "#ffc93c", "T": "#a66bff", "S": "#35d68a", "Z": "#ff5d73", "J": "#3d7bff", "L": "#ff9640" })

-- | 色のテーマの表（メニューの選択肢になる）
themes :: Array Theme
themes =
  [ sodaTheme
  , mk "strawberry" "いちごミルク" 330.0 { bg: "#ffdde8", panel: "#ffffff", board: "#fff5f8", ink: "#4a1d2e", dim: "#9a6578", acc: "#ff3d7f", btn: "#ffc4d7", garbage: "#dcbac6" }
      (O.fromHomogeneous { "I": "#ff8fb8", "O": "#ffcf5c", "T": "#cf78ff", "S": "#6fd690", "Z": "#ff5072", "J": "#8a9dff", "L": "#ffa057" })
  , mk "lemon" "レモン" 40.0 { bg: "#fff1a8", panel: "#fffdf0", board: "#fffbe3", ink: "#3d3200", dim: "#857532", acc: "#ff7a00", btn: "#ffe377", garbage: "#d4ca9c" }
      (O.fromHomogeneous { "I": "#26c0d4", "O": "#ffcc00", "T": "#9b6bff", "S": "#63c93a", "Z": "#ff584c", "J": "#3a88ff", "L": "#ff9419" })
  , mk "mint" "ミント" 150.0 { bg: "#ccf5e2", panel: "#fbfffd", board: "#effcf6", ink: "#0f3b2c", dim: "#4c7b69", acc: "#00a873", btn: "#a3ecca", garbage: "#a9c9bb" }
      (O.fromHomogeneous { "I": "#22c2c9", "O": "#f9c846", "T": "#8e7bff", "S": "#2fcf7f", "Z": "#ff6b6b", "J": "#4a8cff", "L": "#ff9a4a" })
  , mk "lavender" "ラベンダー" 260.0 { bg: "#e6dfff", panel: "#fdfcff", board: "#f6f3ff", ink: "#2a1f55", dim: "#6c64a0", acc: "#7a4dff", btn: "#d3c7ff", garbage: "#c0b9da" }
      (O.fromHomogeneous { "I": "#4fc3f7", "O": "#ffd166", "T": "#b277ff", "S": "#5fd39b", "Z": "#ff6f91", "J": "#6d7cff", "L": "#ffa26b" })
  ]

-- | テーマを作る：id・名前・5マスの色の並びの始まり（色相、度）・基本の色・ブロックごとの色
mk :: String -> String -> Number -> { bg :: String, panel :: String, board :: String, ink :: String, dim :: String, acc :: String, btn :: String, garbage :: String } -> O.Object String -> Theme
mk id name hue c blocks =
  { id, name, bg: c.bg, panel: c.panel, board: c.board, ink: c.ink, dim: c.dim, acc: c.acc, btn: c.btn, garbage: c.garbage, blocks, pento: pentoColors hue blocks }

-- | 5マスのブロック専用の色。
-- | テーマの7色の明るさ・鮮やかさの平均に合わせて、色相を少しずつずらした18色を作る。
-- | 4マスの色と見分けやすいよう、少し深め（暗め）にする
pentoColors :: Number -> O.Object String -> O.Object String
pentoColors hue blocks =
  let
    hs = map hexToSL (O.values blocks)
    n = toNumber (A.length hs)
    s = min pentoShade.satMax (sum (map _.s hs) / n * pentoShade.satScale)
    l = max pentoShade.lightMin (sum (map _.l hs) / n - pentoShade.lightDown)
    step = 360.0 / toNumber (A.length pento)
  in
    O.fromFoldable (A.mapWithIndex (\i t -> Tuple t (hslToHex (hue + toNumber i * step) s l)) pento)

-- | 5マスの色：鮮やかさはテーマの平均×satScale（上限 satMax）、明るさは平均−lightDown（下限 lightMin）
pentoShade :: { satScale :: Number, satMax :: Number, lightDown :: Number, lightMin :: Number }
pentoShade = { satScale: 0.85, satMax: 0.7, lightDown: 0.06, lightMin: 0.5 }

-- | 色が決まっていないときの色
unknownColor :: String
unknownColor = "#888888"

-- | (ctx, x, y, 1マスの大きさ, 色) で1マスを描く
type Draw = D.Ctx -> Number -> Number -> Number -> String -> Effect Unit

-- | ブロックの見た目：id・名前・1マスを描く関数
type Skin = { id :: String, name :: String, draw :: Draw }

-- | つやつや（初めの見た目。表に無い id のときもこれ）
glossSkin :: Skin
glossSkin = { id: "gloss", name: "つやつや", draw: gloss }

-- | ブロックの見た目の表
skins :: Array Skin
skins =
  [ glossSkin
  , { id: "flat", name: "フラット", draw: flat }
  , { id: "retro", name: "レトロ", draw: retro }
  , { id: "jelly", name: "ゼリー", draw: jelly }
  , { id: "glass", name: "ガラス", draw: glass }
  ]

-- | id から見た目を探す（なければつやつや）
skinById :: String -> Skin
skinById id = fromMaybe glossSkin (A.find (\k -> k.id == id) skins)

-- | 見た目：光沢
gloss :: Draw
gloss c x y s col = do
  D.fillStyle c col *> D.fillRect c x y s s
  D.fillStyle c (shade col 0.4) *> D.fillRect c x y s (s * 0.14)
  D.fillStyle c (shade col (-0.18)) *> D.fillRect c x (y + s * 0.82) s (s * 0.18)
  D.fillStyle c "rgba(255,255,255,.55)" *> D.fillRect c (x + s * 0.18) (y + s * 0.24) (s * 0.36) (s * 0.12)
  D.strokeStyle c (shade col (-0.22))
  D.lineWidth c 1.0
  D.strokeRect c (x + 0.5) (y + 0.5) (s - 1.0) (s - 1.0)

-- | 見た目：ベタ塗り（少し濃いふち取りつき）
flat :: Draw
flat c x y s col = do
  D.fillStyle c col *> D.fillRect c x y s s
  let w = max 1.0 (s * 0.06)
  D.strokeStyle c (shade col (-0.15))
  D.lineWidth c w
  D.strokeRect c (x + w / 2.0) (y + w / 2.0) (s - w) (s - w)

-- | 見た目：レトロ（左上が明るく右下が暗い、立体的な枠）
retro :: Draw
retro c x y s col = do
  let b = max 1.0 (s * 0.17)
  -- 左上の明るい面
  D.fillStyle c (shade col 0.5)
  poly [ x, y, x + s, y, x + s - b, y + b, x + b, y + b, x + b, y + s - b, x, y + s ]
  -- 右下の影の面
  D.fillStyle c (shade col (-0.35))
  poly [ x + s, y, x + s, y + s, x, y + s, x + b, y + s - b, x + s - b, y + s - b, x + s - b, y + b ]
  D.fillStyle c col *> D.fillRect c (x + b) (y + b) (s - 2.0 * b) (s - 2.0 * b)
  where
  -- 点の並び [x0, y0, x1, y1, ...] を結んで塗る
  poly pts = do
    D.beginPath c
    forWithIndex_ (pairs pts) \i p -> if i == 0 then D.moveTo c p.x p.y else D.lineTo c p.x p.y
    D.fill c
  pairs pts = A.mapMaybe (\i -> { x: _, y: _ } <$> A.index pts (2 * i) <*> A.index pts (2 * i + 1)) (A.range 0 (A.length pts / 2 - 1))

-- | 見た目：ゼリー
jelly :: Draw
jelly c x y s col = do
  g <- D.radialGradient c (x + s * 0.35) (y + s * 0.3) (s * 0.05) (x + s * 0.5) (y + s * 0.5) (s * 0.75)
  D.addStop g 0.0 (shade col 0.6)
  D.addStop g 0.45 col
  D.addStop g 1.0 (shade col (-0.25))
  D.fillGradient c g *> D.fillRect c x y s s
  D.fillStyle c "rgba(255,255,255,.7)"
  D.beginPath c
  D.ellipse c (x + s * 0.32) (y + s * 0.27) (s * 0.13) (s * 0.08) (-0.5)
  D.fill c

-- | 見た目：ガラス
glass :: Draw
glass c x y s col = do
  a <- D.getAlpha c
  D.alpha c (a * 0.5) *> D.fillStyle c col *> D.fillRect c x y s s
  D.alpha c a
  let w = max 1.0 (s * 0.09)
  D.strokeStyle c col *> D.lineWidth c w *> D.strokeRect c (x + w / 2.0) (y + w / 2.0) (s - w) (s - w)
  D.fillStyle c "rgba(255,255,255,.45)"
  D.beginPath c
  D.moveTo c (x + w) (y + w)
  D.lineTo c (x + s * 0.55) (y + w)
  D.lineTo c (x + w) (y + s * 0.55)
  D.fill c

-- | 画面の背景の模様（CSS の background の部品）
type Background = { id :: String, name :: String, image :: String, size :: String, position :: String }

-- | 色 c を背景色と p% で混ぜた CSS の色
mix :: String -> Int -> String
mix c p = "color-mix(in srgb, " <> c <> " " <> show p <> "%, var(--bg))"

-- | 背景の模様を作る（大きさ・位置は既定）
bg :: String -> String -> String -> Background
bg id name image = { id, name, image, size: "", position: "" }

-- | 背景の模様の表（色はテーマの CSS 変数から作る）
backgrounds :: Array Background
backgrounds =
  [ plainBg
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

-- | 模様なし（初めの背景）
plainBg :: Background
plainBg = bg "plain" "無地" "none"

-- | 表に無い id なら無地
findBackground :: String -> Background
findBackground id = fromMaybe plainBg (A.find (\b -> b.id == id) backgrounds)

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

-- 設定：5マスに専用の色を使うか、5マスだけ別の見た目にするか（null なら4マスと同じ）
pentoColorsRef :: Ref.Ref Boolean
pentoColorsRef = unsafePerformEffect (Ref.new true)

-- | 5マスのブロックだけに使う見た目（なければ4マスと同じ）
pentoSkinRef :: Ref.Ref (Maybe Skin)
pentoSkinRef = unsafePerformEffect (Ref.new Nothing)

-- | 5マスのブロックを別の色にするか
setPentoColors :: Boolean -> Effect Unit
setPentoColors on = Ref.write on pentoColorsRef

-- | 5マスのブロックの見た目を決める
setPentoSkin :: Maybe Skin -> Effect Unit
setPentoSkin s = Ref.write s pentoSkinRef

-- | 色：せり上がりは灰色、5マスは専用の色（設定で4マスと同じ色にもできる）、4マスはテーマの7色
colorOf :: Theme -> String -> Effect String
colorOf theme t
  | t == garbageMark = pure theme.garbage
  | otherwise = do
      own <- Ref.read pentoColorsRef
      let base = fromMaybe unknownColor (O.lookup (colorKey t) theme.blocks)
      pure if own then fromMaybe base (O.lookup t theme.pento) else base

-- | 5マスのブロックは、別の見た目（スキン）で描ける
skinFor :: Skin -> String -> Effect Skin
skinFor skin t = do
  ps <- Ref.read pentoSkinRef
  pure case ps of
    Just p | A.elem t pento -> p
    _ -> skin
