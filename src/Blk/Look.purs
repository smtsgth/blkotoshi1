-- | 見た目まわり：色の計算、色のテーマ（themes）、ブロックの見た目（skins）、画面の背景の模様（backgrounds）、5マスの色・見た目の切り替え、演出や題名の絵と共通の形（星・枠線）。
-- | テーマの色・ブロックの形の寸法・背景の模様は Blk.Data.Look の表にある
module Blk.Look
  ( module Exports -- 背景の表（Background・backgrounds）と unknownColor
  , Theme
  , sodaTheme
  , themes
  , Skin
  , Draw
  , skins
  , skinById
  , applyBackground
  , setPentoColors
  , setPentoSkin
  , colorOf
  , skinFor
  , fillStar
  , innerFrame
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
import Blk.Data.Look (Background, backgrounds, unknownColor) as Exports
import Blk.Data.Look
  ( Background, SkinShape(..), SkinSpec, ThemeSpec, backgrounds, glossSpec, pentoShade, plainBg, skinSpecs, sodaSpec, themeSpecs, unknownColor )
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
    -- "#rrggbb" の赤・緑・青を 0〜1 にする
    r = toNumber (n `shr` 16) / 255.0
    g = toNumber ((n `shr` 8) .&. 255) / 255.0
    b = toNumber (n .&. 255) / 255.0
    mx = max r (max g b)
    mn = min r (min g b)
    -- 明るさは、いちばん強い色と弱い色の真ん中。d：その差（0 なら灰色で、鮮やかさは 0）
    l = (mx + mn) / 2.0
    d = mx - mn
  in
    -- 鮮やかさ：その明るさで取れるいちばん大きい差に対する割合（HSL の決まった式）
    { s: if d == 0.0 then 0.0 else d / (1.0 - abs (2.0 * l - 1.0)), l }

-- | 色相(度)・鮮やかさ・明るさから "#rrggbb"
hslToHex :: Number -> Number -> Number -> String
hslToHex h s l =
  let
    -- HSL から RGB への決まった式。f 0・f 8・f 4 が、赤・緑・青
    k n = fmod (n + h / 30.0) 12.0
    a = s * min l (1.0 - l)
    f n =
      let
        v = round (255.0 * (l - a * max (-1.0) (min (k n - 3.0) (min (9.0 - k n) 1.0))))
        str = toStringAs hexadecimal v
      in
        -- 16進数で必ず2けたにする
        if Str.length str < 2 then "0" <> str else str
  in
    "#" <> f 0.0 <> f 8.0 <> f 4.0
  where
  -- 小数の余り（負の数でも 0 以上になる）
  fmod x m = x - m * toNumber (floorInt (x / m))
  floorInt x = let r = round x in if toNumber r > x then r - 1 else r

-- | 色のテーマ：背景・パネル・盤面・文字・弱い文字・強調・ボタン・おじゃま、各ブロックの色
type Theme =
  -- ここから garbage までは、表（ThemeSpec）の値のまま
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
  -- 4マスのブロックの色と、テーマの色相から計算した5マスの色（どちらも名前で引く）
  , blocks :: O.Object String
  , pento :: O.Object String
  }

-- | ソーダ（初めの色。表に無い id が保存されていたときもこれ）
sodaTheme :: Theme
sodaTheme = mk sodaSpec

-- | 色のテーマの表（メニューの選択肢になる）
themes :: Array Theme
themes = map mk themeSpecs

-- | テーマを作る：表の色に、5マスの色（pento）を足す
mk :: ThemeSpec -> Theme
mk t =
  { id: t.id, name: t.name, bg: t.bg, panel: t.panel, board: t.board, ink: t.ink, dim: t.dim, acc: t.acc, btn: t.btn, garbage: t.garbage
  , blocks: t.blocks, pento: pentoColors t.pentoHue t.blocks }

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

-- | (ctx, x, y, 1マスの大きさ, 色) で1マスを描く
type Draw = D.Ctx -> Number -> Number -> Number -> String -> Effect Unit

-- | ブロックの見た目：id・名前・1マスを描く関数
type Skin = { id :: String, name :: String, draw :: Draw }

-- | つやつや（初めの見た目。表に無い id のときもこれ）
glossSkin :: Skin
glossSkin = mkSkin glossSpec

-- | ブロックの見た目の表
skins :: Array Skin
skins = map mkSkin skinSpecs

-- | 見た目を作る：表の形（SkinShape）に合った描き方を付ける
mkSkin :: SkinSpec -> Skin
mkSkin k = { id: k.id, name: k.name, draw: drawShape k.shape }

-- | 4つ角の星を、いまの色で塗る（(x, y) は中心、r は角までの長さ）。演出のきらめきと、題名の絵が使う
fillStar :: D.Ctx -> Number -> Number -> Number -> Effect Unit
fillStar c x y r = do
  D.beginPath c
  -- 上→右→下→左と、中心へ引っ張った曲線でつなぐと、4つ角の星になる
  D.moveTo c x (y - r)
  D.quadTo c x y (x + r) y
  D.quadTo c x y x (y + r)
  D.quadTo c x y (x - r) y
  D.quadTo c x y x (y - r)
  D.fill c

-- | 左上が (x, y) の w×h の四角の内側に、太さ lw・色 col の枠を描く（線は太さの真ん中が基準なので、半分だけ内へ寄せる）
innerFrame :: D.Ctx -> Number -> Number -> Number -> Number -> Number -> String -> Effect Unit
innerFrame c x y w h lw col = do
  D.strokeStyle c col
  D.lineWidth c lw
  D.strokeRect c (x + lw / 2.0) (y + lw / 2.0) (w - lw) (h - lw)

-- | id から見た目を探す（なければつやつや）
skinById :: String -> Skin
skinById id = fromMaybe glossSkin (A.find (\k -> k.id == id) skins)

-- | 1マスを描く。寸法は1マスの大きさ s に対する割合（形ごとの値は Blk.Data.Look の skinSpecs）
drawShape :: SkinShape -> Draw
drawShape shape c x y s col = case shape of
  -- 光沢
  Gloss k -> do
    D.fillStyle c col *> D.fillRect c x y s s
    D.fillStyle c (shade col k.light) *> D.fillRect c x y s (s * k.topH)
    D.fillStyle c (shade col k.dark) *> D.fillRect c x (y + s * k.bottomY) s (s * k.bottomH)
    D.fillStyle c k.shine *> D.fillRect c (x + s * k.shineX) (y + s * k.shineY) (s * k.shineW) (s * k.shineH)
    innerFrame c x y s s k.edgeW (shade col k.edge)
  -- ベタ塗り（少し濃いふち取りつき）
  Flat k -> do
    D.fillStyle c col *> D.fillRect c x y s s
    innerFrame c x y s s (max k.edgeMin (s * k.edgeW)) (shade col k.edge)
  -- 左上が明るく右下が暗い、立体的な枠
  Retro k -> do
    let b = max k.bevelMin (s * k.bevel)
    -- 左上の明るい面
    D.fillStyle c (shade col k.light)
    poly [ x, y, x + s, y, x + s - b, y + b, x + b, y + b, x + b, y + s - b, x, y + s ]
    -- 右下の影の面
    D.fillStyle c (shade col k.dark)
    poly [ x + s, y, x + s, y + s, x, y + s, x + b, y + s - b, x + s - b, y + s - b, x + s - b, y + b ]
    -- 真ん中の平らな面
    D.fillStyle c col *> D.fillRect c (x + b) (y + b) (s - 2.0 * b) (s - 2.0 * b)
  -- 丸い濃淡と光
  Jelly k -> do
    -- 中心をずらした丸い濃淡で、ふくらんで見せる
    g <- D.radialGradient c (x + s * k.innerX) (y + s * k.innerY) (s * k.innerR) (x + s * k.outerX) (y + s * k.outerY) (s * k.outerR)
    D.addStop g 0.0 (shade col k.light)
    D.addStop g k.mid col
    D.addStop g 1.0 (shade col k.dark)
    D.fillGradient c g *> D.fillRect c x y s s
    D.fillStyle c k.shine
    D.beginPath c
    D.ellipse c (x + s * k.shineX) (y + s * k.shineY) (s * k.shineRX) (s * k.shineRY) k.shineTilt
    D.fill c
  -- 透ける中身とふち
  Glass k -> do
    -- 中身：いまの濃さに、さらに透け具合を掛けて塗り、濃さを戻す
    a <- D.getAlpha c
    D.alpha c (a * k.body) *> D.fillStyle c col *> D.fillRect c x y s s
    D.alpha c a
    -- ふちは透かさない
    let w = max k.edgeMin (s * k.edge)
    innerFrame c x y s s w col
    D.fillStyle c k.shine
    D.beginPath c
    -- 左上の三角の光
    D.moveTo c (x + w) (y + w)
    D.lineTo c (x + s * k.reach) (y + w)
    D.lineTo c (x + w) (y + s * k.reach)
    D.fill c
  where
  -- 点の並び [x0, y0, x1, y1, ...] を結んで塗る
  poly pts = do
    D.beginPath c
    forWithIndex_ (pairs pts) \i p -> if i == 0 then D.moveTo c p.x p.y else D.lineTo c p.x p.y
    D.fill c
  pairs pts = A.mapMaybe (\i -> { x: _, y: _ } <$> A.index pts (2 * i) <*> A.index pts (2 * i + 1)) (A.range 0 (A.length pts / 2 - 1))

-- | id から背景を探す（表に無ければ無地）
findBackground :: String -> Background
findBackground id = fromMaybe plainBg (A.find (\b -> b.id == id) backgrounds)

-- | 背景を要素に当てる（画面全体なら body、メニューの見本ならその枠）。
-- | scale：模様の大きさの倍率（見本は小さな枠なので、模様も小さくして柄が分かるように）
applyBackground :: String -> D.Element -> Number -> Effect Background
applyBackground id el scale = do
  let
    b = findBackground id
    -- CSS の値の中の「○px」を全部見つけて、scale 倍に書き換える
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

-- | 5マスのブロックに専用の色を使うか（使わなければ、4マスの7色から借りる）
pentoColorsRef :: Ref.Ref Boolean
pentoColorsRef = unsafePerformEffect (Ref.new true)

-- | 5マスのブロックだけに使う見た目（なければ4マスと同じ）
pentoSkinRef :: Ref.Ref (Maybe Skin)
pentoSkinRef = unsafePerformEffect (Ref.new Nothing)

-- | 5マスのブロックを別の色にするか
setPentoColors :: Boolean -> Effect Unit
setPentoColors on = Ref.write on pentoColorsRef

-- | 5マスのブロックの見た目を決める（Nothing なら4マスと同じ）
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
