-- | ブロックの見た目（スキン）。どれも1マスをすき間なく塗る。
-- | 追加したいときは { id, name, draw } をこの配列に足すだけ。
-- | draw は呼び出し側の globalAlpha を尊重する（ゴースト表示で薄く描くため）
module Blk.Skins (Skin, Draw, skins, skinById) where

import Prelude

import Data.Array as A
import Data.FoldableWithIndex (forWithIndex_)
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Blk.Canvas as C
import Blk.Color (shade)

-- | (ctx, x, y, 1マスの大きさ, 色) で1マスを描く
type Draw = C.Ctx -> Number -> Number -> Number -> String -> Effect Unit

type Skin = { id :: String, name :: String, draw :: Draw }

skins :: Array Skin
skins =
  [ { id: "gloss", name: "つやつや", draw: gloss }
  , { id: "flat", name: "フラット", draw: flat }
  , { id: "retro", name: "レトロ", draw: retro }
  , { id: "jelly", name: "ゼリー", draw: jelly }
  , { id: "glass", name: "ガラス", draw: glass }
  ]

skinById :: String -> Skin
skinById id = fromMaybe gl (A.find (\k -> k.id == id) skins)
  where
  gl = { id: "gloss", name: "つやつや", draw: gloss }

gloss :: Draw
gloss c x y s col = do
  C.fillStyle c col *> C.fillRect c x y s s
  C.fillStyle c (shade col 0.4) *> C.fillRect c x y s (s * 0.14)
  C.fillStyle c (shade col (-0.18)) *> C.fillRect c x (y + s * 0.82) s (s * 0.18)
  C.fillStyle c "rgba(255,255,255,.55)" *> C.fillRect c (x + s * 0.18) (y + s * 0.24) (s * 0.36) (s * 0.12)
  C.strokeStyle c (shade col (-0.22))
  C.lineWidth c 1.0
  C.strokeRect c (x + 0.5) (y + 0.5) (s - 1.0) (s - 1.0)

flat :: Draw
flat c x y s col = do
  C.fillStyle c col *> C.fillRect c x y s s
  let w = max 1.0 (s * 0.06)
  C.strokeStyle c (shade col (-0.15))
  C.lineWidth c w
  C.strokeRect c (x + w / 2.0) (y + w / 2.0) (s - w) (s - w)

retro :: Draw
retro c x y s col = do
  let b = max 1.0 (s * 0.17)
  -- 左上の明るい面
  C.fillStyle c (shade col 0.5)
  poly [ x, y, x + s, y, x + s - b, y + b, x + b, y + b, x + b, y + s - b, x, y + s ]
  -- 右下の影の面
  C.fillStyle c (shade col (-0.35))
  poly [ x + s, y, x + s, y + s, x, y + s, x + b, y + s - b, x + s - b, y + s - b, x + s - b, y + b ]
  C.fillStyle c col *> C.fillRect c (x + b) (y + b) (s - 2.0 * b) (s - 2.0 * b)
  where
  -- 点の並び [x0, y0, x1, y1, ...] を結んで塗る
  poly pts = do
    C.beginPath c
    forWithIndex_ (pairs pts) \i p -> if i == 0 then C.moveTo c p.x p.y else C.lineTo c p.x p.y
    C.fill c
  pairs pts = A.mapMaybe (\i -> { x: _, y: _ } <$> A.index pts (2 * i) <*> A.index pts (2 * i + 1)) (A.range 0 (A.length pts / 2 - 1))

jelly :: Draw
jelly c x y s col = do
  g <- C.radialGradient c (x + s * 0.35) (y + s * 0.3) (s * 0.05) (x + s * 0.5) (y + s * 0.5) (s * 0.75)
  C.addStop g 0.0 (shade col 0.6)
  C.addStop g 0.45 col
  C.addStop g 1.0 (shade col (-0.25))
  C.fillGradient c g *> C.fillRect c x y s s
  C.fillStyle c "rgba(255,255,255,.7)"
  C.beginPath c
  C.ellipse c (x + s * 0.32) (y + s * 0.27) (s * 0.13) (s * 0.08) (-0.5)
  C.fill c

glass :: Draw
glass c x y s col = do
  a <- C.getAlpha c
  C.alpha c (a * 0.5) *> C.fillStyle c col *> C.fillRect c x y s s
  C.alpha c a
  let w = max 1.0 (s * 0.09)
  C.strokeStyle c col *> C.lineWidth c w *> C.strokeRect c (x + w / 2.0) (y + w / 2.0) (s - w) (s - w)
  C.fillStyle c "rgba(255,255,255,.45)"
  C.beginPath c
  C.moveTo c (x + w) (y + w)
  C.lineTo c (x + s * 0.55) (y + w)
  C.lineTo c (x + w) (y + s * 0.55)
  C.fill c
