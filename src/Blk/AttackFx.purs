-- | おじゃまを送ったときの演出。画面全体に重ねたキャンバスに、送った盤面から受け取る盤面へ飛ぶものを描く。
-- | 種類を足すときは styles に1行足し、draw の中に描き方を書く
module Blk.AttackFx
  ( AttackFx
  , Rect
  , Shot
  , P
  , styles
  , maxShots
  , flyTime
  , newAttackFx
  , resize
  , clear
  , send
  , update
  , draw
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (sequence_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Number (abs, pow)
import Effect (Effect)
import Effect.Ref as Ref
import Blk.Canvas as C
import Blk.Themes (Theme)

styles :: Array { id :: String, name :: String }
styles =
  [ { id: "none", name: "なし" }
  , { id: "text", name: "文字だけ" }
  , { id: "orb", name: "光の玉" }
  , { id: "comet", name: "流れ星" }
  , { id: "beam", name: "ビーム" }
  ]

-- | 同時に飛ばす数の上限（重くならないように）
maxShots :: Int
maxShots = 40

-- | 飛ぶ時間(ms)
flyTime :: Number
flyTime = 520.0

-- | 盤面の画面上の位置（getBoundingClientRect と同じ形）
type Rect = { left :: Number, top :: Number, width :: Number, height :: Number }

type P = { x :: Number, y :: Number }

type Shot =
  { style :: String, a :: P, b :: P, mid :: P, n :: Int, t :: Number, life :: Number
  , hit :: Maybe (Effect Unit), trail :: Array P
  }

-- | blank：何も描いていない（何も飛んでいなければ、毎回消し直さなくてよい）
type AttackFx = { cv :: C.Canvas, view :: Ref.Ref { ctx :: C.Ctx, w :: Number, h :: Number }, shots :: Ref.Ref (Array Shot), blank :: Ref.Ref Boolean }

newAttackFx :: C.Canvas -> Effect AttackFx
newAttackFx cv = do
  v <- C.fitWindow cv
  view <- Ref.new v
  shots <- Ref.new []
  blank <- Ref.new true
  C.setShown cv false
  pure { cv, view, shots, blank }

resize :: AttackFx -> Effect Unit
resize fx = C.fitWindow fx.cv >>= flip Ref.write fx.view

clear :: AttackFx -> Effect Unit
clear fx = do
  Ref.write [] fx.shots
  Ref.write true fx.blank
  C.setShown fx.cv false
  v <- Ref.read fx.view
  C.clearRect v.ctx 0.0 0.0 v.w v.h

-- | 送る。onHit は届いたときに呼ばれる
send :: AttackFx -> String -> Rect -> Rect -> Int -> Effect Unit -> Effect Unit
send fx style from to n onHit = do
  shots <- Ref.read fx.shots
  if style == "none" || style == "text" || A.length shots >= maxShots then when (style /= "none") onHit
  else do
    let
      a = { x: from.left + from.width / 2.0, y: from.top + from.height * 0.45 }
      b = { x: to.left + to.width / 2.0, y: to.top + to.height * 0.45 }
      -- 弧を描いて飛ぶよう、途中の点を横にずらす
      mid = { x: (a.x + b.x) / 2.0 + (b.y - a.y) * 0.25, y: (a.y + b.y) / 2.0 - abs (b.x - a.x) * 0.25 - 40.0 }
      count = if style == "orb" then min n 6 else 1
      shot k =
        { style, a, b, mid, n, t: -(toNumber k) * 70.0, life: if style == "beam" then 420.0 else flyTime
        , hit: if k == count - 1 then Just onHit else Nothing, trail: []
        }
    Ref.write (shots <> map shot (A.range 0 (count - 1))) fx.shots

-- | 時間を進める（届いたら onHit を呼ぶ）
update :: AttackFx -> Number -> Effect Unit
update fx dt = do
  shots <- Ref.read fx.shots
  let
    moved = map (\s -> s { t = s.t + dt }) shots
    arrived s = case s.hit of
      Just _ -> s.t >= (if s.style == "beam" then 120.0 else s.life)
      Nothing -> false
    hits = A.mapMaybe (\s -> if arrived s then s.hit else Nothing) moved
    next = map (\s -> if arrived s then s { hit = Nothing } else s) moved
  Ref.write (A.filter (\s -> s.t < s.life + 220.0) next) fx.shots
  sequence_ hits

draw :: AttackFx -> Theme -> Effect Unit
draw fx theme = do
  shots0 <- Ref.read fx.shots
  blank <- Ref.read fx.blank
  unless (blank && A.null shots0) (drawShots fx theme)

drawShots :: AttackFx -> Theme -> Effect Unit
drawShots fx theme = do
  v <- Ref.read fx.view
  let c = v.ctx
  C.clearRect c 0.0 0.0 v.w v.h
  shots <- Ref.read fx.shots
  Ref.write (A.null shots) fx.blank
  C.setShown fx.cv (not (A.null shots))
  updated <- for shots \s ->
    if s.t < 0.0 then pure s
    else do
      let
        p = min 1.0 (s.t / s.life)
        size = 7.0 + toNumber (min s.n 8) * 2.2
      if s.style == "beam" then do
        -- まっすぐな光線：一瞬で伸び、太さが増してから消える
        let
          grow = min 1.0 (s.t / 120.0)
          fade = if s.t > s.life then 0.0 else 1.0 - max 0.0 ((s.t - 120.0) / (s.life - 120.0))
          x = s.a.x + (s.b.x - s.a.x) * grow
          y = s.a.y + (s.b.y - s.a.y) * grow
        C.lineCap c "round"
        C.alpha c (0.45 * fade)
        C.strokeStyle c theme.acc
        C.lineWidth c (size * 1.6)
        line c s.a x y
        C.alpha c (0.95 * fade)
        C.strokeStyle c "#fff"
        C.lineWidth c (size * 0.45)
        line c s.a x y
        C.alpha c 1.0
        pure s
      else if s.t > s.life then do
        -- 届いたあと：小さくはじける輪
        let q = (s.t - s.life) / 220.0
        C.alpha c (1.0 - q)
        C.strokeStyle c theme.acc
        C.lineWidth c (3.0 * (1.0 - q) + 1.0)
        C.beginPath c
        C.circle c s.b.x s.b.y (size * (1.0 + q * 2.5))
        C.stroke c
        C.alpha c 1.0
        pure s
      else do
        let pt = bezier s.a s.mid s.b (ease p)
        s' <-
          if s.style == "comet" then do
            -- 流れ星：通った跡が尾になる
            let trail = A.takeEnd 16 (A.snoc s.trail pt)
            forWithIndex_ trail \i q -> do
              let k = toNumber (i + 1) / toNumber (A.length trail)
              C.alpha c (k * 0.6)
              C.fillStyle c theme.acc
              C.beginPath c
              C.circle c q.x q.y (size * k)
              C.fill c
            C.alpha c 1.0
            pure s { trail = trail }
          else pure s
        glow c pt.x pt.y size theme.acc
        pure s'
  -- 流れ星の尾を覚えておく（描いている間に増えた弾は残す）
  Ref.modify_ (\now -> updated <> A.drop (A.length updated) now) fx.shots
  where
  for xs f = A.foldM (\acc x -> A.snoc acc <$> f x) [] xs

line :: C.Ctx -> P -> Number -> Number -> Effect Unit
line c a x y = C.beginPath c *> C.moveTo c a.x a.y *> C.lineTo c x y *> C.stroke c

ease :: Number -> Number
ease p = 1.0 - pow (1.0 - p) 3.0

bezier :: P -> P -> P -> Number -> P
bezier a m b t =
  let
    u = 1.0 - t
  in
    { x: u * u * a.x + 2.0 * u * t * m.x + t * t * b.x, y: u * u * a.y + 2.0 * u * t * m.y + t * t * b.y }

glow :: C.Ctx -> Number -> Number -> Number -> String -> Effect Unit
glow c x y r color = do
  g <- C.radialGradient c x y 0.0 x y (r * 1.8)
  C.addStop g 0.0 "#fff"
  C.addStop g 0.35 color
  C.addStop g 1.0 "rgba(255,255,255,0)"
  C.fillGradient c g
  C.beginPath c
  C.circle c x y (r * 1.8)
  C.fill c

