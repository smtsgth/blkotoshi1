-- | おじゃまを送ったときの演出。送った盤面から受け取る盤面へ飛ぶものを、画面に重ねた入れ物（#fxLayer）の中の
-- | 小さな部品（div）で表し、毎フレーム位置（transform）と濃さだけを変える。キャンバスに描かないので、
-- | 画面全体を描き直して写す手間がかからない（前は画面全体のキャンバスに描いていて、スマホの Firefox で重かった）。
-- | 種類を足すときは styles に1行足し、parts（部品を作る）と showShot（動かす）に書く。部品の見た目は style.css の .fxlayer
module Blk.AttackFx
  ( AttackFx
  , Rect
  , Shot
  , Parts
  , P
  , styles
  , maxShots
  , flyTime
  , trailLen
  , newAttackFx
  , clear
  , send
  , update
  , draw
  ) where

import Prelude

import Blk.Dom as D
import Data.Array as A
import Data.Foldable (for_, sequence_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Number (abs, atan2, pow, sqrt)
import Data.Traversable (for)
import Effect (Effect)
import Effect.Ref as Ref

-- | おじゃまを送る演出の種類の表（メニューの選択肢になる）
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

-- | 流れ星の尾の点の数
trailLen :: Int
trailLen = 16

-- | 盤面の画面上の位置（getBoundingClientRect と同じ形）
type Rect = { left :: Number, top :: Number, width :: Number, height :: Number }

-- | 画面上の点
type P = { x :: Number, y :: Number }

-- | 1つの弾の部品：head 光の玉、trail 流れ星の尾、ring 届いたときの輪、beam 光線（外側と芯）
type Parts = { head :: Array D.Element, trail :: Array D.Element, ring :: Array D.Element, beam :: Array D.Element }

-- | 飛んでいる弾1つ：種類・出発点 a・到着点 b・途中の点 mid・おじゃまの段数 n・経過と寿命・届いたときの処理・尾・部品
type Shot =
  { style :: String, a :: P, b :: P, mid :: P, n :: Int, t :: Number, life :: Number
  , hit :: Maybe (Effect Unit), trail :: Array P, parts :: Parts
  }

-- | 演出の入れ物：描く先の層（#fxLayer）と、いま飛んでいる弾の一覧
type AttackFx = { layer :: D.Element, shots :: Ref.Ref (Array Shot) }

-- | 演出の入れ物を作る
newAttackFx :: D.Element -> Effect AttackFx
newAttackFx layer = do
  shots <- Ref.new []
  pure { layer, shots }

-- | 全部消す
clear :: AttackFx -> Effect Unit
clear fx = do
  Ref.read fx.shots >>= traverse_ removeParts
  Ref.write [] fx.shots

-- | 弾の部品（画面の要素）を取り除く
removeParts :: Shot -> Effect Unit
removeParts s = traverse_ D.remove (s.parts.head <> s.parts.trail <> s.parts.ring <> s.parts.beam)

-- | 配列の各要素に処理を順に行う
traverse_ :: forall a. (a -> Effect Unit) -> Array a -> Effect Unit
traverse_ = flip for_

-- | 弾の大きさ（送った段数で大きくなる）
sizeOf :: Int -> Number
sizeOf n = 7.0 + toNumber (min n 8) * 2.2

-- | 部品を作る（出番まで見えないようにしておく）
parts :: D.Element -> String -> Number -> Effect Parts
parts layer style size = do
  let
    mk cls = do
      e <- D.appendDiv layer cls
      D.setStyle e "opacity" "0"
      pure e
    sized r e = D.setStyle e "width" (px (2.0 * r)) *> D.setStyle e "height" (px (2.0 * r)) *> pure e
  -- 先に作ったものが下になるので、尾 → 玉 の順に作る
  trail <- if style == "comet" then for (A.range 1 trailLen) \_ -> mk "dot" >>= sized size else pure []
  head <- if style == "beam" then pure [] else A.singleton <$> (mk "orb" >>= sized (size * 1.8))
  ring <- if style == "beam" then pure [] else A.singleton <$> mk "ring"
  beam <- if style == "beam" then for [ "beam out", "beam in" ] mk else pure []
  pure { head, trail, ring, beam }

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
    new <- for (A.range 0 (count - 1)) \k -> do
      ps <- parts fx.layer style (sizeOf n)
      pure
        { style, a, b, mid, n, t: -(toNumber k) * 70.0, life: if style == "beam" then 420.0 else flyTime
        , hit: if k == count - 1 then Just onHit else Nothing, trail: [], parts: ps
        }
    Ref.write (shots <> new) fx.shots

-- | 時間を進める（届いたら onHit を呼ぶ。終わった弾の部品は片づける）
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
    done s = s.t >= s.life + 220.0
  traverse_ removeParts (A.filter done next)
  Ref.write (A.filter (not <<< done) next) fx.shots
  sequence_ hits

-- | 部品を今の位置・濃さにする
draw :: AttackFx -> Effect Unit
draw fx = do
  shots <- Ref.read fx.shots
  updated <- for shots \s -> if s.t < 0.0 then pure s else showShot s
  -- 流れ星の尾を覚えておく（動かしている間に増えた弾は残す）
  Ref.modify_ (\now -> updated <> A.drop (A.length updated) now) fx.shots

-- | 弾の今の経過時間（t）に合わせて、部品の位置・透明度を更新する（種類ごとに動きが違う。t を進めるのは別の処理）
showShot :: Shot -> Effect Shot
showShot s
  | s.style == "beam" = do
      -- まっすぐな光線：一瞬で伸び、太さが増してから消える
      let
        size = sizeOf s.n
        grow = min 1.0 (s.t / 120.0)
        fade = if s.t > s.life then 0.0 else 1.0 - max 0.0 ((s.t - 120.0) / (s.life - 120.0))
        x = s.a.x + (s.b.x - s.a.x) * grow
        y = s.a.y + (s.b.y - s.a.y) * grow
      forWithIndex_ s.parts.beam \i e ->
        if i == 0 then line e s.a x y (size * 1.6) (0.45 * fade) else line e s.a x y (size * 0.45) (0.95 * fade)
      pure s
  | s.t > s.life = do
      -- 届いたあと：小さくはじける輪
      let
        q = (s.t - s.life) / 220.0
        bw = 3.0 * (1.0 - q) + 1.0
        r = sizeOf s.n * (1.0 + q * 2.5) + bw / 2.0
      traverse_ hide (s.parts.head <> s.parts.trail)
      for_ s.parts.ring \e -> do
        D.setStyle e "width" (px (2.0 * r))
        D.setStyle e "height" (px (2.0 * r))
        D.setStyle e "borderWidth" (px bw)
        D.setStyle e "transform" (translate (s.b.x - r) (s.b.y - r))
        D.setStyle e "opacity" (show (1.0 - q))
      pure s
  | otherwise = do
      let
        size = sizeOf s.n
        pt = bezier s.a s.mid s.b (ease (min 1.0 (s.t / s.life)))
        trail = if s.style == "comet" then A.takeEnd trailLen (A.snoc s.trail pt) else []
        len = toNumber (A.length trail)
      -- 流れ星：通った跡が尾になる（新しい点ほど大きく濃い）
      forWithIndex_ s.parts.trail \i e -> case A.index trail i of
        Just q -> do
          let k = toNumber (i + 1) / len
          D.setStyle e "transform" (translate (q.x - size) (q.y - size) <> " scale(" <> show k <> ")")
          D.setStyle e "opacity" (show (k * 0.6))
        Nothing -> hide e
      for_ s.parts.head \e -> do
        D.setStyle e "transform" (translate (pt.x - size * 1.8) (pt.y - size * 1.8))
        D.setStyle e "opacity" "1"
      pure s { trail = trail }

-- | a から (x, y) への線（端は丸い）。太さ w、濃さ alpha
line :: D.Element -> P -> Number -> Number -> Number -> Number -> Effect Unit
line e a x y w alpha = do
  let
    dx = x - a.x
    dy = y - a.y
  D.setStyle e "width" (px (sqrt (dx * dx + dy * dy) + w))
  D.setStyle e "height" (px w)
  D.setStyle e "transformOrigin" (px (w / 2.0) <> " " <> px (w / 2.0))
  D.setStyle e "transform" (translate (a.x - w / 2.0) (a.y - w / 2.0) <> " rotate(" <> show (atan2 dy dx) <> "rad)")
  D.setStyle e "opacity" (show alpha)

-- | 要素を見えなくする
hide :: D.Element -> Effect Unit
hide e = D.setStyle e "opacity" "0"

-- | 数を CSS の px にする
px :: Number -> String
px n = show n <> "px"

-- | CSS の translate の文字を作る
translate :: Number -> Number -> String
translate x y = "translate(" <> px x <> "," <> px y <> ")"

-- | 動きの緩急（はじめ速く、終わりゆっくり）
ease :: Number -> Number
ease p = 1.0 - pow (1.0 - p) 3.0

-- | 3点の曲線（弾の軌道）上の、割合 t の点
bezier :: P -> P -> P -> Number -> P
bezier a m b t =
  let
    u = 1.0 - t
  in
    { x: u * u * a.x + 2.0 * u * t * m.x + t * t * b.x, y: u * u * a.y + 2.0 * u * t * m.y + t * t * b.y }
