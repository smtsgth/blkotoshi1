-- | 盤面の演出。盤面1つごとに Fx を1つ持つ。位置や大きさはマス単位で持ち、描くときに拡大する。
-- | opts は設定への参照（Ref）なので、途中でオン・オフしてもすぐ反映される
-- | 後半は、おじゃまを送ったときに盤面から盤面へ飛ぶ演出（AttackFx。キャンバスではなく #fxLayer の div を動かす）。
-- | 演出の強さ・長さ・色・形の値は Blk.Data.Look にある
module Blk.Effects
  ( module Exports -- 演出の表（Tier・tiers・fxOptions・attackShake・gravity・attackStyles）
  , FxOpts
  , Fx
  , State
  , Item
  , Kind
  , busy
  , defaultFx
  , setOpt
  , getOpt
  , newFx
  , setOnCallout
  , onLock
  , sent
  , hit
  , onGarbage
  , say
  , update
  , offset
  , draw
  , clearTextCache
  , AttackFx
  , Shot
  , Parts
  , Point
  , newAttackFx
  , clearShots
  , sendShot
  , updateShots
  , drawShots
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (for_, maximum, minimum, sequence_, traverse_)
import Data.Int (ceil, floor, toNumber)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (abs, cos, pi, sin, atan2, pow, sqrt)
import Effect (Effect)
import Effect.Random (random)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object as O
import Data.Traversable (for)
import Blk.Data.Text as Tx
import Blk.Dom as D
import Blk.Engine (LockInfo, Pt, tetrisLines, tetro)
import Blk.Data.Look (Tier, attackShake, attackStyles, fxOptions, gravity, tiers) as Exports
import Blk.Data.Look
  ( Tier, arc, beamLines, beamMs, burstMs, burstRing, confettiFall, confettiLook, confettiMove, confettiSway, debrisMs, dotLook
  , dotMove, easePow, flashLook, flyTime, glowLook, gravity, headScale, landLook, launchAt, lifeMs, maxAttackLines, maxItems, maxShots, orbs
  , ringLook, shakeKicks, shakeMs, shotLook, single, starLook, starMove, sweepLook, textCacheMax, textLook, textOutline, textScale, textStack
  , tiers, trailLook )
import Blk.Look (Theme, colorOf, fillStar, innerFrame)
import Blk.Settings (px, upTo)

-- ===== 盤面の演出 =====

-- | 演出の設定（メニューのオン・オフ）。atkShake はおじゃまのときの揺れの強さ
type FxOpts = { flash :: Boolean, particles :: Boolean, shake :: Boolean, text :: Boolean, vibe :: Boolean, atkShake :: Number }

-- | 演出の設定 o から、k の項目（flash・particles・shake・text・vibe）のオン・オフを読む
getOpt :: String -> FxOpts -> Boolean
getOpt k o = case k of
  "flash" -> o.flash
  "particles" -> o.particles
  "shake" -> o.shake
  "text" -> o.text
  "vibe" -> o.vibe
  _ -> false

-- | 演出の設定 o の k の項目を v にした新しい設定を返す
setOpt :: String -> Boolean -> FxOpts -> FxOpts
setOpt k v o = case k of
  "flash" -> o { flash = v }
  "particles" -> o { particles = v }
  "shake" -> o { shake = v }
  "text" -> o { text = v }
  "vibe" -> o { vibe = v }
  _ -> o

-- | 初めのときの設定。動きを減らす設定の端末（reduce）では、粒とゆれを控える
defaultFx :: Boolean -> FxOpts
defaultFx reduce = { flash: true, particles: not reduce, shake: not reduce, text: true, vibe: true, atkShake: if reduce then 0.0 else 1.0 }

-- 演出の部品の中身（場所 x・y は盤面の左上からのマス、速さ vx・vy は1秒に進むマス）

-- | はじける粒（kind：色を借りるブロックの種類）
type DotInfo = { kind :: String, x :: Number, y :: Number, vx :: Number, vy :: Number }

-- | きらめき（size：いちばんふくらんだときの大きさ(マス)。のぼるだけなので、横の速さは無い）
type StarInfo = { x :: Number, y :: Number, vy :: Number, size :: Number }

-- | 紙吹雪（kind：粒と同じ、rot：向き、vr：回る速さ(1秒あたり)、phase：横にゆれる始まりのずれ）
type ConfettiInfo = { kind :: String, x :: Number, y :: Number, vx :: Number, vy :: Number, rot :: Number, vr :: Number, phase :: Number }

-- | 文字（acc：テーマの強調色か、size：大きさの倍率、pop：弾ませるか、lift：上へずらした量(マス)。場所は持たず、盤面の決まった高さから浮き上がる）
type TextInfo = { text :: String, acc :: Boolean, size :: Number, pop :: Boolean, lift :: Number }

-- | 演出の部品の種類：置いた光・行の光・光の帯・輪・全体の光・粒・きらめき・紙吹雪・文字
data Kind
  = Land (Array Pt)
  | RowFlash (Array Int) Tier
  | Sweep Number Number -- 上端・下端の行
  | Ring (Maybe Number) Boolean -- 中心の行（Nothing は盤面の真ん中）・大きい輪か
  | Glow
  | Dot DotInfo
  | Star StarInfo
  | Conf ConfettiInfo
  | Text TextInfo

-- | 演出1つ分。t：経過時間、life：寿命、k：種類。t が life に達したら消える
type Item = { t :: Number, life :: Number, k :: Kind }

-- | 演出の状態：いま出ているもの（items）と、盤面のゆれの残り時間・強さ
type State = { items :: Array Item, shakeT :: Number, shakeMag :: Number }

-- | 盤面1つぶんの演出の入れ物。opts：設定、st：状態、callout：消した行数・連続を知らせる先
type Fx = { opts :: Ref.Ref FxOpts, st :: Ref.Ref State, callout :: Ref.Ref (Int -> Int -> Effect Unit) }

-- | 空の演出の入れ物を作る
newFx :: Ref.Ref FxOpts -> Effect Fx
newFx opts = do
  st <- Ref.new { items: [], shakeT: 0.0, shakeMag: 0.0 }
  callout <- Ref.new (\_ _ -> pure unit)
  pure { opts, st, callout }

-- | 消した行数と連続回数を知らせる先（表示は画面側に任せる）
setOnCallout :: Fx -> (Int -> Int -> Effect Unit) -> Effect Unit
setOnCallout fx f = Ref.write f fx.callout

-- | 演出を1つ足す
push :: Fx -> Item -> Effect Unit
push fx it = Ref.modify_ (\s -> s { items = A.snoc s.items it }) fx.st

-- | 経過0の演出を作る
item :: Number -> Kind -> Item
item life k = { t: 0.0, life, k }

-- | 配列からランダムに1つ選ぶ（空なら d）
pick :: forall a. a -> Array a -> Effect a
pick d xs = do
  u <- random
  pure (fromMaybe d (A.index xs (floor (u * toNumber (A.length xs)))))

-- | ブロックを置いたとき
onLock :: Fx -> LockInfo -> Effect Unit
onLock fx info = do
  o <- Ref.read fx.opts
  when o.flash $ push fx (item lifeMs.land (Land info.cells))
  -- 一気に落としたときは、盤面を少し揺らす
  when info.hard $ kick fx shakeKicks.hard
  when (info.cleared > 0) do
    let
      -- 消した行数に合わせた演出の強さ（tiers の表）
      tier = fromMaybe single (A.index tiers (min info.cleared (A.length tiers) - 1))
      width = toNumber (fromMaybe 0 (A.length <$> A.head info.colors)) -- 盤面の幅（消えた行の中身の長さ）
      -- 消えた行の、いちばん上と下（マス）
      top = toNumber (fromMaybe 0 (minimum info.rows))
      bottom = toNumber (fromMaybe 0 (maximum info.rows) + 1)
      mid = (top + bottom) / 2.0
    -- いま出ている演出の数（光などを足す前に数える）
    n <- A.length <<< _.items <$> Ref.read fx.st
    when o.flash do
      push fx (item tier.life (RowFlash info.rows tier))
      when tier.sweep $ push fx (item lifeMs.sweep (Sweep top bottom))
      when tier.ring $ push fx (item lifeMs.ring (Ring (Just mid) (info.cleared >= tetrisLines)))
      when (tier.glow > 0.0) $ push fx (item tier.glow Glow)
    -- 出ている演出が多すぎるときは、粒を足さない
    when (o.particles && n < maxItems) (scatter fx info tier width top bottom)
    -- 消した行数と連続回数は、盤面の外（横）に出す
    when o.text do
      f <- Ref.read fx.callout
      f info.cleared info.combo
    kick fx tier.shake

-- | 行を消したときの粒を足す：かけら・きらめき・紙ふぶき（数と速さは tier。width：盤面の幅、top・bottom：消えた行の上端と下端。マス）
scatter :: Fx -> LockInfo -> Tier -> Number -> Number -> Number -> Effect Unit
scatter fx info tier width top bottom = do
  -- かけら：消えたマスごとに、そのブロックの色で飛び散る（4行以上なら、いろいろな色）。a・b・c は乱数で、向きと寿命をばらす
  let rainbow = info.cleared >= tetrisLines
  forWithIndex_ info.rows \ri y ->
    forWithIndex_ (fromMaybe [] (A.index info.colors ri)) \x kind ->
      for_ (upTo 1 tier.dots) \_ -> do
        t <- if rainbow then pick "I" tetro else pure kind
        a <- random
        b <- random
        c <- random
        push fx (item (debrisMs.dot + c * debrisMs.dotVar * tier.speed) (Dot { kind: t, x: toNumber x + 0.5, y: toNumber y + 0.5, vx: (a - 0.5) * dotMove.vx * tier.speed, vy: (-b * dotMove.vy - dotMove.lift) * tier.speed }))
  -- きらめき：消えた行のあたりから、ゆっくりのぼる
  for_ (upTo 1 tier.stars) \_ -> do
    a <- random
    b <- random
    -- a：横の位置、b：消えた行の中の高さ、c：のぼる速さ、d：大きさ、e：寿命
    c <- random
    d <- random
    e <- random
    push fx (item (debrisMs.star + e * debrisMs.starVar) (Star { x: a * width, y: top + b * (bottom - top), vy: -starMove.rise - c * starMove.riseVar, size: starMove.size + d * starMove.sizeVar }))
  -- 紙ふぶき：盤面の上から舞い落ちる
  for_ (upTo 1 tier.confetti) \_ -> do
    -- a：横の位置、b：出始めの高さ、c：横の速さ、d：落ちる速さ、e：向き、f：回る速さ、g：揺れの位相、h：寿命
    t <- pick "I" tetro
    a <- random
    b <- random
    c <- random
    d <- random
    e <- random
    f <- random
    g <- random
    h <- random
    push fx (item (debrisMs.confetti + h * debrisMs.confettiVar) (Conf { kind: t, x: a * width, y: -confettiMove.drop - b * confettiMove.dropVar, vx: (c - 0.5) * confettiMove.vx, vy: confettiMove.vy + d * confettiMove.vyVar, rot: e * confettiMove.rot, vr: (f - 0.5) * confettiMove.spin, phase: g * confettiMove.phase }))

-- | おじゃまを送ったとき（送った側）
sent :: Fx -> Int -> String -> Effect Unit
sent fx n to = say fx (Tx.board.sentTo to n) true textScale.sent true

-- | おじゃまが届いたとき（受け取った側）
hit :: Fx -> Int -> Effect Unit
hit fx n = do
  o <- Ref.read fx.opts
  when o.flash $ push fx (item lifeMs.hit (Ring Nothing (n >= tetrisLines)))
  kick fx ((shakeKicks.hit + toNumber (min n maxAttackLines) * shakeKicks.perLine) * o.atkShake)

-- | おじゃまがせり上がったとき
onGarbage :: Fx -> Int -> Effect Unit
onGarbage fx n = do
  o <- Ref.read fx.opts
  kick fx (shakeKicks.rise * o.atkShake)
  when o.text $ say fx (Tx.board.garbage n) true textScale.garbage false

-- | 文字を出す。acc：テーマの強調色にするか、size：文字の大きさの倍率、pop：弾ませるか。
-- | 重ならないよう、前の文字を上へずらす。同時に出す数は textStack.max まで（超えたら古いものから消す）
say :: Fx -> String -> Boolean -> Number -> Boolean -> Effect Unit
say fx text acc size pop = Ref.read fx.opts >>= \o -> when o.text do
  Ref.modify_
    ( \s ->
        let
          -- 前からある文字を、新しい文字のぶん上へずらす
          lifted = map (\it -> case it.k of
            Text tx -> it { k = Text tx { lift = tx.lift + textStack.gap * size } }
            _ -> it) s.items
          -- いちばん古い文字の場所と、出ている文字の数
          texts = A.findIndex isText lifted
          count = A.length (A.filter isText lifted)
          -- textStack.max 個を超えるときは、いちばん古い文字を消す
          trimmed = if count >= textStack.max then fromMaybe lifted (texts >>= \i -> A.deleteAt i lifted) else lifted
        in
          -- 新しい文字は、いちばん後ろ（手前）に足す
          s { items = A.snoc trimmed (item lifeMs.text (Text { text, acc, size, pop, lift: 0.0 })) }
    )
    fx.st
  where
  isText it = case it.k of
    Text _ -> true
    _ -> false

-- | 揺らす（強いゆれほど長く）
kick :: Fx -> Number -> Effect Unit
kick fx m = Ref.read fx.opts >>= \o -> when (o.shake && m /= 0.0) $
  Ref.modify_ (\s -> s { shakeMag = max (if s.shakeT > 0.0 then s.shakeMag else 0.0) m, shakeT = shakeMs.base + m * shakeMs.per }) fx.st

-- | 時間を進める
update :: Fx -> Number -> Effect Unit
update fx dt = Ref.modify_ step fx.st
  where
  sec = dt / 1000.0
  -- 揺れの残り時間を減らし、寿命の過ぎた演出を捨てる
  step s = s { shakeT = max 0.0 (s.shakeT - dt), items = A.filter (\it -> it.t < it.life) (map move s.items) }
  move it0 =
    let
      it = it0 { t = it0.t + dt }
    in
      case it.k of
        -- かけら：重力で落ちる
        Dot d -> let vy = d.vy + gravity * sec in it { k = Dot d { vy = vy, x = d.x + d.vx * sec, y = d.y + vy * sec } }
        -- きらめき：同じ速さでのぼる
        Star d -> it { k = Star d { y = d.y + d.vy * sec } }
        Conf d ->
          -- ゆっくり舞い落ちる
          let
            vy = min (d.vy + confettiFall.accel * sec) confettiFall.max
          in
            it { k = Conf d { vy = vy, x = d.x + (d.vx + sin (it.t / confettiSway.ms + d.phase) * confettiSway.width) * sec, y = d.y + vy * sec, rot = d.rot + d.vr * sec } }
        _ -> it

-- | 演出が動いているか（止まっていれば、盤面を描き直さなくてよい）
busy :: Fx -> Effect Boolean
busy fx = Ref.read fx.st <#> \s -> not (A.null s.items) || s.shakeT > 0.0

-- | ゆれで盤面をずらす量(px)
offset :: Fx -> Number -> Effect { x :: Number, y :: Number }
offset fx cell = do
  s <- Ref.read fx.st
  o <- Ref.read fx.opts
  if not o.shake || s.shakeT <= 0.0 then pure { x: 0.0, y: 0.0 }
  else do
    let m = s.shakeMag * cell * min 1.0 (s.shakeT / shakeMs.base)
    a <- random
    b <- random
    pure { x: (a - 0.5) * 2.0 * m, y: (b - 0.5) * 2.0 * m }

-- | 描く先：キャンバス、1マスの大きさ(px)、テーマ、盤面のマス数
type Board = { c :: D.Ctx, cell :: Number, theme :: Theme, cols :: Number, rows :: Number }

-- | いま出ている演出を盤面の上に描く（cell：1マスの大きさ(px)、colsI・rowsI：盤面のマス数）。
-- | 濃さ（alpha）は、種類ごとの描き方がそれぞれ始めに決める（1つごとに元へ戻さない。終わったあとは、呼ぶ側の D.restore で戻る）
draw :: Fx -> D.Ctx -> Number -> Theme -> Int -> Int -> Effect Unit
draw fx c cell theme colsI rowsI = do
  s <- Ref.read fx.st
  -- 古いものから順に描く（後のものが手前になる）
  for_ s.items \it -> drawItem it (it.t / it.life)
  where
  -- 描く関数に渡す、盤面のようす
  board = { c, cell, theme, cols: toNumber colsI, rows: toNumber rowsI }
  -- 種類ごとの描き方に分ける。p：始まってから終わるまでの進み具合（0〜1）
  drawItem it p = case it.k of
    RowFlash ys tier -> drawRowFlash board ys tier p
    Sweep top bottom -> drawSweep board top bottom p
    Ring y big -> drawRing board y big p
    Glow -> drawGlow board p
    Star d -> drawStar board d p
    Conf d -> drawConfetti board d p
    Land cells -> drawLand board cells p
    Dot d -> drawDot board d p
    Text d -> drawText board d it.t p

-- 以下は種類ごとの描き方（p は寿命のうち経った割合 0〜1）

-- | 消えた行が光る（2行以上は中央から上下に広がる）
drawRowFlash :: Board -> Array Int -> Tier -> Number -> Effect Unit
drawRowFlash { c, cell, theme, cols } ys tier p = do
  D.alpha c (flashLook.alpha * (1.0 - p))
  D.fillStyle c (if tier.acc then theme.acc else flashLook.color)
  let h = if tier.beam then cell * (flashLook.from + flashLook.grow * min 1.0 (p * flashLook.speed)) else cell
  for_ ys \y -> D.fillRect c 0.0 (toNumber y * cell + (cell - h) / 2.0) (cols * cell) h
  when tier.acc do
    -- 中心は白く
    D.fillStyle c flashLook.color
    for_ ys \y -> D.fillRect c 0.0 (toNumber y * cell + cell * flashLook.coreY) (cols * cell) (cell * flashLook.coreH)

-- | 光の帯が左から右へ横切る（top〜bottom の行）
drawSweep :: Board -> Number -> Number -> Number -> Effect Unit
drawSweep { c, cell, cols } top bottom p = do
  let
    -- x：帯の真ん中（p が 0→1 で、左の外から右の外まで動く）、w：真ん中から端までの幅
    x = (p * sweepLook.span - sweepLook.lead) * cols * cell
    w = cell * sweepLook.width
  -- 真ん中が明るく、両端が透ける、横向きの濃淡
  g <- D.linearGradient c (x - w) 0.0 (x + w) 0.0
  D.addStop g 0.0 sweepLook.edge
  D.addStop g 0.5 sweepLook.center
  D.addStop g 1.0 sweepLook.edge
  D.alpha c 1.0
  D.fillGradient c g
  D.fillRect c (x - w) (top * cell) (w * 2.0) ((bottom - top) * cell)

-- | 広がる衝撃波の輪（y は中心の行、Nothing は盤面の真ん中）
drawRing :: Board -> Maybe Number -> Boolean -> Number -> Effect Unit
drawRing { c, cell, theme, cols, rows } y big p = do
  let r = (ringLook.from + p * cols * (if big then ringLook.growBig else ringLook.grow)) * cell
  D.alpha c (1.0 - p)
  D.strokeStyle c theme.acc
  D.lineWidth c (max 1.0 (cell * (if big then ringLook.lineBig else ringLook.line) * (1.0 - p)))
  D.beginPath c
  D.circle c (cols * cell / 2.0) (fromMaybe (rows / 2.0) y * cell) r
  D.stroke c

-- | 盤面全体がふわっと光り、縁が輝く
drawGlow :: Board -> Number -> Effect Unit
drawGlow { c, cell, theme, cols, rows } p = do
  D.alpha c (glowLook.alpha * (1.0 - p))
  D.fillStyle c theme.acc
  D.fillRect c 0.0 0.0 (cols * cell) (rows * cell)
  D.alpha c (1.0 - p)
  innerFrame c 0.0 0.0 (cols * cell) (rows * cell) (cell * glowLook.edge * (1.0 - p)) theme.acc

-- | 4つ角のきらめき
drawStar :: Board -> StarInfo -> Number -> Effect Unit
drawStar { c, cell } d p = do
  D.fillStyle c starLook.color
  D.alpha c starLook.alpha
  fillStar c (d.x * cell) (d.y * cell) (d.size * cell * sin (pi * p)) -- 大きさは、出てから消えるまでに、ふくらんでしぼむ

-- | 紙吹雪
drawConfetti :: Board -> ConfettiInfo -> Number -> Effect Unit
drawConfetti { c, cell, theme } d p = do
  D.save c
  D.alpha c (if p > confettiLook.fadeFrom then (1.0 - p) / confettiLook.fadeLen else 1.0)
  D.translate c (d.x * cell) (d.y * cell)
  D.rotate c d.rot
  D.fillStyle c (fromMaybe confettiLook.color (O.lookup d.kind theme.blocks))
  let k = abs (cos (d.rot * confettiLook.flip))
  D.fillRect c (-cell * confettiLook.halfW) (-cell * confettiLook.halfH * k - confettiLook.offsetY) (cell * confettiLook.w) (cell * confettiLook.h * k + confettiLook.minH)
  D.restore c

-- | 置いたブロックが光る
drawLand :: Board -> Array Pt -> Number -> Effect Unit
drawLand { c, cell } cells p = do
  D.alpha c 1.0
  D.fillStyle c ("rgba(" <> landLook.rgb <> "," <> show (landLook.alpha * (1.0 - p)) <> ")")
  for_ cells \pt -> when (pt.y >= 0) $ D.fillRect c (toNumber pt.x * cell) (toNumber pt.y * cell) cell cell

-- | はじける粒（盤面の外へ飛び出したものは見えないので描かない）
drawDot :: Board -> DotInfo -> Number -> Effect Unit
drawDot { c, cell, theme, cols, rows } d p = when (near d.x cols && near d.y rows) do
  let sz = cell * dotLook.size * (1.0 - p * dotLook.shrink)
  D.alpha c (1.0 - p * p)
  col <- colorOf theme d.kind
  D.fillStyle c col
  D.fillRect c (d.x * cell - sz / 2.0) (d.y * cell - sz / 2.0) sz sz
  where
  -- 盤面の端（0〜size）から dotLook.margin マスより外に出ていないか
  near v size = v > -dotLook.margin && v < size + dotLook.margin

-- | 浮き上がる文字（t は出てからの時間(ms)）
drawText :: Board -> TextInfo -> Number -> Number -> Effect Unit
drawText { c, cell, theme, cols, rows } d t p = do
  let
    px = max textLook.minPx (cell * textLook.size * d.size)
    y = (rows * textLook.y - d.lift - p * textLook.rise) * cell
    -- 弾む文字：大きく出て、少し縮んでから元の大きさに落ち着く
    k =
      if not d.pop then 1.0
      else if t < textLook.popMs then textLook.popFrom - textLook.popDrop * (t / textLook.popMs)
      else if t < textLook.settleMs then textLook.settleFrom + textLook.settleRise * ((t - textLook.popMs) / textLook.settleLen)
      else 1.0
    cx = cols * cell / 2.0
  -- 縁取りした文字を描くのは重いので、作り置きの絵を写す
  spr <- textSprite d.text px (if d.acc then theme.acc else theme.ink)
  D.save c
  D.translate c cx y
  D.scale c k k
  -- fadeFrom までは濃いまま、そのあと薄くする（p は出てからの割合 0〜1）
  D.alpha c (if p < textLook.fadeFrom then 1.0 else (1.0 - p) / textLook.fadeLen)
  D.drawImage c spr.img (-spr.w / 2.0) (-spr.h / 2.0) spr.w spr.h
  D.restore c

-- ===== 文字の絵の作り置き =====
-- 縁取りした文字は描くのが重い（とくに Firefox）ので、同じ文字・大きさ・色は1回だけ描いて、あとは写す

-- | 作り置きした文字の絵と、その大きさ
type TextSprite = { img :: D.Image, w :: Number, h :: Number }

-- | 作り置きした文字の絵の入れ物（鍵＝文字・大きさ・色・画素倍率）
textSprites :: Ref.Ref (O.Object TextSprite)
textSprites = unsafePerformEffect (Ref.new O.empty)

-- | 文字の幅を測るための小さなキャンバス（最初に使うときに作る）
measurer :: Ref.Ref (Maybe D.Ctx)
measurer = unsafePerformEffect (Ref.new Nothing)

-- | 文字の読み込みが終わったときなどに捨てる（前の字体で作った絵を使わないように）
clearTextCache :: Effect Unit
clearTextCache = Ref.write O.empty textSprites

-- | 文字の絵を返す（あれば使い回し、なければ縁取りして描いて作り置き）
textSprite :: String -> Number -> String -> Effect TextSprite
textSprite text px color = do
  d <- D.pixelRatio
  -- 同じ文字・大きさ・色・画素の倍率なら、同じ絵を使える
  let key = text <> "|" <> show px <> "|" <> color <> "|" <> show d
  cache <- Ref.read textSprites
  case O.lookup key cache of
    Just s -> pure s
    Nothing -> do
      -- 文字の幅を測るためのキャンバス（1つを使い回す）
      -- 絵の大きさを決めるため、先に文字の幅を測る
      m <- Ref.read measurer >>= case _ of
        Just ctx -> pure ctx
        Nothing -> do
          l <- D.layer 1.0 1.0
          Ref.write (Just l.ctx) measurer
          pure l.ctx
      D.font m (D.roundedFont px)
      tw <- D.measure m text
      let
        -- 縁の太さと、縁まで入る絵の大きさ
        lw = px * textOutline.width
        w = toNumber (ceil (tw + lw + textOutline.pad))
        h = toNumber (ceil (px * textOutline.line + lw))
      sp <- D.layer w h
      let c = sp.ctx
      D.font c (D.roundedFont px)
      D.textAlign c "center"
      D.textBaseline c "middle"
      -- 縁を先に描いて、その上に文字を塗る
      D.lineJoin c "round"
      D.lineWidth c lw
      D.strokeStyle c textOutline.color
      D.strokeText c text (w / 2.0) (h / 2.0)
      D.fillStyle c color
      D.fillText c text (w / 2.0) (h / 2.0)
      let s = { img: sp.img, w, h }
      -- たまりすぎたら、全部捨ててためなおす
      Ref.write (O.insert key s (if O.size cache > textCacheMax then O.empty else cache)) textSprites
      pure s

-- ===== おじゃまを送る演出 =====
-- 送った盤面から受け取る盤面へ飛ぶものを、画面に重ねた入れ物（#fxLayer）の中の
-- 小さな部品（div）で表し、毎フレーム位置（transform）と濃さだけを変える。キャンバスに描かないので、
-- 画面全体を描き直して写す手間がかからない（前は画面全体のキャンバスに描いていて、スマホの Firefox で重かった）。
-- 種類を足すときは Blk.Data.Look の attackStyles に1行足し、newParts（部品を作る）と showShot（動かす）に書く。部品の見た目は style.css の .fxlayer（メニューが開いている間は、そこで隠している）

-- | 画面上の点
type Point = { x :: Number, y :: Number }

-- | 1つの弾の部品：head 光の玉、trail 流れ星の尾、ring 届いたときの輪、beam 光線（外側と芯）
type Parts = { head :: Array D.Element, trail :: Array D.Element, ring :: Array D.Element, beam :: Array D.Element }

-- | 飛んでいる弾1つ：種類・出発点 a・到着点 b・途中の点 mid・おじゃまの段数 n・経過と寿命・届いたときの処理・尾・部品
type Shot =
  { style :: String, a :: Point, b :: Point, mid :: Point, n :: Int, t :: Number, life :: Number
  , hit :: Maybe (Effect Unit), trail :: Array Point, parts :: Parts
  }

-- | 演出の入れ物：描く先の層（#fxLayer）と、いま飛んでいる弾の一覧
type AttackFx = { layer :: D.Element, shots :: Ref.Ref (Array Shot) }

-- | 演出の入れ物を作る
newAttackFx :: D.Element -> Effect AttackFx
newAttackFx layer = do
  shots <- Ref.new []
  pure { layer, shots }

-- | 全部消す
clearShots :: AttackFx -> Effect Unit
clearShots fx = do
  Ref.read fx.shots >>= traverse_ removeParts
  Ref.write [] fx.shots

-- | 弾の部品（画面の要素）を取り除く
removeParts :: Shot -> Effect Unit
removeParts s = traverse_ D.remove (s.parts.head <> s.parts.trail <> s.parts.ring <> s.parts.beam)

-- | 弾の大きさ（送った段数で大きくなる）
shotSize :: Int -> Number
shotSize n = shotLook.base + toNumber (min n maxAttackLines) * shotLook.perLine

-- | 部品を作る（出番まで見えないようにしておく）
newParts :: D.Element -> String -> Number -> Effect Parts
newParts layer style size = do
  let
    mk cls = do
      e <- D.appendDiv layer cls
      D.setStyle e "opacity" "0"
      pure e
    sized r e = D.setStyle e "width" (px (2.0 * r)) *> D.setStyle e "height" (px (2.0 * r)) *> pure e
  -- 先に作ったものが下になるので、尾 → 玉 の順に作る
  trail <- if style == "comet" then for (A.range 1 trailLook.len) \_ -> mk "dot" >>= sized size else pure []
  -- style：beam は光の線2本（外と内）、ほかは玉と輪。comet は尾も付ける
  head <- if style == "beam" then pure [] else A.singleton <$> (mk "orb" >>= sized (size * headScale))
  ring <- if style == "beam" then pure [] else A.singleton <$> mk "ring"
  beam <- if style == "beam" then for [ "beam out", "beam in" ] mk else pure []
  pure { head, trail, ring, beam }

-- | おじゃまを送る演出を始める。onHit は届いたときに呼ぶ（飛ばすものがない "text" のときと、飛んでいる数が上限のときは、すぐ呼ぶ。"none" では呼ばない）
sendShot :: AttackFx -> String -> D.Rect -> D.Rect -> Int -> Effect Unit -> Effect Unit
sendShot fx style from to n onHit = do
  shots <- Ref.read fx.shots
  if style == "none" || style == "text" || A.length shots >= maxShots then when (style /= "none") onHit
  else do
    let
      -- 送った盤面と、受け取る盤面の中の位置
      a = { x: from.left + from.width / 2.0, y: from.top + from.height * launchAt }
      b = { x: to.left + to.width / 2.0, y: to.top + to.height * launchAt }
      -- 弧を描いて飛ぶよう、途中の点を横にずらす
      mid = { x: (a.x + b.x) / 2.0 + (b.y - a.y) * arc.bend, y: (a.y + b.y) / 2.0 - abs (b.x - a.x) * arc.bend - arc.lift }
      -- 「玉」だけは段数に合わせて何個か続けて飛ばす（少しずつ遅れて出る。届いた知らせは最後の1個だけ）
      count = if style == "orb" then min n orbs.max else 1
    new <- for (A.range 0 (count - 1)) \k -> do
      ps <- newParts fx.layer style (shotSize n)
      pure
        { style, a, b, mid, n, t: -(toNumber k) * orbs.gapMs, life: if style == "beam" then beamMs.life else flyTime
        , hit: if k == count - 1 then Just onHit else Nothing, trail: [], parts: ps
        }
    Ref.write (shots <> new) fx.shots

-- | 時間を進める（届いたら onHit を呼ぶ。終わった弾の部品は片づける）
updateShots :: AttackFx -> Number -> Effect Unit
updateShots fx dt = do
  shots <- Ref.read fx.shots
  let
    -- 全部の弾の時計を dt 進める（t が負の弾は、まだ出番待ち）
    moved = map (\s -> s { t = s.t + dt }) shots
    -- まだ知らせていない弾（hit がある）が、相手に着いたか。ビームは伸びきったとき
    arrived s = case s.hit of
      Just _ -> s.t >= (if s.style == "beam" then beamMs.reach else s.life)
      Nothing -> false
    -- 届いた弾の知らせを集め、その弾からは外す（2回知らせないように）
    hits = A.mapMaybe (\s -> if arrived s then s.hit else Nothing) moved
    next = map (\s -> if arrived s then s { hit = Nothing } else s) moved
    -- はじける輪も消えたら終わり
    done s = s.t >= s.life + burstMs
  traverse_ removeParts (A.filter done next)
  Ref.write (A.filter (not <<< done) next) fx.shots
  -- 一覧を書き戻してから知らせる
  sequence_ hits

-- | 部品を今の位置・濃さにする
drawShots :: AttackFx -> Effect Unit
drawShots fx = do
  shots <- Ref.read fx.shots
  updated <- for shots \s -> if s.t < 0.0 then pure s else showShot s
  -- 流れ星の尾を覚えておく（動かしている間に増えた弾は残す）
  Ref.modify_ (\now -> updated <> A.drop (A.length updated) now) fx.shots

-- | 弾の今の経過時間（t）に合わせて、部品の位置・濃さを更新する（t を進めるのは updateShots）。尾を覚えた弾を返す
showShot :: Shot -> Effect Shot
showShot s
  | s.style == "beam" = showBeam s $> s
  | s.t > s.life = showBurst s $> s
  | otherwise = showFlying s

-- | 光線の弾：まっすぐな線が一瞬で相手まで伸び、届いたら薄れて消える（太い外側と、細い芯の2本）
showBeam :: Shot -> Effect Unit
showBeam s = do
  let
    size = shotSize s.n
    -- 光の先が相手に届くまでの伸び具合と、そのあとの薄れ具合
    grow = min 1.0 (s.t / beamMs.reach)
    fade = if s.t > s.life then 0.0 else 1.0 - max 0.0 ((s.t - beamMs.reach) / (s.life - beamMs.reach))
    x = s.a.x + (s.b.x - s.a.x) * grow
    y = s.a.y + (s.b.y - s.a.y) * grow
  -- 0番は外側の太い光、1番は内側の細い芯
  forWithIndex_ s.parts.beam \i e ->
    if i == 0 then beamLine e s.a x y (size * beamLines.outer.width) (beamLines.outer.alpha * fade)
    else beamLine e s.a x y (size * beamLines.inner.width) (beamLines.inner.alpha * fade)

-- | 届いたあとの弾（光線のほか）：玉と尾を隠して、小さくはじける輪を出す
showBurst :: Shot -> Effect Unit
showBurst s = do
  let
    -- はじける輪の進み具合（0〜1）。広がりながら、細く薄くなる
    q = (s.t - s.life) / burstMs
    bw = burstRing.width * (1.0 - q) + burstRing.minWidth
    r = shotSize s.n * (1.0 + q * burstRing.grow) + bw / 2.0
  -- 玉と尾は消して、輪だけを見せる
  traverse_ hidePart (s.parts.head <> s.parts.trail)
  for_ s.parts.ring \e -> do
    D.setStyle e "width" (px (2.0 * r))
    D.setStyle e "height" (px (2.0 * r))
    D.setStyle e "borderWidth" (px bw)
    D.setStyle e "transform" (cssTranslate (s.b.x - r) (s.b.y - r))
    D.setStyle e "opacity" (show (1.0 - q))

-- | 飛んでいる弾（玉・流れ星）。流れ星は、通った跡を足して返す
showFlying :: Shot -> Effect Shot
showFlying s = do
  let
    size = shotSize s.n
    -- いまの位置（中間の点に引っ張られた曲線の上。終わりに近いほどゆっくり）
    pt = bezier s.a s.mid s.b (easeOut (min 1.0 (s.t / s.life)))
    trail = if s.style == "comet" then A.takeEnd trailLook.len (A.snoc s.trail pt) else []
    len = toNumber (A.length trail)
  -- 流れ星：通った跡が尾になる（新しい点ほど大きく濃い）
  forWithIndex_ s.parts.trail \i e -> case A.index trail i of
    Just q -> do
      let k = toNumber (i + 1) / len
      D.setStyle e "transform" (cssTranslate (q.x - size) (q.y - size) <> " scale(" <> show k <> ")")
      D.setStyle e "opacity" (show (k * trailLook.alpha))
    Nothing -> hidePart e
  -- 玉の本体
  for_ s.parts.head \e -> do
    D.setStyle e "transform" (cssTranslate (pt.x - size * headScale) (pt.y - size * headScale))
    D.setStyle e "opacity" "1"
  pure s { trail = trail }

-- | a から (x, y) への線（端は丸い）。太さ w、濃さ alpha
beamLine :: D.Element -> Point -> Number -> Number -> Number -> Number -> Effect Unit
beamLine e a x y w alpha = do
  let
    dx = x - a.x
    dy = y - a.y
  D.setStyle e "width" (px (sqrt (dx * dx + dy * dy) + w))
  D.setStyle e "height" (px w)
  D.setStyle e "transformOrigin" (px (w / 2.0) <> " " <> px (w / 2.0))
  D.setStyle e "transform" (cssTranslate (a.x - w / 2.0) (a.y - w / 2.0) <> " rotate(" <> show (atan2 dy dx) <> "rad)")
  D.setStyle e "opacity" (show alpha)

-- | 要素を見えなくする
hidePart :: D.Element -> Effect Unit
hidePart e = D.setStyle e "opacity" "0"

-- | CSS の translate(…) の文字を作る
cssTranslate :: Number -> Number -> String
cssTranslate x y = "translate(" <> px x <> "," <> px y <> ")"

-- | 動きの緩急（はじめ速く、終わりゆっくり）
easeOut :: Number -> Number
easeOut p = 1.0 - pow (1.0 - p) easePow

-- | 3点の曲線（弾の軌道）上の、割合 t の点
bezier :: Point -> Point -> Point -> Number -> Point
bezier a m b t =
  let
    u = 1.0 - t
  in
    { x: u * u * a.x + 2.0 * u * t * m.x + t * t * b.x, y: u * u * a.y + 2.0 * u * t * m.y + t * t * b.y }
