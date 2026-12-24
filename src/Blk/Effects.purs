-- | 盤面の演出。盤面1つごとに Fx を1つ持つ。位置や大きさはマス単位で持ち、描くときに拡大する。
-- | opts は設定への参照（Ref）なので、途中でオン・オフしてもすぐ反映される
-- | 後半は、おじゃまを送ったときに盤面から盤面へ飛ぶ演出（AttackFx。キャンバスではなく #fxLayer の div を動かす）
module Blk.Effects
  ( FxOpts
  , Fx
  , State
  , Item
  , Kind
  , Tier
  , tiers
  , fxOptions
  , attackShake
  , busy
  , defaultFx
  , setOpt
  , getOpt
  , gravity
  , maxItems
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
  , attackStyles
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
import Blk.Dom as D
import Blk.Engine (LockInfo, Pt, tetrisLines, tetro)
import Blk.Look (Theme, colorOf)

-- ===== 盤面の演出 =====

-- | 演出の設定（メニューのオン・オフ）。atkShake はおじゃまのときの揺れの強さ
type FxOpts = { flash :: Boolean, particles :: Boolean, shake :: Boolean, text :: Boolean, vibe :: Boolean, atkShake :: Number }

-- | メニューのオン・オフの一覧（key は FxOpts の項目）
fxOptions :: Array { key :: String, label :: String }
fxOptions =
  [ { key: "flash", label: "ライン消しの光" }
  , { key: "particles", label: "はじける粒" }
  , { key: "shake", label: "画面のゆれ" }
  , { key: "text", label: "文字の演出" }
  , { key: "vibe", label: "スマホの振動" }
  ]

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

-- | おじゃまのときの揺れの強さ（atkShake に入る値）
attackShake :: Array { v :: Number, name :: String }
attackShake = [ { v: 0.0, name: "なし" }, { v: 0.5, name: "弱い" }, { v: 1.0, name: "ふつう" }, { v: 1.8, name: "強い" } ]

-- | 消した行数ごとの演出。数字を変えれば強さを調整できる
-- |  flash: 光の色（acc なら強調色）  beam: 光が中央から広がる  sweep: 光の帯が横切る  ring: 衝撃波の輪
-- |  dots: 1マスあたりの粒の数  speed: 粒の勢い  stars: きらめき  confetti: 紙吹雪
-- |  glow: 盤面全体が光る時間(ms)  shake: ゆれの強さ
type Tier =
  { acc :: Boolean, life :: Number, beam :: Boolean, sweep :: Boolean, ring :: Boolean
  , dots :: Int, speed :: Number, stars :: Int, confetti :: Int, glow :: Number, shake :: Number
  }

-- | 消した行数ごとの演出の強さの表（添字＝行数-1。行数が表より多いときは最後の段）
tiers :: Array Tier
tiers =
  [ single
  , { acc: false, life: 380.0, beam: true, sweep: false, ring: false, dots: 2, speed: 1.0, stars: 0, confetti: 0, glow: 0.0, shake: 0.1 }
  , { acc: true, life: 450.0, beam: true, sweep: true, ring: true, dots: 3, speed: 1.25, stars: 6, confetti: 0, glow: 0.0, shake: 0.22 }
  , { acc: true, life: 600.0, beam: true, sweep: true, ring: true, dots: 4, speed: 1.5, stars: 14, confetti: 45, glow: 750.0, shake: 0.4 }
  ]

-- | 1行消しの演出（いちばん弱い段）
single :: Tier
single = { acc: false, life: 300.0, beam: false, sweep: false, ring: false, dots: 1, speed: 0.8, stars: 0, confetti: 0, glow: 0.0, shake: 0.0 }

-- | 置いた光・光の帯・衝撃波の輪・おじゃまが届いた輪・文字が出ている長さ(ms)
lifeMs :: { land :: Number, sweep :: Number, ring :: Number, hit :: Number, text :: Number }
lifeMs = { land: 180.0, sweep: 380.0, ring: 520.0, hit: 420.0, text: 1000.0 }

-- | はじける粒・きらめき・紙吹雪が出ている長さ(ms)。xxxVar は乱数で足すばらつき
debrisMs :: { dot :: Number, dotVar :: Number, star :: Number, starVar :: Number, confetti :: Number, confettiVar :: Number }
debrisMs = { dot: 650.0, dotVar: 350.0, star: 700.0, starVar: 500.0, confetti: 1500.0, confettiVar: 600.0 }

-- | ゆれの強さ：一気に落として置いたとき、おじゃまがせり上がったとき、おじゃまが届いたとき（hit＋段数×perLine）
kicks :: { hard :: Number, rise :: Number, hit :: Number, perLine :: Number }
kicks = { hard: 0.12, rise: 0.25, hit: 0.12, perLine: 0.03 }

-- | ゆれの長さ(ms)：base＋強さ×per。残りが base を切ると、だんだん弱まる
shakeMs :: { base :: Number, per :: Number }
shakeMs = { base: 220.0, per: 400.0 }

-- | 届いたおじゃまの段数が多くても、ゆれや弾の大きさはこの段数で頭打ち
maxAttackLines :: Int
maxAttackLines = 8

-- | 同時に出す文字の数と、前の文字を上へずらす高さ（文字の大きさの何倍か）
textStack :: { max :: Int, gap :: Number }
textStack = { max: 3, gap: 1.3 }

-- | 「○へ +n」と「おじゃま +n」の文字の大きさ
textScale :: { sent :: Number, garbage :: Number }
textScale = { sent: 0.7, garbage: 0.8 }

-- | 紙吹雪が落ちる加速（マス/秒²）と、それより速くならない速さ（マス/秒）
confettiFall :: { accel :: Number, max :: Number }
confettiFall = { accel: 4.0, max: 5.0 }

-- | 作り置きする文字の絵の上限（超えたら全部捨てる）
textCacheMax :: Int
textCacheMax = 60

-- | 粒の重力（マス/秒²）
gravity :: Number
gravity = 26.0

-- | 同時に出す演出の上限（重くならないように）
maxItems :: Int
maxItems = 700

-- | 演出の部品の種類：置いた光・行の光・光の帯・輪・全体の光・粒・きらめき・紙吹雪・文字
data Kind
  = Land (Array Pt)
  | RowFlash (Array Int) Tier
  | Sweep Number Number
  | Ring (Maybe Number) Boolean
  | Glow
  | Dot { kind :: String, x :: Number, y :: Number, vx :: Number, vy :: Number }
  | Star { x :: Number, y :: Number, vy :: Number, size :: Number }
  | Conf { kind :: String, x :: Number, y :: Number, vx :: Number, vy :: Number, rot :: Number, vr :: Number, phase :: Number }
  | Text { text :: String, acc :: Boolean, size :: Number, pop :: Boolean, lift :: Number }

-- | 演出1つ分。t：経過時間、life：寿命、k：種類。t が life に達したら消える
type Item = { t :: Number, life :: Number, k :: Kind }

-- | 演出の状態：いま出ているもの（items）と、画面のゆれの残り時間・強さ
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

-- | 1〜n（n が 0 なら空）
upTo :: Int -> Array Int
upTo n = if n <= 0 then [] else A.range 1 n

-- | 0〜1 の乱数
rnd :: Effect Number
rnd = random

-- | ブロックを置いたとき
onLock :: Fx -> LockInfo -> Effect Unit
onLock fx info = do
  o <- Ref.read fx.opts
  when o.flash $ push fx (item lifeMs.land (Land info.cells))
  when info.hard $ kick fx kicks.hard
  when (info.cleared > 0) do
    let
      tier = fromMaybe single (A.index tiers (min info.cleared (A.length tiers) - 1))
      width = toNumber (fromMaybe 0 (A.length <$> A.head info.colors)) -- 盤面の幅（消えた行の中身の長さ）
      top = toNumber (fromMaybe 0 (minimum info.rows))
      bottom = toNumber (fromMaybe 0 (maximum info.rows) + 1)
      mid = (top + bottom) / 2.0
    n <- A.length <<< _.items <$> Ref.read fx.st
    when o.flash do
      push fx (item tier.life (RowFlash info.rows tier))
      when tier.sweep $ push fx (item lifeMs.sweep (Sweep top bottom))
      when tier.ring $ push fx (item lifeMs.ring (Ring (Just mid) (info.cleared >= tetrisLines)))
      when (tier.glow > 0.0) $ push fx (item tier.glow Glow)
    when (o.particles && n < maxItems) do
      let rainbow = info.cleared >= tetrisLines
      forWithIndex_ info.rows \ri y ->
        forWithIndex_ (fromMaybe [] (A.index info.colors ri)) \x kind ->
          for_ (upTo tier.dots) \_ -> do
            t <- if rainbow then pick "I" tetro else pure kind
            a <- rnd
            b <- rnd
            c <- rnd
            push fx (item (debrisMs.dot + c * debrisMs.dotVar * tier.speed) (Dot { kind: t, x: toNumber x + 0.5, y: toNumber y + 0.5, vx: (a - 0.5) * 10.0 * tier.speed, vy: (-b * 9.0 - 3.0) * tier.speed }))
      for_ (upTo tier.stars) \_ -> do
        a <- rnd
        b <- rnd
        c <- rnd
        d <- rnd
        e <- rnd
        push fx (item (debrisMs.star + e * debrisMs.starVar) (Star { x: a * width, y: top + b * (bottom - top), vy: -2.0 - c * 3.0, size: 0.3 + d * 0.35 }))
      for_ (upTo tier.confetti) \_ -> do
        t <- pick "I" tetro
        a <- rnd
        b <- rnd
        c <- rnd
        d <- rnd
        e <- rnd
        f <- rnd
        g <- rnd
        h <- rnd
        push fx (item (debrisMs.confetti + h * debrisMs.confettiVar) (Conf { kind: t, x: a * width, y: -1.0 - b * 4.0, vx: (c - 0.5) * 2.0, vy: 2.0 + d * 3.0, rot: e * 6.0, vr: (f - 0.5) * 12.0, phase: g * 6.0 }))
    -- 消した行数と連続回数は、盤面の外（横）に出す
    when o.text do
      f <- Ref.read fx.callout
      f info.cleared info.combo
    kick fx tier.shake

-- | おじゃまを送ったとき（送った側）
sent :: Fx -> Int -> String -> Effect Unit
sent fx n to = say fx (to <> "へ +" <> show n) true textScale.sent true

-- | おじゃまが届いたとき（受け取った側）
hit :: Fx -> Int -> Effect Unit
hit fx n = do
  o <- Ref.read fx.opts
  when o.flash $ push fx (item lifeMs.hit (Ring Nothing (n >= tetrisLines)))
  kick fx ((kicks.hit + toNumber (min n maxAttackLines) * kicks.perLine) * o.atkShake)

-- | おじゃまがせり上がったとき
onGarbage :: Fx -> Int -> Effect Unit
onGarbage fx n = do
  o <- Ref.read fx.opts
  kick fx (kicks.rise * o.atkShake)
  when o.text $ say fx ("おじゃま +" <> show n) true textScale.garbage false

-- | 文字。重ならないよう、前の文字を上へずらす。同時に出す数は textStack.max まで
say :: Fx -> String -> Boolean -> Number -> Boolean -> Effect Unit
say fx text acc size pop = Ref.read fx.opts >>= \o -> when o.text do
  Ref.modify_
    ( \s ->
        let
          lifted = map (\it -> case it.k of
            Text tx -> it { k = Text tx { lift = tx.lift + textStack.gap * size } }
            _ -> it) s.items
          texts = A.findIndex isText lifted
          count = A.length (A.filter isText lifted)
          trimmed = if count >= textStack.max then fromMaybe lifted (texts >>= \i -> A.deleteAt i lifted) else lifted
        in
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
  step s = s { shakeT = max 0.0 (s.shakeT - dt), items = A.filter (\it -> it.t < it.life) (map move s.items) }
  move it0 =
    let
      it = it0 { t = it0.t + dt }
    in
      case it.k of
        Dot d -> let vy = d.vy + gravity * sec in it { k = Dot d { vy = vy, x = d.x + d.vx * sec, y = d.y + vy * sec } }
        Star d -> it { k = Star d { y = d.y + d.vy * sec } }
        Conf d ->
          -- ゆっくり舞い落ちる
          let
            vy = min (d.vy + confettiFall.accel * sec) confettiFall.max
          in
            it { k = Conf d { vy = vy, x = d.x + (d.vx + sin (it.t / 200.0 + d.phase) * 1.5) * sec, y = d.y + vy * sec, rot = d.rot + d.vr * sec } }
        _ -> it

-- | 演出が動いているか（止まっていれば、盤面を描き直さなくてよい）
busy :: Fx -> Effect Boolean
busy fx = Ref.read fx.st <#> \s -> not (A.null s.items) || s.shakeT > 0.0

-- | 画面のゆれ（ピクセル）
offset :: Fx -> Number -> Effect { x :: Number, y :: Number }
offset fx cell = do
  s <- Ref.read fx.st
  o <- Ref.read fx.opts
  if not o.shake || s.shakeT <= 0.0 then pure { x: 0.0, y: 0.0 }
  else do
    let m = s.shakeMag * cell * min 1.0 (s.shakeT / shakeMs.base)
    a <- rnd
    b <- rnd
    pure { x: (a - 0.5) * 2.0 * m, y: (b - 0.5) * 2.0 * m }

-- | 描く
draw :: Fx -> D.Ctx -> Number -> Theme -> Int -> Int -> Effect Unit
draw fx c cell theme colsI rowsI = do
  s <- Ref.read fx.st
  for_ s.items \it -> drawItem it (it.t / it.life)
  where
  cols = toNumber colsI
  rows = toNumber rowsI
  drawItem it p = case it.k of
    RowFlash ys tier -> do
      -- 消えた行が光る。2行以上は中央から上下に広がる
      D.alpha c (0.85 * (1.0 - p))
      D.fillStyle c (if tier.acc then theme.acc else "#fff")
      let h = if tier.beam then cell * (0.25 + 0.75 * min 1.0 (p * 5.0)) else cell
      for_ ys \y -> D.fillRect c 0.0 (toNumber y * cell + (cell - h) / 2.0) (cols * cell) h
      when tier.acc do
        -- 中心は白く
        D.fillStyle c "#fff"
        for_ ys \y -> D.fillRect c 0.0 (toNumber y * cell + cell * 0.38) (cols * cell) (cell * 0.24)
      D.alpha c 1.0
    Sweep top bottom -> do
      -- 光の帯が左から右へ横切る
      let
        x = (p * 1.3 - 0.15) * cols * cell
        w = cell * 2.2
      g <- D.linearGradient c (x - w) 0.0 (x + w) 0.0
      D.addStop g 0.0 "rgba(255,255,255,0)"
      D.addStop g 0.5 "rgba(255,255,255,.9)"
      D.addStop g 1.0 "rgba(255,255,255,0)"
      D.fillGradient c g
      D.fillRect c (x - w) (top * cell) (w * 2.0) ((bottom - top) * cell)
    Ring y big -> do
      -- 消えた行の中心から広がる衝撃波
      let r = (0.6 + p * cols * (if big then 1.1 else 0.7)) * cell
      D.alpha c (1.0 - p)
      D.strokeStyle c theme.acc
      D.lineWidth c (max 1.0 (cell * (if big then 0.5 else 0.3) * (1.0 - p)))
      D.beginPath c
      D.circle c (cols * cell / 2.0) (fromMaybe (rows / 2.0) y * cell) r
      D.stroke c
      D.alpha c 1.0
    Glow -> do
      -- 盤面全体がふわっと光り、縁が輝く
      D.alpha c (0.28 * (1.0 - p))
      D.fillStyle c theme.acc
      D.fillRect c 0.0 0.0 (cols * cell) (rows * cell)
      D.alpha c (1.0 - p)
      let lw = cell * 0.5 * (1.0 - p)
      D.lineWidth c lw
      D.strokeStyle c theme.acc
      D.strokeRect c (lw / 2.0) (lw / 2.0) (cols * cell - lw) (rows * cell - lw)
      D.alpha c 1.0
    Star d -> do
      -- 4つ角のきらめき
      let
        sz = d.size * cell * sin (pi * p)
        cx = d.x * cell
        cy = d.y * cell
      D.fillStyle c "#fff"
      D.alpha c 0.95
      D.beginPath c
      D.moveTo c cx (cy - sz)
      D.quadTo c cx cy (cx + sz) cy
      D.quadTo c cx cy cx (cy + sz)
      D.quadTo c cx cy (cx - sz) cy
      D.quadTo c cx cy cx (cy - sz)
      D.fill c
      D.alpha c 1.0
    Conf d -> do
      -- 紙吹雪
      D.save c
      D.alpha c (if p > 0.8 then (1.0 - p) / 0.2 else 1.0)
      D.translate c (d.x * cell) (d.y * cell)
      D.rotate c d.rot
      D.fillStyle c (fromMaybe "#fff" (O.lookup d.kind theme.blocks))
      let k = abs (cos (d.rot * 1.7))
      D.fillRect c (-cell * 0.18) (-cell * 0.09 * k - 0.5) (cell * 0.36) (cell * 0.18 * k + 1.0)
      D.restore c
    Land cells -> do
      D.fillStyle c ("rgba(255,255,255," <> show (0.55 * (1.0 - p)) <> ")")
      for_ cells \pt -> when (pt.y >= 0) $ D.fillRect c (toNumber pt.x * cell) (toNumber pt.y * cell) cell cell
    Dot d -> do
      let sz = cell * 0.28 * (1.0 - p * 0.6)
      D.alpha c (1.0 - p * p)
      col <- colorOf theme d.kind
      D.fillStyle c col
      D.fillRect c (d.x * cell - sz / 2.0) (d.y * cell - sz / 2.0) sz sz
      D.alpha c 1.0
    Text d -> do
      let
        px = max 12.0 (cell * 1.15 * d.size)
        y = (rows * 0.42 - d.lift - p * 2.2) * cell
        t = it.t
        -- 弾む文字：大きく出て、少し縮んでから元の大きさに落ち着く
        k =
          if not d.pop then 1.0
          else if t < 120.0 then 1.8 - 0.95 * (t / 120.0)
          else if t < 220.0 then 0.85 + 0.15 * ((t - 120.0) / 100.0)
          else 1.0
        cx = cols * cell / 2.0
      -- 縁取りした文字を描くのは重いので、作り置きの絵を写す
      spr <- textSprite d.text px (if d.acc then theme.acc else theme.ink)
      D.save c
      D.translate c cx y
      D.scale c k k
      D.alpha c (if p < 0.7 then 1.0 else (1.0 - p) / 0.3)
      D.drawImage c spr.img (-spr.w / 2.0) (-spr.h / 2.0) spr.w spr.h
      D.restore c
      D.alpha c 1.0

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
  let key = text <> "|" <> show px <> "|" <> color <> "|" <> show d
  cache <- Ref.read textSprites
  case O.lookup key cache of
    Just s -> pure s
    Nothing -> do
      m <- Ref.read measurer >>= case _ of
        Just ctx -> pure ctx
        Nothing -> do
          l <- D.layer 1.0 1.0
          Ref.write (Just l.ctx) measurer
          pure l.ctx
      D.font m (D.roundedFont px)
      tw <- D.measure m text
      let
        lw = px * 0.22
        w = toNumber (ceil (tw + lw + 4.0))
        h = toNumber (ceil (px * 1.6 + lw))
      sp <- D.layer w h
      let c = sp.ctx
      D.font c (D.roundedFont px)
      D.textAlign c "center"
      D.textBaseline c "middle"
      D.lineJoin c "round"
      D.lineWidth c lw
      D.strokeStyle c "#fff"
      D.strokeText c text (w / 2.0) (h / 2.0)
      D.fillStyle c color
      D.fillText c text (w / 2.0) (h / 2.0)
      let s = { img: sp.img, w, h }
      Ref.write (O.insert key s (if O.size cache > textCacheMax then O.empty else cache)) textSprites
      pure s

-- ===== おじゃまを送る演出 =====

-- | おじゃまを送ったときの演出。送った盤面から受け取る盤面へ飛ぶものを、画面に重ねた入れ物（#fxLayer）の中の
-- | 小さな部品（div）で表し、毎フレーム位置（transform）と濃さだけを変える。キャンバスに描かないので、
-- | 画面全体を描き直して写す手間がかからない（前は画面全体のキャンバスに描いていて、スマホの Firefox で重かった）。
-- | 種類を足すときは attackStyles に1行足し、newParts（部品を作る）と showShot（動かす）に書く。部品の見た目は style.css の .fxlayer

-- | おじゃまを送る演出の種類の表（メニューの選択肢になる）
attackStyles :: Array { id :: String, name :: String }
attackStyles =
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

-- | ビームの長さ(ms)：全体と、相手に届くまで
beamMs :: { life :: Number, reach :: Number }
beamMs = { life: 420.0, reach: 120.0 }

-- | 届いたあと、はじける輪が広がっている時間(ms)
burstMs :: Number
burstMs = 220.0

-- | 光の玉は段数ぶん飛ぶ：多くても max 個で、次の玉は gapMs 遅れて出る
orbs :: { max :: Int, gapMs :: Number }
orbs = { max: 6, gapMs: 70.0 }

-- | 弾が出る点と着く点の高さ（盤面の上からの割合）
launchAt :: Number
launchAt = 0.45

-- | 弧の曲がり方：距離に対する割合と、さらに上へ持ち上げる高さ(px)
arc :: { bend :: Number, lift :: Number }
arc = { bend: 0.25, lift: 40.0 }

-- | 光の玉の大きさ（尾の点の何倍か）
headScale :: Number
headScale = 1.8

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
shotSize n = 7.0 + toNumber (min n maxAttackLines) * 2.2

-- | 部品を作る（出番まで見えないようにしておく）
newParts :: D.Element -> String -> Number -> Effect Parts
newParts layer style size = do
  let
    mk cls = do
      e <- D.appendDiv layer cls
      D.setStyle e "opacity" "0"
      pure e
    sized r e = D.setStyle e "width" (cssPx (2.0 * r)) *> D.setStyle e "height" (cssPx (2.0 * r)) *> pure e
  -- 先に作ったものが下になるので、尾 → 玉 の順に作る
  trail <- if style == "comet" then for (A.range 1 trailLen) \_ -> mk "dot" >>= sized size else pure []
  head <- if style == "beam" then pure [] else A.singleton <$> (mk "orb" >>= sized (size * headScale))
  ring <- if style == "beam" then pure [] else A.singleton <$> mk "ring"
  beam <- if style == "beam" then for [ "beam out", "beam in" ] mk else pure []
  pure { head, trail, ring, beam }

-- | 送る。onHit は届いたときに呼ばれる
sendShot :: AttackFx -> String -> D.Rect -> D.Rect -> Int -> Effect Unit -> Effect Unit
sendShot fx style from to n onHit = do
  shots <- Ref.read fx.shots
  if style == "none" || style == "text" || A.length shots >= maxShots then when (style /= "none") onHit
  else do
    let
      a = { x: from.left + from.width / 2.0, y: from.top + from.height * launchAt }
      b = { x: to.left + to.width / 2.0, y: to.top + to.height * launchAt }
      -- 弧を描いて飛ぶよう、途中の点を横にずらす
      mid = { x: (a.x + b.x) / 2.0 + (b.y - a.y) * arc.bend, y: (a.y + b.y) / 2.0 - abs (b.x - a.x) * arc.bend - arc.lift }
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
    moved = map (\s -> s { t = s.t + dt }) shots
    arrived s = case s.hit of
      Just _ -> s.t >= (if s.style == "beam" then beamMs.reach else s.life)
      Nothing -> false
    hits = A.mapMaybe (\s -> if arrived s then s.hit else Nothing) moved
    next = map (\s -> if arrived s then s { hit = Nothing } else s) moved
    done s = s.t >= s.life + burstMs
  traverse_ removeParts (A.filter done next)
  Ref.write (A.filter (not <<< done) next) fx.shots
  sequence_ hits

-- | 部品を今の位置・濃さにする
drawShots :: AttackFx -> Effect Unit
drawShots fx = do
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
        size = shotSize s.n
        grow = min 1.0 (s.t / beamMs.reach)
        fade = if s.t > s.life then 0.0 else 1.0 - max 0.0 ((s.t - beamMs.reach) / (s.life - beamMs.reach))
        x = s.a.x + (s.b.x - s.a.x) * grow
        y = s.a.y + (s.b.y - s.a.y) * grow
      forWithIndex_ s.parts.beam \i e ->
        if i == 0 then beamLine e s.a x y (size * 1.6) (0.45 * fade) else beamLine e s.a x y (size * 0.45) (0.95 * fade)
      pure s
  | s.t > s.life = do
      -- 届いたあと：小さくはじける輪
      let
        q = (s.t - s.life) / burstMs
        bw = 3.0 * (1.0 - q) + 1.0
        r = shotSize s.n * (1.0 + q * 2.5) + bw / 2.0
      traverse_ hidePart (s.parts.head <> s.parts.trail)
      for_ s.parts.ring \e -> do
        D.setStyle e "width" (cssPx (2.0 * r))
        D.setStyle e "height" (cssPx (2.0 * r))
        D.setStyle e "borderWidth" (cssPx bw)
        D.setStyle e "transform" (cssTranslate (s.b.x - r) (s.b.y - r))
        D.setStyle e "opacity" (show (1.0 - q))
      pure s
  | otherwise = do
      let
        size = shotSize s.n
        pt = bezier s.a s.mid s.b (easeOut (min 1.0 (s.t / s.life)))
        trail = if s.style == "comet" then A.takeEnd trailLen (A.snoc s.trail pt) else []
        len = toNumber (A.length trail)
      -- 流れ星：通った跡が尾になる（新しい点ほど大きく濃い）
      forWithIndex_ s.parts.trail \i e -> case A.index trail i of
        Just q -> do
          let k = toNumber (i + 1) / len
          D.setStyle e "transform" (cssTranslate (q.x - size) (q.y - size) <> " scale(" <> show k <> ")")
          D.setStyle e "opacity" (show (k * 0.6))
        Nothing -> hidePart e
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
  D.setStyle e "width" (cssPx (sqrt (dx * dx + dy * dy) + w))
  D.setStyle e "height" (cssPx w)
  D.setStyle e "transformOrigin" (cssPx (w / 2.0) <> " " <> cssPx (w / 2.0))
  D.setStyle e "transform" (cssTranslate (a.x - w / 2.0) (a.y - w / 2.0) <> " rotate(" <> show (atan2 dy dx) <> "rad)")
  D.setStyle e "opacity" (show alpha)

-- | 要素を見えなくする
hidePart :: D.Element -> Effect Unit
hidePart e = D.setStyle e "opacity" "0"

-- | 数を CSS の cssPx にする
cssPx :: Number -> String
cssPx n = show n <> "px"

-- | CSS の cssTranslate の文字を作る
cssTranslate :: Number -> Number -> String
cssTranslate x y = "translate(" <> cssPx x <> "," <> cssPx y <> ")"

-- | 動きの緩急（はじめ速く、終わりゆっくり）
easeOut :: Number -> Number
easeOut p = 1.0 - pow (1.0 - p) 3.0

-- | 3点の曲線（弾の軌道）上の、割合 t の点
bezier :: Point -> Point -> Point -> Number -> Point
bezier a m b t =
  let
    u = 1.0 - t
  in
    { x: u * u * a.x + 2.0 * u * t * m.x + t * t * b.x, y: u * u * a.y + 2.0 * u * t * m.y + t * t * b.y }
