-- | Web Audio を PureScript から使うための薄い橋渡しと、その上の音の部品（1音の出し方 tone・雑音 noise・音色 note・鐘 bell・アルペジオ arp）。
-- | 効果音・BGM の組み立ては Blk.Sound
module Blk.Audio where

import Prelude

import Data.FoldableWithIndex (forWithIndex_)
import Data.Int (toNumber)
import Data.Nullable (Nullable)
import Data.Number (pow)
import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3, EffectFn4, runEffectFn1, runEffectFn2, runEffectFn3, runEffectFn4)

foreign import data Ctx :: Type
foreign import data Node :: Type
foreign import data Param :: Type
foreign import data Buffer :: Type
foreign import data Timer :: Type

foreign import newContextImpl :: Effect (Nullable Ctx)
foreign import stateImpl :: EffectFn1 Ctx String
foreign import nowImpl :: EffectFn1 Ctx Number
foreign import resumeImpl :: EffectFn1 Ctx Unit
foreign import suspendImpl :: EffectFn1 Ctx Unit
foreign import sampleRate :: Ctx -> Number
foreign import destination :: Ctx -> Node
foreign import compressorImpl :: EffectFn1 Ctx Node
foreign import gainImpl :: EffectFn1 Ctx Node
foreign import oscImpl :: EffectFn2 Ctx String Node
foreign import filterImpl :: EffectFn4 Ctx String Number Number Node
foreign import sourceImpl :: EffectFn2 Ctx Buffer Node
foreign import convolverImpl :: EffectFn2 Ctx Buffer Node
foreign import connectImpl :: EffectFn2 Node Node Unit
foreign import gainParam :: Node -> Param
foreign import freqParam :: Node -> Param
foreign import detuneParam :: Node -> Param
foreign import setValueImpl :: EffectFn2 Param Number Unit
foreign import setAtImpl :: EffectFn3 Param Number Number Unit
foreign import linearToImpl :: EffectFn3 Param Number Number Unit
foreign import expToImpl :: EffectFn3 Param Number Number Unit
foreign import targetAtImpl :: EffectFn4 Param Number Number Number Unit
foreign import startStopImpl :: EffectFn3 Node Number Number Unit
foreign import impulseImpl :: EffectFn2 Ctx Number Buffer
foreign import noiseImpl :: EffectFn1 Ctx Buffer
foreign import setIntervalImpl :: EffectFn2 Int (Effect Unit) Timer
foreign import clearIntervalImpl :: EffectFn1 Timer Unit
-- | 32ビットの掛け算（Math.imul）
foreign import imul :: Int -> Int -> Int

newContext :: Effect (Nullable Ctx)
newContext = newContextImpl

state :: Ctx -> Effect String
state = runEffectFn1 stateImpl

now :: Ctx -> Effect Number
now = runEffectFn1 nowImpl

resume :: Ctx -> Effect Unit
resume = runEffectFn1 resumeImpl

suspend :: Ctx -> Effect Unit
suspend = runEffectFn1 suspendImpl

compressor :: Ctx -> Effect Node
compressor = runEffectFn1 compressorImpl

gain :: Ctx -> Effect Node
gain = runEffectFn1 gainImpl

osc :: Ctx -> String -> Effect Node
osc = runEffectFn2 oscImpl

filter :: Ctx -> String -> Number -> Number -> Effect Node
filter = runEffectFn4 filterImpl

source :: Ctx -> Buffer -> Effect Node
source = runEffectFn2 sourceImpl

convolver :: Ctx -> Buffer -> Effect Node
convolver = runEffectFn2 convolverImpl

connect :: Node -> Node -> Effect Unit
connect = runEffectFn2 connectImpl

setValue :: Param -> Number -> Effect Unit
setValue = runEffectFn2 setValueImpl

setAt :: Param -> Number -> Number -> Effect Unit
setAt = runEffectFn3 setAtImpl

linearTo :: Param -> Number -> Number -> Effect Unit
linearTo = runEffectFn3 linearToImpl

expTo :: Param -> Number -> Number -> Effect Unit
expTo = runEffectFn3 expToImpl

targetAt :: Param -> Number -> Number -> Number -> Effect Unit
targetAt = runEffectFn4 targetAtImpl

startStop :: Node -> Number -> Number -> Effect Unit
startStop = runEffectFn3 startStopImpl

impulse :: Ctx -> Number -> Effect Buffer
impulse = runEffectFn2 impulseImpl

newNoise :: Ctx -> Effect Buffer
newNoise = runEffectFn1 noiseImpl

setInterval :: Int -> Effect Unit -> Effect Timer
setInterval = runEffectFn2 setIntervalImpl

clearInterval :: Timer -> Effect Unit
clearInterval = runEffectFn1 clearIntervalImpl

-- | 鳴らす先。sfx は効果音の流れ（やわらかさが効く）
type Bus = { node :: Node, sfx :: Boolean }

type Graph =
  { ac :: Ctx, out :: Node, verb :: Node, sfxBus :: Bus, sfxSend :: Node, bgmBus :: Bus, bgmSend :: Node, noiseBuf :: Buffer }

mtof :: Number -> Number
mtof m = 440.0 * pow 2.0 ((m - 69.0) / 12.0)

mtofI :: Int -> Number
mtofI = mtof <<< toNumber

-- ===== 音の部品 =====

-- | decay を 0 より大きくすると、鳴らした瞬間から自然に減衰する（はじく音）。0 なら dur のあいだ伸ばす
type ToneOpts =
  { f :: Number, t :: Number, dur :: Number, typ :: String, gain :: Number, attack :: Number, decay :: Number
  , release :: Number, cutoff :: Number, glide :: Number, detune :: Number }

tone0 :: ToneOpts
tone0 = { f: 440.0, t: 0.0, dur: 0.2, typ: "sine", gain: 0.2, attack: 0.008, decay: 0.0, release: 0.15, cutoff: 3000.0, glide: 0.0, detune: 0.0 }

-- | 鳴らすときの道具（効果音の表から使う）
type Kit = { g :: Graph, soft :: Number, inst :: String }

-- | 効果音の長さの倍率（音の長さ・余韻・雑音を、この割合に縮める。BGM には効かない）
sfxShort :: Number
sfxShort = 0.65

tone :: Kit -> Bus -> ToneOpts -> Effect Unit
tone kit b oRaw = do
  let
    sh = if b.sfx then sfxShort else 1.0
    o0 = oRaw { dur = oRaw.dur * sh, decay = oRaw.decay * sh, release = oRaw.release * sh }
    k = if b.sfx then kit.soft else 0.0
    o =
      if k == 0.0 then o0
      else
        o0
          { detune = o0.detune - 700.0 * k -- 低く（最大で5度）
          , gain = (if o0.f > 600.0 then o0.gain * pow (600.0 / o0.f) (1.2 * k) else o0.gain) * (1.0 - 0.2 * k) -- 高い音ほど小さく、全体を少し控えめに
          , cutoff = min o0.cutoff 2500.0 * (1.0 - 0.75 * k) + 200.0 -- 高域を削る
          , attack = max o0.attack (0.004 + 0.04 * k) -- 立ち上がりをゆっくり（「プチッ」を消す）
          , decay = o0.decay * (1.0 + 0.8 * k) -- 余韻を長く
          , typ = if k >= 0.3 && o0.typ == "triangle" then "sine" else o0.typ -- 角のある音色を丸い音色に
          }
    ac = kit.g.ac
  o1 <- osc ac o.typ
  g <- gain ac
  lp <- filter ac "lowpass" o.cutoff 0.4
  setAt (freqParam o1) o.f o.t
  when (o.glide > 0.0) (expTo (freqParam o1) o.glide (o.t + o.dur))
  setValue (detuneParam o1) o.detune
  setAt (gainParam g) 0.0 o.t
  linearTo (gainParam g) o.gain (o.t + o.attack)
  if o.decay > 0.0 then targetAt (gainParam g) 0.0 (o.t + o.attack) o.decay
  else targetAt (gainParam g) 0.0 (o.t + o.dur) (o.release / 3.0)
  connect o1 lp
  connect lp g
  connect g b.node
  startStop o1 o.t (o.t + o.attack + (if o.decay > 0.0 then o.decay * 6.0 else o.dur + o.release) + 0.05)

type NoiseOpts = { t :: Number, dur :: Number, gain :: Number, freq :: Number, typ :: String }

noise0 :: NoiseOpts
noise0 = { t: 0.0, dur: 0.1, gain: 0.05, freq: 800.0, typ: "lowpass" }

noise :: Kit -> Bus -> NoiseOpts -> Effect Unit
noise kit b o = do
  let
    k = if b.sfx then kit.soft else 0.0
    ac = kit.g.ac
    sh = if b.sfx then sfxShort else 1.0
  src <- source ac kit.g.noiseBuf
  f <- filter ac o.typ (o.freq * (1.0 - 0.7 * k)) 1.0 -- 雑音を弱く、こもった音に
  g <- gain ac
  setAt (gainParam g) (o.gain * (1.0 - 0.9 * k)) o.t
  targetAt (gainParam g) 0.0 o.t (o.dur * sh / 3.0)
  connect src f
  connect f g
  connect g b.node
  startStop src o.t (o.t + o.dur * sh * 2.0 + 0.05)

-- | 効果音の音色（メニューの「効果音の音色」。bell は今までの音）
type Inst = { id :: String, name :: String }

instruments :: Array Inst
instruments =
  [ { id: "bell", name: "ベル" }, { id: "xylo", name: "木琴" }, { id: "marimba", name: "マリンバ" }
  , { id: "organ", name: "オルガン" }, { id: "wind", name: "木管" }
  , { id: "chip", name: "ピコピコ" }, { id: "pluck", name: "弦" }, { id: "glass", name: "グラス" }, { id: "pop", name: "ポップ" }
  ]

-- | 高さのある効果音の1音。音色が bell ならそのまま、ほかは音色に合わせて倍音・立ち上がり・余韻を作る。
-- | 効果音の流れ（b.sfx）だけに効き、BGM には効かない。o.decay > 0 は「はじく音」、0 は「のばす音」
note :: Kit -> Bus -> ToneOpts -> Effect Unit
note kit b o
  | not b.sfx || kit.inst == "bell" = tone kit b o
  | otherwise = case kit.inst of
      -- 木琴：硬い撥の高い響きが、一瞬で消える
      "xylo" -> do
        pl 1.0 0.9 (if plucked then o.decay * 0.9 else 0.14)
        pl 3.0 0.35 0.06
      -- マリンバ：まるくて温かい基音に、4倍音がほんの少し。余韻はやや長め
      "marimba" -> do
        pl 1.0 1.0 (if plucked then o.decay * 1.6 else 0.32)
        pl 4.0 0.22 0.07
      -- オルガン：基音と2・3倍音をそろえて、のばす
      "organ" -> do
        sus 1.0 0.7 0.012 0.09
        sus 2.0 0.35 0.012 0.09
        sus 3.0 0.18 0.012 0.09
      -- ピコピコ：四角い波を、一瞬だけ鳴らす（昔のゲーム機のような音）
      "chip" -> tone kit b o { typ = "square", gain = o.gain * 0.45, cutoff = 4000.0, decay = if plucked then o.decay * 0.7 else 0.0, dur = if plucked then o.dur else min o.dur 0.08, release = 0.03 }
      -- 弦：のこぎり波を、低域フィルタで丸くして、はじく
      "pluck" -> tone kit b o { typ = "sawtooth", gain = o.gain * 0.5, cutoff = 1600.0, decay = if plucked then o.decay * 0.8 else 0.16, release = 0.08 }
      -- グラス：基音に、ずれた倍音（2.76・5.4倍）を足した、ガラスをはじくような音
      "glass" -> do
        pl 1.0 0.8 (if plucked then o.decay * 1.2 else 0.22)
        pl 2.76 0.3 0.08
        pl 5.4 0.1 0.04
      -- ポップ：高いところから下がる、まるい音
      "pop" -> tone kit b o { f = o.f * 1.5, glide = o.f, dur = 0.05, typ = "sine", decay = if plucked then o.decay * 0.7 else 0.07, release = 0.05 }
      -- 木管：基音と3倍音（クラリネットのような奇数倍音）を、息を入れるようにゆっくり立ち上げる
      _ -> do
        sus 1.0 0.8 0.05 0.12
        sus 3.0 0.12 0.05 0.12
  where
  plucked = o.decay > 0.0
  -- のばす楽器では、はじく音（decay 指定）も短くのばす音にする
  len = if plucked then o.decay * 3.0 + 0.06 else o.dur
  gl m = if o.glide > 0.0 then o.glide * m else 0.0
  pl m g d = tone kit b o { f = o.f * m, glide = gl m, gain = o.gain * g, typ = "sine", decay = d, dur = o.dur }
  sus m g att rel = tone kit b o { f = o.f * m, glide = gl m, gain = o.gain * g, typ = "sine", decay = 0.0, dur = len, attack = max o.attack att, release = rel }

-- | オルゴールのような鐘の音（基音＋小さな倍音）
bell :: Kit -> Bus -> Number -> Number -> Number -> Number -> Effect Unit
bell kit b m t amp decay = do
  let k = if b.sfx then kit.soft else 0.0 -- やわらかいほど、きらっとした倍音を弱く
  if b.sfx && kit.inst /= "bell" then note kit b tone0 { f = mtof m, t = t, gain = amp, decay = decay }
  else do
    tone kit b tone0 { f = mtof m, t = t, gain = amp, decay = decay }
    tone kit b tone0 { f = mtof m * 2.0, t = t, gain = amp * 0.18 * (1.0 - 0.8 * k), decay = decay * 0.5 }

arp :: Kit -> Array Int -> Number -> Number -> Number -> Number -> Effect Unit
arp kit notes t gap amp decay =
  forWithIndex_ notes \i m -> bell kit kit.g.sfxBus (toNumber m) (t + toNumber i * gap * sfxShort) amp decay
