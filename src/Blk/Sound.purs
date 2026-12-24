-- | 効果音と BGM。音声ファイルは使わず、その場で合成する。
-- | 柔らかく聞こえるように：正弦波・三角波だけを使い、低域フィルタで角を取り、
-- | 立ち上がりと余韻をなだらかにして、軽い残響をかける。
-- | 効果音は「やわらかさ」（soft 0〜1）でさらに丸くできる：音を少し低く、高い音を小さく、
-- | 高域を削り、立ち上がりをゆっくりに、雑音（ザッという音）を弱く、残響を少し深く
-- | 前半は Web Audio の薄い橋渡し（Sound.js）と音の部品（tone・noise・note・bell・arp）、後半が効果音と BGM の組み立て
module Blk.Sound
  ( Opts
  , Sound
  , Bgm
  , Song
  , Track
  , Sfx
  , Ctx
  , Node
  , Buffer
  , Timer
  , Bus
  , Graph
  , Kit
  , newSound
  , unlock
  , applyVolume
  , setDuck
  , suspend
  , resume
  , play
  , setBgm
  , stopBgm
  , hasBgm
  , sfxList
  , tracks
  , composeSong
  , Inst
  , instruments
  ) where

import Prelude

import Data.FoldableWithIndex (forWithIndex_)
import Data.Int (toNumber, floor)
import Data.Nullable (Nullable, toMaybe)
import Data.Number (pow)
import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3, EffectFn4, runEffectFn1, runEffectFn2, runEffectFn3, runEffectFn4)
import Data.Array as Arr
import Blk.Engine (comboFrom)
import Data.Foldable (for_)
import Data.Int.Bits (xor, zshr, (.|.))
import Data.Maybe (Maybe(..), fromMaybe)
import Effect.Ref as Ref
import Data.Tuple (Tuple(..))
import Foreign.Object as O

-- ===== Web Audio と音の部品 =====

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

-- | Web Audio を作る（使えなければ null）
newContext :: Effect (Nullable Ctx)
newContext = newContextImpl

-- | Web Audio の状態（running・suspended など）
state :: Ctx -> Effect String
state = runEffectFn1 stateImpl

-- | Web Audio の現在時刻（秒）
now :: Ctx -> Effect Number
now = runEffectFn1 nowImpl

-- | 音を再開する
resumeCtx :: Ctx -> Effect Unit
resumeCtx = runEffectFn1 resumeImpl

-- | 音を止める
suspendCtx :: Ctx -> Effect Unit
suspendCtx = runEffectFn1 suspendImpl

-- | 音が大きくなりすぎないようにする部品を作る
compressor :: Ctx -> Effect Node
compressor = runEffectFn1 compressorImpl

-- | 音量の部品を作る
gain :: Ctx -> Effect Node
gain = runEffectFn1 gainImpl

-- | 発振器（波の形 typ）を作る
osc :: Ctx -> String -> Effect Node
osc = runEffectFn2 oscImpl

-- | フィルター（種類・周波数・Q）を作る
filter :: Ctx -> String -> Number -> Number -> Effect Node
filter = runEffectFn4 filterImpl

-- | 音のデータ（バッファ）を鳴らす部品を作る
source :: Ctx -> Buffer -> Effect Node
source = runEffectFn2 sourceImpl

-- | 残響の部品（バッファ＝反響の形）を作る
convolver :: Ctx -> Buffer -> Effect Node
convolver = runEffectFn2 convolverImpl

-- | 部品をつなぐ（a から b へ）
connect :: Node -> Node -> Effect Unit
connect = runEffectFn2 connectImpl

-- | 値をすぐ設定する
setValue :: Param -> Number -> Effect Unit
setValue = runEffectFn2 setValueImpl

-- | 指定した時刻に値を設定する
setAt :: Param -> Number -> Number -> Effect Unit
setAt = runEffectFn3 setAtImpl

-- | 指定した時刻までに、直線的に値を変える
linearTo :: Param -> Number -> Number -> Effect Unit
linearTo = runEffectFn3 linearToImpl

-- | 指定した時刻までに、指数的に値を変える
expTo :: Param -> Number -> Number -> Effect Unit
expTo = runEffectFn3 expToImpl

-- | 指定した時刻から、目標の値へなめらかに近づける（最後の数は近づく速さ）
targetAt :: Param -> Number -> Number -> Number -> Effect Unit
targetAt = runEffectFn4 targetAtImpl

-- | 指定した時刻に鳴らし始め、止める
startStop :: Node -> Number -> Number -> Effect Unit
startStop = runEffectFn3 startStopImpl

-- | 残響用の反響の形を作る（長さ：秒）
impulse :: Ctx -> Number -> Effect Buffer
impulse = runEffectFn2 impulseImpl

-- | ノイズのバッファを作る
newNoise :: Ctx -> Effect Buffer
newNoise = runEffectFn1 noiseImpl

-- | 一定の間隔(ms)で処理を行う（BGM の拍用）
setInterval :: Int -> Effect Unit -> Effect Timer
setInterval = runEffectFn2 setIntervalImpl

-- | setInterval を止める
clearInterval :: Timer -> Effect Unit
clearInterval = runEffectFn1 clearIntervalImpl

-- | 鳴らす先。sfx は効果音の流れ（やわらかさが効く）
type Bus = { node :: Node, sfx :: Boolean }

-- | 音の配線の全体：本線・残響・効果音とBGMそれぞれの通り道と残響への送り・ノイズの素
type Graph =
  { ac :: Ctx, out :: Node, verb :: Node, sfxBus :: Bus, sfxSend :: Node, bgmBus :: Bus, bgmSend :: Node, noiseBuf :: Buffer }

-- | MIDI の音の番号を周波数(Hz)にする
mtof :: Number -> Number
mtof m = 440.0 * pow 2.0 ((m - 69.0) / 12.0)

-- | mtof の整数版
mtofI :: Int -> Number
mtofI = mtof <<< toNumber

-- ===== 音の部品 =====

-- | decay を 0 より大きくすると、鳴らした瞬間から自然に減衰する（はじく音）。0 なら dur のあいだ伸ばす
type ToneOpts =
  { f :: Number, t :: Number, dur :: Number, typ :: String, gain :: Number, attack :: Number, decay :: Number
  , release :: Number, cutoff :: Number, glide :: Number, detune :: Number }

-- | 音の既定値（これを書き換えて使う）
tone0 :: ToneOpts
tone0 = { f: 440.0, t: 0.0, dur: 0.2, typ: "sine", gain: 0.2, attack: 0.008, decay: 0.0, release: 0.15, cutoff: 3000.0, glide: 0.0, detune: 0.0 }

-- | 鳴らすときの道具（効果音の表から使う）
type Kit = { g :: Graph, soft :: Number, inst :: String }

-- | 効果音の長さの倍率（音の長さ・余韻・雑音を、この割合に縮める。BGM には効かない）
sfxShort :: Number
sfxShort = 0.65

-- | 「やわらかさ」の効き方。k（0〜1）に掛けて使う
softness ::
  { cents :: Number, highFrom :: Number, highPow :: Number, quieter :: Number
  , cutoffTop :: Number, cutoffCut :: Number, cutoffFloor :: Number, attackMin :: Number, attackAdd :: Number
  , longer :: Number, roundFrom :: Number, noiseDull :: Number, noiseQuiet :: Number }
softness =
  { cents: 700.0 -- 音を下げる（セント。700 で5度）
  , highFrom: 600.0, highPow: 1.2 -- この周波数より高い音ほど、小さくする
  , quieter: 0.2 -- 全体の音量を下げる割合
  , cutoffTop: 2500.0, cutoffCut: 0.75, cutoffFloor: 200.0 -- 高域を削る（上限を決めてから削り、最低は残す）
  , attackMin: 0.004, attackAdd: 0.04 -- 立ち上がり(秒)
  , longer: 0.8 -- 余韻を伸ばす割合
  , roundFrom: 0.3 -- これ以上なら、三角波を正弦波にする
  , noiseDull: 0.7, noiseQuiet: 0.9 -- 雑音をこもらせて、小さくする
  }

-- | 音の配線：残響の長さ(秒)と、残響へ送る量（効果音は、やわらかいほど足す）
reverbSec :: Number
reverbSec = 2.4

reverbSend :: { sfx :: Number, sfxSoft :: Number, bgm :: Number }
reverbSend = { sfx: 0.18, sfxSoft: 0.32, bgm: 0.45 }

-- | 設定の音量 1 のときの大きさと、変えるときになめらかに追いつく速さ(秒)
masterGain :: { sfx :: Number, bgm :: Number, sfxTime :: Number, bgmTime :: Number }
masterGain = { sfx: 0.9, bgm: 0.55, sfxTime: 0.05, bgmTime: 0.15 }

-- | 同じ効果音を続けて鳴らす最短の間隔(秒)と、鳴らし始めを先にする時間(秒)
sfxTiming :: { minGap :: Number, lead :: Number }
sfxTiming = { minGap: 0.06, lead: 0.005 }

-- | BGM の予約：始めるまでの時間(秒)・予約を進める間隔(ms)・先に予約しておく長さ(秒)
bgmClock :: { lead :: Number, tickMs :: Int, ahead :: Number }
bgmClock = { lead: 0.1, tickMs: 30, ahead: 0.2 }

-- | 連続消去の音が高くなる上限（連続回数）
comboPitchMax :: Int
comboPitchMax = 10

-- | 音を1つ鳴らす：発振器→フィルター→音量の変化（立ち上がり・減衰・余韻）→通り道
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
          { detune = o0.detune - softness.cents * k -- 低く
          , gain = (if o0.f > softness.highFrom then o0.gain * pow (softness.highFrom / o0.f) (softness.highPow * k) else o0.gain) * (1.0 - softness.quieter * k) -- 高い音ほど小さく、全体を少し控えめに
          , cutoff = min o0.cutoff softness.cutoffTop * (1.0 - softness.cutoffCut * k) + softness.cutoffFloor -- 高域を削る
          , attack = max o0.attack (softness.attackMin + softness.attackAdd * k) -- 立ち上がりをゆっくり（「プチッ」を消す）
          , decay = o0.decay * (1.0 + softness.longer * k) -- 余韻を長く
          , typ = if k >= softness.roundFrom && o0.typ == "triangle" then "sine" else o0.typ -- 角のある音色を丸い音色に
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

-- | ノイズ1つの設定：開始時刻・長さ・音量・周波数・フィルターの種類
type NoiseOpts = { t :: Number, dur :: Number, gain :: Number, freq :: Number, typ :: String }

-- | ノイズの既定値
noise0 :: NoiseOpts
noise0 = { t: 0.0, dur: 0.1, gain: 0.05, freq: 800.0, typ: "lowpass" }

-- | ノイズを1つ鳴らす（打楽器や風の音に使う）
noise :: Kit -> Bus -> NoiseOpts -> Effect Unit
noise kit b o = do
  let
    k = if b.sfx then kit.soft else 0.0
    ac = kit.g.ac
    sh = if b.sfx then sfxShort else 1.0
  src <- source ac kit.g.noiseBuf
  f <- filter ac o.typ (o.freq * (1.0 - softness.noiseDull * k)) 1.0 -- 雑音を弱く、こもった音に
  g <- gain ac
  setAt (gainParam g) (o.gain * (1.0 - softness.noiseQuiet * k)) o.t
  targetAt (gainParam g) 0.0 o.t (o.dur * sh / 3.0)
  connect src f
  connect f g
  connect g b.node
  startStop src o.t (o.t + o.dur * sh * 2.0 + 0.05)

-- | 効果音の音色（メニューの「効果音の音色」。bell は今までの音）
type Inst = { id :: String, name :: String }

-- | 音色の表（note で選ぶ。鐘・木琴・マリンバなど、倍音と減衰の組み合わせ）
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

-- | 鐘の音（MIDI の番号 notes）を、gap 秒の間隔で順に鳴らす（amp：音量、decay：余韻。効果音の流れだけ）
arp :: Kit -> Array Int -> Number -> Number -> Number -> Number -> Effect Unit
arp kit notes t gap amp decay =
  forWithIndex_ notes \i m -> bell kit kit.g.sfxBus (toNumber m) (t + toNumber i * gap * sfxShort) amp decay

-- ===== 効果音と BGM =====

-- | 音量など（0〜1）。画面側の設定をそのつど読む
type Opts = { sfx :: Number, bgm :: Number, soft :: Number, inst :: String }

-- | 曲のメロディ（1拍ごとの音の度数。Nothing は休み）。曲の seed から決まった並びで作る（composeSong）
type Song = { melody :: Array (Maybe Int) }

-- | いま流れている BGM：曲の設定（track）・メロディ・何拍目か・次の拍を鳴らす時刻
type Bgm = { track :: Track, song :: Song, step :: Int, next :: Number }

-- | 音の全体：設定の読み出し、Web Audio の部品（最初に音を出すときに作る）、効果音ごとの前回の時刻（間引き用）、BGM を下げる量（duck）、BGM の状態とタイマー
type Sound =
  { opts :: Effect Opts
  , graph :: Ref.Ref (Maybe Graph)
  , last :: Ref.Ref (O.Object Number)
  , duck :: Ref.Ref Number
  , bgm :: Ref.Ref (Maybe Bgm)
  , timer :: Ref.Ref (Maybe Timer)
  }

-- | 音の入れ物を作る（まだ Web Audio は作らない。ブラウザは操作のあとでないと音を出せないため）
newSound :: Effect Opts -> Effect Sound
newSound opts = do
  graph <- Ref.new Nothing
  last <- Ref.new O.empty
  duck <- Ref.new 1.0
  bgm <- Ref.new Nothing
  timer <- Ref.new Nothing
  pure { opts, graph, last, duck, bgm, timer }

-- | 効果音のやわらかさ（0〜1）
softOf :: Sound -> Effect Number
softOf s = s.opts <#> \o -> max 0.0 (min 1.0 o.soft)

-- | ブラウザの決まりで、音はタップなどの操作のあとでないと鳴らせない
unlock :: Sound -> Effect Boolean
unlock s = do
  g0 <- Ref.read s.graph
  g <- case g0 of
    Just g -> pure (Just g)
    Nothing -> do
      mac <- toMaybe <$> newContext
      case mac of
        Nothing -> pure Nothing
        Just ac -> do
          out <- compressor ac
          connect out (destination ac)
          verb <- convolver ac =<< impulse ac reverbSec
          connect verb out
          sb <- bus ac out verb reverbSend.sfx
          bb <- bus ac out verb reverbSend.bgm
          noiseBuf <- newNoise ac
          let g = { ac, out, verb, sfxBus: { node: sb.g, sfx: true }, sfxSend: sb.send, bgmBus: { node: bb.g, sfx: false }, bgmSend: bb.send, noiseBuf }
          Ref.write (Just g) s.graph
          applyVolume s
          pure (Just g)
  case g of
    Nothing -> pure false
    Just g' -> do
      st <- state g'.ac
      when (st == "suspended") (resumeCtx g'.ac)
      pure true

-- | 音の通り道を作る：本線（out）と残響（verb）に、reverb の量で分けて送る
bus :: Ctx -> Node -> Node -> Number -> Effect { g :: Node, send :: Node }
bus ac out verb reverb = do
  g <- gain ac
  send <- gain ac
  setValue (gainParam send) reverb
  connect g out
  connect g send
  connect send verb
  pure { g, send }

-- | 設定の音量を、本線・残響・BGM の大きさに反映する（BGM は duck で下げる）
applyVolume :: Sound -> Effect Unit
applyVolume s = Ref.read s.graph >>= case _ of
  Nothing -> pure unit
  Just g -> do
    o <- s.opts
    k <- softOf s
    d <- Ref.read s.duck
    t <- now g.ac
    targetAt (gainParam g.sfxBus.node) (o.sfx * masterGain.sfx) t masterGain.sfxTime
    targetAt (gainParam g.sfxSend) (reverbSend.sfx + reverbSend.sfxSoft * k) t masterGain.sfxTime -- やわらかいほど残響を深く
    targetAt (gainParam g.bgmBus.node) (o.bgm * masterGain.bgm * d) t masterGain.bgmTime

-- | BGM を一時的に下げる割合を決める（効果音を聞こえやすくするため）
setDuck :: Sound -> Number -> Effect Unit
setDuck s v = Ref.write v s.duck *> applyVolume s

-- | 音を止める（一時停止中など）
suspend :: Sound -> Effect Unit
suspend s = Ref.read s.graph >>= for_ <@> \g -> suspendCtx g.ac

-- | 音を再開する
resume :: Sound -> Effect Unit
resume s = Ref.read s.graph >>= for_ <@> \g -> resumeCtx g.ac

-- ===== 効果音 =====

-- | 効果音1つ：id・名前・鳴らし方（道具 Kit・鳴らし始める時刻・連続消去の数などの引数）
type Sfx = { id :: String, name :: String, play :: Kit -> Number -> Int -> Effect Unit }

-- | 効果音の一覧。name はメニューの試聴ボタンに出る
sfxList :: Array Sfx
sfxList =
  [ { id: "move", name: "移動", play: \s t _ -> note s (sb s) tone0 { f = mtofI 84, t = t, gain = 0.08, decay = 0.025 } }
  , { id: "rotate", name: "回転", play: \s t _ -> note s (sb s) tone0 { f = mtofI 86, glide = mtofI 91, t = t, dur = 0.06, typ = "triangle", gain = 0.11, decay = 0.045, cutoff = 2400.0 } }
  , { id: "soft", name: "ゆっくり落下", play: \s t _ -> note s (sb s) tone0 { f = mtofI 62, t = t, gain = 0.05, decay = 0.03 } }
  , { id: "hard", name: "一気に落下", play: \s t _ -> do
        tone s (sb s) tone0 { f = 200.0, glide = 70.0, t = t, dur = 0.18, gain = 0.32, decay = 0.08 }
        noise s (sb s) noise0 { t = t, dur = 0.1, gain = 0.1, freq = 450.0 }
    }
  , { id: "lock", name: "着地", play: \s t _ -> do
        note s (sb s) tone0 { f = mtofI 57, t = t, gain = 0.12, decay = 0.045 }
        note s (sb s) tone0 { f = mtofI 64, t = t, gain = 0.05, decay = 0.035 }
    }
  , { id: "clear1", name: "×1", play: \s t _ -> arp s [ 79, 84 ] t 0.07 0.14 0.35 }
  , { id: "clear2", name: "×2", play: \s t _ -> arp s [ 79, 84, 88 ] t 0.065 0.14 0.35 }
  , { id: "clear3", name: "×3", play: \s t _ -> arp s [ 76, 79, 84, 88 ] t 0.06 0.14 0.35 }
  , { id: "clear4", name: "×4", play: \s t _ -> do
        arp s [ 72, 76, 79, 84, 88, 91 ] t 0.055 0.15 0.5
        arp s [ 96, 100 ] (t + 0.26) 0.06 0.05 0.5
    }
  , { id: "garbage", name: "せり上がり", play: \s t _ -> do
        tone s (sb s) tone0 { f = 160.0, glide = 90.0, t = t, dur = 0.3, typ = "triangle", gain = 0.2, decay = 0.12, cutoff = 600.0 }
        noise s (sb s) noise0 { t = t, dur = 0.25, gain = 0.06, freq = 280.0 }
    }
  , { id: "attack", name: "攻撃", play: \s t _ -> do
        tone s (sb s) tone0 { f = 480.0, glide = 1100.0, t = t, dur = 0.18, typ = "triangle", gain = 0.06, decay = 0.08, cutoff = 1800.0 }
        bell s (sb s) 91.0 (t + 0.12) 0.05 0.25
    }
  , { id: "levelup", name: "レベルアップ", play: \s t _ -> arp s [ 79, 83, 86, 91 ] t 0.05 0.12 0.4 }
  , { id: "rush", name: "おじゃまタイム", play: \s t _ -> arp s [ 88, 84, 88, 84 ] t 0.15 0.12 0.4 }
  , { id: "out", name: "脱落", play: \s t _ ->
        forWithIndex_ [ 76, 72, 67 ] \i m -> note s (sb s) tone0 { f = mtofI m, t = t + toNumber i * 0.09, typ = "triangle", gain = 0.1, decay = 0.1, cutoff = 1500.0 }
    }
  , { id: "win", name: "勝利", play: \s t _ -> do
        arp s [ 72, 76, 79 ] t 0.13 0.13 0.4
        for_ [ 72, 76, 79, 84 ] \m -> note s (sb s) tone0 { f = mtofI m, t = t + 0.3, dur = 0.8, typ = "triangle", gain = 0.07, attack = 0.04, release = 0.6, cutoff = 1800.0 }
    }
  , { id: "lose", name: "ゲームオーバー", play: \s t _ -> do
        forWithIndex_ [ 76, 74, 72 ] \i m -> note s (sb s) tone0 { f = mtofI m, t = t + toNumber i * 0.15, dur = 0.14, typ = "triangle", gain = 0.1, release = 0.3, cutoff = 1200.0 }
        note s (sb s) tone0 { f = mtofI 69, t = t + 0.45, dur = 0.6, typ = "triangle", gain = 0.1, attack = 0.03, release = 0.7, cutoff = 1000.0 }
    }
  , { id: "pause", name: "一時停止", play: \s t _ -> arp s [ 79, 72 ] t 0.1 0.1 0.25 }
  , { id: "resume", name: "再開", play: \s t _ -> arp s [ 72, 79 ] t 0.1 0.1 0.25 }
  , { id: "hold", name: "HOLD", play: \s t _ -> do
        note s (sb s) tone0 { f = mtofI 76, glide = mtofI 72, t = t, dur = 0.09, typ = "triangle", gain = 0.1, decay = 0.06, cutoff = 2000.0 }
        note s (sb s) tone0 { f = mtofI 83, t = t + 0.05, gain = 0.05, decay = 0.05 }
    }
  , { id: "combo", name: "連続消去", play: \s t n -> -- 続くほど音が高くなる
        let up = min n comboPitchMax - comboFrom in arp s [ 84 + up, 88 + up, 91 + up ] (t + 0.18) 0.05 0.1 0.3
    }
  , { id: "tap", name: "ボタン", play: \s t _ -> note s (sb s) tone0 { f = mtofI 84, t = t, gain = 0.08, decay = 0.02 } }
  , { id: "start", name: "スタート", play: \s t _ -> do
        arp s [ 72, 79, 84 ] t 0.09 0.13 0.45
        for_ [ 60, 67, 72 ] \m -> note s (sb s) tone0 { f = mtofI m, t = t, dur = 0.5, typ = "triangle", gain = 0.04, attack = 0.05, release = 0.6, cutoff = 1200.0 }
    }
  ]
  where
  sb s = s.g.sfxBus

-- | id から効果音を引く表（sfxList から作る）
sfxTable :: O.Object Sfx
sfxTable = O.fromFoldable (map (\x -> Tuple x.id x) sfxList)

-- | 効果音を鳴らす。force でなければ、同じ音が続きすぎないように間引く。arg は連続消去の数など
play :: Sound -> String -> Boolean -> Int -> Effect Unit
play s name force arg = Ref.read s.graph >>= case _ of
  Nothing -> pure unit
  Just g -> do
    st <- state g.ac
    o <- s.opts
    case O.lookup name sfxTable of
      Just x | st == "running" && o.sfx > 0.0 -> do
        t <- now g.ac
        last <- Ref.read s.last
        when (force || t - fromMaybe 0.0 (O.lookup name last) >= sfxTiming.minGap) do
          Ref.write (O.insert name t last) s.last
          k <- softOf s
          x.play { g, soft: k, inst: o.inst } (t + sfxTiming.lead) arg
      _ -> pure unit

-- ===== BGM（5曲） =====

-- | prog はコード進行（音階の何番目を根音にするか）。メロディは seed から毎回同じものが作られる
type Track =
  { id :: String, name :: String, bpm :: Number, root :: Int, scale :: Array Int, prog :: Array Int
  , arp :: String, hat :: Boolean, seed :: Int, density :: Number }

-- | 長音階の半音の並び
major :: Array Int
major = [ 0, 2, 4, 5, 7, 9, 11 ]

-- | 短音階の半音の並び
minor :: Array Int
minor = [ 0, 2, 3, 5, 7, 8, 10 ]

-- | ドリアン音階の半音の並び
dorian :: Array Int
dorian = [ 0, 2, 3, 5, 7, 9, 10 ]

-- | BGM の曲の表（音階・和音の進行・速さ・音色など）
tracks :: Array Track
tracks =
  [ { id: "soyokaze", name: "そよかぜ", bpm: 84.0, root: 60, scale: major, prog: [ 0, 4, 5, 3 ], arp: "pluck", hat: false, seed: 3, density: 0.55 }
  , { id: "yuyake", name: "ゆうやけ", bpm: 72.0, root: 65, scale: major, prog: [ 1, 4, 0, 5 ], arp: "pluck", hat: false, seed: 11, density: 0.45 }
  , { id: "hoshizora", name: "ほしぞら", bpm: 66.0, root: 57, scale: minor, prog: [ 0, 5, 2, 6 ], arp: "bell", hat: false, seed: 7, density: 0.4 }
  , { id: "pokapoka", name: "ぽかぽか", bpm: 104.0, root: 67, scale: major, prog: [ 0, 3, 4, 0 ], arp: "pluck", hat: true, seed: 21, density: 0.6 }
  , { id: "amefuri", name: "あめふり", bpm: 78.0, root: 62, scale: dorian, prog: [ 0, 3, 0, 4 ], arp: "bell", hat: true, seed: 5, density: 0.5 }
  ]

-- | 1小節を8分音符8つで刻む
steps :: Int
steps = 8

-- | 決まった並びの乱数（同じ曲が毎回同じに聞こえるように）。次の種と 0〜1 の値を返す
rng :: Int -> { seed :: Int, v :: Number }
rng seed0 =
  let
    seed = seed0 + 0x6d2b79f5
    t1 = imul (seed `xor` (seed `zshr` 15)) (1 .|. seed)
    t2 = (t1 + imul (t1 `xor` (t1 `zshr` 7)) (61 .|. t1)) `xor` t1
    u = t2 `xor` (t2 `zshr` 14)
    un = toNumber u + (if u < 0 then 4294967296.0 else 0.0)
  in
    { seed, v: un / 4294967296.0 }

-- | 配列の i 番目（範囲外は 0）
at :: Array Int -> Int -> Int
at xs i = fromMaybe 0 (Arr.index xs i)

-- | 曲の度数 deg を、MIDI の音の番号にする（7度ごとに1オクターブ上がる）
midiOf :: Track -> Int -> Int
midiOf tr deg = tr.root + 12 * (deg `div` 7) + at tr.scale (deg `mod` 7)

-- | メロディの度数の範囲と、小節の拍の頭を休みにする割合（ほかの拍は曲の density）
melodyRange :: { lo :: Int, hi :: Int }
melodyRange = { lo: 5, hi: 14 }

strongRest :: Number
strongRest = 0.92

-- | 4小節のメロディを作り、後半は最後の小節だけ変えて、根音で終わる8小節にする
composeSong :: Track -> Song
composeSong tr =
  let
    four = go 0 (at tr.prog 0 + 9) tr.seed []
    tailBar = bar 3 four.cur four.seed true
    a = four.notes
  in
    { melody: a <> Arr.take (steps * 3) a <> tailBar.notes }
  where
  go b cur seed acc
    | b >= 4 = { notes: acc, cur, seed }
    | otherwise = let x = bar b cur seed false in go (b + 1) x.cur x.seed (acc <> x.notes)
  bar b cur0 seed0 end = loop 0 cur0 seed0 []
    where
    c = at tr.prog (b `mod` 4) + 7
    loop s cur seed out
      | s >= steps = { notes: out, cur, seed }
      | end && s == 0 = loop (s + 1) c seed (Arr.snoc out (Just c))
      | end && s > 2 = loop (s + 1) cur seed (Arr.snoc out Nothing)
      | otherwise =
          let
            r1 = rng seed
            strong = s `mod` 4 == 0
          in
            if r1.v > (if strong then strongRest else tr.density) then loop (s + 1) cur r1.seed (Arr.snoc out Nothing)
            else
              let
                cands0 = if s `mod` 2 == 0 then [ c, c + 2, c + 4, c + 7, c - 3 ] else [ cur - 2, cur - 1, cur + 1, cur + 2 ]
                cands = Arr.sortBy (comparing \x -> absI (x - cur)) cands0
                r2 = rng r1.seed
                pick = at cands (floor (r2.v * toNumber (min 3 (Arr.length cands))))
                cur' = max melodyRange.lo (min melodyRange.hi pick)
              in
                loop (s + 1) cur' r2.seed (Arr.snoc out (Just cur'))
  absI x = if x < 0 then -x else x

-- | 分散和音の順（和音の何番目の音を鳴らすか）
arpOrder :: Array Int
arpOrder = [ 0, 2, 1, 2, 0, 2, 1, 2 ]

-- | BGM の1拍を鳴らす：パッド（小節の頭）・ベース・分散和音・ハイハット・メロディ
playStep :: Kit -> Track -> Song -> Int -> Number -> Number -> Effect Unit
playStep kit tr song step t sd = do
  let
    b = kit.g.bgmBus
    barIdx = step `div` steps
    st = step `mod` steps
    c = at tr.prog (barIdx `mod` 4)
    chord = [ c, c + 2, c + 4 ]
    melodyLen = Arr.length song.melody
    noteAt i = join (Arr.index song.melody i)
  when (st == 0) do -- やわらかいパッド（小節の頭で和音を伸ばす）
    for_ chord \d -> for_ [ -7.0, 7.0 ] \det ->
      tone kit b tone0 { f = mtofI (midiOf tr d), t = t, dur = sd * toNumber steps * 0.9, typ = "triangle", gain = 0.022, attack = 0.35, release = 0.8, cutoff = 900.0, detune = det }
  when (st == 0 || st == 4) do -- ベース
    tone kit b tone0 { f = mtofI (midiOf tr c - 12), t = t, gain = 0.13, decay = sd * 1.6, cutoff = 500.0 }
  let chordNote = midiOf tr (at chord (at arpOrder st))
  if tr.arp == "pluck" then -- 分散和音
    tone kit b tone0 { f = mtofI chordNote, t = t, typ = "triangle", gain = 0.035, decay = 0.18, cutoff = 1400.0 }
  else when (st `mod` 3 == 0) (bell kit b (toNumber (chordNote + 12)) t 0.03 0.5)
  when (tr.hat && st `mod` 2 == 1) (noise kit b noise0 { t = t, dur = 0.03, gain = 0.012, freq = 7000.0, typ = "highpass" })
  case noteAt step of -- メロディ（次の音まで、最大2拍のばす）
    Nothing -> pure unit
    Just m -> do
      let
        len = holdLen 1
        holdLen l = if l < 4 && noteAt ((step + l) `mod` melodyLen) == Nothing then holdLen (l + 1) else l
      tone kit b tone0 { f = mtofI (midiOf tr m), t = t, dur = sd * toNumber len * 0.85, typ = if tr.arp == "bell" then "sine" else "triangle", gain = 0.06, attack = 0.03, release = 0.25, cutoff = 1800.0 }

-- | BGM が流れているか
hasBgm :: Sound -> Effect Boolean
hasBgm s = Ref.read s.bgm <#> case _ of
  Just _ -> true
  Nothing -> false

-- | BGM を止める（タイマーも捨てる）
stopBgm :: Sound -> Effect Unit
stopBgm s = do
  Ref.read s.timer >>= for_ <@> clearInterval
  Ref.write Nothing s.timer
  Ref.write Nothing s.bgm

-- | 曲を変える（"off" や知らない id なら止めるだけ）
setBgm :: Sound -> String -> Effect Unit
setBgm s id = do
  stopBgm s
  g <- Ref.read s.graph
  case g, Arr.find (\k -> k.id == id) tracks of
    Just g', Just track -> do
      t <- now g'.ac
      Ref.write (Just { track, song: composeSong track, step: 0, next: t + bgmClock.lead }) s.bgm
      timer <- setInterval bgmClock.tickMs (schedule s)
      Ref.write (Just timer) s.timer
    _, _ -> pure unit

-- | 少し先までの音符を予約しておく（タイマーのずれで音が乱れないように）
schedule :: Sound -> Effect Unit
schedule s = do
  mb <- Ref.read s.bgm
  mg <- Ref.read s.graph
  case mb, mg of
    Just b, Just g -> do
      t0 <- now g.ac
      k <- softOf s
      let
        sd = 60.0 / b.track.bpm / 2.0
        n = Arr.length b.song.melody
        loop bg
          | bg.next < t0 + bgmClock.ahead = do
              playStep { g, soft: k, inst: "bell" } b.track b.song bg.step bg.next sd
              loop bg { step = (bg.step + 1) `mod` n, next = bg.next + sd }
          | otherwise = pure bg
      b' <- loop b
      Ref.write (Just b') s.bgm
    _, _ -> pure unit
