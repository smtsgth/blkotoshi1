-- | 効果音と BGM。音声ファイルは使わず、その場で合成する。
-- | 柔らかく聞こえるように：主に正弦波・三角波を使い（音色の「ピコピコ」「弦」だけは四角波・のこぎり波）、低域フィルタで角を取り、
-- | 立ち上がりと余韻をなだらかにして、軽い残響をかける。
-- | 効果音は「やわらかさ」（soft 0〜1）でさらに丸くできる：音を少し低く、高い音を小さく、
-- | 高域を削り、立ち上がりをゆっくりに、雑音（ザッという音）を弱く、残響を少し深く
-- | 前半は Web Audio の薄い橋渡し（Sound.js）と音の部品（tone・noise・note・bell・arp）、後半が効果音と BGM の組み立て。
-- | 音色・効果音の楽譜・BGM の曲と伴奏は Blk.Data.Sound にある
module Blk.Sound
  ( module Blk.Data.Sound -- 音色・効果音・曲の表（instruments・sfxList・tracks）など
  , Opts
  , Sound
  , Bgm
  , Song
  , Ctx
  , Node
  , Buffer
  , Timer
  , Bus
  , Graph
  , Kit
  , newSound
  , unlock
  , warm
  , applyVolume
  , setDuck
  , suspend
  , resume
  , play
  , setBgm
  , hasBgm
  ) where

import Prelude

import Data.FoldableWithIndex (forWithIndex_)
import Data.Int (toNumber, floor)
import Data.Nullable (Nullable, toMaybe)
import Data.Number (pow)
import Blk.Data.Sound
  ( Decay(..), Inst, NoiseOpts, Sfx, Timbre(..), ToneOpts, Track, Voice(..), arpOrder, bellOvertone, bgmClock, bgmParts, comboPitchMax, fading
  , heldLength, instruments, masterGain, melodyRules, mtof, mtofI, noiseQ, progBars, reverb, reverbSend, sfxList, sfxShort, sfxTiming, softness
  , steps, tone0, toneQ, tracks, windInst )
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

-- ===== Web Audio の橋渡し =====

-- | 音全体（Ctx。AudioContext）、音の部品、部品のつまみ（音量・高さなど）、録った音、タイマー
foreign import data Ctx :: Type
foreign import data Node :: Type
foreign import data Param :: Type
foreign import data Buffer :: Type
foreign import data Timer :: Type

-- Web Audio の命令そのまま（〜Impl）。使うのは、下の同じ名前のほう
-- 音全体：作る（使えないブラウザでは null）・様子（"running" など）・いまの時刻（秒）・動かす・止める・出口（スピーカー）
foreign import newContextImpl :: Effect (Nullable Ctx)
foreign import stateImpl :: EffectFn1 Ctx String
foreign import nowImpl :: EffectFn1 Ctx Number
foreign import resumeImpl :: EffectFn1 Ctx Unit
foreign import suspendImpl :: EffectFn1 Ctx Unit
foreign import destination :: Ctx -> Node
-- 音の部品：大きすぎる音を抑える・音量・発振器（波の形）・フィルター（種類・周波数・鋭さ）・録った音・残響。connect で順につなぐ
foreign import compressorImpl :: EffectFn1 Ctx Node
foreign import gainImpl :: EffectFn1 Ctx Node
foreign import oscImpl :: EffectFn2 Ctx String Node
foreign import filterImpl :: EffectFn4 Ctx String Number Number Node
foreign import sourceImpl :: EffectFn2 Ctx Buffer Node
foreign import convolverImpl :: EffectFn2 Ctx Buffer Node
foreign import connectImpl :: EffectFn2 Node Node Unit
-- 部品のつまみ（音量・周波数・わずかな高さのずれ）
foreign import gainParam :: Node -> Param
foreign import freqParam :: Node -> Param
foreign import detuneParam :: Node -> Param
-- つまみの動かし方：すぐ変える・決まった時刻に変える・まっすぐ動かす・比で動かす（高さをすべらせる）・
-- 目標へだんだん近づける（最後の数は速さ。小さいほど速い）
foreign import setValueImpl :: EffectFn2 Param Number Unit
foreign import setAtImpl :: EffectFn3 Param Number Number Unit
foreign import linearToImpl :: EffectFn3 Param Number Number Unit
foreign import expToImpl :: EffectFn3 Param Number Number Unit
foreign import targetAtImpl :: EffectFn4 Param Number Number Number Unit
-- 鳴らし始める時刻と止める時刻
foreign import startStopImpl :: EffectFn3 Node Number Number Unit
-- 残響の響き（長さ・小さくなる速さ）と、雑音1秒ぶん
foreign import impulseImpl :: EffectFn3 Ctx Number Number Buffer
foreign import noiseImpl :: EffectFn1 Ctx Buffer
-- くり返しのタイマー（BGM の予約に使う）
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

-- | 鳴らし始める時刻と、止める時刻を決める
startStop :: Node -> Number -> Number -> Effect Unit
startStop = runEffectFn3 startStopImpl

-- | 残響用の反響の形を作る（長さ：秒、消え方：大きいほど早く消える）
impulse :: Ctx -> Number -> Number -> Effect Buffer
impulse = runEffectFn3 impulseImpl

-- | ノイズのバッファを作る
newNoise :: Ctx -> Effect Buffer
newNoise = runEffectFn1 noiseImpl

-- | 一定の間隔(ms)で処理を行う（BGM の音を少しずつ予約していくため）
setInterval :: Int -> Effect Unit -> Effect Timer
setInterval = runEffectFn2 setIntervalImpl

-- | setInterval を止める
clearInterval :: Timer -> Effect Unit
clearInterval = runEffectFn1 clearIntervalImpl

-- | 鳴らす先。sfx は効果音の流れ（やわらかさが効く）
type Bus = { node :: Node, sfx :: Boolean }

-- | 音の配線の全体：本線（out）・残響（verb）・効果音の通り道と残響への送り（やわらかさで量を変える）・BGM の通り道・ノイズの素
type Graph =
  { ac :: Ctx, out :: Node, verb :: Node, sfxBus :: Bus, sfxSend :: Node, bgmBus :: Bus, noiseBuf :: Buffer }

-- ===== 音の部品 =====

-- | 鳴らすときの道具：音の配線・効果音のやわらかさ（0〜1）・効果音の音色の id（BGM も同じ形で使う）
type Kit = { g :: Graph, soft :: Number, inst :: String }

-- | この流れに効かせる、やわらかさ（効果音だけ。BGM は 0）
softIn :: Kit -> Bus -> Number
softIn kit b = if b.sfx then kit.soft else 0.0

-- | この流れの、長さの倍率（効果音は短めに鳴らす）
shortIn :: Bus -> Number
shortIn b = if b.sfx then sfxShort else 1.0

-- | 音を1つ鳴らす：発振器→フィルター→音量の変化（立ち上がり・減衰・余韻）→通り道
tone :: Kit -> Bus -> ToneOpts -> Effect Unit
tone kit b oRaw = do
  let
    -- sh：長さの倍率（効果音は短め）、k：やわらかさ（BGM は 0 なので、下の変化は付かない）
    sh = shortIn b
    o0 = oRaw { dur = oRaw.dur * sh, decay = oRaw.decay * sh, release = oRaw.release * sh }
    k = softIn kit b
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
  -- 部品：発振器・音量・高い音を削るフィルター
  o1 <- osc ac o.typ
  g <- gain ac
  lp <- filter ac "lowpass" o.cutoff toneQ
  -- 高さ：glide があれば、鳴っている間に、その高さへすべらせる
  setAt (freqParam o1) o.f o.t
  when (o.glide > 0.0) (expTo (freqParam o1) o.glide (o.t + o.dur))
  setValue (detuneParam o1) o.detune
  -- 音量：0 から attack 秒で上げ、decay があればすぐ減り始める。無ければ dur だけのばしてから消す
  setAt (gainParam g) 0.0 o.t
  linearTo (gainParam g) o.gain (o.t + o.attack)
  if o.decay > 0.0 then targetAt (gainParam g) 0.0 (o.t + o.attack) o.decay
  else targetAt (gainParam g) 0.0 (o.t + o.dur) (o.release / fading.fade)
  -- つないで、消え切るころに止める
  connect o1 lp
  connect lp g
  connect g b.node
  startStop o1 o.t (o.t + o.attack + (if o.decay > 0.0 then o.decay * fading.rings else o.dur + o.release) + fading.margin)

-- | ノイズを1つ鳴らす（打楽器や風の音に使う）
noise :: Kit -> Bus -> NoiseOpts -> Effect Unit
noise kit b o = do
  let
    k = softIn kit b
    ac = kit.g.ac
    sh = shortIn b
  -- 雑音の元 → 周波数を選ぶフィルタ → 音量（だんだん消す）→ 出口、とつなぐ
  src <- source ac kit.g.noiseBuf
  f <- filter ac o.typ (o.freq * (1.0 - softness.noiseDull * k)) noiseQ -- 雑音を弱く、こもった音に
  g <- gain ac
  setAt (gainParam g) (o.gain * (1.0 - softness.noiseQuiet * k)) o.t
  targetAt (gainParam g) 0.0 o.t (o.dur * sh / fading.fade)
  connect src f
  connect f g
  connect g b.node
  startStop src o.t (o.t + o.dur * sh * fading.noise + fading.margin)

-- | id の音色（表に無ければ木管）
timbreOf :: String -> Timbre
timbreOf id = _.timbre (fromMaybe windInst (Arr.find (\i -> i.id == id) instruments))

-- | 高さのある効果音の1音。音色が「ベル」（Original）なら tone でそのまま、ほかは音色の表に合わせて倍音・立ち上がり・余韻を作る。
-- | 効果音の流れ（b.sfx）だけに効き、BGM には効かない。o.decay > 0 は「はじく音」、0 は「のばす音」
note :: Kit -> Bus -> ToneOpts -> Effect Unit
note kit b o
  | not b.sfx = tone kit b o
  | otherwise = case timbreOf kit.inst of
      Original -> tone kit b o
      -- はじく楽器・のばす楽器：高さと大きさの違う音（倍音）を重ねる
      Struck parts -> for_ parts \p -> pl p.mult p.gain (decayOf p.decay)
      Held parts -> for_ parts \p -> sus p.mult p.gain p.attack p.release
      -- 波の形をそのまま使う音色
      Wave w -> tone kit b o
        { typ = w.typ, gain = o.gain * w.gain, cutoff = w.cutoff, decay = decayOf w.decay
        , dur = case w.maxDur of
            Just m | not plucked -> min o.dur m
            _ -> o.dur
        , release = w.release
        }
      -- 高い所から、その音の高さへすべり落ちる音色
      Drop d -> tone kit b o { f = o.f * d.from, glide = o.f, dur = d.dur, typ = d.typ, decay = decayOf d.decay, release = d.release }
  where
  -- はじく音か
  plucked = o.decay > 0.0
  -- 余韻の長さ：決まった長さ（Fixed）か、もとの音の余韻に合わせて伸び縮みさせるか（Follow。もとがのばす音なら、決まった長さ d）
  decayOf = case _ of
    Fixed d -> d
    Follow k d -> if plucked then o.decay * k else d
  -- のばす楽器では、はじく音（decay 指定）も短くのばす音にする
  len = if plucked then o.decay * heldLength.perDecay + heldLength.add else o.dur
  -- すべる先の高さ（すべらない音は 0 のまま）
  gl m = if o.glide > 0.0 then o.glide * m else 0.0
  -- はじく音1つ（pl）、のばす音1つ（sus）。m：高さの倍率、g：大きさの倍率
  pl m g d = tone kit b o { f = o.f * m, glide = gl m, gain = o.gain * g, typ = "sine", decay = d, dur = o.dur }
  sus m g att rel = tone kit b o { f = o.f * m, glide = gl m, gain = o.gain * g, typ = "sine", decay = 0.0, dur = len, attack = max o.attack att, release = rel }

-- | オルゴールのような鐘の音（基音＋小さな倍音 bellOvertone）
bell :: Kit -> Bus -> Number -> Number -> Number -> Number -> Effect Unit
bell kit b m t amp decay = do
  let k = softIn kit b -- やわらかいほど、きらっとした倍音を弱く
  if b.sfx && not (original (timbreOf kit.inst)) then note kit b tone0 { f = mtof m, t = t, gain = amp, decay = decay }
  else do
    tone kit b tone0 { f = mtof m, t = t, gain = amp, decay = decay }
    tone kit b tone0 { f = mtof m * bellOvertone.mult, t = t, gain = amp * bellOvertone.gain * (1.0 - bellOvertone.softCut * k), decay = decay * bellOvertone.decay }
  where
  original = case _ of
    Original -> true
    _ -> false

-- | 鐘の音（MIDI の番号 notes）を、gap 秒の間隔で順に鳴らす（amp：音量、decay：余韻。効果音の流れだけ）
arp :: Kit -> Array Int -> Number -> Number -> Number -> Number -> Effect Unit
arp kit notes t gap amp decay =
  forWithIndex_ notes \i m -> bell kit kit.g.sfxBus (toNumber m) (t + toNumber i * gap * sfxShort) amp decay

-- ===== 効果音と BGM =====

-- | 音量とやわらかさ（0〜1）、音色の id。画面側の設定をそのつど読む
type Opts = { sfx :: Number, bgm :: Number, soft :: Number, inst :: String }

-- | 曲のメロディ（8分音符1つごとの音の度数。Nothing は休み）。曲の seed から決まった並びで作る（composeSong）
type Song = { melody :: Array (Maybe Int) }

-- | いま流れている BGM：曲の設定（track）・メロディ・何番目の8分音符か・それを鳴らす時刻
type Bgm = { track :: Track, song :: Song, step :: Int, next :: Number }

-- | 音の全体：設定の読み出し、Web Audio の部品（最初に音を出すときに作る）、効果音ごとの前回の時刻（間引き用）、BGM の大きさの倍率（duck。1 でふだんどおり）、BGM の状態とタイマー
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

-- | 音を使えるようにする：初めてなら Web Audio の部品を作り、動かす。使えないブラウザなら false。
-- | ブラウザの決まりで、音はタップやキーなどの操作のあとでないと鳴らせないので、操作のときに呼ぶ
unlock :: Sound -> Effect Boolean
unlock s = graphOf s >>= case _ of
  Nothing -> pure false
  -- 動き始めるのは少しあと（この時点では、まだ止まっていることがある）。もう動いていれば何も起きない
  Just g -> resumeCtx g.ac $> true

-- | 音の部品を先に作っておく（まだ鳴らさない）。残響を作るのは重く、「スタート」を押したときに作ると始まりが引っかかるため。
-- | もう作ってあれば（先に操作があったら）何もしない
warm :: Sound -> Effect Unit
warm s = Ref.read s.graph >>= case _ of
  Just _ -> pure unit
  Nothing -> graphOf s >>= for_ <@> \g -> suspendCtx g.ac

-- | 音の通り道。初めてなら作る：効果音・BGM → それぞれの音量 →（残響を足して）→ 大きすぎる音をおさえる部品 → スピーカー
graphOf :: Sound -> Effect (Maybe Graph)
graphOf s = Ref.read s.graph >>= case _ of
  Just g -> pure (Just g)
  Nothing -> do
    mac <- toMaybe <$> newContext
    case mac of
      -- Web Audio の無いブラウザ
      Nothing -> pure Nothing
      Just ac -> do
        -- 出口：音が重なって大きくなりすぎるのを抑えてから、スピーカーへ
        out <- compressor ac
        connect out (destination ac)
        -- 残響：だんだん小さくなる雑音を響きの型にする（数が多く、作るのに時間がかかる）
        verb <- convolver ac =<< impulse ac reverb.sec reverb.falloff
        connect verb out
        -- 効果音と BGM の、それぞれの通り道
        sb <- bus ac out verb reverbSend.sfx
        bb <- bus ac out verb reverbSend.bgm
        -- 雑音は1秒ぶんを1つだけ作って、使い回す
        noiseBuf <- newNoise ac
        let g = { ac, out, verb, sfxBus: { node: sb.g, sfx: true }, sfxSend: sb.send, bgmBus: { node: bb.g, sfx: false }, noiseBuf }
        -- 覚えておき、いまの音量の設定を当てる
        Ref.write (Just g) s.graph
        applyVolume s
        pure (Just g)

-- | 音の通り道を作る：本線（out）へはそのまま、残響（verb）へは amount の量で送る
bus :: Ctx -> Node -> Node -> Number -> Effect { g :: Node, send :: Node }
bus ac out verb amount = do
  g <- gain ac
  send <- gain ac
  setValue (gainParam send) amount
  connect g out
  connect g send
  connect send verb
  pure { g, send }

-- | 設定の音量とやわらかさを、効果音・効果音の残響・BGM の大きさに反映する（BGM には duck を掛ける）。
-- | 音量も 0〜1 に収める：復元や共有で入る値は範囲を確かめていないので、大きすぎる数を渡すと例外になる
applyVolume :: Sound -> Effect Unit
applyVolume s = Ref.read s.graph >>= case _ of
  Nothing -> pure unit
  Just g -> do
    o <- s.opts
    k <- softOf s
    d <- Ref.read s.duck
    t <- now g.ac
    targetAt (gainParam g.sfxBus.node) (clamp 0.0 1.0 o.sfx * masterGain.sfx) t masterGain.sfxTime
    targetAt (gainParam g.sfxSend) (reverbSend.sfx + reverbSend.sfxSoft * k) t masterGain.sfxTime -- やわらかいほど残響を深く
    targetAt (gainParam g.bgmBus.node) (clamp 0.0 1.0 o.bgm * masterGain.bgm * d) t masterGain.bgmTime

-- | BGM の大きさの倍率を決める（メニューや結果の画面を出している間、小さくするため。1 で元どおり）
setDuck :: Sound -> Number -> Effect Unit
setDuck s v = Ref.write v s.duck *> applyVolume s

-- | 音を止める（ページが裏に回ったとき）
suspend :: Sound -> Effect Unit
suspend s = Ref.read s.graph >>= for_ <@> \g -> suspendCtx g.ac

-- | 音を再開する（ページに戻ったとき）
resume :: Sound -> Effect Unit
resume s = Ref.read s.graph >>= for_ <@> \g -> resumeCtx g.ac

-- ===== 効果音 =====

-- | 効果音1つを t から鳴らす（音の並びは Blk.Data.Sound の sfxList）。count は連続消去の数（RisingArp の高さ）
playSfx :: Kit -> Sfx -> Number -> Int -> Effect Unit
playSfx kit x t count = for_ x.voices case _ of
  -- 楽譜の中の時刻は、効果音の始まりからの秒数なので、鳴らし始める時刻 t を足す
  Tone o -> tone kit sb o { t = t + o.t }
  Note o -> note kit sb o { t = t + o.t }
  Noise o -> noise kit sb o { t = t + o.t }
  Arp a -> arp kit a.notes (t + a.at) a.gap a.amp a.decay
  RisingArp a -> do
    -- 連続するほど高くする（上限 comboPitchMax まで）
    let up = min count comboPitchMax - comboFrom
    arp kit (map (_ + up) a.notes) (t + a.at) a.gap a.amp a.decay
  Bell v -> bell kit sb v.m (t + v.at) v.amp v.decay
  where
  sb = kit.g.sfxBus

-- | id から効果音を引く表（sfxList から作る）
sfxTable :: O.Object Sfx
sfxTable = O.fromFoldable (map (\x -> Tuple x.id x) sfxList)

-- | 効果音を鳴らす。force でなければ、同じ音が続きすぎないように間引く。
-- | force なら、音が動き始める前（unlock の直後）でも予約して、動き始めたときに鳴らす。arg は連続消去の数（連続消去の音の高さに使う。ほかの音では使わない）
play :: Sound -> String -> Boolean -> Int -> Effect Unit
play s name force arg = Ref.read s.graph >>= case _ of
  Nothing -> pure unit
  Just g -> do
    st <- state g.ac
    o <- s.opts
    case O.lookup name sfxTable of
      -- 鳴らせるのは、音が動いているとき（force なら、動き出す前も）で、音量が 0 でないとき
      Just x | (st == "running" || force && st == "suspended") && o.sfx > 0.0 -> do
        t <- now g.ac
        last <- Ref.read s.last
        -- 同じ音を最後に鳴らした時刻から、minGap より近ければ飛ばす
        when (force || t - fromMaybe 0.0 (O.lookup name last) >= sfxTiming.minGap) do
          Ref.write (O.insert name t last) s.last
          -- 少しだけ先（lead）に予約する
          k <- softOf s
          playSfx { g, soft: k, inst: o.inst } x (t + sfxTiming.lead) arg
      _ -> pure unit

-- ===== BGM（5曲） =====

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

-- | 4小節のメロディを作り、後半は最後の小節だけ作り直して8小節にする。
-- | 最後の小節は、その和音の根音で始めて8分音符 melodyRules.lastNotes 個めまで鳴らし、あとは休む
composeSong :: Track -> Song
composeSong tr =
  let
    -- はじめの4小節
    four = go 0 (at tr.prog 0 + melodyRules.start) tr.seed []
    -- 作り直す最後の小節（曲の終わりらしく、根音に戻って休む）
    tailBar = bar (progBars - 1) four.cur four.seed true
    a = four.notes
  in
    { melody: a <> Arr.take (steps * (progBars - 1)) a <> tailBar.notes }
  where
  -- b：何小節目か、cur：前の音の高さ（度数）、seed：乱数の種、acc：ここまでの音
  go b cur seed acc
    | b >= progBars = { notes: acc, cur, seed }
    | otherwise = let x = bar b cur seed false in go (b + 1) x.cur x.seed (acc <> x.notes)
  -- 1小節。end：曲の最後の小節か。c はその小節の和音の根音
  bar b cur0 seed0 end = loop 0 cur0 seed0 []
    where
    c = at tr.prog (b `mod` progBars) + melodyRules.chordUp
    loop s cur seed out
      | s >= steps = { notes: out, cur, seed }
      | end && s == 0 = loop (s + 1) c seed (Arr.snoc out (Just c))
      | end && s >= melodyRules.lastNotes = loop (s + 1) cur seed (Arr.snoc out Nothing)
      | otherwise =
          let
            -- 音を出すか休むか（拍の頭は出しやすい）
            r1 = rng seed
            strong = s `mod` melodyRules.strongEvery == 0
          in
            if r1.v > (if strong then melodyRules.strongRate else tr.density) then loop (s + 1) cur r1.seed (Arr.snoc out Nothing)
            else
              let
                -- 表の拍は和音の音から、裏の拍は前の音のとなりから候補を出し、前の音に近いほうの何個か（nearest）の中から選ぶ（急に飛ばないように）
                cands0 = if s `mod` melodyRules.chordEvery == 0 then map (c + _) melodyRules.chordTones else map (cur + _) melodyRules.passing
                cands = Arr.sortBy (comparing \x -> absI (x - cur)) cands0
                r2 = rng r1.seed
                pick = at cands (floor (r2.v * toNumber (min melodyRules.nearest (Arr.length cands))))
                cur' = max melodyRules.range.lo (min melodyRules.range.hi pick)
              in
                loop (s + 1) cur' r2.seed (Arr.snoc out (Just cur'))
  absI x = if x < 0 then -x else x

-- | BGM の8分音符1つぶんを鳴らす：パッド（小節の頭）・ベース・分散和音・ハイハット・メロディ（音の形は bgmParts）。
-- | step：何番目の8分音符か、t：鳴らす時刻、sd：8分音符の長さ(秒)
playStep :: Kit -> Track -> Song -> Int -> Number -> Number -> Effect Unit
playStep kit tr song step t sd = do
  let
    b = kit.g.bgmBus
    -- barIdx：何小節目か、st：小節の中の何番目か、c：この小節の和音の根音（度数）、chord：その和音の3つの音
    barIdx = step `div` steps
    st = step `mod` steps
    c = at tr.prog (barIdx `mod` progBars)
    chord = map (c + _) bgmParts.chord
    -- noteAt：メロディの i 番目（休みなら Nothing）
    melodyLen = Arr.length song.melody
    noteAt i = join (Arr.index song.melody i)
    pad = bgmParts.pad
    bass = bgmParts.bass
    melody = bgmParts.melody
  when (st == 0) do -- やわらかいパッド（小節の頭で和音を伸ばす）
    for_ chord \d -> for_ pad.detune \det ->
      tone kit b pad.voice { f = mtofI (midiOf tr d), t = t, dur = sd * toNumber steps * pad.length, detune = det }
  when (Arr.elem st bass.steps) do -- ベース
    tone kit b bass.voice { f = mtofI (midiOf tr c - bass.down), t = t, decay = sd * bass.decay }
  -- 分散和音で、いま鳴らす音
  let chordNote = midiOf tr (at chord (at arpOrder st))
  if tr.arp == "pluck" then -- 分散和音
    tone kit b bgmParts.pluck { f = mtofI chordNote, t = t }
  else when (st `mod` bgmParts.bell.every == 0) (bell kit b (toNumber (chordNote + bgmParts.bell.up)) t bgmParts.bell.amp bgmParts.bell.decay)
  when (tr.hat && st `mod` 2 == 1) (noise kit b bgmParts.hat { t = t })
  case noteAt step of -- メロディ（次の音まで、最大で8分音符 melody.hold 個ぶんのばす）
    Nothing -> pure unit
    Just m -> do
      let
        -- 次の音か、上限まで、何個ぶんのばすか
        len = holdLen 1
        holdLen l = if l < melody.hold && noteAt ((step + l) `mod` melodyLen) == Nothing then holdLen (l + 1) else l
      tone kit b melody.voice { f = mtofI (midiOf tr m), t = t, dur = sd * toNumber len * melody.length, typ = if tr.arp == "bell" then "sine" else "triangle" }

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
      -- 曲を組み立て、少し先（lead）から始める。このあとは schedule が tickMs ごとに、先の音符を予約していく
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
      -- t0：今の時刻(秒)、k：やわらかさ
      t0 <- now g.ac
      k <- softOf s
      let
        -- 8分音符1つの長さ(秒)
        sd = 60.0 / b.track.bpm / 2.0
        n = Arr.length b.song.melody
        -- bgmClock.ahead 秒先まで予約したら、いったんやめる。最後まで行ったら始めに戻る
        loop bg
          | bg.next < t0 + bgmClock.ahead = do
              playStep { g, soft: k, inst: "bell" } b.track b.song bg.step bg.next sd
              loop bg { step = (bg.step + 1) `mod` n, next = bg.next + sd }
          | otherwise = pure bg
      b' <- loop b
      Ref.write (Just b') s.bgm
    _, _ -> pure unit
