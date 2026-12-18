-- | 効果音と BGM。音声ファイルは使わず、その場で合成する。
-- | 柔らかく聞こえるように：正弦波・三角波だけを使い、低域フィルタで角を取り、
-- | 立ち上がりと余韻をなだらかにして、軽い残響をかける。
-- | 効果音は「やわらかさ」（soft 0〜1）でさらに丸くできる：音を少し低く、高い音を小さく、
-- | 高域を削り、立ち上がりをゆっくりに、雑音（ザッという音）を弱く、残響を少し深く
module Blk.Sound
  ( Opts
  , Sound
  , Graph
  , Bus
  , Bgm
  , Song
  , Track
  , ToneOpts
  , NoiseOpts
  , Sfx
  , Kit
  , Inst
  , instruments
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
  , mtof
  ) where

import Prelude

import Blk.Audio as A
import Data.Array as Arr
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int (floor, toNumber)
import Data.Int.Bits (xor, zshr, (.|.))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (toMaybe)
import Data.Number (pow)
import Effect (Effect)
import Effect.Ref as Ref
import Data.Tuple (Tuple(..))
import Foreign.Object as O

-- | 音量など（0〜1）。画面側の設定をそのつど読む
type Opts = { sfx :: Number, bgm :: Number, soft :: Number, inst :: String }

-- | 鳴らす先。sfx は効果音の流れ（やわらかさが効く）
type Bus = { node :: A.Node, sfx :: Boolean }

type Graph =
  { ac :: A.Ctx, out :: A.Node, verb :: A.Node, sfxBus :: Bus, sfxSend :: A.Node, bgmBus :: Bus, bgmSend :: A.Node, noiseBuf :: A.Buffer }

type Song = { melody :: Array (Maybe Int) }

type Bgm = { track :: Track, song :: Song, step :: Int, next :: Number }

type Sound =
  { opts :: Effect Opts
  , graph :: Ref.Ref (Maybe Graph)
  , last :: Ref.Ref (O.Object Number)
  , duck :: Ref.Ref Number
  , bgm :: Ref.Ref (Maybe Bgm)
  , timer :: Ref.Ref (Maybe A.Timer)
  }

mtof :: Number -> Number
mtof m = 440.0 * pow 2.0 ((m - 69.0) / 12.0)

mtofI :: Int -> Number
mtofI = mtof <<< toNumber

newSound :: Effect Opts -> Effect Sound
newSound opts = do
  graph <- Ref.new Nothing
  last <- Ref.new O.empty
  duck <- Ref.new 1.0
  bgm <- Ref.new Nothing
  timer <- Ref.new Nothing
  pure { opts, graph, last, duck, bgm, timer }

softOf :: Sound -> Effect Number
softOf s = s.opts <#> \o -> max 0.0 (min 1.0 o.soft)

-- | ブラウザの決まりで、音はタップなどの操作のあとでないと鳴らせない
unlock :: Sound -> Effect Boolean
unlock s = do
  g0 <- Ref.read s.graph
  g <- case g0 of
    Just g -> pure (Just g)
    Nothing -> do
      mac <- toMaybe <$> A.newContext
      case mac of
        Nothing -> pure Nothing
        Just ac -> do
          out <- A.compressor ac
          A.connect out (A.destination ac)
          verb <- A.convolver ac =<< A.impulse ac 2.4
          A.connect verb out
          sb <- bus ac out verb 0.18
          bb <- bus ac out verb 0.45
          noiseBuf <- A.noise ac
          let g = { ac, out, verb, sfxBus: { node: sb.g, sfx: true }, sfxSend: sb.send, bgmBus: { node: bb.g, sfx: false }, bgmSend: bb.send, noiseBuf }
          Ref.write (Just g) s.graph
          applyVolume s
          pure (Just g)
  case g of
    Nothing -> pure false
    Just g' -> do
      st <- A.state g'.ac
      when (st == "suspended") (A.resume g'.ac)
      pure true

bus :: A.Ctx -> A.Node -> A.Node -> Number -> Effect { g :: A.Node, send :: A.Node }
bus ac out verb reverb = do
  g <- A.gain ac
  send <- A.gain ac
  A.setValue (A.gainParam send) reverb
  A.connect g out
  A.connect g send
  A.connect send verb
  pure { g, send }

applyVolume :: Sound -> Effect Unit
applyVolume s = Ref.read s.graph >>= case _ of
  Nothing -> pure unit
  Just g -> do
    o <- s.opts
    k <- softOf s
    d <- Ref.read s.duck
    t <- A.now g.ac
    A.targetAt (A.gainParam g.sfxBus.node) (o.sfx * 0.9) t 0.05
    A.targetAt (A.gainParam g.sfxSend) (0.18 + 0.32 * k) t 0.05 -- やわらかいほど残響を深く
    A.targetAt (A.gainParam g.bgmBus.node) (o.bgm * 0.55 * d) t 0.15

setDuck :: Sound -> Number -> Effect Unit
setDuck s v = Ref.write v s.duck *> applyVolume s

suspend :: Sound -> Effect Unit
suspend s = Ref.read s.graph >>= for_ <@> \g -> A.suspend g.ac

resume :: Sound -> Effect Unit
resume s = Ref.read s.graph >>= for_ <@> \g -> A.resume g.ac

-- ===== 音の部品 =====

-- | decay を 0 より大きくすると、鳴らした瞬間から自然に減衰する（はじく音）。0 なら dur のあいだ伸ばす
type ToneOpts =
  { f :: Number, t :: Number, dur :: Number, typ :: String, gain :: Number, attack :: Number, decay :: Number
  , release :: Number, cutoff :: Number, glide :: Number, detune :: Number }

tone0 :: ToneOpts
tone0 = { f: 440.0, t: 0.0, dur: 0.2, typ: "sine", gain: 0.2, attack: 0.008, decay: 0.0, release: 0.15, cutoff: 3000.0, glide: 0.0, detune: 0.0 }

-- | 鳴らすときの道具（効果音の表から使う）
type Kit = { g :: Graph, soft :: Number, inst :: String }

tone :: Kit -> Bus -> ToneOpts -> Effect Unit
tone kit b o0 = do
  let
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
  osc <- A.osc ac o.typ
  g <- A.gain ac
  lp <- A.filter ac "lowpass" o.cutoff 0.4
  A.setAt (A.freqParam osc) o.f o.t
  when (o.glide > 0.0) (A.expTo (A.freqParam osc) o.glide (o.t + o.dur))
  A.setValue (A.detuneParam osc) o.detune
  A.setAt (A.gainParam g) 0.0 o.t
  A.linearTo (A.gainParam g) o.gain (o.t + o.attack)
  if o.decay > 0.0 then A.targetAt (A.gainParam g) 0.0 (o.t + o.attack) o.decay
  else A.targetAt (A.gainParam g) 0.0 (o.t + o.dur) (o.release / 3.0)
  A.connect osc lp
  A.connect lp g
  A.connect g b.node
  A.startStop osc o.t (o.t + o.attack + (if o.decay > 0.0 then o.decay * 6.0 else o.dur + o.release) + 0.05)

type NoiseOpts = { t :: Number, dur :: Number, gain :: Number, freq :: Number, typ :: String }

noise0 :: NoiseOpts
noise0 = { t: 0.0, dur: 0.1, gain: 0.05, freq: 800.0, typ: "lowpass" }

noise :: Kit -> Bus -> NoiseOpts -> Effect Unit
noise kit b o = do
  let
    k = if b.sfx then kit.soft else 0.0
    ac = kit.g.ac
  src <- A.source ac kit.g.noiseBuf
  f <- A.filter ac o.typ (o.freq * (1.0 - 0.7 * k)) 1.0 -- 雑音を弱く、こもった音に
  g <- A.gain ac
  A.setAt (A.gainParam g) (o.gain * (1.0 - 0.9 * k)) o.t
  A.targetAt (A.gainParam g) 0.0 o.t (o.dur / 3.0)
  A.connect src f
  A.connect f g
  A.connect g b.node
  A.startStop src o.t (o.t + o.dur * 2.0 + 0.05)

-- | 効果音の音色（メニューの「効果音の音色」。bell は今までの音）
type Inst = { id :: String, name :: String }

instruments :: Array Inst
instruments =
  [ { id: "bell", name: "ベル" }, { id: "xylo", name: "木琴" }, { id: "marimba", name: "マリンバ" }
  , { id: "organ", name: "オルガン" }, { id: "wind", name: "木管" }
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
bell kit b m t gain decay = do
  let k = if b.sfx then kit.soft else 0.0 -- やわらかいほど、きらっとした倍音を弱く
  if b.sfx && kit.inst /= "bell" then note kit b tone0 { f = mtof m, t = t, gain = gain, decay = decay }
  else do
    tone kit b tone0 { f = mtof m, t = t, gain = gain, decay = decay }
    tone kit b tone0 { f = mtof m * 2.0, t = t, gain = gain * 0.18 * (1.0 - 0.8 * k), decay = decay * 0.5 }

arp :: Kit -> Array Int -> Number -> Number -> Number -> Number -> Effect Unit
arp kit notes t gap gain decay =
  forWithIndex_ notes \i m -> bell kit kit.g.sfxBus (toNumber m) (t + toNumber i * gap) gain decay

-- ===== 効果音 =====

type Sfx = { id :: String, name :: String, play :: Kit -> Number -> Int -> Effect Unit }

-- | 効果音の一覧（22種類）。name はメニューの試聴ボタンに出る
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
        arp s [ 96, 100 ] (t + 0.36) 0.08 0.05 0.6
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
  , { id: "rush", name: "おじゃまタイム", play: \s t _ -> arp s [ 88, 84, 88, 84 ] t 0.22 0.12 0.45 }
  , { id: "out", name: "脱落", play: \s t _ ->
        forWithIndex_ [ 76, 72, 67 ] \i m -> note s (sb s) tone0 { f = mtofI m, t = t + toNumber i * 0.12, typ = "triangle", gain = 0.1, decay = 0.12, cutoff = 1500.0 }
    }
  , { id: "win", name: "勝利", play: \s t _ -> do
        arp s [ 72, 76, 79 ] t 0.13 0.13 0.4
        for_ [ 72, 76, 79, 84 ] \m -> note s (sb s) tone0 { f = mtofI m, t = t + 0.42, dur = 1.1, typ = "triangle", gain = 0.07, attack = 0.04, release = 0.9, cutoff = 1800.0 }
    }
  , { id: "lose", name: "ゲームオーバー", play: \s t _ -> do
        forWithIndex_ [ 76, 74, 72 ] \i m -> note s (sb s) tone0 { f = mtofI m, t = t + toNumber i * 0.22, dur = 0.18, typ = "triangle", gain = 0.1, release = 0.3, cutoff = 1200.0 }
        note s (sb s) tone0 { f = mtofI 69, t = t + 0.66, dur = 0.9, typ = "triangle", gain = 0.1, attack = 0.03, release = 1.0, cutoff = 1000.0 }
    }
  , { id: "pause", name: "一時停止", play: \s t _ -> arp s [ 79, 72 ] t 0.1 0.1 0.25 }
  , { id: "resume", name: "再開", play: \s t _ -> arp s [ 72, 79 ] t 0.1 0.1 0.25 }
  , { id: "hold", name: "HOLD", play: \s t _ -> do
        note s (sb s) tone0 { f = mtofI 76, glide = mtofI 72, t = t, dur = 0.09, typ = "triangle", gain = 0.1, decay = 0.06, cutoff = 2000.0 }
        note s (sb s) tone0 { f = mtofI 83, t = t + 0.05, gain = 0.05, decay = 0.05 }
    }
  , { id: "combo", name: "連続消去", play: \s t n -> -- 続くほど音が高くなる
        let up = min n 10 - 2 in arp s [ 84 + up, 88 + up, 91 + up ] (t + 0.18) 0.05 0.1 0.3
    }
  , { id: "tap", name: "ボタン", play: \s t _ -> note s (sb s) tone0 { f = mtofI 84, t = t, gain = 0.08, decay = 0.02 } }
  , { id: "start", name: "スタート", play: \s t _ -> do
        arp s [ 72, 79, 84 ] t 0.09 0.13 0.45
        for_ [ 60, 67, 72 ] \m -> note s (sb s) tone0 { f = mtofI m, t = t, dur = 0.5, typ = "triangle", gain = 0.04, attack = 0.05, release = 0.6, cutoff = 1200.0 }
    }
  ]
  where
  sb s = s.g.sfxBus

sfxTable :: O.Object Sfx
sfxTable = O.fromFoldable (map (\x -> Tuple x.id x) sfxList)

-- | 効果音を鳴らす。force でなければ、同じ音が続きすぎないように間引く。arg は連続消去の数など
play :: Sound -> String -> Boolean -> Int -> Effect Unit
play s name force arg = Ref.read s.graph >>= case _ of
  Nothing -> pure unit
  Just g -> do
    st <- A.state g.ac
    o <- s.opts
    case O.lookup name sfxTable of
      Just x | st == "running" && o.sfx > 0.0 -> do
        t <- A.now g.ac
        last <- Ref.read s.last
        when (force || t - fromMaybe 0.0 (O.lookup name last) >= 0.06) do
          Ref.write (O.insert name t last) s.last
          k <- softOf s
          x.play { g, soft: k, inst: o.inst } (t + 0.005) arg
      _ -> pure unit

-- ===== BGM（5曲） =====

-- | prog はコード進行（音階の何番目を根音にするか）。メロディは seed から毎回同じものが作られる
type Track =
  { id :: String, name :: String, bpm :: Number, root :: Int, scale :: Array Int, prog :: Array Int
  , arp :: String, hat :: Boolean, seed :: Int, density :: Number }

major :: Array Int
major = [ 0, 2, 4, 5, 7, 9, 11 ]

minor :: Array Int
minor = [ 0, 2, 3, 5, 7, 8, 10 ]

dorian :: Array Int
dorian = [ 0, 2, 3, 5, 7, 9, 10 ]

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
    t1 = A.imul (seed `xor` (seed `zshr` 15)) (1 .|. seed)
    t2 = (t1 + A.imul (t1 `xor` (t1 `zshr` 7)) (61 .|. t1)) `xor` t1
    u = t2 `xor` (t2 `zshr` 14)
    un = toNumber u + (if u < 0 then 4294967296.0 else 0.0)
  in
    { seed, v: un / 4294967296.0 }

at :: Array Int -> Int -> Int
at xs i = fromMaybe 0 (Arr.index xs i)

midiOf :: Track -> Int -> Int
midiOf tr deg = tr.root + 12 * (deg `div` 7) + at tr.scale (deg `mod` 7)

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
            if r1.v > (if strong then 0.92 else tr.density) then loop (s + 1) cur r1.seed (Arr.snoc out Nothing)
            else
              let
                cands0 = if s `mod` 2 == 0 then [ c, c + 2, c + 4, c + 7, c - 3 ] else [ cur - 2, cur - 1, cur + 1, cur + 2 ]
                cands = Arr.sortBy (comparing \x -> absI (x - cur)) cands0
                r2 = rng r1.seed
                pick = at cands (floor (r2.v * toNumber (min 3 (Arr.length cands))))
                cur' = max 5 (min 14 pick)
              in
                loop (s + 1) cur' r2.seed (Arr.snoc out (Just cur'))
  absI x = if x < 0 then -x else x

arpOrder :: Array Int
arpOrder = [ 0, 2, 1, 2, 0, 2, 1, 2 ]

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

hasBgm :: Sound -> Effect Boolean
hasBgm s = Ref.read s.bgm <#> case _ of
  Just _ -> true
  Nothing -> false

stopBgm :: Sound -> Effect Unit
stopBgm s = do
  Ref.read s.timer >>= for_ <@> A.clearInterval
  Ref.write Nothing s.timer
  Ref.write Nothing s.bgm

-- | 曲を変える（"off" や知らない id なら止めるだけ）
setBgm :: Sound -> String -> Effect Unit
setBgm s id = do
  stopBgm s
  g <- Ref.read s.graph
  case g, Arr.find (\k -> k.id == id) tracks of
    Just g', Just track -> do
      t <- A.now g'.ac
      Ref.write (Just { track, song: composeSong track, step: 0, next: t + 0.1 }) s.bgm
      timer <- A.setInterval 30 (schedule s)
      Ref.write (Just timer) s.timer
    _, _ -> pure unit

-- | 少し先までの音符を予約しておく（タイマーのずれで音が乱れないように）
schedule :: Sound -> Effect Unit
schedule s = do
  mb <- Ref.read s.bgm
  mg <- Ref.read s.graph
  case mb, mg of
    Just b, Just g -> do
      now <- A.now g.ac
      k <- softOf s
      let
        sd = 60.0 / b.track.bpm / 2.0
        n = Arr.length b.song.melody
        loop bg
          | bg.next < now + 0.2 = do
              playStep { g, soft: k, inst: "bell" } b.track b.song bg.step bg.next sd
              loop bg { step = (bg.step + 1) `mod` n, next = bg.next + sd }
          | otherwise = pure bg
      b' <- loop b
      Ref.write (Just b') s.bgm
    _, _ -> pure unit
