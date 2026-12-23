-- | 効果音と BGM。音声ファイルは使わず、その場で合成する。
-- | 柔らかく聞こえるように：正弦波・三角波だけを使い、低域フィルタで角を取り、
-- | 立ち上がりと余韻をなだらかにして、軽い残響をかける。
-- | 効果音は「やわらかさ」（soft 0〜1）でさらに丸くできる：音を少し低く、高い音を小さく、
-- | 高域を削り、立ち上がりをゆっくりに、雑音（ザッという音）を弱く、残響を少し深く
module Blk.Sound
  ( Opts
  , Sound
  , Bgm
  , Song
  , Track
  , Sfx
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
  ) where

import Prelude

import Blk.Audio as A
import Blk.Audio (Graph, Kit, arp, bell, mtofI, noise, noise0, note, tone, tone0)
import Data.Array as Arr
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int (floor, toNumber)
import Data.Int.Bits (xor, zshr, (.|.))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (toMaybe)
import Effect (Effect)
import Effect.Ref as Ref
import Data.Tuple (Tuple(..))
import Foreign.Object as O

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
  , timer :: Ref.Ref (Maybe A.Timer)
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
          noiseBuf <- A.newNoise ac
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

-- | 音の通り道を作る：本線（out）と残響（verb）に、reverb の量で分けて送る
bus :: A.Ctx -> A.Node -> A.Node -> Number -> Effect { g :: A.Node, send :: A.Node }
bus ac out verb reverb = do
  g <- A.gain ac
  send <- A.gain ac
  A.setValue (A.gainParam send) reverb
  A.connect g out
  A.connect g send
  A.connect send verb
  pure { g, send }

-- | 設定の音量を、本線・残響・BGM の大きさに反映する（BGM は duck で下げる）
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

-- | BGM を一時的に下げる割合を決める（効果音を聞こえやすくするため）
setDuck :: Sound -> Number -> Effect Unit
setDuck s v = Ref.write v s.duck *> applyVolume s

-- | 音を止める（一時停止中など）
suspend :: Sound -> Effect Unit
suspend s = Ref.read s.graph >>= for_ <@> \g -> A.suspend g.ac

-- | 音を再開する
resume :: Sound -> Effect Unit
resume s = Ref.read s.graph >>= for_ <@> \g -> A.resume g.ac

-- ===== 効果音 =====

-- | 効果音1つ：id・名前・鳴らし方（道具 Kit・鳴らし始める時刻・連続消去の数などの引数）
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

-- | id から効果音を引く表（sfxList から作る）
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
    t1 = A.imul (seed `xor` (seed `zshr` 15)) (1 .|. seed)
    t2 = (t1 + A.imul (t1 `xor` (t1 `zshr` 7)) (61 .|. t1)) `xor` t1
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
