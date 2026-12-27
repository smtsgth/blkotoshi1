-- | 音の値：音の時間、音色、効果音（楽譜）、BGM の曲と伴奏、やわらかさの効き方、残響と音量。
-- | 値を変えるときはここを直す（鳴らすしくみは Blk.Sound にある）
module Blk.Data.Sound where

import Prelude

import Data.Array as A
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Number (pow)

-- ===== 音の高さ =====

-- | MIDI の音の番号を周波数(Hz)にする（69 ＝ ラ 440Hz）
mtof :: Number -> Number
mtof m = 440.0 * pow 2.0 ((m - 69.0) / 12.0)

-- | mtof の整数版
mtofI :: Int -> Number
mtofI = mtof <<< toNumber

-- ===== 音1つの形 =====

-- | f：周波数、t：鳴らす時刻（効果音の表では、鳴り始めからの遅れ。秒）、dur：長さ、typ：波の形、gain：音量、attack：立ち上がり、
-- | decay を 0 より大きくすると、鳴らした瞬間から自然に減衰する（はじく音）。0 なら dur のあいだ伸ばす、
-- | release：余韻、cutoff：高域を削る周波数、glide：鳴っている間に近づく周波数（0 は変えない）、detune：ずらし(セント)
type ToneOpts =
  { f :: Number, t :: Number, dur :: Number, typ :: String, gain :: Number, attack :: Number, decay :: Number
  , release :: Number, cutoff :: Number, glide :: Number, detune :: Number }

-- | 音の既定値（これを書き換えて使う）
tone0 :: ToneOpts
tone0 = { f: 440.0, t: 0.0, dur: 0.2, typ: "sine", gain: 0.2, attack: 0.008, decay: 0.0, release: 0.15, cutoff: 3000.0, glide: 0.0, detune: 0.0 }

-- | ノイズ1つの設定：開始の遅れ・長さ・音量・周波数・フィルターの種類
type NoiseOpts = { t :: Number, dur :: Number, gain :: Number, freq :: Number, typ :: String }

-- | ノイズの既定値
noise0 :: NoiseOpts
noise0 = { t: 0.0, dur: 0.1, gain: 0.05, freq: 800.0, typ: "lowpass" }

-- | 音にかけるフィルターの鋭さ（Q）
toneQ :: Number
toneQ = 0.4

-- | ノイズにかけるフィルターの鋭さ（Q）
noiseQ :: Number
noiseQ = 1.0

-- ===== 音の時間 =====

-- | 同じ効果音を続けて鳴らす最短の間隔(秒。メニューの試し聴きでは間引かない)と、鳴らし始めを今より少しあとにする時間(秒)
sfxTiming :: { minGap :: Number, lead :: Number }
sfxTiming = { minGap: 0.06, lead: 0.005 }

-- | BGM の予約：始めるまでの時間(秒)・予約を進める間隔(ms)・先に予約しておく長さ(秒)
bgmClock :: { lead :: Number, tickMs :: Int, ahead :: Number }
bgmClock = { lead: 0.1, tickMs: 30, ahead: 0.2 }

-- | 音の消え方：のばす音・雑音の弱まる速さは、余韻・長さの fade 分の1。止めるのは、はじく音は減衰の rings 倍、のばす音は長さと余韻、雑音は長さの noise 倍のあと、
-- | さらに margin 秒たってから（切れ目の「プチッ」を防ぐ）
fading :: { fade :: Number, rings :: Number, noise :: Number, margin :: Number }
fading = { fade: 3.0, rings: 6.0, noise: 2.0, margin: 0.05 }

-- ===== 音色（メニューの「効果音の音色」） =====

-- | 余韻の決め方。Fixed d：いつも d。Follow k d：はじく音（decay あり）ならその k 倍、のばす音なら d
data Decay = Fixed Number | Follow Number Number

-- | はじく・打つ楽器の倍音1つ：周波数の倍率・音量の倍率・余韻
type Harmonic = { mult :: Number, gain :: Number, decay :: Decay }

-- | のばす楽器の倍音1つ：周波数の倍率・音量の倍率・立ち上がり(秒)・余韻(秒)
type HeldHarmonic = { mult :: Number, gain :: Number, attack :: Number, release :: Number }

-- | 音色。効果音の「音色で鳴らす音」（Note・鐘）を、この形に作り替える
data Timbre
  = Original -- そのまま（ベル）
  | Struck (Array Harmonic) -- 正弦波の倍音を重ねて、はじく・打つ
  | Held (Array HeldHarmonic) -- 正弦波の倍音を重ねて、のばす
  -- | 波の形を変える。maxDur：のばす音の長さの上限
  | Wave { typ :: String, gain :: Number, cutoff :: Number, decay :: Decay, release :: Number, maxDur :: Maybe Number }
  -- | 高いところ（from 倍）から、ねらいの音へ下がる
  | Drop { typ :: String, from :: Number, dur :: Number, decay :: Decay, release :: Number }

-- | 音色1つ：id（設定に保存する値）・名前・形
type Inst = { id :: String, name :: String, timbre :: Timbre }

-- | 木管：基音と3倍音（クラリネットのような奇数倍音）を、息を入れるようにゆっくり立ち上げる。
-- | 表に無い id のときもこの音
windInst :: Inst
windInst =
  { id: "wind", name: "木管"
  , timbre: Held [ { mult: 1.0, gain: 0.8, attack: 0.05, release: 0.12 }, { mult: 3.0, gain: 0.12, attack: 0.05, release: 0.12 } ]
  }

-- | 音色の表（鐘・木琴・マリンバなど、倍音と減衰の組み合わせ）
instruments :: Array Inst
instruments =
  [ { id: "bell", name: "ベル", timbre: Original }
  -- 木琴：硬い撥の高い響きが、一瞬で消える
  , { id: "xylo", name: "木琴", timbre: Struck [ { mult: 1.0, gain: 0.9, decay: Follow 0.9 0.14 }, { mult: 3.0, gain: 0.35, decay: Fixed 0.06 } ] }
  -- マリンバ：まるくて温かい基音に、4倍音がほんの少し。余韻はやや長め
  , { id: "marimba", name: "マリンバ", timbre: Struck [ { mult: 1.0, gain: 1.0, decay: Follow 1.6 0.32 }, { mult: 4.0, gain: 0.22, decay: Fixed 0.07 } ] }
  -- オルガン：基音と2・3倍音をそろえて、のばす
  , { id: "organ", name: "オルガン", timbre: Held
        [ { mult: 1.0, gain: 0.7, attack: 0.012, release: 0.09 }, { mult: 2.0, gain: 0.35, attack: 0.012, release: 0.09 }, { mult: 3.0, gain: 0.18, attack: 0.012, release: 0.09 } ]
    }
  , windInst
  -- ピコピコ：四角い波を、一瞬だけ鳴らす（昔のゲーム機のような音）
  , { id: "chip", name: "ピコピコ", timbre: Wave { typ: "square", gain: 0.45, cutoff: 4000.0, decay: Follow 0.7 0.0, release: 0.03, maxDur: Just 0.08 } }
  -- 弦：のこぎり波を、低域フィルタで丸くして、はじく
  , { id: "pluck", name: "弦", timbre: Wave { typ: "sawtooth", gain: 0.5, cutoff: 1600.0, decay: Follow 0.8 0.16, release: 0.08, maxDur: Nothing } }
  -- グラス：基音に、ずれた倍音（2.76・5.4倍）を足した、ガラスをはじくような音
  , { id: "glass", name: "グラス", timbre: Struck
        [ { mult: 1.0, gain: 0.8, decay: Follow 1.2 0.22 }, { mult: 2.76, gain: 0.3, decay: Fixed 0.08 }, { mult: 5.4, gain: 0.1, decay: Fixed 0.04 } ]
    }
  -- ポップ：高いところから下がる、まるい音
  , { id: "pop", name: "ポップ", timbre: Drop { typ: "sine", from: 1.5, dur: 0.05, decay: Follow 0.7 0.07, release: 0.05 } }
  ]

-- | のばす楽器で、はじく音（decay 指定）を鳴らすときの長さ：decay×perDecay＋add（秒）
heldLength :: { perDecay :: Number, add :: Number }
heldLength = { perDecay: 3.0, add: 0.06 }

-- | 鐘の音に重ねる倍音（BGM と、音色が「ベル」の効果音で）：周波数の倍率・音量の倍率・やわらかさで弱める割合・余韻の倍率
bellOvertone :: { mult :: Number, gain :: Number, softCut :: Number, decay :: Number }
bellOvertone = { mult: 2.0, gain: 0.18, softCut: 0.8, decay: 0.5 }

-- ===== 効果音の調整 =====

-- | 効果音の長さの倍率（音の長さ・余韻・雑音と、鐘を順に鳴らす間隔をこの割合に縮める。鳴り始めの遅れは縮めない。BGM には効かない）
sfxShort :: Number
sfxShort = 0.65

-- | 「やわらかさ」k（0〜1。設定の値）の効き方。割合の値は k を掛けて使う
softness ::
  { cents :: Number, highFrom :: Number, highPow :: Number, quieter :: Number
  , cutoffTop :: Number, cutoffCut :: Number, cutoffFloor :: Number, attackMin :: Number, attackAdd :: Number
  , longer :: Number, roundFrom :: Number, noiseDull :: Number, noiseQuiet :: Number }
softness =
  { cents: 700.0 -- 音を下げる（セント。700 で5度）
  , highFrom: 600.0, highPow: 1.2 -- この周波数より高い音ほど、小さくする
  , quieter: 0.2 -- 全体の音量を下げる割合
  , cutoffTop: 2500.0, cutoffCut: 0.75, cutoffFloor: 200.0 -- 高域を削る（上限を決めてから削り、最後に cutoffFloor を足す）
  , attackMin: 0.004, attackAdd: 0.04 -- 立ち上がり(秒)
  , longer: 0.8 -- 余韻を伸ばす割合
  , roundFrom: 0.3 -- これ以上なら、三角波を正弦波にする
  , noiseDull: 0.7, noiseQuiet: 0.9 -- 雑音をこもらせて、小さくする
  }

-- | 残響の長さ(秒)と、消え方（大きいほど早く消える）
reverb :: { sec :: Number, falloff :: Number }
reverb = { sec: 2.4, falloff: 3.0 }

-- | 残響へ送る量（効果音は、やわらかいほど足す）
reverbSend :: { sfx :: Number, sfxSoft :: Number, bgm :: Number }
reverbSend = { sfx: 0.18, sfxSoft: 0.32, bgm: 0.45 }

-- | 設定の音量 1 のときの大きさと、変えるときになめらかに追いつく速さ(秒)
masterGain :: { sfx :: Number, bgm :: Number, sfxTime :: Number, bgmTime :: Number }
masterGain = { sfx: 0.9, bgm: 0.55, sfxTime: 0.05, bgmTime: 0.15 }

-- | 連続消去の音は、続くたびに半音ずつ高くする。高くなるのはこの連続回数まで
comboPitchMax :: Int
comboPitchMax = 10

-- ===== 効果音 =====

-- | 鐘の音を順に鳴らす：MIDI の番号 notes を gap 秒の間隔で、at 秒遅れて（amp：音量、decay：余韻）
type ArpOpts = { notes :: Array Int, at :: Number, gap :: Number, amp :: Number, decay :: Number }

-- | 効果音を作る音1つ
data Voice
  = Tone ToneOpts -- いつもこのままの音
  | Note ToneOpts -- 選んだ音色で鳴らす
  | Noise NoiseOpts -- 雑音
  | Arp ArpOpts -- 鐘の音を順に
  | RisingArp ArpOpts -- 同じく。連続消去が続くほど高くする
  | Bell { m :: Number, at :: Number, amp :: Number, decay :: Number } -- 鐘の音1つ

-- | 効果音1つ：id・名前・音の並び
type Sfx = { id :: String, name :: String, voices :: Array Voice }

-- | すぐに始まる Arp
bells :: Array Int -> Number -> Number -> Number -> Voice
bells notes gap amp decay = Arp { notes, at: 0.0, gap, amp, decay }

-- | 効果音の一覧。name はメニューの試聴ボタンに出る
sfxList :: Array Sfx
sfxList =
  [ -- 操作の音：何度も鳴るので、短く小さく。回転は少し上へすべらせる
    { id: "move", name: "移動", voices: [ Note tone0 { f = mtofI 84, gain = 0.08, decay = 0.025 } ] }
  , { id: "rotate", name: "回転", voices: [ Note tone0 { f = mtofI 86, glide = mtofI 91, dur = 0.06, typ = "triangle", gain = 0.11, decay = 0.045, cutoff = 2400.0 } ] }
  , { id: "soft", name: "ゆっくり落下", voices: [ Note tone0 { f = mtofI 62, gain = 0.05, decay = 0.03 } ] }
  -- 低くすべり落ちる音に、短い雑音を重ねて「ドン」とさせる
  , { id: "hard", name: "一気に落下", voices:
        [ Tone tone0 { f = 200.0, glide = 70.0, dur = 0.18, gain = 0.32, decay = 0.08 }
        , Noise noise0 { dur = 0.1, gain = 0.1, freq = 450.0 }
        ]
    }
  -- 低い音と、その少し上の小さい音
  , { id: "lock", name: "着地", voices:
        [ Note tone0 { f = mtofI 57, gain = 0.12, decay = 0.045 }
        , Note tone0 { f = mtofI 64, gain = 0.05, decay = 0.035 }
        ]
    }
  -- 消した行数の音：多いほど、鐘の音の数が増える（4行は、いちばん高い音まで上がる）
  , { id: "clear1", name: "×1", voices: [ bells [ 79, 84 ] 0.07 0.14 0.35 ] }
  , { id: "clear2", name: "×2", voices: [ bells [ 79, 84, 88 ] 0.065 0.14 0.35 ] }
  , { id: "clear3", name: "×3", voices: [ bells [ 76, 79, 84, 88 ] 0.06 0.14 0.35 ] }
  , { id: "clear4", name: "×4", voices:
        [ bells [ 72, 76, 79, 84, 88, 91 ] 0.055 0.15 0.5
        , Arp { notes: [ 96, 100 ], at: 0.26, gap: 0.06, amp: 0.05, decay: 0.5 }
        ]
    }
  -- 下がる低い音に、こもった雑音を重ねる
  , { id: "garbage", name: "せり上がり", voices:
        [ Tone tone0 { f = 160.0, glide = 90.0, dur = 0.3, typ = "triangle", gain = 0.2, decay = 0.12, cutoff = 600.0 }
        , Noise noise0 { dur = 0.25, gain = 0.06, freq = 280.0 }
        ]
    }
  -- 上へすべる音の終わりぎわに、高い鐘を1つ重ねる
  , { id: "attack", name: "攻撃", voices:
        [ Tone tone0 { f = 480.0, glide = 1100.0, dur = 0.18, typ = "triangle", gain = 0.06, decay = 0.08, cutoff = 1800.0 }
        , Bell { m: 91.0, at: 0.12, amp: 0.05, decay: 0.25 }
        ]
    }
  -- 知らせの音：上がっていく鐘と、高低をくり返す鐘
  , { id: "levelup", name: "レベルアップ", voices: [ bells [ 79, 83, 86, 91 ] 0.05 0.12 0.4 ] }
  , { id: "rush", name: "おじゃまタイム", voices: [ bells [ 88, 84, 88, 84 ] 0.15 0.12 0.4 ] }
  -- 1つずつ低くなる3音
  , { id: "out", name: "脱落", voices:
        A.mapWithIndex (\i m -> Note tone0 { f = mtofI m, t = toNumber i * 0.09, typ = "triangle", gain = 0.1, decay = 0.1, cutoff = 1500.0 }) [ 76, 72, 67 ]
    }
  -- のぼる鐘のあとに、和音を長くのばす
  , { id: "win", name: "勝利", voices:
        [ bells [ 72, 76, 79 ] 0.13 0.13 0.4 ]
          <> map (\m -> Note tone0 { f = mtofI m, t = 0.3, dur = 0.8, typ = "triangle", gain = 0.07, attack = 0.04, release = 0.6, cutoff = 1800.0 }) [ 72, 76, 79, 84 ]
    }
  -- 少しずつ低くなる3音のあとに、もっと低い音を長くのばす
  , { id: "lose", name: "ゲームオーバー", voices:
        A.mapWithIndex (\i m -> Note tone0 { f = mtofI m, t = toNumber i * 0.15, dur = 0.14, typ = "triangle", gain = 0.1, release = 0.3, cutoff = 1200.0 }) [ 76, 74, 72 ]
          <> [ Note tone0 { f = mtofI 69, t = 0.45, dur = 0.6, typ = "triangle", gain = 0.1, attack = 0.03, release = 0.7, cutoff = 1000.0 } ]
    }
  -- 一時停止は下がる2音、再開は同じ2音を上がる向きに
  , { id: "pause", name: "一時停止", voices: [ bells [ 79, 72 ] 0.1 0.1 0.25 ] }
  , { id: "resume", name: "再開", voices: [ bells [ 72, 79 ] 0.1 0.1 0.25 ] }
  -- 少し下がる音の途中から、高い小さな音を重ねる
  , { id: "hold", name: "HOLD", voices:
        [ Note tone0 { f = mtofI 76, glide = mtofI 72, dur = 0.09, typ = "triangle", gain = 0.1, decay = 0.06, cutoff = 2000.0 }
        , Note tone0 { f = mtofI 83, t = 0.05, gain = 0.05, decay = 0.05 }
        ]
    }
  -- 消した音に、少し遅らせて重ねる。続くほど高くなる（comboPitchMax 連続まで）
  , { id: "combo", name: "連続消去", voices: [ RisingArp { notes: [ 84, 88, 91 ], at: 0.18, gap: 0.05, amp: 0.1, decay: 0.3 } ] }
  , { id: "tap", name: "ボタン", voices: [ Note tone0 { f = mtofI 84, gain = 0.08, decay = 0.02 } ] }
  -- のぼる鐘と、低い和音を同時に
  , { id: "start", name: "スタート", voices:
        [ bells [ 72, 79, 84 ] 0.09 0.13 0.45 ]
          <> map (\m -> Note tone0 { f = mtofI m, dur = 0.5, typ = "triangle", gain = 0.04, attack = 0.05, release = 0.6, cutoff = 1200.0 }) [ 60, 67, 72 ]
    }
  ]

-- ===== BGM（5曲） =====

-- | prog はコード進行（音階の何番目を根音にするか。4小節ぶん）、root：基準の音（MIDI の番号）、arp：分散和音の音（pluck か bell）、
-- | hat：裏拍の刻みを入れるか、density：拍の頭以外で音を出す割合。メロディは seed から毎回同じものが作られる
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

-- | BGM の曲の表（音階・和音の進行・速さ・伴奏の音色など）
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

-- | コード進行をひと回りする小節の数（曲の prog の長さと同じ）
progBars :: Int
progBars = 4

-- | 分散和音の順（和音の何番目の音を鳴らすか。8分音符ごと）
arpOrder :: Array Int
arpOrder = [ 0, 2, 1, 2, 0, 2, 1, 2 ]

-- | メロディの作り方（度数は音階の何番目か）
melodyRules ::
  { start :: Int -- 最初の音を選ぶときに「前の音」とみなす高さ（1小節目の和音の根音からの度数）
  , chordUp :: Int -- 和音の根音を、この度数だけ上で考える
  , chordEvery :: Int -- この数の8分音符ごと（表の拍）に、和音の音から選ぶ
  , chordTones :: Array Int -- 表の拍で選ぶ、和音の根音からの度数
  , passing :: Array Int -- 裏の拍で選ぶ、前の音からの度数
  , nearest :: Int -- 候補のうち、前の音に近いほうから何個の中で選ぶか
  , range :: { lo :: Int, hi :: Int } -- 度数の範囲
  , strongEvery :: Int -- この数の8分音符ごとを、拍の頭とみなす
  , strongRate :: Number -- 拍の頭で音を出す割合（ほかの拍は曲の density）
  , lastNotes :: Int -- 曲の最後の小節で、音を置く8分音符の数（あとは休む）
  }
melodyRules = { start: 9, chordUp: 7, chordEvery: 2, chordTones: [ 0, 2, 4, 7, -3 ], passing: [ -2, -1, 1, 2 ], nearest: 3, range: { lo: 5, hi: 14 }, strongEvery: 4, strongRate: 0.92, lastNotes: 3 }

-- | 伴奏の作り方。chord：和音の音（根音からの度数）。pad：小節の頭でのばす和音（detune はセント、length は小節の何倍）、
-- | bass：低い音（steps は何番目の8分音符か、down は下げる半音の数、decay は8分音符の何倍）、pluck・bell：分散和音
-- | （bell は every 個の8分音符ごと、up は上げる半音の数）、hat：裏拍の刻み、melody：メロディ（次の音まで、最大 hold 個の8分音符ぶんのばす）
bgmParts ::
  { chord :: Array Int
  , pad :: { voice :: ToneOpts, detune :: Array Number, length :: Number }
  , bass :: { voice :: ToneOpts, steps :: Array Int, down :: Int, decay :: Number }
  , pluck :: ToneOpts
  , bell :: { every :: Int, up :: Int, amp :: Number, decay :: Number }
  , hat :: NoiseOpts
  , melody :: { voice :: ToneOpts, length :: Number, hold :: Int }
  }
bgmParts =
  { chord: [ 0, 2, 4 ]
  , pad: { voice: tone0 { typ = "triangle", gain = 0.022, attack = 0.35, release = 0.8, cutoff = 900.0 }, detune: [ -7.0, 7.0 ], length: 0.9 }
  , bass: { voice: tone0 { gain = 0.13, cutoff = 500.0 }, steps: [ 0, 4 ], down: 12, decay: 1.6 }
  , pluck: tone0 { typ = "triangle", gain = 0.035, decay = 0.18, cutoff = 1400.0 }
  , bell: { every: 3, up: 12, amp: 0.03, decay: 0.5 }
  , hat: noise0 { dur = 0.03, gain = 0.012, freq = 7000.0, typ = "highpass" }
  , melody: { voice: tone0 { gain = 0.06, attack = 0.03, release = 0.25, cutoff = 1800.0 }, length: 0.85, hold: 4 }
  }
