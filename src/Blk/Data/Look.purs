-- | 見た目の値：色のテーマ、ブロックの形、背景の模様、盤面と HOLD・NEXT の描き方、盤面の演出、おじゃまを送る演出、作り置きの上限。
-- | 値を変えるときはここを直す（描くしくみは Blk.Look・Blk.Render・Blk.Effects にある）
module Blk.Data.Look where

import Prelude

import Data.String as S
import Foreign.Object as O

-- | 画面の文字の字体（キャンバスに描く文字。画面の部品は style.css で、同じ並びにそろえる）。先頭から順に、字のあるフォントを使う
-- | （Blk Rounded は fonts/ の、画面で使う文字だけのもの）
fontFamily :: String
fontFamily = "\"Blk Rounded\", \"M PLUS Rounded 1c\", system-ui, sans-serif"

-- ===== 色のテーマ =====

-- | 色のテーマの値：背景・パネル・盤面・文字・弱い文字・強調・ボタン・おじゃま、各ブロックの色。
-- | pentoHue は、5マスの色の並びの始まり（色相、度）
type ThemeSpec = Record (ThemeRow (pentoHue :: Number))

-- | 色のテーマの値のうち、描くときにもそのまま使うもの（Blk.Look の Theme が、これに5マスの色を足す）
type ThemeRow r =
  -- 保存する値と、画面に出す名前
  ( id :: String
  , name :: String
  -- 画面の背景・パネル（カードや枠の地）・盤面の地
  , bg :: String
  , panel :: String
  , board :: String
  -- 文字・弱い文字（説明など）・強調の色・ボタンの地
  , ink :: String
  , dim :: String
  , acc :: String
  , btn :: String
  -- おじゃまのマスの色と、4マスのブロック7種の色（名前で引く。5マスの色は pentoHue から計算する）
  , garbage :: String
  , blocks :: O.Object String
  | r
  )

-- | ソーダ（初めの色。表に無い id が保存されていたときもこれ）
sodaSpec :: ThemeSpec
sodaSpec =
  { id: "soda", name: "ソーダ", pentoHue: 8.0, bg: "#d6f1ff", panel: "#ffffff", board: "#f2faff", ink: "#16324f", dim: "#5b7590", acc: "#ff5d8f", btn: "#bfe6ff", garbage: "#b3c3d3"
  , blocks: O.fromHomogeneous { "I": "#1ec6f0", "O": "#ffc93c", "T": "#a66bff", "S": "#35d68a", "Z": "#ff5d73", "J": "#3d7bff", "L": "#ff9640" }
  }

-- | 色のテーマの表（メニューの選択肢になる）
themeSpecs :: Array ThemeSpec
themeSpecs =
  -- 初めのテーマ（上の sodaSpec）。並びの順に、メニューに出る
  [ sodaSpec
  , { id: "strawberry", name: "いちごミルク", pentoHue: 330.0, bg: "#ffdde8", panel: "#ffffff", board: "#fff5f8", ink: "#4a1d2e", dim: "#9a6578", acc: "#ff3d7f", btn: "#ffc4d7", garbage: "#dcbac6"
    , blocks: O.fromHomogeneous { "I": "#ff8fb8", "O": "#ffcf5c", "T": "#cf78ff", "S": "#6fd690", "Z": "#ff5072", "J": "#8a9dff", "L": "#ffa057" }
    }
  , { id: "lemon", name: "レモン", pentoHue: 40.0, bg: "#fff1a8", panel: "#fffdf0", board: "#fffbe3", ink: "#3d3200", dim: "#857532", acc: "#ff7a00", btn: "#ffe377", garbage: "#d4ca9c"
    , blocks: O.fromHomogeneous { "I": "#26c0d4", "O": "#ffcc00", "T": "#9b6bff", "S": "#63c93a", "Z": "#ff584c", "J": "#3a88ff", "L": "#ff9419" }
    }
  , { id: "mint", name: "ミント", pentoHue: 150.0, bg: "#ccf5e2", panel: "#fbfffd", board: "#effcf6", ink: "#0f3b2c", dim: "#4c7b69", acc: "#00a873", btn: "#a3ecca", garbage: "#a9c9bb"
    , blocks: O.fromHomogeneous { "I": "#22c2c9", "O": "#f9c846", "T": "#8e7bff", "S": "#2fcf7f", "Z": "#ff6b6b", "J": "#4a8cff", "L": "#ff9a4a" }
    }
  , { id: "lavender", name: "ラベンダー", pentoHue: 260.0, bg: "#e6dfff", panel: "#fdfcff", board: "#f6f3ff", ink: "#2a1f55", dim: "#6c64a0", acc: "#7a4dff", btn: "#d3c7ff", garbage: "#c0b9da"
    , blocks: O.fromHomogeneous { "I": "#4fc3f7", "O": "#ffd166", "T": "#b277ff", "S": "#5fd39b", "Z": "#ff6f91", "J": "#6d7cff", "L": "#ffa26b" }
    }
  ]

-- | 5マスの色：鮮やかさはテーマの平均×satScale（上限 satMax）、明るさは平均−lightDown（下限 lightMin）
pentoShade :: { satScale :: Number, satMax :: Number, lightDown :: Number, lightMin :: Number }
pentoShade = { satScale: 0.85, satMax: 0.7, lightDown: 0.06, lightMin: 0.5 }

-- | 色が決まっていないときの色
unknownColor :: String
unknownColor = "#888888"

-- ===== ブロック1マスの形 =====
-- 大きさ・位置は1マスの大きさに対する割合（shineTilt は傾き・ラジアン）。色の明暗は +なら明るく、−なら暗く

-- | 1マスの描き方の種類と、その寸法（描くのは Blk.Look の drawShape）
data SkinShape
  -- | つやつや：上の明るい帯・下の暗い帯・左上の光（shine）・ふち
  = Gloss
      { light :: Number, topH :: Number, dark :: Number, bottomY :: Number, bottomH :: Number
      , shine :: String, shineX :: Number, shineY :: Number, shineW :: Number, shineH :: Number
      , edge :: Number, edgeW :: Number -- ふちの太さは px
      }
  -- | ベタ塗り：ふちの暗さと太さ（太さは最低 edgeMin px）
  | Flat { edge :: Number, edgeW :: Number, edgeMin :: Number }
  -- | 立体：斜めの面の幅（最低 bevelMin px）と、左上・右下の明暗
  | Retro { bevel :: Number, bevelMin :: Number, light :: Number, dark :: Number }
  -- | ゼリー：中心をずらした丸い濃淡（inner→outer の円。mid の位置が元の色）と、左上の丸い光
  | Jelly
      { innerX :: Number, innerY :: Number, innerR :: Number, outerX :: Number, outerY :: Number, outerR :: Number
      , light :: Number, mid :: Number, dark :: Number
      , shine :: String, shineX :: Number, shineY :: Number, shineRX :: Number, shineRY :: Number, shineTilt :: Number
      }
  -- | ガラス：中の透け具合・ふちの太さ（最低 edgeMin px）と、左上の三角の光（reach：伸びる長さ）
  | Glass { body :: Number, edge :: Number, edgeMin :: Number, shine :: String, reach :: Number }

-- | ブロックの見た目1件：id（保存する値）・名前・形
type SkinSpec = { id :: String, name :: String, shape :: SkinShape }

-- | つやつや（初めの見た目。表に無い id のときもこれ）
glossSpec :: SkinSpec
glossSpec =
  { id: "gloss", name: "つやつや"
  , shape: Gloss
      { light: 0.4, topH: 0.14, dark: -0.18, bottomY: 0.82, bottomH: 0.18
      , shine: "rgba(255,255,255,.55)", shineX: 0.18, shineY: 0.24, shineW: 0.36, shineH: 0.12
      , edge: -0.22, edgeW: 1.0
      }
  }

-- | ブロックの見た目の表（メニューの選択肢になる）
skinSpecs :: Array SkinSpec
skinSpecs =
  -- 値はどれも1マスの大きさに対する割合（〜Min は px、light・dark・edge の一部は明るさの増減。正なら明るく、負なら暗く）
  [ glossSpec
  , { id: "flat", name: "フラット", shape: Flat { edge: -0.15, edgeW: 0.06, edgeMin: 1.0 } }
  , { id: "retro", name: "レトロ", shape: Retro { bevel: 0.17, bevelMin: 1.0, light: 0.5, dark: -0.35 } }
  , { id: "jelly", name: "ゼリー", shape: Jelly
        { innerX: 0.35, innerY: 0.3, innerR: 0.05, outerX: 0.5, outerY: 0.5, outerR: 0.75
        , light: 0.6, mid: 0.45, dark: -0.25
        , shine: "rgba(255,255,255,.7)", shineX: 0.32, shineY: 0.27, shineRX: 0.13, shineRY: 0.08, shineTilt: -0.5
        }
    }
  , { id: "glass", name: "ガラス", shape: Glass { body: 0.5, edge: 0.09, edgeMin: 1.0, shine: "rgba(255,255,255,.45)", reach: 0.55 } }
  ]

-- ===== 画面の背景の模様 =====

-- | 画面の背景の模様（CSS の background の部品）
type Background = { id :: String, name :: String, image :: String, size :: String, position :: String }

-- | 色 c を背景色と p% で混ぜた CSS の色
mix :: String -> Int -> String
mix c p = "color-mix(in srgb, " <> c <> " " <> show p <> "%, var(--bg))"

-- | 背景の模様を作る（大きさ・位置は既定）
background :: String -> String -> String -> Background
background id name image = { id, name, image, size: "", position: "" }

-- | 模様なし（初めの背景）
plainBg :: Background
plainBg = background "plain" "無地" "none"

-- | 背景の模様の表（色はテーマの CSS 変数から作る）
backgrounds :: Array Background
backgrounds =
  [ plainBg
  , (background "dots" "水玉" ("radial-gradient(circle, " <> mix "var(--btn)" 75 <> " 22%, transparent 24%), radial-gradient(circle, " <> mix "var(--panel)" 55 <> " 22%, transparent 24%)"))
      { size = "32px 32px", position = "0 0, 16px 16px" }
  , background "stripe" "ストライプ" ("repeating-linear-gradient(135deg, transparent 0 16px, " <> mix "var(--btn)" 40 <> " 16px 32px)")
  , (background "check" "チェック" ("conic-gradient(" <> mix "var(--btn)" 38 <> " 25%, transparent 0 50%, " <> mix "var(--btn)" 38 <> " 0 75%, transparent 0)"))
      { size = "44px 44px" }
  , background "fuwari" "ふんわり" $ S.joinWith ", "
      [ "radial-gradient(circle at 12% 18%, " <> mix "var(--acc)" 22 <> " 0, transparent 34%)"
      , "radial-gradient(circle at 88% 30%, " <> mix "var(--btn)" 90 <> " 0, transparent 38%)"
      , "radial-gradient(circle at 25% 85%, " <> mix "var(--btn)" 80 <> " 0, transparent 36%)"
      , "radial-gradient(circle at 80% 90%, " <> mix "var(--acc)" 16 <> " 0, transparent 32%)"
      , "linear-gradient(180deg, " <> mix "var(--panel)" 35 <> ", var(--bg))"
      ]
  , (background "kirakira" "きらきら" $ S.joinWith ", "
      [ "radial-gradient(circle at 20% 30%, " <> mix "var(--panel)" 90 <> " 0 2px, transparent 3px)"
      , "radial-gradient(circle at 70% 15%, " <> mix "var(--acc)" 45 <> " 0 1.5px, transparent 2.5px)"
      , "radial-gradient(circle at 55% 65%, " <> mix "var(--panel)" 90 <> " 0 1.5px, transparent 2.5px)"
      , "radial-gradient(circle at 85% 80%, " <> mix "var(--btn)" 100 <> " 0 3px, transparent 4px)"
      , "radial-gradient(circle at 10% 85%, " <> mix "var(--acc)" 35 <> " 0 2px, transparent 3px)"
      , "radial-gradient(circle at 35% 50%, " <> mix "var(--btn)" 100 <> " 0 2.5px, transparent 3.5px)"
      ]) { size = "120px 120px" }
  ]

-- ===== 盤面と HOLD・NEXT =====

-- | 方眼の濃さ（#rrggbbaa の aa）
gridInk :: String
gridInk = "12"

-- | ゲームが終わった盤面にかける白
overVeil :: String
overVeil = "rgba(255,255,255,.6)"

-- | 落ちる先の影の濃さ
ghostAlpha :: Number
ghostAlpha = 0.22

-- | おじゃまの予告（盤面の左端の帯と、その上の段数の札）。
-- | 帯：幅（1マスの何倍か。最低 min px）、まだ待っている分の濃さ、ブロックと見分けるための縁の太さ（1マスの何倍か。最低 edgeMin px。白抜きの札の線の太さにも使う）、
-- | 段の区切りの太さ(px)。札：文字の大きさ（1マスの何倍か。最低 fontMin px）、高さ・数字1つの幅・左右の余白（文字の大きさの何倍か）、角の丸み（高さの何倍か）
pendingBar ::
  { width :: Number, min :: Number, waiting :: Number, edge :: Number, edgeMin :: Number, split :: Number
  , font :: Number, fontMin :: Number, height :: Number, digit :: Number, pad :: Number, round :: Number }
pendingBar =
  { width: 0.36, min: 4.0, waiting: 0.45, edge: 0.09, edgeMin: 1.0, split: 1.0
  , font: 0.72, fontMin: 10.0, height: 1.25, digit: 0.62, pad: 0.32, round: 0.3 }

-- HOLD・NEXT の帯の寸法。u ＝ 小さいブロック1マスの大きさを単位にする

-- | 枠の幅
boxW :: Number
boxW = 4.6

-- | 枠1つの高さ（下のすき間 boxGap を含む）
boxH :: Number
boxH = 2.8

-- | 枠の下に残すすき間
boxGap :: Number
boxGap = 0.3

-- | 枠の上の見出し（HOLD・NEXT）の高さ
labelH :: Number
labelH = 1.3

-- | HOLD と NEXT の間のすき間
sepH :: Number
sepH = 0.6

-- | 枠の中でブロックが使える大きさ（u の何倍か。収まらない形は小さくする）
miniFit :: { w :: Number, h :: Number }
miniFit = { w: 4.2, h: 2.3 }

-- | 枠の角の丸み：u の scale 倍（最大 max px）
miniRadius :: { max :: Number, scale :: Number }
miniRadius = { max: 3.0, scale: 0.2 }

-- | このブロックではもう HOLD できないときの、HOLD の中のブロックの濃さ
usedHoldAlpha :: Number
usedHoldAlpha = 0.55

-- | HOLD・NEXT の見出し：文字の大きさ（u の何倍。最低 min px）と、枠に入らないときに小さくする下限と刻み。
-- | 余白(px)：小さくするかを決めるとき fitPad、出すかを決めるとき showPad、左の位置 x
labelFont :: { scale :: Number, min :: Number, floor :: Number, step :: Number, fitPad :: Number, showPad :: Number, x :: Number }
labelFont = { scale: 0.95, min: 10.0, floor: 6.0, step: 0.5, fitPad: 3.0, showPad: 2.0, x: 2.0 }

-- ===== メニューの見本 =====

-- | 見本の1マスの大きさ(px)
sampleCell :: Number
sampleCell = 12.0

-- | 見本の絵の1マス（x, y はマスの位置、t はブロックの名前）
type SampleCell = { x :: Number, y :: Number, t :: String }

-- | 見本の1マスを書くための道具
sc :: Number -> Number -> String -> SampleCell
sc x y t = { x, y, t }

-- | 4マスの見た目の見本（T・O・S・Z）
sample :: { w :: Number, h :: Number, cells :: Array SampleCell }
sample =
  { w: 5.0, h: 2.0
  , cells: [ sc 0.0 0.0 "T", sc 1.0 0.0 "T", sc 2.0 0.0 "T", sc 1.0 1.0 "T", sc 3.0 0.0 "O", sc 4.0 0.0 "O", sc 3.0 1.0 "O", sc 4.0 1.0 "O", sc 0.0 1.0 "S", sc 2.0 1.0 "Z" ]
  }

-- | 5マスの見た目の見本（F と I5）
sample5 :: { w :: Number, h :: Number, cells :: Array SampleCell }
sample5 =
  { w: 5.0, h: 4.0
  , cells: [ sc 1.0 0.0 "F", sc 2.0 0.0 "F", sc 0.0 1.0 "F", sc 1.0 1.0 "F", sc 1.0 2.0 "F", sc 0.0 3.0 "I5", sc 1.0 3.0 "I5", sc 2.0 3.0 "I5", sc 3.0 3.0 "I5", sc 4.0 3.0 "I5" ]
  }

-- ===== 最初の画面の絵と題名 =====

-- | 題名の上の絵の1マスの大きさ(px)
titleCell :: Number
titleCell = 12.0

-- | 題名の上の絵：絵の大きさ(マス)、置くマス（t はブロックの名前で、色はテーマから）、
-- | きらめき（中心と大きさ(マス)）。下に積まれたブロック、上に落ちてくるブロック
titleArt :: { w :: Number, h :: Number, cells :: Array SampleCell, stars :: Array { x :: Number, y :: Number, r :: Number } }
titleArt =
  { w: 18.0, h: 8.0
  , cells:
      -- 下に積まれたブロック（左から順に）
      [ sc 0.0 7.0 "L", sc 1.0 7.0 "L", sc 2.0 7.0 "L", sc 2.0 6.0 "L"
      , sc 3.0 6.0 "O", sc 4.0 6.0 "O", sc 3.0 7.0 "O", sc 4.0 7.0 "O"
      , sc 5.0 7.0 "I", sc 6.0 7.0 "I", sc 7.0 7.0 "I", sc 8.0 7.0 "I"
      , sc 9.0 7.0 "T", sc 10.0 7.0 "T", sc 11.0 7.0 "T", sc 10.0 6.0 "T"
      , sc 12.0 7.0 "S", sc 13.0 7.0 "S", sc 13.0 6.0 "S", sc 14.0 6.0 "S"
      , sc 15.0 6.0 "Z", sc 16.0 6.0 "Z", sc 16.0 7.0 "Z", sc 17.0 7.0 "Z"
      -- 落ちてくるブロック
      , sc 4.0 1.0 "T", sc 5.0 1.0 "T", sc 6.0 1.0 "T", sc 5.0 2.0 "T"
      , sc 15.0 0.0 "I", sc 15.0 1.0 "I", sc 15.0 2.0 "I", sc 15.0 3.0 "I"
      , sc 9.0 2.0 "J", sc 9.0 3.0 "J", sc 10.0 3.0 "J", sc 11.0 3.0 "J"
      , sc 1.0 2.0 "O", sc 2.0 2.0 "O", sc 1.0 3.0 "O", sc 2.0 3.0 "O"
      ]
  , stars:
      [ { x: 8.0, y: 0.9, r: 0.6 }, { x: 13.0, y: 2.0, r: 0.5 }, { x: 3.6, y: 4.3, r: 0.35 }, { x: 17.3, y: 1.3, r: 0.35 }, { x: 12.0, y: 0.5, r: 0.3 } ]
  }

-- | 題名の文字の色（ブロックの名前。テーマのそのブロックの色を、1文字ずつ左から順に使い、
-- | 題名のほうが長ければ、また先頭から使う）
titleColors :: Array String
titleColors = [ "Z", "L", "S", "I", "J", "T" ]

-- ===== 盤面の演出 =====

-- | メニューのオン・オフの一覧（key は FxOpts の項目）
fxOptions :: Array { key :: String, label :: String }
fxOptions =
  [ { key: "flash", label: "ライン消しの光" }
  , { key: "particles", label: "はじける粒" }
  , { key: "shake", label: "画面のゆれ" }
  , { key: "text", label: "文字の演出" }
  , { key: "vibe", label: "スマホの振動" }
  ]

-- | おじゃまのときの揺れの強さ（atkShake に入る値。せり上がりと、届いたときのゆれに掛ける）
attackShake :: Array { v :: Number, name :: String }
attackShake = [ { v: 0.0, name: "なし" }, { v: 0.5, name: "弱い" }, { v: 1.0, name: "ふつう" }, { v: 1.8, name: "強い" } ]

-- | 消した行数ごとの演出
-- |  acc: 光の色を強調色にする（中心に白い芯も出す）  beam: 光が中央から上下に広がる  sweep: 光の帯が横切る  ring: 衝撃波の輪
-- |  dots: 1マスあたりの粒の数  speed: 粒の勢い（消えるまでの時間のばらつきも広がる）  stars: きらめきの数  confetti: 紙吹雪の数
-- |  life: 行の光の長さ(ms)  glow: 盤面全体が光る時間(ms)  shake: ゆれの強さ（マス）
type Tier =
  { acc :: Boolean, life :: Number, beam :: Boolean, sweep :: Boolean, ring :: Boolean
  , dots :: Int, speed :: Number, stars :: Int, confetti :: Int, glow :: Number, shake :: Number
  }

-- | 1行消しの演出（いちばん弱い段）
single :: Tier
single = { acc: false, life: 300.0, beam: false, sweep: false, ring: false, dots: 1, speed: 0.8, stars: 0, confetti: 0, glow: 0.0, shake: 0.0 }

-- | 消した行数ごとの演出の強さの表（添字＝行数-1。行数が表より多いときは最後の段）
tiers :: Array Tier
tiers =
  [ single
  , { acc: false, life: 380.0, beam: true, sweep: false, ring: false, dots: 2, speed: 1.0, stars: 0, confetti: 0, glow: 0.0, shake: 0.1 }
  , { acc: true, life: 450.0, beam: true, sweep: true, ring: true, dots: 3, speed: 1.25, stars: 6, confetti: 0, glow: 0.0, shake: 0.22 }
  , { acc: true, life: 600.0, beam: true, sweep: true, ring: true, dots: 4, speed: 1.5, stars: 14, confetti: 45, glow: 750.0, shake: 0.4 }
  ]

-- | 置いた光・光の帯・衝撃波の輪・おじゃまが届いた輪・文字が出ている長さ(ms)
lifeMs :: { land :: Number, sweep :: Number, ring :: Number, hit :: Number, text :: Number }
lifeMs = { land: 180.0, sweep: 380.0, ring: 520.0, hit: 420.0, text: 1000.0 }

-- | はじける粒・きらめき・紙吹雪が出ている長さ(ms)。xxxVar は乱数で足すばらつき（粒は、さらに speed 倍）
debrisMs :: { dot :: Number, dotVar :: Number, star :: Number, starVar :: Number, confetti :: Number, confettiVar :: Number }
debrisMs = { dot: 650.0, dotVar: 350.0, star: 700.0, starVar: 500.0, confetti: 1500.0, confettiVar: 600.0 }

-- | はじける粒の飛び出す速さ（マス/秒。横は±vx/2、上は lift に乱数×vy を足す。どちらも speed 倍）
dotMove :: { vx :: Number, vy :: Number, lift :: Number }
dotMove = { vx: 10.0, vy: 9.0, lift: 3.0 }

-- | きらめき：上る速さ（rise に乱数×riseVar を足す）と大きさ（size に乱数×sizeVar を足す。マス単位）
starMove :: { rise :: Number, riseVar :: Number, size :: Number, sizeVar :: Number }
starMove = { rise: 2.0, riseVar: 3.0, size: 0.3, sizeVar: 0.35 }

-- | 紙吹雪：出る高さ（盤面の上の y ＝ −(drop＋乱数×dropVar)）、横の速さ、落ちる速さ、回り方、ゆれの位相の幅
confettiMove :: { drop :: Number, dropVar :: Number, vx :: Number, vy :: Number, vyVar :: Number, rot :: Number, spin :: Number, phase :: Number }
confettiMove = { drop: 1.0, dropVar: 4.0, vx: 2.0, vy: 2.0, vyVar: 3.0, rot: 6.0, spin: 12.0, phase: 6.0 }

-- | 紙吹雪が落ちる加速（マス/秒²）と、それより速くならない速さ（マス/秒）
confettiFall :: { accel :: Number, max :: Number }
confettiFall = { accel: 4.0, max: 5.0 }

-- | 紙吹雪の左右のゆれ：ms は揺れのゆっくりさ（2π×ms ミリ秒で1往復）、width は横の速さの振れ幅（マス/秒）
confettiSway :: { ms :: Number, width :: Number }
confettiSway = { ms: 200.0, width: 1.5 }

-- | 粒の重力（マス/秒²）
gravity :: Number
gravity = 26.0

-- | ゆれの強さ（マス）：一気に落として置いたとき、おじゃまがせり上がったとき、おじゃまが届いたとき（hit＋段数×perLine）
shakeKicks :: { hard :: Number, rise :: Number, hit :: Number, perLine :: Number }
shakeKicks = { hard: 0.12, rise: 0.25, hit: 0.12, perLine: 0.03 }

-- | ゆれの長さ(ms)：base＋強さ×per。残りが base を切ると、だんだん弱まる
shakeMs :: { base :: Number, per :: Number }
shakeMs = { base: 220.0, per: 400.0 }

-- | 届いたおじゃまの段数が多くても、ゆれや弾の大きさはこの段数で頭打ち
maxAttackLines :: Int
maxAttackLines = 8

-- | 同時に出す文字の数と、前の文字を上へずらす高さ（gap × 新しい文字の大きさの倍率。マス）
textStack :: { max :: Int, gap :: Number }
textStack = { max: 3, gap: 1.3 }

-- | 「○へ +n」「おじゃま +n」「おじゃまタイム！」の文字の大きさ（textLook.size の何倍か）
textScale :: { sent :: Number, garbage :: Number, rush :: Number }
textScale = { sent: 0.7, garbage: 0.8, rush: 1.0 }

-- | 行の光：濃さ、中央から広がるときの始めの高さ・伸びる高さ・速さ、白い芯の位置と高さ（マスの何倍か）
flashLook :: { alpha :: Number, color :: String, from :: Number, grow :: Number, speed :: Number, coreY :: Number, coreH :: Number }
flashLook = { alpha: 0.85, color: "#fff", from: 0.25, grow: 0.75, speed: 5.0, coreY: 0.38, coreH: 0.24 }

-- | 横切る光の帯：進む範囲（盤面の幅の span 倍、左に lead はみ出して始まる）、帯の半分の幅（マス）、色
sweepLook :: { span :: Number, lead :: Number, width :: Number, edge :: String, center :: String }
sweepLook = { span: 1.3, lead: 0.15, width: 2.2, edge: "rgba(255,255,255,0)", center: "rgba(255,255,255,.9)" }

-- | 衝撃波の輪：始めの半径（マス）、広がる大きさ（盤面の幅の何倍か）と線の太さ（大きい消しは big）
ringLook :: { from :: Number, grow :: Number, growBig :: Number, line :: Number, lineBig :: Number }
ringLook = { from: 0.6, grow: 0.7, growBig: 1.1, line: 0.3, lineBig: 0.5 }

-- | 盤面全体の光：塗りの濃さと、縁の太さ（マス）
glowLook :: { alpha :: Number, edge :: Number }
glowLook = { alpha: 0.28, edge: 0.5 }

-- | きらめき（4つ角の星）の色と濃さ
starLook :: { color :: String, alpha :: Number }
starLook = { color: "#fff", alpha: 0.95 }

-- | 紙吹雪の形（halfW・halfH・w・h はマスの何倍か、minH・offsetY は px）：回って見えるように、高さを cos(rot×flip) で変える。
-- | 出ている時間の割合が fadeFrom を過ぎると消え始める。color は、ブロックの色が無いときの色
confettiLook :: { halfW :: Number, halfH :: Number, w :: Number, h :: Number, minH :: Number, offsetY :: Number, flip :: Number, fadeFrom :: Number, fadeLen :: Number, color :: String }
confettiLook = { halfW: 0.18, halfH: 0.09, w: 0.36, h: 0.18, minH: 1.0, offsetY: 0.5, flip: 1.7, fadeFrom: 0.8, fadeLen: 0.2, color: "#fff" }

-- | 置いた光の色（r,g,b）と濃さ
landLook :: { rgb :: String, alpha :: Number }
landLook = { rgb: "255,255,255", alpha: 0.55 }

-- | はじける粒の大きさ（マス）と、消えるまでに小さくなる割合。margin：盤面の端からこれより外（マス）に出た粒は描かない（粒の半分と、盤面のゆれより大きくする）
dotLook :: { size :: Number, shrink :: Number, margin :: Number }
dotLook = { size: 0.28, shrink: 0.6, margin: 1.0 }

-- | 文字の演出：大きさ（マスの size 倍、最低 minPx px）、出る高さ（盤面の高さの y 倍）、上る高さ（マス）。
-- | 弾む文字は popFrom の大きさで出て、popMs で popFrom−popDrop まで縮み、settleMs までに元へ戻る。fadeFrom から消える
textLook ::
  { minPx :: Number, size :: Number, y :: Number, rise :: Number
  , popMs :: Number, popFrom :: Number, popDrop :: Number, settleMs :: Number, settleFrom :: Number, settleRise :: Number, settleLen :: Number
  , fadeFrom :: Number, fadeLen :: Number
  }
textLook =
  { minPx: 12.0, size: 1.15, y: 0.42, rise: 2.2
  , popMs: 120.0, popFrom: 1.8, popDrop: 0.95, settleMs: 220.0, settleFrom: 0.85, settleRise: 0.15, settleLen: 100.0
  , fadeFrom: 0.7, fadeLen: 0.3
  }

-- | 文字の絵の縁取り：太さ（文字の何倍か）と色、まわりの余白(px)、行の高さ（文字の何倍か）
textOutline :: { width :: Number, color :: String, pad :: Number, line :: Number }
textOutline = { width: 0.22, color: "#fff", pad: 4.0, line: 1.6 }

-- ===== おじゃまを送る演出 =====

-- | おじゃまを送る演出の種類の表（メニューの選択肢になる）
attackStyles :: Array { id :: String, name :: String }
attackStyles =
  [ { id: "none", name: "なし" }
  , { id: "text", name: "文字だけ" }
  , { id: "orb", name: "光の玉" }
  , { id: "comet", name: "流れ星" }
  , { id: "beam", name: "ビーム" }
  ]

-- | 飛ぶ時間(ms)
flyTime :: Number
flyTime = 520.0

-- | 流れ星の尾の点の数と、尾の濃さ
trailLook :: { len :: Int, alpha :: Number }
trailLook = { len: 16, alpha: 0.6 }

-- | ビームが出ている時間(ms)：全体と、相手に届くまで
beamMs :: { life :: Number, reach :: Number }
beamMs = { life: 420.0, reach: 120.0 }

-- | ビームの外側と芯：太さ（弾の大きさの何倍か）と濃さ
beamLines :: { outer :: { width :: Number, alpha :: Number }, inner :: { width :: Number, alpha :: Number } }
beamLines = { outer: { width: 1.6, alpha: 0.45 }, inner: { width: 0.45, alpha: 0.95 } }

-- | 届いたあと、はじける輪が広がっている時間(ms)
burstMs :: Number
burstMs = 220.0

-- | はじける輪：線の太さ（始め width＋minWidth、終わり minWidth px）と、広がる大きさ（弾の何倍か）
burstRing :: { width :: Number, minWidth :: Number, grow :: Number }
burstRing = { width: 3.0, minWidth: 1.0, grow: 2.5 }

-- | 光の玉は段数ぶん飛ぶ：多くても max 個で、次の玉は gapMs 遅れて出る
orbs :: { max :: Int, gapMs :: Number }
orbs = { max: 6, gapMs: 70.0 }

-- | 弾の半径(px)：base＋段数×perLine（段数は maxAttackLines で頭打ち）
shotLook :: { base :: Number, perLine :: Number }
shotLook = { base: 7.0, perLine: 2.2 }

-- | 弾が出る点と着く点の高さ（盤面の上からの割合）
launchAt :: Number
launchAt = 0.45

-- | 弧の曲がり方：距離に対する割合と、さらに上へ持ち上げる高さ(px)
arc :: { bend :: Number, lift :: Number }
arc = { bend: 0.25, lift: 40.0 }

-- | 弾の進み方の緩急（大きいほど、はじめ速く終わりゆっくり）
easePow :: Number
easePow = 3.0

-- | 光の玉の大きさ（尾の点の何倍か）
headScale :: Number
headScale = 1.8

-- ===== 作り置きと同時に出す数の上限 =====

-- | 作り置きする1マスの絵の数の上限（超えたら全部捨てる）
spriteCacheMax :: Int
spriteCacheMax = 600

-- | HOLD・NEXT の見出しの文字の大きさを、帯の幅ごとに作り置きする数の上限（超えたら全部捨てる）
labelCacheMax :: Int
labelCacheMax = 40

-- | 作り置きする文字の絵の数の上限（超えたら全部捨てる）
textCacheMax :: Int
textCacheMax = 60

-- | 出ている演出がこの数以上なら、粒・きらめき・紙吹雪は足さない（重くならないように）
maxItems :: Int
maxItems = 700

-- | おじゃまを送る演出を、同時に飛ばす数の上限（重くならないように。これより多いぶんは飛ばさず、すぐ届いたことにする）
maxShots :: Int
maxShots = 40
