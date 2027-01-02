-- | ゲームの中身の値：ブロックの形、ルールの数、出てくるブロックの組み合わせ、一人用モード、おじゃまの調整。
-- | 値を変えるときはここを直す（動かすしくみは Blk.Engine などにある）
module Blk.Data.Game where

import Prelude

import Data.Int (floor)
import Foreign.Object as O

-- ===== ブロックの形と色 =====

-- | 形を書くための点（左上を原点にしたマスの位置）
pt :: Int -> Int -> { x :: Int, y :: Int }
pt x y = { x, y }

-- | ブロックの形（左上を原点にした座標）
-- | 4マス（テトロミノ）7種と、5マス（ペントミノ）18種。回転だけでは重ならない鏡写しの形（Fm・J5・N5m・Pm・Ym・S5 など）も別の形として入れている
shapeList :: Array { name :: String, cells :: Array { x :: Int, y :: Int } }
shapeList =
  [ -- 4マス：横棒・四角・T 字・段違い（S・Z は互いに鏡写し）・かぎ形（J・L は互いに鏡写し）
    { name: "I", cells: [ pt 0 1, pt 1 1, pt 2 1, pt 3 1 ] }
  , { name: "O", cells: [ pt 1 0, pt 2 0, pt 1 1, pt 2 1 ] }
  , { name: "T", cells: [ pt 1 0, pt 0 1, pt 1 1, pt 2 1 ] }
  , { name: "S", cells: [ pt 1 0, pt 2 0, pt 0 1, pt 1 1 ] }
  , { name: "Z", cells: [ pt 0 0, pt 1 0, pt 1 1, pt 2 1 ] }
  , { name: "J", cells: [ pt 0 0, pt 0 1, pt 1 1, pt 2 1 ] }
  , { name: "L", cells: [ pt 2 0, pt 0 1, pt 1 1, pt 2 1 ] }
  -- 5マス：ここから下。F と Fm（鏡写し）
  , { name: "F", cells: [ pt 1 0, pt 2 0, pt 0 1, pt 1 1, pt 1 2 ] }
  , { name: "Fm", cells: [ pt 0 0, pt 1 0, pt 1 1, pt 2 1, pt 1 2 ] }
  -- 横棒
  , { name: "I5", cells: [ pt 0 2, pt 1 2, pt 2 2, pt 3 2, pt 4 2 ] }
  -- 長いかぎ形（L5・J5 は互いに鏡写し）
  , { name: "L5", cells: [ pt 3 0, pt 0 1, pt 1 1, pt 2 1, pt 3 1 ] }
  , { name: "J5", cells: [ pt 0 0, pt 0 1, pt 1 1, pt 2 1, pt 3 1 ] }
  -- 長い段違い（N5・N5m は互いに鏡写し）
  , { name: "N5", cells: [ pt 0 0, pt 1 0, pt 1 1, pt 2 1, pt 3 1 ] }
  , { name: "N5m", cells: [ pt 2 0, pt 3 0, pt 0 1, pt 1 1, pt 2 1 ] }
  -- 四角に1マス足した形（P・Pm は互いに鏡写し）
  , { name: "P", cells: [ pt 0 0, pt 1 0, pt 0 1, pt 1 1, pt 0 2 ] }
  , { name: "Pm", cells: [ pt 0 0, pt 1 0, pt 0 1, pt 1 1, pt 1 2 ] }
  -- 足の長い T 字・コの字・大きなかぎ形・階段・十字
  , { name: "T5", cells: [ pt 0 0, pt 1 0, pt 2 0, pt 1 1, pt 1 2 ] }
  , { name: "U", cells: [ pt 0 0, pt 2 0, pt 0 1, pt 1 1, pt 2 1 ] }
  , { name: "V", cells: [ pt 0 0, pt 0 1, pt 0 2, pt 1 2, pt 2 2 ] }
  , { name: "W", cells: [ pt 0 0, pt 0 1, pt 1 1, pt 1 2, pt 2 2 ] }
  , { name: "X", cells: [ pt 1 0, pt 0 1, pt 1 1, pt 2 1, pt 1 2 ] }
  -- 横棒4マスの途中に1マス付いた形（Y・Ym は互いに鏡写し）
  , { name: "Y", cells: [ pt 1 0, pt 0 1, pt 1 1, pt 2 1, pt 3 1 ] }
  , { name: "Ym", cells: [ pt 2 0, pt 0 1, pt 1 1, pt 2 1, pt 3 1 ] }
  -- 足の長い Z 形（Z5・S5 は互いに鏡写し）
  , { name: "Z5", cells: [ pt 0 0, pt 1 0, pt 1 1, pt 1 2, pt 2 2 ] }
  , { name: "S5", cells: [ pt 1 0, pt 2 0, pt 1 1, pt 0 2, pt 1 2 ] }
  ]

-- | 4マスのブロックの名前
tetro :: Array String
tetro = [ "I", "O", "T", "S", "Z", "J", "L" ]

-- | 5マスのブロックが色を借りる、4マスのブロック（テーマにある7色）
pentoColorKeys :: O.Object String
pentoColorKeys = O.fromHomogeneous
  { "F": "T", "Fm": "L", "I5": "I", "L5": "L", "J5": "J", "N5": "S", "N5m": "Z", "P": "O", "Pm": "O"
  , "T5": "T", "U": "J", "V": "L", "W": "S", "X": "Z", "Y": "I", "Ym": "T", "Z5": "Z", "S5": "S"
  }

-- | 回した形が重なるとき、ずらして入るかを試す順（右回りの順。左回りは左右を逆にする。AI が置き場所まで回せるかを調べるのにも使う）
kicks :: Array { kx :: Int, ky :: Int }
kicks = [ { kx: 0, ky: 0 }, { kx: -1, ky: 0 }, { kx: 1, ky: 0 }, { kx: -2, ky: 0 }, { kx: 2, ky: 0 }, { kx: 0, ky: -1 } ]

-- | 出てくるとき、左右の中央にそろえる四角の大きさの下限
spawnMinBox :: Int
spawnMinBox = 3

-- ===== ルール =====

-- | 出てくるブロックの組み合わせ（id は設定に保存する値）
pieceSets :: Array { id :: String, name :: String }
pieceSets =
  [ { id: "tetro", name: "4マスだけ" }
  , { id: "mix", name: "4＋5マス" }
  , { id: "pento", name: "5マスだけ" }
  ]

-- | 選べる盤面の大きさの範囲。幅の16は、以前の AI が1行を16ビットで持っていたときの上限
-- | （今は32ビットの整数。広げるときは、AI と学習が正しく動くか確かめる）
sizeLimits :: { cols :: { min :: Int, max :: Int }, rows :: { min :: Int, max :: Int } }
sizeLimits = { cols: { min: 4, max: 16 }, rows: { min: 8, max: 40 } }

-- | 標準の盤面の大きさ
defaultSize :: { cols :: Int, rows :: Int }
defaultSize = { cols: 10, rows: 20 }

-- | 対戦の人数の上限
maxPlayers :: Int
maxPlayers = 4

-- | 選べる NEXT の数の上限（0 から）
maxNext :: Int
maxNext = 6

-- | 選べる HOLD の数の上限（0 から）
maxHold :: Int
maxHold = 5

-- | 4行消し（テトリス）の行数
tetrisLines :: Int
tetrisLines = 4

-- | 続けて消した回数がこれ以上なら「連続消去」（画面の欄に出し、音を鳴らす）
comboFrom :: Int
comboFrom = 2

-- | このライン数を消すごとに、レベルが1上がる
linesPerLevel :: Int
linesPerLevel = 10

-- | 落ちる速さ（1マス落ちるまでのミリ秒）：レベル1で start、1上がるごとに step ずつ速くなり、fastest が下限
fallTime :: { start :: Number, step :: Number, fastest :: Number }
fallTime = { start: 800.0, step: 70.0, fastest: 70.0 }

-- | 自分で落としたときの得点（1段あたり）：soft は1段下げる、hard は一気に落とす
dropPoints :: { soft :: Int, hard :: Int }
dropPoints = { soft: 1, hard: 2 }

-- | 消したライン数ごとの得点（添字＝行数。これにレベルを掛ける）
points :: Array Int
points = [ 0, 100, 300, 500, 800, 1200 ]

-- | 消したライン数ごとに相手へ送るせり上がり段数（添字＝行数。連続消去のぶんは別に足す）
attackTable :: Array Int
attackTable = [ 0, 0, 1, 2, 4, 6 ]

-- | 一度にせり上がる段数の上限
maxRise :: Int
maxRise = 8

-- | 着地してから固定されるまでのミリ秒
lockDelay :: Number
lockDelay = 450.0

-- | 1つのブロックで、移動や回転によって固定までの時間を戻せる回数（落ちている間の操作も数える）
maxResets :: Int
maxResets = 15

-- | 「4＋5マス」の1セットの個数（5マスの割合は5%きざみなので、20個ならぴったり割り切れる）
mixBagSize :: Int
mixBagSize = 20

-- | 先の分まで用意しておくブロック数（AIの先読み32手＋HOLD用）
queueLen :: Int
queueLen = 33

-- | せり上がりブロックの印（盤面のマスの文字）
garbageMark :: String
garbageMark = "G"

-- | 自動せり上がりは、始まってからこの時間(ms)がたつごとに、1回の段数が1段ずつ増える
rushRampMs :: Number
rushRampMs = 20000.0

-- ===== 出てくるブロックの選び方 =====

-- | 設定やルールの pieces に入る値（保存や成績の鍵にも使うので、変えない）：4マスだけ・4マスと5マスを混ぜる・5マスだけ
piecesTetro :: String
piecesTetro = "tetro"

piecesMix :: String
piecesMix = "mix"

piecesPento :: String
piecesPento = "pento"

-- ===== 一人用のモード =====

-- | 一人用のモード。目標（行数・分）は targets から選ぶ（エンドレスは目標なし）。def：目標の初期値、hint：モードの説明、
-- | name：目標の数のあとに付ける名前（「40ライン」「2分間」）、menu：メニューのボタン、unit：目標を選ぶボタンの単位
type Mode = { id :: String, name :: String, menu :: String, unit :: String, targets :: Array Int, def :: Int, hint :: String }

-- | エンドレス（目標なし）
endless :: Mode
endless = { id: "endless", name: "エンドレス", menu: "エンドレス", unit: "", targets: [], def: 0, hint: "詰まるまで続けて、得点を競います。" }

-- | ライン消し
sprint :: Mode
sprint = { id: "sprint", name: "ライン", menu: "ライン消し", unit: "ライン", targets: [ 20, 40, 100 ], def: 40, hint: "決めた行数を消すまでのタイムを競います。" }

-- | 時間制限
ultra :: Mode
ultra = { id: "ultra", name: "分間", menu: "時間制限", unit: "分", targets: [ 1, 2, 3, 5 ], def: 2, hint: "決めた時間のうちに、どれだけ得点できるかを競います。" }

-- | 一人用のモードの表
modes :: Array Mode
modes = [ endless, sprint, ultra ]

-- | 成績に残す「最近の結果」と「CPUのゲーム」の件数（それぞれ）
recentMax :: Int
recentMax = 30

-- ===== 進み方とリプレイ =====

-- | 盤面を1回進める時間(ms)。経った時間をこの長さに区切って進める（リプレイで同じように再現できるように）
stepMs :: Number
stepMs = 1000.0 / 60.0

-- | 盤面の乱数のたねは、0 からこの数の手前までから選ぶ（整数は32ビットなので、その正の範囲。0 にならないように、選んだあと奇数にする）
seedRange :: Number
seedRange = 2147483648.0

-- | リプレイの記録の版。ルール（Engine やこのファイルの表）を変えて、前の記録を同じように再現できなくなったら上げる
replayVersion :: Int
replayVersion = 1

-- ===== おじゃまの調整 =====

-- | おじゃまの項目。key：保存のキー、id：画面の部品の名前の頭、label：項目名、aria：スライダーの読み上げ名、
-- | lo・hi・step：スライダーの範囲と刻み、fine：−／＋ボタン1回ぶん、fineName：そのボタンの読み上げ名の頭、
-- | def：初期値（「初期値」ボタンで戻す値）、desc：項目名を押したり値を変えたりしたときに出す吹き出しの説明
type GarbageRuleSpec = Record (GarbageRuleRow ())

-- | 上の項目の並び（Blk.Settings の GarbageRule が、これに読み書きのしかたを足す）
type GarbageRuleRow r =
  ( key :: String, id :: String, label :: String, aria :: String
  , lo :: Number, hi :: Number, step :: Number, fine :: Number, fineName :: String
  , def :: Number
  , desc :: String
  | r
  )

-- | 遅れ
delayRule :: GarbageRuleSpec
delayRule =
  { key: "garbageDelay", id: "delay", label: "遅れ", aria: "おじゃまの遅れ"
  , lo: 0.0, hi: 5000.0, step: 10.0, fine: 10.0, fineName: "0.01秒", def: 0.0
  , desc: "受け取ったおじゃまが、せり上がれるようになるまでの時間。盤面左の帯は、濃い部分がすぐせり上がる段、薄い部分が待っている段です。帯の上の数字は、合わせた段数です。"
  }

-- | 連続の倍率
comboRule :: GarbageRuleSpec
comboRule =
  { key: "comboRate", id: "combo", label: "連続の倍率", aria: "連続消去の倍率"
  , lo: 0.0, hi: 3.0, step: 0.01, fine: 0.01, fineName: "0.01", def: 0.5
  , desc: "連続して消したとき、消した行のぶんに加えて送る段数の倍率です。"
  }

-- | 自動せり上がりが始まるまでの時間
rushStartRule :: GarbageRuleSpec
rushStartRule =
  { key: "rushStart", id: "rushStart", label: "自動せり上がり開始", aria: "自動せり上がりが始まるまでの時間"
  , lo: 0.0, hi: 300000.0, step: 1000.0, fine: 1000.0, fineName: "1秒", def: 90000.0
  , desc: "対戦が長引いたときの決着用。この時間が過ぎると、全員の下から自動でせり上がります。0にすると、せり上がりません。"
  }

-- | 自動せり上がりの間隔
rushEveryRule :: GarbageRuleSpec
rushEveryRule =
  { key: "rushEvery", id: "rushEvery", label: "自動せり上がり間隔", aria: "自動せり上がりの間隔"
  , lo: 1000.0, hi: 20000.0, step: 500.0, fine: 500.0, fineName: "0.5秒", def: 5000.0
  , desc: "自動せり上がりの間隔です。短いほど速く積み上がります（段数は" <> show (floor (rushRampMs / 1000.0)) <> "秒ごとに1段増えます）。"
  }
