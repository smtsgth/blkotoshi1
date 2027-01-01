-- | CPU の強さと学習の値：強さのプリセット、調整画面の項目、盤面の評価の係数、学習の条件と加点、腕前の測り方、
-- | CPU の操作の速さ、ニューラルネットの形とファイルの形式、学習ワーカーの区切り。
-- | 値を変えるときはここを直す（考える中身は Blk.AI・Blk.AIControl・Blk.Net・Blk.Train にある）
module Blk.Data.AI where

import Data.Nullable (Nullable)
import Prelude

import Blk.Data.Game (defaultSize)

-- | 調整できる値（各値の意味は下の 〜Spec の説明）。端末には「blk-ais」に、CPU ごとにこの形で保存する
type AIParams =
  { step :: Number, think :: Number, noise :: Number, depth :: Number, width :: Number
  , useHold :: Boolean, drop :: Boolean, useNet :: Boolean
  , wHeight :: Number, wLines :: Number, wTetris :: Number, wPenta :: Number, wHoles :: Number, wBump :: Number
  }

-- ===== 強さのプリセット =====

-- | 強さのプリセット：id・名前・設定
type Preset = { id :: String, name :: String, cfg :: AIParams }

-- | 4行消しの加点は強さごとに変える（先読みのない AI は大きくすると詰まりやすい）
tetrisBonus :: { easy :: Number, normal :: Number, hard :: Number, max :: Number }
tetrisBonus = { easy: 0.0, normal: 2.0, hard: 5.0, max: 10.0 }

-- | 5行消しは4行消しと同じか、少し大きく
pentaBonus :: { easy :: Number, normal :: Number, hard :: Number, max :: Number }
pentaBonus = { easy: 0.0, normal: 2.0, hard: 6.0, max: 12.0 }

-- | プリセットの土台になる設定
base :: AIParams
base =
  { step: 170.0, think: 170.0, noise: 0.15, depth: 0.0, width: 4.0, useHold: true, drop: true, useNet: false
  , wHeight: 0.51, wLines: 0.76, wHoles: 0.36, wBump: 0.18, wTetris: 0.0, wPenta: 0.0
  }

-- | 「ふつう」の設定
normalCfg :: AIParams
normalCfg = base { wTetris = tetrisBonus.normal, wPenta = pentaBonus.normal }

-- | 設定が無い・読めないときに使うプリセット
defaultPreset :: String
defaultPreset = "normal"

-- | 強さのプリセットの表
presets :: Array Preset
presets =
  [ { id: "easy", name: "よわい", cfg: base { step = 230.0, think = 300.0, noise = 1.0, useHold = false, wTetris = tetrisBonus.easy, wPenta = pentaBonus.easy } }
  , { id: "normal", name: "ふつう", cfg: normalCfg }
  , { id: "hard", name: "つよい", cfg: base { step = 50.0, think = 40.0, noise = 0.0, depth = 2.0, width = 6.0, wTetris = tetrisBonus.hard, wPenta = pentaBonus.hard } }
  , { id: "max", name: "さいきょう", cfg: base { step = 0.0, think = 0.0, noise = 0.0, depth = 6.0, width = 8.0, wTetris = tetrisBonus.max, wPenta = pentaBonus.max } }
  , { id: "neural", name: "ニューラルネット", cfg: base { step = 0.0, think = 0.0, noise = 0.0, depth = 3.0, width = 6.0, useNet = true } }
  ]

-- ===== 調整画面の項目 =====
-- 画面の並びと、どの値を読み書きするかは AIControl の params

-- | スライダーの項目：key（AIParams の項目名）・名前・最小・最大・刻み・単位・説明・見出し（group があれば見出しの下にまとめる）
type SliderSpec = { key :: String, label :: String, min :: Number, max :: Number, step :: Number, unit :: String, hint :: String, group :: String }

-- | スイッチの項目：key（同じ）・名前・説明・見出し
type ToggleSpec = { key :: String, label :: String, hint :: String, group :: String }

-- | 評価の式の好みをまとめる見出し
prefGroup :: String
prefGroup = "置き方の好み"

-- | 操作の速さ
stepSpec :: SliderSpec
stepSpec = { key: "step", label: "操作の速さ", min: 0.0, max: 400.0, step: 5.0, unit: "ms", hint: "移動・回転1回ごとの間隔。0にすると考えた瞬間に置く。落下が速くて間に合わないときは急ぐ", group: "" }

-- | 考える時間
thinkSpec :: SliderSpec
thinkSpec = { key: "think", label: "考える時間", min: 0.0, max: 1500.0, step: 10.0, unit: "ms", hint: "ブロックが出てから動き始めるまで", group: "" }

-- | ミスのしやすさ（置き方の点数に足す、ぶれの大きさ）
noiseSpec :: SliderSpec
noiseSpec = { key: "noise", label: "ミスのしやすさ", min: 0.0, max: 3.0, step: 0.05, unit: "", hint: "大きいほど最善ではない場所に置きやすい", group: "" }

-- | 先読みの手数
depthSpec :: SliderSpec
depthSpec = { key: "depth", label: "先読み", min: 0.0, max: 32.0, step: 1.0, unit: "手", hint: "この先に来るブロックを何個まで考えるか。0は今のブロックだけ", group: "" }

-- | 先読みで、1手ごとに残す候補の数
widthSpec :: SliderSpec
widthSpec = { key: "width", label: "先読みの幅", min: 1.0, max: 32.0, step: 1.0, unit: "", hint: "1手ごとに残す候補の数。大きいほど強いが計算が重くなる。先読みを深くするときは幅も大きくしないと、かえって弱くなることがある", group: "" }

-- | HOLD を使うか
useHoldSpec :: ToggleSpec
useHoldSpec = { key: "useHold", label: "HOLDを使う", hint: "HOLDしたほうが良い形になるときはHOLDする（HOLDありのルールのとき）", group: "" }

-- | 向きと列がそろったら一気に落とすか
dropSpec :: ToggleSpec
dropSpec = { key: "drop", label: "最後は一気に落とす", hint: "オフだと1段ずつ下ろす", group: "" }

-- | 評価に、下の式でなくニューラルネットを使うか
useNetSpec :: ToggleSpec
useNetSpec = { key: "useNet", label: "ニューラルネットで評価", hint: "盤面の良さをニューラルネット（学習した重み）で決める。オンのとき、下の「置き方の好み」は使わない。学習はメニューの「ニューラルネットCPUの学習」で", group: "" }

-- | 評価の式の重み：盤面の高さ
wHeightSpec :: SliderSpec
wHeightSpec = { key: "wHeight", label: "高く積むのを嫌う", min: 0.0, max: 1.5, step: 0.01, unit: "", hint: "盤面全体の高さへの減点", group: prefGroup }

-- | 評価の式の重み：消した行数
wLinesSpec :: SliderSpec
wLinesSpec = { key: "wLines", label: "ライン消しを狙う", min: 0.0, max: 1.5, step: 0.01, unit: "", hint: "消したライン数への加点", group: prefGroup }

-- | 評価の式の重み：4行消し
wTetrisSpec :: SliderSpec
wTetrisSpec = { key: "wTetris", label: "4行消しを狙う", min: 0.0, max: 15.0, step: 0.5, unit: "", hint: "4行まとめて消すと加点。大きいほど1列あけて積み、4行消しを狙う", group: prefGroup }

-- | 評価の式の重み：5行消し
wPentaSpec :: SliderSpec
wPentaSpec = { key: "wPenta", label: "5行消しを狙う", min: 0.0, max: 15.0, step: 0.5, unit: "", hint: "5行まとめて消すと加点（5マスの棒で消せる）。5マスが出るルールのときに効く", group: prefGroup }

-- | 評価の式の重み：穴
wHolesSpec :: SliderSpec
wHolesSpec = { key: "wHoles", label: "穴を嫌う", min: 0.0, max: 1.5, step: 0.01, unit: "", hint: "ブロックの下にできるすき間への減点", group: prefGroup }

-- | 評価の式の重み：でこぼこ
wBumpSpec :: SliderSpec
wBumpSpec = { key: "wBump", label: "でこぼこを嫌う", min: 0.0, max: 1.5, step: 0.01, unit: "", hint: "隣の列との高さの差への減点", group: prefGroup }

-- ===== 盤面の評価（手で決めた式） =====

-- | 5行消しを当てにするのは近い先だけ（先読みを深くしても、遠い先の棒はあてにしない）。5マスの棒（I5）は、今のブロック・HOLD と、
-- | NEXT の先頭（先読みの手数。soon まで）＋soonMargin 個から探す。先読みの中で5行消しの加点と小さな消しの減点を数えるのも soon 手まで
soon :: Int
soon = 6

-- | 5マスの棒が「もうすぐ」来るかを見るとき、先読みの手数（soon まで）より余分に見る NEXT の数
soonMargin :: Int
soonMargin = 2

-- | 高く積むのを許す度合い（0〜1）。出てくるブロックの組み合わせごとで、5マスだけのときは許さない
risk :: { tetro :: Number, mix :: Number, pento :: Number }
risk = { tetro: 1.0, mix: 0.6, pento: 0.0 }

-- | 4行・5行消しを狙うとき（k ＝ 4行消しと5行消しの加点の大きいほう）の評価の係数
goalWeights ::
  { smallClear :: Number -- 小さな消し（4行未満）の行数あたりの減点（×k）
  , well :: Number -- 井戸の深さ1段あたりの加点（×k。数えるのは4段まで、5行消しの加点のほうが大きいときは5段まで）
  , safeMin :: Number -- 安全な高さ（段）の下限
  , safeBase :: Number -- 安全な高さ（盤面の高さに対する割合）
  , safeRisk :: Number -- risk が1のときに、安全な高さに足す割合
  , lenient :: Number -- 高さの減点をゆるめる割合（×k。さらに risk を掛ける）
  , lenientMax :: Number -- lenient×k の上限
  , tooHigh :: Number -- 安全な高さを超えた段数の2乗にかける減点
  }
goalWeights = { smallClear: 0.2, well: 0.1, safeMin: 2.0, safeBase: 0.3, safeRisk: 0.2, lenient: 0.12, lenientMax: 0.7, tooHigh: 0.5 }

-- ===== 学習の加点 =====

-- | 先の見込みの割引（1手先は gamma 倍）
gamma :: Number
gamma = 0.98

-- | ゲームオーバーになる盤面の価値
deathValue :: Number
deathValue = -2.0

-- | 攻撃（おじゃまを送る・打ち消す）1段あたりの加点
attackWeight :: Number
attackWeight = 0.15

-- | 消した行数ごとの加点（添字＝行数。4行消し＝1）
lineRewards :: Array Number
lineRewards = [ 0.0, 0.1, 0.3, 0.55, 1.0, 1.6 ]

-- ===== 学習の条件 =====

-- | 学習の対戦相手。cpu：CPU の設定（手で決めた式で打つ。学習しない）。null なら net 番の重みで打つ（0 は P1 の重み）。learns が true なら、その重みを学習する。net が負なら、ゲームごとに pool から無作為に選ぶ
type Foe = { cpu :: Nullable AIParams, net :: Int, learns :: Boolean }

-- | 自己対戦の学習の条件
-- | cols・rows：盤面の大きさ、pieces：出てくるブロック（tetro／mix／pento。any・any5 ならゲームごとにどれかにする）、pentoRatio：mix のときの5マスの割合（0〜1）
-- | players：自己対戦の人数（1なら1人で積み上げる。2〜4人は最後の1人まで）、delay：おじゃまがせり上がれるまでの手数、comboRate：連続消去の倍率
-- | lr：学習の細かさ、eps：ためしにランダムに置く割合、maxPieces：1人あたりの最大手数（それ以上は引き分け）
-- | selfGarbage：1人のときだけ、この手数ごとに自分におじゃまを selfGarbageLines 段降らせる（0 ならなし。腕前の測定用）、useHold：HOLD を使うか、search：探索つき学習で次のブロックまで読む手の数（0 なら1手先だけ）、replay：経験の再利用（DQN の工夫）で、1手ごとにためた手から学び直す数（0 ならしない）、ppo：PPO で学ぶときに、ためてからまとめて学ぶ手の数（0 ならしない）、foes：P2 から順の対戦相手（足りない分は、P1 の重みで打つ）、pool：無作為に割り当てる相手の候補、poolFixed：同じく、学習しない席が引く候補
type Config =
  { cols :: Int, rows :: Int, pieces :: String, pentoRatio :: Number
  , players :: Int, delay :: Int, comboRate :: Number
  , lr :: Number, eps :: Number, maxPieces :: Int
  , selfGarbage :: Int, selfGarbageLines :: Int, useHold :: Boolean, search :: Int, replay :: Int, ppo :: Int, foes :: Array Foe, pool :: Array Foe, poolFixed :: Array Foe
  }

-- | 学習の既定の条件
defaultConfig :: Config
defaultConfig =
  { cols: defaultSize.cols, rows: defaultSize.rows, pieces: "tetro", pentoRatio: 0.3
  , players: 2, delay: 2, comboRate: 1.0
  , lr: 0.002, eps: 0.05, maxPieces: 400
  , selfGarbage: 0, selfGarbageLines: 1, useHold: true, search: 0, replay: 0, ppo: 0, foes: [], pool: [], poolFixed: []
  }

-- | 探索つき学習で、次のブロックまで読む手の数（1手先の点数が高い順）
searchWidth :: Int
searchWidth = 6

-- | 学習の方法（画面に並べる順）：1手先・探索つき・経験の再利用（DQN の工夫）
methodOne :: String
methodOne = "one"

methodSearch :: String
methodSearch = "search"

methodReplay :: String
methodReplay = "replay"

methods :: Array String
methods = [ methodOne, methodSearch, methodReplay, methodPpo ]

methodPpo :: String
methodPpo = "ppo"

-- | PPO：まとめて学ぶ手の数、同じ手の組を学び直す回数、打つ手の候補の数（点数が高い順）、
-- | 手を選ぶ確率の温度（小さいほど点数の高い手に寄る）、確率の変わり方を抑える幅、
-- | 手の選び方を学ぶ細かさ、偏りすぎを防ぐ加点の重み、先の誤差をさかのぼって数える割合（GAE の λ）
ppoBatch :: Int
ppoBatch = 512

ppoEpochs :: Int
ppoEpochs = 3

ppoWidth :: Int
ppoWidth = 8

ppoTemperature :: Number
ppoTemperature = 0.1

ppoClip :: Number
ppoClip = 0.2

ppoRate :: Number
ppoRate = 0.0002

ppoEntropy :: Number
ppoEntropy = 0.01

ppoLambda :: Number
ppoLambda = 0.95

-- | 経験の再利用（DQN の工夫）：1手ごとに学び直す数、ためておく手の数（超えたら古いものから捨てる）、
-- | 学び始めるまでにためる数、1つの手について控える次の置き方の数（点数が高い順）、
-- | 目標の計算に使う重みの写しを、今の重みで取り直す間隔（学び直した回数）
replayBatch :: Int
replayBatch = 4

replaySize :: Int
replaySize = 10000

replayStart :: Int
replayStart = 500

replayWidth :: Int
replayWidth = 8

replaySync :: Int
replaySync = 4000

-- | 出てくるブロックを "any" にしたとき、ゲームごとに引く5マスの割合の範囲（10分のいくつか）
anyRatio :: { lo :: Int, hi :: Int }
anyRatio = { lo: 2, hi: 8 }

-- | 同じく、"any5" にしたとき
any5Ratio :: { lo :: Int, hi :: Int }
any5Ratio = { lo: 4, hi: 9 }

-- | "any5" の引き方（10回のうち、5マスだけ・4＋5マスになる回数。残りは4マスだけ）
any5Mix :: { pento :: Int, mix :: Int }
any5Mix = { pento: 5, mix: 3 }

-- | ためしにランダムに置く割合は、遊んだゲーム数とともに下げる：1ゲームごとに epsDecay 倍
epsDecay :: Number
epsDecay = 0.9985

-- | その割合の下限
epsMin :: Number
epsMin = 0.02

-- | 画面から始める学習の条件：おじゃまの遅れ(ms)を手数に直すときの1手ぶんの時間と、ためしにランダムに置く割合
learnConfig :: { moveMs :: Number, eps :: Number }
learnConfig = { moveMs: 700.0, eps: 0.08 }

-- | 遊びながら学習するときの学習の細かさ（自己対戦より小さく、動きが急に変わらないように）
onlineRate :: Number
onlineRate = 0.0007

-- | 学習1回で戻す誤差の大きさの上限（大きすぎる誤差で重みが飛ばないように）
errorClip :: Number
errorClip = 1.5

-- | 学習1回の刻みの上限：学習の細かさ × 出力の変わりやすさ がこれを超えるときは、細かさを小さくする。
-- | 1なら、価値が目標を行き過ぎない（重みがふくらんで数でなくなるのを防ぐ。ふつうの学習ではほとんどかからない）
stepLimit :: Number
stepLimit = 1.0

-- | 画面なしの学習中に腕前を測る間隔（ms）
benchEvery :: Number
benchEvery = 45000.0

-- | 腕前の測定で遊ぶゲームの数
benchGames :: Int
benchGames = 6

-- | 学習の様子に出す平均（手数・ライン・勝率）で、新しい値をどれだけ取り入れるか
emaRate :: Number
emaRate = 0.05

-- ===== CPU の操作（置き場所まで動かす速さ） =====

-- | 操作の速さが0のとき、1フレームでまとめて操作する回数の上限
instantSteps :: Int
instantSteps = 100

-- | 1つのブロックの操作の回数の上限（これを超えたら、そこで落とす）
maxSteps :: Int
maxSteps = 80

-- | 試し動かしのフレーム数の上限
rehearseFrames :: Int
rehearseFrames = 600

-- | 時間がほとんど進まないほど速い倍率（届くかを比べる基準にする）
instantPace :: Number
instantPace = 1.0e6

-- | 急ぐ倍率の候補（小さい順に試す）
paces :: Array Number
paces = [ 1.0, 1.25, 1.5, 2.0, 2.5, 3.0, 4.0, 6.0, 10.0 ]

-- | いちばん速い倍率（1フレームで何マスも動かせる）。候補のどれでも届かないときに使う
fastest :: Number
fastest = 100.0

-- | 試し動かしの1フレーム(ms)。遅めの端末（30fps）でも間に合うように長めにする
rehearseFrame :: Number
rehearseFrame = 33.0

-- | 試し動かしは、落下をこの倍率それぞれにして行う。全部で届く速さを選ぶ
-- | （本番はフレームの区切りがずれ、ぎりぎりだと1段ずれて届かないため）
rehearseFalls :: Array Number
rehearseFalls = [ 1.0, 1.25, 1.5 ]

-- ===== ニューラルネットの形とファイル =====

-- | 1つ目の隠れ層の数
nH1 :: Int
nH1 = 48

-- | 2つ目の隠れ層の数
nH2 :: Int
nH2 = 24

-- | ネットの形（入力 i・隠れ a・b）
type Shape = { i :: Int, a :: Int, b :: Int }

-- | 昔の形（入力の数・第1層・第2層）。新しい順（昔の形なので、今の定数を使わず、そのときの数を書く）
legacyShapes :: Array Shape
legacyShapes = [ { i: 67, a: 24, b: 12 }, { i: 17, a: 24, b: 12 }, { i: 13, a: 24, b: 12 } ]

-- | 盤面の特徴を 0〜1 ほどにそろえるときの割る数と境目（Net の features。変えると、学習した重みに入る値が変わるので、学習し直しが要る）。
-- | rowTurns・colTurns：横・縦の、埋まり／空きの切り替わりの数（1行・1列あたり）、bumps：でこぼこ（1列あたり）、
-- | tall：いちばん高い列が、盤面の高さのこの割合を超えたぶんを「高すぎる」とみなす
featureScale :: { rowTurns :: Number, colTurns :: Number, bumps :: Number, tall :: Number }
featureScale = { rowTurns: 4.0, colTurns: 4.0, bumps: 3.0, tall: 0.5 }

-- | 昔の形の重みに足す、新しいユニットへの重みの大きさの上限
newWeightScale :: Number
newWeightScale = 0.05

-- | 乱数から作る重みで、出力の層だけを小さくする倍率（大きいと、学習の始めに価値が暴れて、
-- | 重みが数でなくなったり、何も学べない重みになったりすることがある）
outputScale :: Number
outputScale = 0.1

-- | 使える重みの大きさの上限（これ以上の値や数でない値は、壊れたものとみなして0にする）
maxWeight :: Number
maxWeight = 1.0e6

-- | 重みのファイルの形式の名前（層ごとの JSON は、この名前が書いてなければ読まない）
fileFormat :: String
fileFormat = "blk-net"

-- | JSON のファイルに書く版の番号（読み込むときは見ていない）
fileVersion :: Int
fileVersion = 1

-- ===== 学習ワーカーの区切り =====

-- | 1回に続けて学習する時間（ms）。ゲームが終わるたびに見て、これを過ぎていたら区切る（なので少しこえる）。この間は止める命令に答えられない
sliceMs :: Number
sliceMs = 60.0

-- | 進み具合を画面側へ知らせる間隔（ms）
progressEvery :: Number
progressEvery = 1000.0
