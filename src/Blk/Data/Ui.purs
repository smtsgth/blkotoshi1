-- | 画面と操作の値：盤面の並べ方、文字の大きさ、操作の手ざわり、振動、メニューの動き、学習の画面の説明と書き出しの形式、設定の初期値。
-- | 値を変えるときはここを直す（使う側は Blk.Screen・Blk.Menu・Blk.Input・Blk.Learn など）
module Blk.Data.Ui where

import Prelude

import Blk.Data.Game (comboRule, defaultSize, delayRule, maxPlayers, rushEveryRule, rushStartRule, sprint, ultra)
import Data.Tuple (Tuple(..))

-- ===== 盤面の並べ方 =====

-- | 盤面どうしのすき間(px)
gap :: Number
gap = 10.0

-- | 盤面と HOLD・NEXT の帯の間(px)。CSS の .brow の gap と同じ
sideGap :: Number
sideGap = 6.0

-- | 1マスの大きさの下限(px)：ふつうの表示と拡大表示
minCell :: Number
minCell = 2.0

zoomMinCell :: Number
zoomMinCell = 8.0

-- | 盤面を置く枠の大きさから引く余白(px)：ふつうの表示（arenaPad）と拡大表示（zoomPad。h は名前欄などのぶんも引く）
arenaPad :: { w :: Number, h :: Number }
arenaPad = { w: 24.0, h: 20.0 }

zoomPad :: { w :: Number, h :: Number }
zoomPad = { w: 24.0, h: 120.0 }

-- | 使える幅が高さのこの倍より大きいときは、名前欄を盤面の左に置く
wideRatio :: Number
wideRatio = 1.15

-- | 測った名前欄に足す余白(px)：盤面の左に置くとき（side）と、上に置くとき（top）
tagPad :: { side :: Number, top :: Number }
tagPad = { side: 10.0, top: 6.0 }

-- | 人がいるときの並べ方の選び方：ほかの盤面の大きさを P1 の lo〜hi 倍（step きざみ）で試して、
-- | P1 の1マス ×（1 + otherWeight × 倍率）がいちばん大きい並べ方にする
otherScale :: { lo :: Number, hi :: Number, step :: Number }
otherScale = { lo: 0.3, hi: 0.7, step: 0.05 }

otherWeight :: Number
otherWeight = 1.2

-- | HOLD・NEXT の小さい1マス（Blk.Data.Look の boxW などの単位）を、盤面の何マスぶんまでにするか（max）と、縦に残す余白（spare。盤面のマス）
sideScale :: { max :: Number, spare :: Number }
sideScale = { max: 0.5, spare: 0.2 }

-- | HOLD・NEXT のキャンバスの下の余白(px)
sideExtra :: Number
sideExtra = 2.0

-- | HOLD・NEXT の下に「消去」「連続」の枠が入る場所も残す（小さい1マスの何倍か。約8マスぶん）
calloutUnits :: Number
calloutUnits = 8.2

-- | 名前欄の文字の大きさ(px)：拡大表示（big）・小さな盤面（mini）・ふつう（normal）と、入らないときに縮める下限（min）
type FontSizes = { big :: Int, mini :: Int, normal :: Int, min :: Int }

-- | 名前の行の文字の大きさ
whoFont :: FontSizes
whoFont = { big: 22, mini: 13, normal: 17, min: 9 }

-- | 得点・行数の欄の文字の大きさ
subFont :: FontSizes
subFont = { big: 20, mini: 12, normal: 16, min: 10 }

-- | 観戦のとき、盤面がこの数以上なら名前欄を小さくする
watchMiniFrom :: Int
watchMiniFrom = 3

-- ===== 振動（ms。[ 鳴らす, 休む, 鳴らす, … ]） =====

-- | 消した行数ごとの振動（添字＝行数。それより多いときは最後のもの。P1 が人のとき）
buzz :: Array (Array Int)
buzz = [ [ 0 ], [ 15 ], [ 30 ], [ 30, 40, 30 ], [ 40, 50, 40, 50, 90 ] ]

-- | そのほかの振動：おじゃまがせり上がったとき、勝ったとき、負けた（終わった）とき
vibes :: { garbage :: Array Int, win :: Array Int, lose :: Array Int }
vibes = { garbage: [ 40 ], win: [ 40, 60, 40 ], lose: [ 200 ] }

-- ===== 操作の手ざわり =====

-- | ボタンの押しっぱなし：最初の待ち時間と、くり返しの間隔(ms)
holdRepeat :: { delay :: Int, every :: Int }
holdRepeat = { delay: 170, every: 55 }

-- | 盤面のスワイプ：1回動かすのに要る距離は1マス（最低 minStep px）。下へは、その down 倍、上へ（HOLD）は up 倍。
-- | 触れてから flickMs 以内に離し、触れた所から下へ flickPx より離れていれば（横より縦に大きく）、一気に落とす
swipe :: { minStep :: Number, down :: Number, up :: Number, flickMs :: Number, flickPx :: Number }
swipe = { minStep: 18.0, down: 1.2, up: 1.5, flickMs: 220.0, flickPx: 40.0 }

-- | 一時停止のキー
pauseKeys :: Array String
pauseKeys = [ "p", "P", "Escape" ]

-- | 画面のボタンやキーを押しっぱなしにすると続けて動く操作（回転・一気に落とす・HOLD は1回だけ）
repeats :: Array String
repeats = [ "left", "right", "down" ]

-- | キーボードのキーと操作（パソコンで確かめるとき用）。大文字は CapsLock のとき
keys :: Array (Tuple String String)
keys =
  [ Tuple "ArrowLeft" "left", Tuple "ArrowRight" "right", Tuple "ArrowDown" "down", Tuple "ArrowUp" "rotate"
  , Tuple "x" "rotate", Tuple "z" "rotateLeft", Tuple " " "drop", Tuple "c" "hold", Tuple "Shift" "hold"
  , Tuple "X" "rotate", Tuple "Z" "rotateLeft", Tuple "C" "hold"
  ]

-- ===== メニューの動き =====

-- | テーマの見本の点に使うブロック
swatchPieces :: Array String
swatchPieces = [ "I", "O", "T", "Z" ]

-- | 背景の見本の模様の縮尺
bgPreviewScale :: Number
bgPreviewScale = 0.5

-- | メニューを出している間の BGM の音量（ふだんの何倍か）
menuDuck :: Number
menuDuck = 0.5

-- | 「全AIに反映しました」「消しました」を元の表示に戻すまでの時間(ms)
doneMs :: Int
doneMs = 1400

-- | 「成績をすべて消す」は、この時間(ms)のうちにもう一度押すと消える
confirmMs :: Int
confirmMs = 3000

-- | おじゃまの項目の説明を出しておく時間(ms)
tipMs :: Int
tipMs = 5000

-- | −／＋ボタンの押しっぱなし：最初の待ち時間と、くり返しの間隔(ms)
adjustRepeat :: { delay :: Int, every :: Int }
adjustRepeat = { delay: 400, every: 60 }

-- | 試しに鳴らす音：音色を選んだときと、効果音の音量・やわらかさを決めたとき
previewSounds :: { inst :: Array String, volume :: Array String }
previewSounds = { inst: [ "clear3", "rotate" ], volume: [ "clear2", "hard" ] }

-- | 連続の倍率の説明に出す、連続回数の例
comboExamples :: Array Int
comboExamples = [ 2, 3, 4, 5 ]

-- | 選べる、小さい盤面を描く速さ（fps）
miniFpsChoices :: Array Int
miniFpsChoices = [ 30, 60 ]

-- | 並列で学習するワーカーの数として選べる上限（「自動」のときは、使える処理の数 − 1 で、1〜この数）
maxWorkers :: Int
maxWorkers = 4

-- | 学習の画面の項目ごとの説明（項目の名前と文）
learnTips :: Array (Tuple String String)
learnTips =
  [ Tuple "players" $ "画面なしで高速に自己対戦して学びます。2〜" <> show maxPlayers <> "人は、同じ重みの人たちが最後の1人まで対戦します（おじゃまの決まりは本番と同じで、生き残っている相手の1人にランダムに送ります）。1人は、おじゃまなしで積み上げる練習です。盤面の大きさ・出てくるブロック・おじゃまは、今のメニューの値を使います。学習中は変えられません。"
  , Tuple "par" $ "同時に自己対戦するワーカーの数です。多いほど速く学べますが、熱くなり電池も減ります（自動：使える処理の数−1、最大" <> show maxWorkers <> "）。学習中は変えられません。"
  , Tuple "target" "どの重みから学習を始めるか。保存した重みを選ぶと、その重みから始めます。学習中は変えられません。"
  , Tuple "dest" "学習した結果の書き込み先です。「同じ」は学習する重みに、「新しく保存」は学習を始めるときに新しい保存枠を作ります（枠がいっぱいのときは使えません）。保存先以外の重みは変わりません。"
  , Tuple "awake" "オンだと、学習を始めてから止めるまで画面が自動で暗くならず、学習が止まりにくくなります（電池は減ります）。"
  , Tuple "online" "ふつうに遊んでいるとき、ニューラルネットCPUが自分の手から少しずつ学びます（CPUの設定で「ニューラルネット」を選んだとき）。ゲームが終わると保存します。"
  , Tuple "use" "CPUが使う重みです。押した重みに切り替わります（学習中は変えられません）。"
  , Tuple "save" "枠を選ぶと、その枠を今の重みで上書きします（名前を打ったときだけ名前も変わります）。「新しい枠」は新しく保存します。学習中は上書きできません。学習の前に保存しておくと、あとで元に戻せます。"
  , Tuple "file" "読み込みは、上で選んだ保存先（新しい枠か、上書きする枠）に入ります。書き出す形式は選べます。JSON は層ごとの行列、safetensors は float32 で fc1〜fc3 の weight／bias、base64 は safetensors を文字にしたもの（コピーして貼り付けられます）。読み込みは形式を自動で見分け、数の並びだけの JSON や float64・float16 の safetensors も読めます。"
  ]

-- | 学習した重みをファイルに書き出す形式（id は保存する値）
formats :: Array { id :: String, name :: String }
formats = [ { id: "json", name: "JSON" }, { id: "safetensors", name: "safetensors" }, { id: "base64", name: "base64" } ]

-- | 書き出す形式の初期値（formats の id）
defaultFmt :: String
defaultFmt = "json"

-- ===== 設定の初期値 =====

-- | メニューの設定（端末に「blk-」のキーで1つずつ保存する）。
-- | count：対戦の人数、mode・sprintLines・ultraMin：一人用のモードと目標、next・hold：NEXT と HOLD の数、pieces：出てくるブロック（pieceSets の id）、
-- | pentoRatio：5マスの割合(%)、pentoColor：5マスを別の色にするか、skin5：5マスの見た目、garbageDelay・comboRate・rushStart・rushEvery：おじゃまの調整、
-- | cols・rows：盤面の大きさ、p1："human"（人）か "ai"、theme・bg・skin・attackFx：テーマ・背景・ブロックの見た目・送る演出の id
type Settings =
  { count :: Int, mode :: String, sprintLines :: Int, ultraMin :: Int
  , next :: Int, hold :: Int, pieces :: String, pentoRatio :: Int, pentoColor :: Boolean, skin5 :: String
  , garbageDelay :: Number, comboRate :: Number, rushStart :: Number, rushEvery :: Number, cols :: Int, rows :: Int, p1 :: String
  , theme :: String, bg :: String, skin :: String, attackFx :: String
  , miniFps :: Int -- 小さい盤面を描く速さ（miniFpsChoices のどれか）
  , help :: Boolean -- 操作説明を対戦画面に出すか
  }

-- | 設定の初期値（保存が無い項目・使えない値の項目は、この値にする）
defaults :: Settings
defaults =
  { count: 2, mode: "endless", sprintLines: sprint.def, ultraMin: ultra.def
  , next: 1, hold: 1, pieces: "tetro", pentoRatio: 50, pentoColor: true, skin5: "retro"
  , garbageDelay: delayRule.def, comboRate: comboRule.def, rushStart: rushStartRule.def, rushEvery: rushEveryRule.def
  , cols: defaultSize.cols, rows: defaultSize.rows, p1: "human"
  , theme: "soda", bg: "plain", skin: "gloss", attackFx: "orb", miniFps: 30, help: true
  }

-- | 音の設定（sfx・bgm：音量 0〜1、soft：効果音のやわらかさ 0〜1、track：BGM の曲の id（"off" なら鳴らさない）、inst：音色の id）
type SoundSet = { sfx :: Number, bgm :: Number, soft :: Number, track :: String, inst :: String }

-- | 音の設定の初期値（保存してない項目はこの値）
defaultSound :: SoundSet
defaultSound = { sfx: 0.7, bgm: 0.4, soft: 0.6, track: "soyokaze", inst: "bell" }
