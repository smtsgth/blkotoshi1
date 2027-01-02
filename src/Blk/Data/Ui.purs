-- | 画面と操作の値：盤面の並べ方、文字の大きさ、操作の手ざわり、振動、メニューの動き、学習の保存枠と書き出しの形式、保存と復元・Gist、描画と処理の区切り、設定の初期値。
-- | 値を変えるときはここを直す（使う側は Blk.Screen・Blk.Menu・Blk.Main・Blk.Learn など）
module Blk.Data.Ui where

import Prelude

import Blk.Data.Game (comboRule, defaultSize, delayRule, rushEveryRule, rushStartRule, sprint, ultra)
import Data.Tuple (Tuple(..))

-- ===== 盤面の並べ方 =====

-- | 盤面どうしのすき間(px)
gap :: Number
gap = 10.0

-- | 盤面と HOLD・NEXT の帯の間(px)。CSS の .brow の gap と同じ
sideGap :: Number
sideGap = 6.0

-- | 1マスの大きさの下限(px)
minCell :: Number
minCell = 2.0

-- | 拡大表示の、1マスの大きさの下限(px)
zoomMinCell :: Number
zoomMinCell = 8.0

-- | 盤面を置く枠の大きさから引く余白(px)
arenaPad :: { w :: Number, h :: Number }
arenaPad = { w: 24.0, h: 20.0 }

-- | 拡大表示で引く余白(px)。h は名前欄などのぶんも引く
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

-- | 並べ方を選ぶとき、ほかの盤面の大きさをどれだけ重く見るか（上の式の otherWeight）
otherWeight :: Number
otherWeight = 1.2

-- | HOLD・NEXT の小さい1マス（Blk.Data.Look の boxW などの単位）を、盤面の何マスぶんまでにするか（max）と、縦に残す余白（spare。盤面のマス）
sideScale :: { max :: Number, spare :: Number }
sideScale = { max: 0.5, spare: 0.2 }

-- | HOLD・NEXT のキャンバスの下の余白(px)
sideExtra :: Number
sideExtra = 2.0

-- | HOLD・NEXT の下に「消去」「連続」の枠が入る場所も残す（小さい1マスの何倍か。約8マスぶん。
-- | とても小さい盤面では、枠の大きさに下限があるので足りず、NEXT に重なることがある）
calloutUnits :: Number
calloutUnits = 8.2

-- | 「消去」「連続」の枠の幅の下限(px)。HOLD・NEXT の幅がこれより狭い小さな盤面でも、文字が重ならないように
calloutMin :: Number
calloutMin = 28.0

-- | 盤面の高さがこれ(px)より低いときは、「消去」「連続」の見出しを省いて数字だけにする（枠が盤面の大半を隠さないように）
calloutShort :: Number
calloutShort = 110.0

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

-- | キーの押しっぱなし：最初の待ち時間と、くり返しの間隔(ms)。間隔は、前に任せていたパソコンのキーリピート（ふつう約33ms）に合わせる
keyRepeat :: { delay :: Int, every :: Int }
keyRepeat = { delay: 170, every: 33 }

-- | 盤面のスワイプ：1回動かすのに要る距離は1マス（最低 minStep px）。下へは、その down 倍、上へ（HOLD）は up 倍。
-- | 触れてから flickMs 以内に離し、触れた所から下へ flickPx より離れていれば（横より縦に大きく）、一気に落とす
swipe :: { minStep :: Number, down :: Number, up :: Number, flickMs :: Number, flickPx :: Number }
swipe = { minStep: 18.0, down: 1.2, up: 1.5, flickMs: 220.0, flickPx: 40.0 }

-- | 一時停止のボタンから指を離したあと、ブラウザの click を待つ時間(ms)。来なければ、その場で止める。
-- | 短すぎると click より先に止まって、その click がメニューに当たり、長いと止まるのが遅れて感じる
tapClickMs :: Int
tapClickMs = 60

-- | リプレイの再生の速さ(倍)。押すたびに次の値になる
replaySpeeds :: Array Int
replaySpeeds = [ 1, 2, 4 ]

-- | 再生が最後まで来てから、演出が終わるのを待つ時間(ms)
replayTailMs :: Number
replayTailMs = 1500.0

-- | 一時停止と再開のキー（調整・学習の画面では、その画面を閉じてメニューに戻る。拡大中の Escape は、拡大を閉じる）
pauseKeys :: Array String
pauseKeys = [ "p", "P", "Escape" ]

-- | 画面のボタンやキーを押しっぱなしにすると続けて動く操作（回転・一気に落とす・HOLD は1回だけ）
repeats :: Array String
repeats = [ "left", "right", "down" ]

-- | キーボードのキーと操作（パソコンで遊ぶとき）。大文字は CapsLock のとき（Ctrl などと一緒のときは、この表も、pauseKeys・blockedKeys も使わない）
keys :: Array (Tuple String String)
keys =
  [ Tuple "ArrowLeft" "left", Tuple "ArrowRight" "right", Tuple "ArrowDown" "down", Tuple "ArrowUp" "rotate"
  , Tuple "x" "rotate", Tuple "z" "rotateLeft", Tuple " " "drop", Tuple "c" "hold", Tuple "Shift" "hold"
  , Tuple "X" "rotate", Tuple "Z" "rotateLeft", Tuple "C" "hold"
  ]

-- | 自分で操作して遊んでいる間だけ、ブラウザに渡さないキー（ゲームの操作には使わない）。Firefox では、押すとページ内検索が開いて
-- | キーを取られ、ゲームが一時停止するため。メニュー・一時停止中・リプレイ・観戦中は、ブラウザに任せる
blockedKeys :: Array String
blockedKeys = [ "/", "'" ]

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

-- | 結果の画面を出してから、指やマウスで押せるようになるまでの時間(ms)。連打の続きで設定を押さないため（キーはすぐ使える）
resultGuardMs :: Int
resultGuardMs = 700

-- | CPU の調整画面で、つまみを動かし終えてから、説明の吹き出しを消すまでの時間(ms)
tipHoldMs :: Int
tipHoldMs = 1500

-- | 「全AIに反映しました」「消しました」を元の表示に戻すまでの時間(ms)
doneMs :: Int
doneMs = 1400

-- | 「成績をすべて消す」は、この時間(ms)のうちにもう一度押すと消える
confirmMs :: Int
confirmMs = 3000

-- | そのあと、もう一度押されなかったボタンの文字を元に戻すまでの余り(ms)（先に戻って、まだ2回目が効くのに消えて見えることがないように）
confirmSlack :: Int
confirmSlack = 100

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

-- | 学習の対戦相手で、無作為に割り当てる候補に選べる数の上限
foePoolMax :: Int
foePoolMax = 16

-- | 重みを保存しておける枠の数
slotMax :: Int
slotMax = 16

-- | 保存枠に付ける名前の長さの上限（文字）
slotNameMax :: Int
slotNameMax = 24

-- | 保存枠に入れる名前の長さの上限（文字）。これより長い名前は切り詰める（ファイルや Gist の名前には長さの決まりがなく、端末の保存場所を使い切れるため）。
-- | 自動で付ける名前は、打った名前（slotNameMax まで）に日時などが加わるので、slotNameMax より長くする
slotNameLimit :: Int
slotNameLimit = 64

-- | 学習した重みをファイルに書き出す形式（id は保存する値）
formats :: Array { id :: String, name :: String }
formats = [ { id: "json", name: "JSON" }, { id: "safetensors", name: "safetensors" }, { id: "base64", name: "base64" } ]

-- | 書き出す形式の初期値（formats の id）
defaultFmt :: String
defaultFmt = "json"

-- | 書き出すファイル名の頭
filePrefix :: String
filePrefix = "blk-net-"

-- | 形式ごとの拡張子
extensions :: { json :: String, safetensors :: String, base64 :: String }
extensions = { json: ".json", safetensors: ".safetensors", base64: ".safetensors.b64.txt" }

-- | 保存と復元：設定にあたる保存の名前（blk- を除く）。復元や自動共有は、ここと statsKeys・weightKeys・リプレイの名前だけを
-- | 受け付ける（外から知らない名前を入れられて、保存場所を使い切られないように）。**設定の保存を足したら、ここにも足す**
settingKeys :: Array String
settingKeys =
  [ "count", "mode", "sprintLines", "ultraMin", "next", "hold", "pieces", "pentoRatio", "pentoColor", "skin5"
  , "garbageDelay", "comboRate", "rushStart", "rushEvery", "cols", "rows", "p1", "ais"
  , "theme", "bg", "skin", "attackFx", "miniFps", "help", "perf", "fx", "sound", "demospeed"
  , "learn", "learnmode", "learnsearch", "learnmethod", "learnfmt", "learnplayers", "learnawake", "learnpar"
  , "learnfoes", "learnpool", "learnoff"
  ]

-- | 復元や自動共有で受け付ける、小さい値（設定・前の版の成績・学習したゲーム数）1つの長さの上限（JSON の文字数）
smallValueLimit :: Int
smallValueLimit = 20000

-- | 成績と重みにあたる保存の名前（成績はほかにリプレイ）
statsKeys :: Array String
statsKeys = [ "stats", "best", "win", "games" ]

-- | 重み：今の重み、保存枠、学習したゲーム数
weightKeys :: Array String
weightKeys = [ "net", "netslots", "netgames" ]

-- | 保存と復元の中身の、形式の名前
dataFormat :: String
dataFormat = "blk-data"

-- | 形式を変えて前の版が読めなくなったら上げる
dataVersion :: Int
dataVersion = 1

-- | 保存するファイル名の頭（このあとに日時）
dataFilePrefix :: String
dataFilePrefix = "blk-data-"

-- | 保存するファイルの拡張子
dataExt :: String
dataExt = ".json"

-- | Gist での送受信。この端末だけで持つ保存の名前：トークン、使っている Gist の id、自動共有の入・切、
-- | 前に自動共有でそろえた内容（deviceKeys。保存や自動共有の中身に入れない）
tokenKey :: String
tokenKey = "gisttoken"

-- | 使っている Gist の id（毎回探さないように覚える）
gistIdKey :: String
gistIdKey = "gistid"

-- | 自動共有を「する」か（真偽）
autoSyncKey :: String
autoSyncKey = "autosync"

-- | 自動共有で前にそろえた内容（設定と成績）
syncBaseKey :: String
syncBaseKey = "syncbase"

-- | この端末だけのもの。保存・復元・自動共有の中身に入れない
deviceKeys :: Array String
deviceKeys = [ tokenKey, gistIdKey, autoSyncKey, syncBaseKey ]

-- | 自動共有を、同時に1つのタブだけにするための鍵の名前
syncLock :: String
syncLock = "blk-sync"

-- | Gist を新しく作るのを、同時に1つだけにするための鍵の名前
gistLock :: String
gistLock = "blk-gist"

-- | 自動共有で使う Gist のファイル名
syncFile :: String
syncFile = "blk-sync.json"

-- | 自動共有のファイルの中の、形式の名前
syncFormat :: String
syncFormat = "blk-sync"

-- | 形式の版。違う版のファイルは、読まずに上書きもしない
syncVersion :: Int
syncVersion = 1

-- | この端末で変わったものが無いかを見る間隔(ms)
syncEvery :: Int
syncEvery = 15000

-- | GitHub の Gist の API の場所
gistApi :: String
gistApi = "https://api.github.com/gists"

-- | 大きいファイルを読み直してよい場所（これで始まる住所だけ）
gistRaw :: String
gistRaw = "https://gist.githubusercontent.com/"

-- | 通信を打ち切るまで(ms)
gistTimeout :: Int
gistTimeout = 30000

-- | Gist を探すときの1ページの数
gistPerPage :: Int
gistPerPage = 100

-- | Gist を探すときに見るページの数
gistPages :: Int
gistPages = 10

-- | Gist の中のファイル名：目印、設定と成績（kind は "settings"・"stats"）、重み（頭と拡張子の間に、保存した時刻）
gistMarker :: String
gistMarker = "blk-readme.md"

-- | 手動で送る設定・成績のファイル名
gistDataFile :: String -> String
gistDataFile kind = "blk-data-" <> kind <> ".json"

-- | 重みのファイル名の頭（このあとに保存した時刻）
gistWeightPrefix :: String
gistWeightPrefix = "blk-weight-"

-- | 重みのファイル名の終わり
gistWeightExt :: String
gistWeightExt = ".b64.txt"

-- | ファイルを書き出してから、そのための一時的なアドレスを片づけるまでの時間(ms)（すぐ片づけると、保存が始まらないことがある）
revokeMs :: Int
revokeMs = 1000

-- | 重みを読み込むとき、ファイルを選ぶ画面で選べるもの（拡張子と種類）。書き出せる3つの形式がどれも入るようにする。
-- | スマホは拡張子でなく種類で絞るので、種類も並べる（safetensors は決まった種類がなく、octet-stream になる）
acceptFiles :: String
acceptFiles = ".json,.safetensors,.txt,application/json,text/plain,application/octet-stream"

-- | 学習中に重みを保存する間隔(ms)
autoSaveMs :: Number
autoSaveMs = 10000.0

-- | 使える処理の数（学習を何本並べるかを「自動」で決めるのに使う）が分からないときの数
fallbackCores :: Int
fallbackCores = 2

-- ===== 描画と処理の区切り・画面の高さ合わせ =====

-- | 1フレームで進める時間の上限(ms)。タブを離れたあとに、一気に進まないように
maxFrameMs :: Number
maxFrameMs = 100.0

-- | 画面の描き換えはおよそ毎秒この回数（小さい盤面を描く速さ miniFps が小さいときは、その分だけ描くのを飛ばす）
screenFps :: Int
screenFps = 60

-- | 盤面の大きさがまだ決まっていないときの、スワイプの基準にする1マス(px)
fallbackCell :: Number
fallbackCell = 20.0

-- | AI を画面側で考えさせるとき（ワーカーが使えないとき）、1フレームで使ってよい時間(ms)。
-- | 1人が考えたあとにこれを過ぎていたら、残りの CPU は次のフレームに回す
aiBudget :: Number
aiBudget = 8.0

-- | Firefox ではキャンバスの画素の倍率をここまでにする（スマホの Firefox はキャンバスを CPU で描いて画面へ写すので、
-- | 画素が多いと重い。ブロックの絵なので 2 倍でも見た目はほとんど変わらない）
firefoxMaxRatio :: Number
firefoxMaxRatio = 2.0

-- | 見えている範囲の高さは、min より大きく、窓の高さより slack より小さいときに使う(px)
visibleHeight :: { min :: Number, slack :: Number }
visibleHeight = { min: 120.0, slack: 2.0 }

-- | 見えている範囲が変わったことを、何段階に分けて知らせてもらうか（100 なら 1% 変わるごと）
visibleSteps :: Int
visibleSteps = 100

-- | 画面の向きが変わってから、高さを測り直すまでの時間(ms)
orientationDelay :: Int
orientationDelay = 300

-- | この間隔(ms)をこえたフレームを、計測表示で「遅れ」と数える（60fps の2フレームぶん）
lateMs :: Number
lateMs = 34.0

-- | 計測表示の数字を書き直す間隔(ms)
reportMs :: Number
reportMs = 1000.0

-- ===== 設定の初期値 =====

-- | 起動してから、音の部品を作っておくまでの時間(ms)。始めの画面を出し終わってから作る
warmMs :: Int
warmMs = 700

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

-- | 時間の表示の小数の桁数。live：遊んでいる間の名前欄や経過時間、result：ライン消しのタイム
timeDigits :: { live :: Int, result :: Int }
timeDigits = { live: 1, result: 2 }
