-- | 画面に出す文字（ボタン・項目名・お知らせ・結果・学習の画面の説明など）。言い回しを変えるときはここを直す。
-- | ここに置かないもの：表の項目の名前と説明（モード・ブロックの組み合わせ・おじゃまは Data/Game、CPU は Data/AI、
-- | テーマ・見た目・演出は Data/Look、音は Data/Sound、書き出しの形式は Data/Ui、
-- | ルール説明の実演の文と吹き出しは Data/Demo）と、index.html に直接書いてある文字
module Blk.Data.Text where

import Prelude

import Blk.Data.Game (maxPlayers)
import Blk.Data.Ui (maxWorkers, slotMax, foePoolMax)
import Data.Tuple (Tuple(..))

-- | アプリの名前。ここだけ直せば、npm run build が index.html（タブの名前・対戦画面の上・メニューの題名）と
-- | manifest.webmanifest（ホーム画面に追加したときの名前）にも書き込む（build.mjs）
appName :: String
appName = "よこけし"

-- ===== いくつもの画面で使う言葉 =====

-- | 文字の型。関数の項目は、数や名前をはめこんで文にする
type Common =
  { on :: String, off :: String, yes :: String, no :: String, none :: String, custom :: String, colon :: String, dot :: String, dash :: String, space :: String
  , tie :: String, score :: String, lines :: String, time :: String, best :: String, placed :: String
  , quads :: String, pentas :: String, maxCombo :: String
  , player :: Int -> String, people :: Int -> String, versus :: Int -> String, rank :: Int -> String
  , points :: String -> String, times :: String -> String, chain :: Int -> String, lineCount :: String -> String
  , seconds :: String -> String
  }

-- | いくつもの画面で使う文字。関数の項目は、数や名前をはめこんで文にする
common :: Common
common =
  { on: "オン", off: "オフ", yes: "有", no: "無", none: "なし", custom: "カスタム", colon: "："
  , dot: "・" -- 並べるときの区切り
  , dash: "—" -- 記録がないとき
  , space: "　" -- 項目の間の全角の空白
  , tie: "引き分け", score: "得点", lines: "行数", time: "タイム", best: "ベスト", placed: "置いたブロック"
  , quads: "4行消し", pentas: "5行消し", maxCombo: "最大の連続"
  , player: \i -> "P" <> show (i + 1) -- i は0から
  , people: \n -> show n <> "人"
  , versus: \n -> show n <> "人対戦"
  , rank: \n -> show n <> "位"
  , points: \x -> x <> "点"
  , times: \x -> x <> "回"
  , chain: \n -> show n <> "連続"
  , lineCount: \x -> x <> "ライン"
  , seconds: \x -> x <> "秒"
  }

-- ===== 対戦中の画面（名前欄・盤面の上の文字・HOLD と NEXT） =====

-- | 対戦中の画面の文字の型
type Board =
  { you :: String, label :: String -> String, zoomLabel :: String -> String, watchHint :: String
  , level :: String, perRow :: String -> String, timeLeft :: String
  , cleared :: String, clearedCount :: Int -> String, combo :: String
  , sentTo :: String -> Int -> String, garbage :: Int -> String, rush :: String
  , hold :: String, next :: String
  }

-- | 対戦中の画面の文字
board :: Board
board =
  { you: "あなた" -- 人が操作する盤面の名前
  , label: \name -> name <> "の盤面" -- 読み上げ用
  , zoomLabel: \name -> name <> "の盤面（拡大）"
  , watchHint: "CPU観戦中・盤面をタップで拡大"
  , level: "Lv"
  , perRow: \x -> x <> "秒/段" -- 1段落ちるのにかかる時間
  , timeLeft: "残り" -- 時間制限の残り時間
  , cleared: "消去", clearedCount: \n -> "×" <> show n, combo: "連続" -- 盤面の右下の「消去」「連続」の枠
  , sentTo: \to n -> to <> "へ +" <> show n -- おじゃまを送ったとき
  , garbage: \n -> "おじゃま +" <> show n -- おじゃまがせり上がったとき
  , rush: "おじゃまタイム！" -- 自動せり上がりが始まるとき
  , hold: "HOLD", next: "NEXT"
  }

-- ===== メニュー・一時停止・AI の調整 =====

-- | メニューの文字の型
type Menu =
  -- 5マスの色の選び方
  { pentoOwn :: String, pentoSame :: String
  -- プレイヤーの欄（人か AI か、強さの調整ボタン）
  , human :: String, ai :: String, youPlay :: String, tune :: String
  -- 盤面の演出を、まとめて切り替えるボタン
  , allOn :: String, allOff :: String
  -- 始めるボタンと、一時停止の見出し・説明
  , start :: String, restart :: String, again :: String
  , pauseTitle :: String, pauseNote :: String
  -- AI の調整画面の見出しと、「全員に反映」したときの文
  , aiTitle :: String -> String, breakAfter :: String, tipMark :: String, tipLabel :: String -> String, copiedAll :: String
  -- 成績を消すボタンの、1回目と2回目を押したあとの文
  , clearAgain :: String, cleared :: String
  -- 効果音の一覧の見出し（種類の数）と、小さい盤面を描く速さ
  , sfxTitle :: Int -> String, fps :: Int -> String
  -- おじゃまの調整：初期値に戻す・減らす・増やす（記号はボタンの字、decrease・increase は読み上げ用）
  , reset :: String, minus :: String, decrease :: String, plus :: String, increase :: String
  -- 連続の倍率の値・例（何連続で何段）・今の値での例をまとめた文
  , rate :: String -> String, comboExample :: Int -> Int -> String, comboNow :: String -> String
  -- 盤面を標準の大きさ（列数・行数）に戻すボタン
  , sizeReset :: Int -> Int -> String
  }

-- | メニューの文字
menu :: Menu
menu =
  { pentoOwn: "専用の色", pentoSame: "4マスと同じ色"
  , human: "人", ai: "CPU", youPlay: "あなたが操作", tune: "調整 ›"
  , allOn: "すべてオン", allOff: "すべてオフ"
  , start: "スタート", restart: "最初から", again: "もう一度" -- 始めるボタン（順にメニュー・一時停止・結果の画面）
  , pauseTitle: "一時停止"
  , pauseNote: "CPUの調整はそのまま反映されます。人数や1人めの変更は「最初から」で反映されます。"
  , aiTitle: \name -> name <> " のCPU"
  , breakAfter: "ニューラル" -- CPU の調整画面では、この言葉のあとで改行する
  , tipMark: "？", tipLabel: \name -> name <> "の説明" -- 項目の説明の吹き出しを開くボタン
  , copiedAll: "全CPUに反映しました"
  , clearAgain: "もう一度押すと消えます", cleared: "消しました" -- 「成績をすべて消す」のボタン
  , sfxTitle: \n -> "効果音を試聴（" <> show n <> "種類）"
  , fps: \n -> show n <> "fps"
  -- おじゃまの項目（ボタン、値の書き方、連続の倍率の説明）
  , reset: "初期値", minus: "−", decrease: "へらす", plus: "＋", increase: "ふやす"
  , rate: \x -> "×" <> x
  , comboExample: \combo bonus -> show combo <> "連続 +" <> show bonus
  , comboNow: \examples -> "今の値では " <> examples <> "。" -- 連続の倍率の説明（Data/Game）の後ろに付ける
  -- 盤面の大きさ
  , sizeReset: \cols rows -> "標準（幅" <> show cols <> "×高さ" <> show rows <> "）に戻す"
  }

-- ===== 結果の画面 =====

-- | 結果の画面の文字の型
type Result =
  { youWin :: String, youRank :: Int -> String, winner :: String -> String
  , clear :: String, timeUp :: String, over :: String
  , aiPrefix :: String, newRecord :: String, elapsed :: String, perSecond :: String -> String
  , aiNotRecorded :: String, alive :: String, strength :: String -> String
  }

-- | 結果の画面の文字
result :: Result
result =
  { youWin: "あなたの優勝！", youRank: \n -> "あなたは " <> show n <> "位", winner: \name -> name <> " の優勝"
  , clear: "クリア！", timeUp: "タイムアップ！", over: "ゲームオーバー"
  , aiPrefix: "CPU・" -- CPU が遊んだ一人用の結果
  , newRecord: "　★新記録！"
  , elapsed: "時間"
  , perSecond: \x -> "（1秒に" <> x <> "個）" -- 置いたブロックの数の後ろ
  , aiNotRecorded: "CPUの結果は、成績の「CPUのゲーム」に残ります（ベストや勝率には入りません）"
  , alive: "残り" -- 順位表の、まだ順位が決まっていない人
  , strength: \name -> "（" <> name <> "）" -- 順位表の名前の後ろの、CPU の強さ
  }

-- ===== 成績 =====
-- 最近の結果の文は保存するので、言い回しを変えても、それまでの記録は前の言い回しのまま

-- | 成績の文字の型
type Stats =
  -- 遊んだ時間の書き方
  { hoursMinutes :: Int -> Int -> String, minutes :: Int -> String
  -- ルールの名前（列数・行数・ブロックの種類）と、5マスの割合
  , ruleName :: Int -> Int -> String -> String, pentoShare :: Int -> String
  -- ライン消しの失敗（消した行数・目標）、新記録の印、対戦で1位になったとき
  , failed :: Int -> Int -> String, newRecord :: String, first :: String
  -- 対戦の成績（勝った数・遊んだ数）と、記録が無いとき
  , vsRecord :: Int -> Int -> String, noRecord :: String
  -- 「成績」の画面の見出し
  , solo :: String, ofRule :: String -> String, vs :: String, total :: String, recent :: String
  -- 通算の項目の名前
  , playCount :: String, playTime :: String, clearedLines :: String
  -- ベストの横に小さく添える文（最後までできた数と遊んだ数・遊んだ数だけ・最多の行数）
  , clearsOf :: Int -> Int -> String, playsOf :: Int -> String, mostLines :: String -> String
  -- 勝率と、人数ごとに分けて記録する前の勝敗の見出し
  , winRate :: Int -> String, beforeByCount :: String
  -- CPU だけのゲームの見出しと勝った CPU の書き方、中断の印
  , cpu :: String, cpuWinner :: String -> String -> String, stopped :: String
  -- リプレイのボタンの字・読み上げ・説明（見られないとき・記録が無くなっているときの文も）
  , replayMark :: String, replayLabel :: String, replayHint :: String, replayBusy :: String, replayGone :: String
  }

-- | 成績の文字
stats :: Stats
stats =
  { hoursMinutes: \h m -> show h <> "時間" <> show m <> "分", minutes: \m -> show m <> "分"
  , ruleName: \cols rows pieces -> "幅" <> show cols <> "×高さ" <> show rows <> "・" <> pieces
  , pentoShare: \ratio -> "（5マス" <> show ratio <> "%）"
  , failed: \done target -> show done <> "/" <> show target <> "ライン（失敗）" -- ライン消しで目標に届かなかった
  , newRecord: "　★新記録", first: "優勝"
  , vsRecord: \win games -> show win <> "勝 / " <> show games <> "戦"
  , noRecord: "まだ記録がありません"
  , solo: "一人用", ofRule: \rule -> rule <> " の記録", vs: "対戦", total: "通算（あなたが遊んだぶん）", recent: "最近の結果"
  , playCount: "遊んだ回数", playTime: "遊んだ時間", clearedLines: "消した行数"
  , clearsOf: \done plays -> "（" <> show done <> "/" <> show plays <> "回クリア）"
  , playsOf: \plays -> "（" <> show plays <> "回）"
  , mostLines: \n -> "・最多 " <> n <> "ライン"
  , winRate: \rate -> "（勝率" <> show rate <> "%）"
  , beforeByCount: "人数別になる前" -- 人数ごとに分ける前の古い対戦の記録
  , cpu: "CPUのゲーム", cpuWinner: \name strength -> name <> "（" <> strength <> "）の勝ち", stopped: "（中断）"
  , replayMark: "▶", replayLabel: "リプレイを見る"
  , replayHint: "▶ でリプレイを見られます（これから遊ぶゲームに付きます）。"
  , replayBusy: "対戦中は、リプレイを見られません。"
  , replayGone: "このリプレイは再生できません。"
  }

-- ===== リプレイの画面 =====

-- | リプレイのボタンの文字の型
type Replay = { title :: String, play :: String, pause :: String, playLabel :: String, pauseLabel :: String, speed :: Int -> String }

-- | リプレイのボタンの文字（〜Label は読み上げ用）
replay :: Replay
replay = { title: "リプレイ", play: "▶", pause: "Ⅱ", playLabel: "再生", pauseLabel: "一時停止", speed: \n -> "×" <> show n }

-- ===== ルール説明の実演（項目の文と吹き出しは Blk.Data.Demo） =====

-- | ルール説明の実演の文字（title：項目の見出し、foe：相手の盤面の名前、sent：飛ぶ玉の中の段数、speed：速さのボタン、ほかは再生のボタン）
demo :: { title :: Int -> String -> String, foe :: String, sent :: Int -> String, speed :: String -> String, play :: String, stop :: String, again :: String }
demo = { title: \n t -> show n <> ". " <> t, foe: "相手", sent: \n -> "+" <> show n, speed: \x -> "×" <> x, play: "▶ 続き", stop: "Ⅱ 止める", again: "最初から" }

-- ===== 学習の画面 =====

-- | 学習の画面の文字の型
type Learn =
  -- 学習の様子と腕前
  { running :: String, parallel :: Int -> String, counts :: Int -> Int -> String, average :: String -> String -> String
  , winRate :: String -> String, stopped :: String, bench :: String -> String -> String -> String, noBench :: String
  -- ボタンと項目
  , start :: String, stop :: String, players :: String, par :: String, auto :: String
  , foes :: String, foeSame :: String, foeRandom :: String, pool :: Int -> Int -> String, seatLearn :: String, netHeading :: String, method :: String, oneStep :: String, searched :: String, replayed :: String, ppo :: String, custom :: Int -> String
  , target :: String, current :: String, dest :: String, same :: String, newSlot :: String
  , awake :: String, online :: String, measure :: String, randomize :: String, reallyRandomize :: String, reallyInitial :: String, reallyUse :: String, total :: Int -> String
  -- 重みの保存とファイル
  , use :: String, initial :: String, saveTitle :: Int -> Int -> String, namePlaceholder :: String, nameLabel :: String
  , emptySlot :: String, saveCurrent :: String, file :: String, writeFile :: String, readFile :: String
  , b64Placeholder :: String, b64Label :: String, copy :: String, paste :: String
  , noSlots :: String, writeSlot :: String, reallyDelete :: String, delete :: String
  -- 名前と知らせ
  , autoName :: String -> Int -> String -> String, autoLines :: String -> String, namedAt :: String -> String -> String
  , pastedName :: String, trainedName :: String -> String
  , overwritten :: String, saved :: String, trained :: Int -> String, resetInitial :: String, resetRandom :: String
  , exportedCurrent :: String, exported :: String -> String, copied :: Int -> String, copyFailed :: String
  , pasted :: String, badText :: String, loaded :: String, badFile :: String, using :: String -> String, deleted :: String
  , noWorker :: String, broken :: String, full :: Int -> String, noRoom :: String, measuring :: String
  }

-- | 学習の画面の文字
learn :: Learn
learn =
  -- 様子（学習中の数字、止まっているとき、腕前）
  { running: "学習中…"
  , parallel: \n -> "（" <> show n <> "並列）"
  , counts: \games moves -> "　このゲーム数 " <> show games <> "／手数 " <> show moves
  , average: \moves lines -> "1ゲームの平均 " <> moves <> "手・" <> lines <> "ライン"
  , winRate: \rate -> "　P1の勝率 " <> rate
  , stopped: "止まっています"
  , bench: \lines moves survived -> "腕前（ひとりで積む・おじゃまなし）：平均 " <> lines <> " ライン・" <> moves <> " 手・最後まで続いた割合 " <> survived
  , noBench: "腕前：まだ測っていません"
  -- 操作と選ぶ項目の名前
  , start: "学習を始める", stop: "学習を止める"
  , players: "自己対戦の人数", par: "並列の数", auto: "自動"
  , foes: "対戦相手", foeSame: "自分と同じ", foeRandom: "無作為", seatLearn: "学習", netHeading: "ニューラルネット（全CPU共通）", method: "学習の方法", oneStep: "1手先", searched: "探索つき", replayed: "再利用", ppo: "PPO", pool: \n m -> "割り当て候補（" <> show n <> "／" <> show m <> "）", custom: \n -> "カスタム（P" <> show n <> "）"
  , target: "学習する重み", current: "今の重み" -- current は書き出すときの名前にも使う
  , dest: "結果の保存先", same: "同じ", newSlot: "新しく保存"
  , awake: "学習中は画面を消さない", online: "遊びながら学習"
  , measure: "腕前を測る", randomize: "乱数から作り直す", reallyRandomize: "本当に作り直す"
  , total: \n -> "学習したゲーム：" <> show n
  -- 使う重みの切り替えと、保存の欄（really〜 は、1回目を押したあとのボタンの字）
  , use: "使う重み", initial: "最初の重み", reallyInitial: "本当に戻す", reallyUse: "本当に切り替える"
  , saveTitle: \n max -> "重みの保存（" <> show n <> "／" <> show max <> "）"
  , namePlaceholder: "名前（空なら日時と腕前）", nameLabel: "保存する重みの名前"
  , emptySlot: "新しい枠", saveCurrent: "今の重みを保存"
  -- ファイルの書き出し・読み込みの欄
  , file: "ファイル", writeFile: "書き出す", readFile: "読み込む"
  , b64Placeholder: "ここに base64 の文字を貼り付けて読み込みます", b64Label: "base64 の文字"
  , copy: "コピー", paste: "貼り付けを読み込む"
  , noSlots: "保存した重みはまだありません。", writeSlot: "書き出し", reallyDelete: "本当に削除", delete: "削除"
  -- 保存枠の名前
  , autoName: \date games lines -> date <> "（" <> show games <> "ゲーム" <> lines <> "）" -- 名前を打たなかったとき
  , autoLines: \lines -> "・" <> lines <> "ライン" -- autoName の lines（保存する重みの腕前を測ってあるとき）
  , namedAt: \name date -> name <> "　" <> date
  , pastedName: "貼り付けた重み"
  , trainedName: \date -> "学習 " <> date -- 学習結果を「新しく保存」する枠
  -- 知らせ
  , overwritten: "枠に上書きしました", saved: "今の重みを保存しました"
  , trained: \games -> "止めました（" <> show games <> "ゲーム学習）"
  , resetInitial: "最初の重みに戻しました", resetRandom: "乱数の重みから作り直しました"
  , exportedCurrent: "今の重みをファイルに書き出しました"
  , exported: \name -> "「" <> name <> "」をファイルに書き出しました"
  , copied: \n -> "base64 の文字をコピーしました（" <> show n <> "文字）"
  , copyFailed: "コピーできませんでした。下の欄の文字を選んでコピーしてください"
  , pasted: "貼り付けた文字から読み込みました"
  , badText: "この文字は読めません（base64 の safetensors ではないか、途中で切れています）"
  , loaded: "ファイルから読み込みました"
  , badFile: "このファイルは読めません（重みの形が合わないか、途中で切れています）"
  , using: \name -> "この重みを使います（" <> name <> "）"
  , deleted: "削除しました"
  -- できなかったときの文と、測っている間の文
  , noWorker: "このブラウザでは、画面なしの学習ができません"
  , broken: "学習用のプログラムを動かせなくなったので、止めました。ネットにつながっているか見て、もう一度始めてください。それでも動かなければ、ページを読み直してください"
  , full: \max -> "保存枠がいっぱいです（" <> show max <> "個）。不要な重みを削除してください"
  , noRoom: "端末の保存場所に空きがなく、保存できませんでした。不要な重みを削除してください"
  , measuring: "腕前を測っています…"
  }

-- | 学習の画面の項目ごとの説明（項目の id と、箇条書きの行。Blk.Learn の lab が id で引く）
learnTips :: Array (Tuple String (Array String))
learnTips =
  [ Tuple "players"
      [ "画面なしの高速な自己対戦で学ぶ"
      , "2〜" <> show maxPlayers <> "人：最後の1人まで対戦／1人：おじゃまなしで積む練習"
      , "盤面・ブロック・おじゃまは、今のメニューの設定"
      , "学習中は変えられない"
      ]
  , Tuple "foes"
      [ "P2 から順に、固定したい相手を選ぶ"
      , "無作為：ゲームごとに、割り当て候補から1つ引く"
      , "自分と同じ：P1 の重みで打ち、一緒に学ぶ"
      , "右の「学習」を押してある席の重みは、学習して元に書き戻す"
      , "最初の重みは、新しい枠を作って学習する"
      , "CPU は打つだけで学ばない"
      , "カスタム：CPU の調整画面でその番号に作った設定"
      , "「つよい」「さいきょう」は考える量が多く、学習が遅くなる"
      , "学習中は変えられない"
      ]
  , Tuple "pool"
      [ "無作為の席に割り当てる相手（押して入れ外し）"
      , "最大" <> show foePoolMax <> "個。全部外すと「自分と同じ」"
      , "重みを学習させるかは、席の「学習」で選ぶ"
      ]
  , Tuple "method"
      [ "1手先：置いた直後の盤面で手を選んで学ぶ"
      , "探索つき：有望な手を次のブロックまで読んで学ぶ"
      , "再利用：打った手をためて、何度も学び直す（DQN の工夫）"
      , "PPO：手を選ぶ確率を学ぶ（わざと違う手は打たない）"
      , "1手先のほかは、同じ時間に遊べる数が減る"
      , "学習中は変えられない"
      ]
  , Tuple "par"
      [ "同時に学習する数。多いほど速いが、熱くなり電池も減る"
      , "自動：使える処理の数−1（最大" <> show maxWorkers <> "）"
      , "学習中は変えられない"
      ]
  , Tuple "target" [ "学習を始める重み", "学習中は変えられない" ]
  , Tuple "dest"
      [ "学習した結果の書き込み先"
      , "同じ：学習する重みに書く"
      , "新しく保存：新しい枠に書く（枠がいっぱいなら使えない）"
      , "書き込み先のほかの重みは変わらない"
      ]
  , Tuple "awake" [ "学習中は画面が暗くならない（電池は減る）" ]
  , Tuple "online"
      [ "遊んでいる間も、「ニューラルネット」の CPU が学ぶ"
      , "ゲームが終わると保存する"
      ]
  , Tuple "use" [ "CPU が使う重み", "2回押すと切り替わる（学習中は不可）" ]
  , Tuple "save"
      [ "枠を選ぶと、今の重みで上書き（名前は打ったときだけ変わる）"
      , "「新しい枠」は追加で保存（" <> show slotMax <> "個まで）"
      , "学習中は、上書きと、書き込み中の枠の削除はできない"
      , "学習の前に保存しておくと、元に戻せる"
      ]
  , Tuple "file"
      [ "読み込みは、上で選んだ保存先に入る"
      , "書き出す形式：JSON・safetensors・base64（コピーして貼れる）"
      , "読み込みは形式を自動で見分ける"
      ]
  ]

-- ===== 計測表示 =====

-- | 設定・成績・重みの保存と復元の文字の型
type Transfer =
  { kind :: String -> String, ready :: String -> String, copied :: Int -> String
  , saved :: String, copyFailed :: String, empty :: String, bad :: String, nothing :: String, learning :: String, noRoom :: String
  }

-- | 設定・成績・重みの保存と復元の文字。kind は index.html の data-kind の値の名前
transfer :: Transfer
transfer =
  { kind: case _ of
      "settings" -> "設定"
      "stats" -> "成績"
      _ -> "重み"
  , ready: \kinds -> "読み込める内容：" <> kinds <> "。復元すると、この端末の同じ種類は置き換わります（対戦の途中なら終わります）。"
  , copied: \n -> "コピーしました（" <> show n <> " 文字）。メモなどに残すか、別の端末の欄に貼り付けて復元してください。"
  , saved: "ファイルに保存しました。この端末や別の端末で復元できます。"
  , copyFailed: "コピーできませんでした。欄の文字をすべて選んでコピーしてください。"
  , empty: "保存するものがありません。"
  , bad: "読み込めませんでした。保存した内容がそのまま入っているか確かめてください。"
  , nothing: "選んだ種類は、この内容に入っていません。"
  , learning: "学習を止めてから、もう一度行ってください。"
  , noRoom: "端末の空きが足りず、復元できませんでした（元のままです）。"
  }

-- | Gist での送受信の文字の型
type Gist =
  { description :: String, marker :: String, currentName :: String -> String
  , noToken :: String, hasToken :: String, keptToken :: String, forgot :: String
  , working :: String, busy :: String, badToken :: String, offline :: String, httpError :: Int -> String
  , sent :: String, noGist :: String, nothing :: String, pick :: String
  , sentWeights :: Int -> String, listed :: Int -> String, noWeights :: String
  , take :: String, taken :: Int -> String, full :: Int -> String
  , delete :: String, reallyDelete :: String, deleted :: Int -> String
  , receive :: String, reallyReceive :: String
  , synced :: String -> String, syncedLater :: String -> String, syncOffline :: String, syncBad :: String, syncNoRoom :: String
  }

-- | Gist での送受信の文字
gist :: Gist
gist =
  { description: appName <> "のデータ"
  , marker: "このファイルは、ゲームがこの Gist を見つけるための目印です。消さないでください。\n"
  , currentName: \date -> "今の重み " <> date
  , noToken: "トークンは未登録です。"
  , hasToken: "トークンは登録してあります。"
  , keptToken: "トークンをこの端末に保存しました。"
  , forgot: "この端末からトークンを消しました。"
  , working: "通信しています…"
  , busy: "前の通信が終わるまで待ってください。"
  , badToken: "トークンが使えません。期限と、gist の権限を確かめてください。"
  , offline: "GitHub につながりませんでした。"
  , httpError: \n -> "GitHub からエラーが返りました（" <> show n <> "）。"
  , sent: "Gist へ送りました。"
  , noGist: "Gist に、まだ何も送られていません。"
  , nothing: "送る・受け取るものがありません。"
  , pick: "重みを選んでください。"
  , sentWeights: \n -> "重みを " <> show n <> " 個送りました。"
  , listed: \n -> "Gist の重み：" <> show n <> " 個"
  , noWeights: "Gist に重みはありません。"
  , take: "保存枠に受け取る"
  , taken: \n -> "保存枠に " <> show n <> " 個足しました。"
  , full: \n -> "保存枠がいっぱいです（" <> show n <> " 個だけ足しました）。"
  , delete: "Gist から削除"
  , reallyDelete: "もう一度押すと削除"
  , deleted: \n -> "Gist から " <> show n <> " 個削除しました。"
  , receive: "Gist から受け取る"
  , reallyReceive: "もう一度押すと入れ替え"
  , synced: \time -> "自動共有しました（" <> time <> "）"
  , syncedLater: \time -> "自動共有しました（" <> time <> "）。設定は、次に開いたときに反映します。"
  , syncNoRoom: "自動共有：端末の空きが足りず、取り込めませんでした。不要な重みを削除してください。"
  , syncOffline: "自動共有：GitHub につながりません。あとでやり直します。"
  , syncBad: "自動共有：Gist の中身が読めないため、共有していません。アプリを読み込み直してください。"
  }

-- | 計測表示の文字の型
type Perf =
  { frames :: String -> String -> String -> String, work :: String -> String -> String -> String
  , ai :: String -> String -> String -> String, aiTime :: String -> String -> String
  }

-- | 計測表示の文字
perf :: Perf
perf =
  { frames: \fps late worst -> fps <> "fps　遅れ " <> late <> "回（最長 " <> worst <> "ms）"
  , work: \average paint worst -> "処理 平均 " <> average <> "ms（うち描画 " <> paint <> "）最大 " <> worst <> "ms"
  , ai: \time ratio device -> "CPU 1手 " <> time <> "　倍率 " <> ratio <> "/" <> device
  , aiTime: \average worst -> average <> "ms（最大" <> worst <> "）"
  }
