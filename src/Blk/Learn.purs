-- | ニューラルCPUの学習（メニューの「ニューラルCPUの学習」）。
-- |  ・遊びながら学習：ふつうのゲームで、ニューラルCPUが自分の手から学ぶ（Blk.AIControl が行う。ここではオン・オフと保存）
-- |  ・画面なしの自己対戦：ワーカー（dist/trainworker.js）が盤面を描かずに高速で対戦して学ぶ
-- | 重みは「blk-net」に保存する。最初の重みは Blk.NetInit（無ければ乱数）
module Blk.Learn
  ( init
  , render
  , action
  , save
  , finished
  , TrainSettings
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (for_)
import Data.Int (round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Blk.Dom as D
import Blk.Net as N
import Blk.NetInit (initial)
import Blk.Train as T

foreign import data Worker :: Type
foreign import newWorkerImpl :: Effect (Nullable Worker)
foreign import postMsg :: forall a. Worker -> a -> Effect Unit
foreign import onMsg :: forall a. Worker -> (a -> Effect Unit) -> Effect Unit
foreign import terminate :: Worker -> Effect Unit
foreign import setWake :: Boolean -> Effect Unit

-- | 画面側の設定から作る学習の条件（盤面の大きさ・出てくるブロック・おじゃま）
type TrainSettings = { cols :: Int, rows :: Int, pieces :: String, pentoRatio :: Number, comboRate :: Number, delayMs :: Number }

type Bench = { avgLines :: Number, avgMoves :: Number, survived :: Number }

type St =
  { worker :: Maybe Worker, running :: Boolean, versus :: Boolean
  , games :: Int, moves :: Int, avgMoves :: Number, avgLines :: Number, win1 :: Number
  , total :: Int -- これまでに学習したゲーム数（保存する）
  , bench :: Maybe Bench, benchTime :: Maybe Number, msg :: String
  , wasOnline :: Boolean, lastSave :: Number
  , awake :: Boolean -- 学習中は画面を消さない（保存は blk-learnawake）
  }

st :: Ref.Ref St
st = unsafePerformEffect do
  Ref.new
    { worker: Nothing, running: false, versus: true, games: 0, moves: 0, avgMoves: 0.0, avgLines: 0.0, win1: 0.5
    , total: 0, bench: Nothing, benchTime: Nothing, msg: "", wasOnline: false, lastSave: 0.0, awake: true }

-- | 起動時：保存してある重み・設定を読む（なければ、最初から入れてある重み、それも無ければ乱数）
init :: Effect Unit
init = do
  saved <- D.storeGet "net"
  let
    arr = saved >>= D.asArray <#> A.mapMaybe D.asNumber
  ok <- case arr of
    Just w -> N.replace w
    Nothing -> pure false
  unless ok do
    ok2 <- N.replace initial
    unless ok2 (N.fresh >>= void <<< N.replace)
  on <- D.storeGet "learn" <#> \v -> fromMaybe false (v >>= D.asBool)
  Ref.write on N.learnOn
  total <- D.storeGet "netgames" <#> \v -> fromMaybe 0 (round <$> (v >>= D.asNumber))
  vs <- D.storeGet "learnmode" <#> \v -> fromMaybe true (v >>= D.asBool)
  awake <- D.storeGet "learnawake" <#> \v -> fromMaybe true (v >>= D.asBool)
  Ref.modify_ (_ { total = total, versus = vs, awake = awake }) st

-- | 重みと学習したゲーム数を保存する
save :: Effect Unit
save = do
  w <- N.current
  D.storeSet "net" w
  s <- Ref.read st
  D.storeSet "netgames" s.total

-- | ゲームが終わったとき：遊びながら学習した分があれば保存する
finished :: Effect Unit
finished = do
  n <- Ref.read N.updates
  when (n > 0) do
    save
    Ref.write 0 N.updates

fix1 :: Number -> String
fix1 x = show (toNumber (round (x * 10.0)) / 10.0)

pct :: Number -> String
pct x = show (round (x * 100.0)) <> "%"

-- 学習中の様子と腕前の文
statusText :: St -> String
statusText s =
  if s.running then
    "学習中…　このゲーム数 " <> show s.games <> "／手数 " <> show s.moves <> "<br>"
      <> "1ゲームの平均 " <> fix1 s.avgMoves <> "手・" <> fix1 s.avgLines <> "ライン"
      <> (if s.versus then "　P1の勝率 " <> pct s.win1 else "")
  else if s.msg /= "" then s.msg
  else "止まっています"

benchText :: St -> String
benchText s = case s.bench of
  Just b -> "腕前（ひとりで積む・おじゃまなし）：平均 " <> fix1 b.avgLines <> " ライン・" <> fix1 b.avgMoves <> " 手・最後まで続いた割合 " <> pct b.survived
  Nothing -> "腕前：まだ測っていません"

-- | 数字だけ更新する（ボタンは作り直さない。押している途中でボタンが入れ替わらないように）
refresh :: Effect Unit
refresh = do
  s <- Ref.read st
  toMaybe <$> D.byIdN "learnStatus" >>= \m -> for_ m (flip D.setHtml (statusText s))
  toMaybe <$> D.byIdN "learnBench" >>= \m -> for_ m (flip D.setHtml (benchText s))

-- | メニューの「ニューラルCPUの学習」の中身を作り直す
render :: Effect Unit
render = do
  s <- Ref.read st
  on <- Ref.read N.learnOn
  box <- toMaybe <$> D.byIdN "learnBody"
  for_ box \e -> do
    let
      pressed b = if b then "true" else "false"
      btn attrs label = "<button type=\"button\" " <> attrs <> ">" <> label <> "</button>"
    D.setHtml e $
      "<div class=\"field\"><span class=\"label\">遊びながら学習</span><div class=\"chips\">"
        <> btn ("class=\"chip\" data-learn=\"online\" aria-pressed=\"" <> pressed on <> "\"") (if on then "オン" else "オフ")
        <> "</div><p class=\"hint\">ふつうに遊んでいるとき、ニューラルCPUが自分の手から少しずつ学びます（CPUの設定で「ニューラル」を選んだとき）。ゲームが終わると保存します。</p></div>"
        <> "<div class=\"field\"><span class=\"label\">画面なしの自己対戦で学習</span><div class=\"seg\">"
        <> btn ("data-learn=\"mode:versus\" aria-pressed=\"" <> pressed s.versus <> "\"") "対戦"
        <> btn ("data-learn=\"mode:solo\" aria-pressed=\"" <> pressed (not s.versus) <> "\"") "ひとり"
        <> "</div><div class=\"field\"><span class=\"label\">学習中は画面を消さない</span><div class=\"chips\">"
        <> btn ("class=\"chip\" data-learn=\"awake\" aria-pressed=\"" <> pressed s.awake <> "\"") (if s.awake then "オン" else "オフ")
        <> "</div><p class=\"hint\">オンだと、学習を始めてから止めるまで、画面が自動で暗くならず、学習が止まりにくくなります（電池は減ります）。</p></div><div class=\"actions\">"
        <> (if s.running then btn "class=\"main\" data-learn=\"stop\"" "学習を止める" else btn "class=\"main\" data-learn=\"start\"" "学習を始める")
        <> "</div><p class=\"record\" id=\"learnStatus\">" <> statusText s <> "</p>"
        <> "<p class=\"hint\">対戦：同じ重みの2人が、盤面を描かずに高速で対戦します（おじゃまの決まりは本番と同じ）。ひとり：おじゃまなしで積み上げる練習です。盤面の大きさ・出てくるブロック・おじゃまの設定は、今のメニューの値を使います。</p></div>"
        <> "<p class=\"record\" id=\"learnBench\">" <> benchText s <> "</p>"
        <> "<p class=\"hint\">これまでに自己対戦で学習したゲーム：" <> show s.total <> "</p>"
        <> "<div class=\"chips\">"
        <> btn "class=\"chip all\" data-learn=\"bench\"" "腕前を測る"
        <> btn "class=\"chip all\" data-learn=\"initial\"" "最初の重みに戻す"
        <> btn "class=\"chip all\" data-learn=\"random\"" "乱数から作り直す"
        <> "</div>"

-- | 学習の条件
configOf :: Boolean -> TrainSettings -> T.Config
configOf versus ts =
  T.defaultConfig
    { cols = ts.cols, rows = ts.rows, pieces = ts.pieces, pentoRatio = ts.pentoRatio, comboRate = ts.comboRate
    , versus = versus, delay = max 0 (round (ts.delayMs / 700.0)), eps = 0.08 }

-- | ワーカーを用意する（なければ作る）。作れない環境では Nothing
workerOf :: Effect (Maybe Worker)
workerOf = do
  s <- Ref.read st
  case s.worker of
    Just w -> pure (Just w)
    Nothing -> do
      mw <- toMaybe <$> newWorkerImpl
      for_ mw \w -> do
        onMsg w onWorker
        Ref.modify_ (_ { worker = Just w }) st
      pure mw

type Msg = { type :: String, w :: Array Number, games :: Int, moves :: Int, avgMoves :: Number, avgLines :: Number, win1 :: Number, survived :: Number }

onWorker :: Msg -> Effect Unit
onWorker m = do
  case m.type of
    "progress" -> do
      void (N.replace m.w)
      now <- D.perfNow
      s0 <- Ref.read st
      Ref.modify_ (_ { games = m.games, moves = m.moves, avgMoves = m.avgMoves, avgLines = m.avgLines, win1 = m.win1, total = s0.total + (m.games - s0.games) }) st
      -- 10秒ごとに保存（ページを閉じても続きから）
      when (now - s0.lastSave > 10000.0) do
        Ref.modify_ (_ { lastSave = now }) st
        save
      refresh
    "stopped" -> do
      void (N.replace m.w)
      Ref.modify_ (\s -> s { running = false, total = s.total + (m.games - s.games), msg = "止めました（" <> show m.games <> "ゲーム学習）" }) st
      restoreOnline
      setWake false
      save
      render
    "bench" -> do
      now <- D.perfNow
      Ref.modify_ (\s -> s { bench = Just { avgLines: m.avgLines, avgMoves: m.avgMoves, survived: m.survived }, benchTime = Just now, msg = if s.running then s.msg else "" }) st
    _ -> pure unit
  render

-- 学習中は遊びながらの学習を止めている（重みを取り合わないように）。終わったら元に戻す
restoreOnline :: Effect Unit
restoreOnline = do
  s <- Ref.read st
  Ref.write s.wasOnline N.learnOn

-- | メニューのボタン：online（遊びながら学習のオン・オフ）、mode:versus／mode:solo、start、stop、bench、initial、random
action :: String -> TrainSettings -> Effect Unit
action a ts = do
  s <- Ref.read st
  case a of
    "online" -> do
      on <- Ref.read N.learnOn
      unless s.running do
        Ref.write (not on) N.learnOn
        D.storeSet "learn" (not on)
    "awake" -> do
      Ref.modify_ (_ { awake = not s.awake }) st
      D.storeSet "learnawake" (not s.awake)
      when s.running (setWake (not s.awake))
    "mode:versus" -> setMode true
    "mode:solo" -> setMode false
    "start" -> unless s.running do
      mw <- workerOf
      case mw of
        Nothing -> Ref.modify_ (_ { msg = "このブラウザでは、画面なしの学習ができません" }) st
        Just w -> do
          on <- Ref.read N.learnOn
          Ref.write false N.learnOn
          cur <- N.current
          Ref.modify_ (_ { running = true, wasOnline = on, games = 0, moves = 0, msg = "" }) st
          setWake s.awake
          postMsg w { cmd: "start", w: N.copyOf cur, cfg: configOf s.versus ts }
    "stop" -> when s.running (for_ s.worker \w -> postMsg w { cmd: "stop" })
    "bench" -> unless s.running do
      mw <- workerOf
      for_ mw \w -> do
        cur <- N.current
        postMsg w { cmd: "bench", w: N.copyOf cur, cfg: configOf s.versus ts }
        Ref.modify_ (_ { msg = "腕前を測っています…" }) st
    "initial" -> unless s.running do
      ok <- N.replace initial
      unless ok (N.fresh >>= void <<< N.replace)
      Ref.modify_ (_ { bench = Nothing, msg = "最初の重みに戻しました" }) st
      save
    "random" -> unless s.running do
      N.fresh >>= void <<< N.replace
      Ref.modify_ (_ { bench = Nothing, msg = "乱数の重みから作り直しました" }) st
      save
    _ -> pure unit
  render
  where
  setMode v = do
    Ref.modify_ (_ { versus = v }) st
    D.storeSet "learnmode" v
