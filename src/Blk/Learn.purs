-- | ニューラルネットCPUの学習（メニューの「ニューラルネットCPUの学習」）。
-- |  ・遊びながら学習：ふつうのゲームで、ニューラルネットCPUが自分の手から学ぶ（Blk.AIControl が行う。ここではオン・オフと保存）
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

import Control.Alt ((<|>))
import Data.Array as A
import Data.Foldable (fold, for_, sum)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), fst, snd)
import Data.Int (fromString, round, toNumber)
import Data.String as Str
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Blk.Dom (fmtDate)
import Blk.Dom as D
import Blk.Net as N
import Blk.Net (Bytes, fromBase64Text, fromBytes, toBase64, toFile, toSafetensors)
import Blk.NetInit (initial)
import Blk.Engine (maxPlayers) -- 自己対戦の人数の上限は、本番の対戦と同じ
import Blk.Train as T

foreign import data Worker :: Type
foreign import newWorkerImpl :: Effect (Nullable Worker)
foreign import postMsg :: forall a. Worker -> a -> Effect Unit
foreign import onMsg :: forall a. Worker -> (a -> Effect Unit) -> Effect Unit
foreign import terminate :: Worker -> Effect Unit
foreign import setWake :: Boolean -> Effect Unit
foreign import cores :: Effect Int
foreign import downloadText :: String -> String -> Effect Unit
foreign import downloadBytes :: String -> Bytes -> Effect Unit
foreign import copyText :: String -> Effect Boolean
foreign import pickBytes :: (String -> Bytes -> Effect Unit) -> Effect Unit

-- | 並列で学習するワーカーの数の上限（実際は、使える処理の数 − 1 で、1〜この数）
maxWorkers :: Int
maxWorkers = 4

-- | 使える処理の数が分からないときの数
fallbackCores :: Int
fallbackCores = 2

-- | 画面から始める学習の条件：おじゃまの遅れ(ms)を手数に直すときの1手ぶんの時間と、ためしにランダムに置く割合
learnConfig :: { moveMs :: Number, eps :: Number }
learnConfig = { moveMs: 700.0, eps: 0.08 }

-- | 学習中に重みを保存する間隔(ms)
autoSaveMs :: Number
autoSaveMs = 10000.0

-- | ファイルに書き出す形式（id は保存する値。最初の1つが初期値）
formats :: Array { id :: String, name :: String }
formats = [ { id: "json", name: "JSON" }, { id: "safetensors", name: "safetensors" }, { id: "base64", name: "base64" } ]

defaultFmt :: String
defaultFmt = "json"

-- | v が formats にある形式ならそのまま、なければ初期値
fmtOr :: String -> String
fmtOr v = if A.any (\f -> f.id == v) formats then v else defaultFmt

-- | 書き出すファイル名の頭と、形式ごとの拡張子
filePrefix :: String
filePrefix = "blk-net-"

extensions :: { json :: String, safetensors :: String, base64 :: String }
extensions = { json: ".json", safetensors: ".safetensors", base64: ".safetensors.b64.txt" }

-- | 保存枠の名前の長さの上限（文字）
slotNameMax :: Int
slotNameMax = 24

-- 「学習する重み」「結果の保存先」「今の重みを保存」の選択で、枠の番号の代わりに使う値

-- | 学習する重み：今の重み
targetCurrent :: Int
targetCurrent = -1

-- | 結果の保存先：学習する重みと同じ
destSame :: Int
destSame = -2

-- | 結果の保存先：今の重み
destCurrent :: Int
destCurrent = -1

-- | 結果の保存先：新しく保存
destNew :: Int
destNew = -3

-- | 今の重みを保存：新しい枠
saveToNew :: Int
saveToNew = -1

-- | 画面側の設定から作る学習の条件（盤面の大きさ・出てくるブロック・おじゃま）
type TrainSettings = { cols :: Int, rows :: Int, pieces :: String, pentoRatio :: Number, comboRate :: Number, delayMs :: Number }

-- | 保存しておく重み（blk-netslots）。名前は保存した日時と学習したゲーム数、腕前（分かれば）
type Slot = { name :: String, t :: Number, w :: Array Number }

-- | 保存できる数
slotMax :: Int
slotMax = 16

type Bench = { avgLines :: Number, avgMoves :: Number, survived :: Number }

-- | 学習画面の状態（1つの Ref st に持つ）。ボタンを押すたびに action がこれを書き換えて、render が画面を作り直す
type St =
  { workers :: Array Worker, running :: Boolean, players :: Int -- 自己対戦の人数（1〜maxPlayers）
  , reports :: Array (Maybe Msg), stops :: Array Msg -- 並列の各ワーカーからの、まだ平均していない知らせ
  , games :: Int, moves :: Int, avgMoves :: Number, avgLines :: Number, win1 :: Number
  , total :: Int -- これまでに学習したゲーム数（保存する）
  , bench :: Maybe Bench, benchTime :: Maybe Number, msg :: String
  , fileErr :: String -- 読み込めなかったときの文。画面の上の msg は下の方を開いていると見えないので、読み込みのボタンの下にも出す
  , wasOnline :: Boolean, lastSave :: Number
  , target :: Maybe Int -- 学習する重み（Nothing：今の重み、Just i：保存した i 番目）
  , slots :: Array Slot, delAsk :: Maybe Int -- 保存してある重みと、削除の確認待ちの番号
  , awake :: Boolean -- 学習中は画面を消さない（保存は blk-learnawake）
  , fmt :: String -- ファイルに書き出す形式（formats の id。保存は blk-learnfmt）
  , b64 :: String -- 画面に出している base64 の文字（safetensors の中身）
  , saveTo :: Int -- 「今の重みを保存」の保存先（saveToNew：新しい枠、i：保存した i 番目を上書き）
  , dest :: Int -- 学習結果の保存先（destSame：学習する重みと同じ、destCurrent：今の重み、destNew：新しく保存、i：保存した i 番目）
  , outTo :: Maybe Int -- 学習中の書き戻し先（Nothing：今の重み）
  , par :: Int -- 並列の数（0：自動。保存は blk-learnpar）
  }

-- | 学習画面の状態の本体（モジュール全体で1つ）
st :: Ref.Ref St
st = unsafePerformEffect do
  Ref.new
    { workers: [], reports: [], stops: [], running: false, players: T.defaultConfig.players, games: 0, moves: 0, avgMoves: 0.0, avgLines: 0.0, win1: 0.5
    , total: 0, bench: Nothing, benchTime: Nothing, msg: "", fileErr: "", wasOnline: false, lastSave: 0.0, awake: true, fmt: defaultFmt, b64: "", saveTo: saveToNew, dest: destSame, outTo: Nothing, par: 0, slots: [], delAsk: Nothing, target: Nothing }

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
  fmtSaved <- D.storeGet "learnfmt" <#> \v -> v >>= D.asString
  plSaved <- D.storeGet "learnplayers" <#> \v -> round <$> (v >>= D.asNumber)
  -- 古い保存（learnmode：true＝対戦、false＝ひとり）も読む
  old <- D.storeGet "learnmode" <#> \v -> v >>= D.asBool
  let pl = fromMaybe (if old == Just false then 1 else 2) plSaved
  awake <- D.storeGet "learnawake" <#> \v -> fromMaybe true (v >>= D.asBool)
  par <- D.storeGet "learnpar" <#> \v -> fromMaybe 0 (round <$> (v >>= D.asNumber))
  slotsRaw <- D.storeGet "netslots" <#> \v -> fromMaybe [] (v >>= D.asArray)
  let
    slot j = do
      name <- D.field j "name" >>= D.asString
      t <- D.field j "t" >>= D.asNumber
      w <- D.field j "w" >>= D.asArray <#> A.mapMaybe D.asNumber
      w' <- N.upgrade w -- 特徴が13個だったころの保存も、足した入力を0にして使う
      Just { name, t, w: w' }
  Ref.modify_ (_ { total = total, fmt = maybe defaultFmt fmtOr fmtSaved, players = (if pl >= 1 && pl <= maxPlayers then pl else T.defaultConfig.players), awake = awake, par = if par >= 0 && par <= maxWorkers then par else 0, slots = A.mapMaybe slot slotsRaw }) st

-- | 重みと学習したゲーム数を保存する（保存した重みを学習しているときは、その重みも）
save :: Effect Unit
save = do
  w <- N.current
  D.storeSet "net" w
  s <- Ref.read st
  D.storeSet "netgames" s.total
  when (isJust s.target || isJust s.outTo) (saveSlots s.slots)

-- 学習する重み：選んだ保存済みの重み、なければ今の重み
-- | 学習の元にする重み（「今の重み」か、選んだ保存枠の重み）
targetWeights :: St -> Effect (Array Number)
targetWeights s = case s.target >>= A.index s.slots of
  Just sl -> pure sl.w
  Nothing -> N.current

-- 学習で変わった重みを戻す先：学習を始めるときに決めた保存先（outTo）。なければ今の重み
-- | 学習した重みの書き戻し先（outTo の保存枠、なければ今の重み）に入れる
putWeights :: Array Number -> Effect Unit
putWeights w = do
  s <- Ref.read st
  case s.outTo of
    Just i -> Ref.modify_ (_ { slots = fromMaybe s.slots (A.modifyAt i (_ { w = w }) s.slots) }) st
    Nothing -> void (N.replace w)

-- | ゲームが終わったとき：遊びながら学習した分があれば保存する
finished :: Effect Unit
finished = do
  n <- Ref.read N.updates
  when (n > 0) do
    save
    Ref.write 0 N.updates

-- 小数1けたの文字
fix1 :: Number -> String
fix1 x = show (toNumber (round (x * 10.0)) / 10.0)

-- 割合を % の文字にする
pct :: Number -> String
pct x = show (round (x * 100.0)) <> "%"

-- 学習中の様子（ゲーム数・手数・平均）の文
-- 学習中の様子と腕前の文
statusText :: St -> String
statusText s =
  if s.running then
    "学習中…" <> (if A.length s.workers > 1 then "（" <> show (A.length s.workers) <> "並列）" else "") <> "　このゲーム数 " <> show s.games <> "／手数 " <> show s.moves <> "<br>"
      <> "1ゲームの平均 " <> fix1 s.avgMoves <> "手・" <> fix1 s.avgLines <> "ライン"
      <> (if s.players > 1 then "　P1の勝率 " <> pct s.win1 else "")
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

-- | メニューの「ニューラルネットCPUの学習」の中身を作り直す
render :: Effect Unit
render = do
  s <- Ref.read st
  on <- Ref.read N.learnOn
  curW <- N.current
  box <- toMaybe <$> D.byIdN "learnBody"
  for_ box \e -> do
    let
      pressed b = if b then "true" else "false"
      btn attrs label = "<button type=\"button\" " <> attrs <> ">" <> label <> "</button>"
    D.setHtml e $
      "<p class=\"record\" id=\"learnStatus\">" <> statusText s <> "</p>"
        <> "<p class=\"record sub\" id=\"learnBench\">" <> benchText s <> "</p>"
        <> "<div class=\"actions\">"
        <> (if s.running then btn "class=\"main\" data-learn=\"stop\"" "学習を止める" else btn "class=\"main\" data-learn=\"start\"" "学習を始める")
        <> "</div>"
        <> "<div class=\"field\">" <> lab s "players" "自己対戦の人数" <> "<div class=\"seg\">"
        <> A.fold (map (\n -> btn ("data-learn=\"players:" <> show n <> "\" aria-pressed=\"" <> pressed (s.players == n) <> "\"" <> (if s.running then " disabled" else "")) (show n <> "人")) (A.range 1 maxPlayers))
        <> "</div></div>"
        <> "<div class=\"field\">" <> lab s "par" "並列の数" <> "<div class=\"seg\">"
        <> A.fold (map (\n -> btn ("data-learn=\"par:" <> show n <> "\" aria-pressed=\"" <> pressed (s.par == n) <> "\"" <> (if s.running then " disabled" else "")) (if n == 0 then "自動" else show n)) (A.range 0 maxWorkers))
        <> "</div></div>"
        <> "<div class=\"field\">" <> lab s "target" "学習する重み" <> "<div class=\"chips\">"
        <> targetChip s targetCurrent "今の重み"
        <> A.fold (A.mapWithIndex (\i sl -> targetChip s i sl.name) s.slots)
        <> "</div></div>"
        <> "<div class=\"field\">" <> lab s "dest" "結果の保存先" <> "<div class=\"chips\">"
        <> destChip s destSame "同じ"
        <> destChip s destCurrent "今の重み"
        <> A.fold (A.mapWithIndex (\i sl -> destChip s i sl.name) s.slots)
        <> destChip s destNew "新しく保存"
        <> "</div></div>"
        <> "<div class=\"field\">" <> lab s "awake" "学習中は画面を消さない" <> "<div class=\"seg\">"
        <> btn ("data-learn=\"awake:on\" aria-pressed=\"" <> pressed s.awake <> "\"") "オン" <> btn ("data-learn=\"awake:off\" aria-pressed=\"" <> pressed (not s.awake) <> "\"") "オフ"
        <> "</div></div>"
        <> "<div class=\"field\">" <> lab s "online" "遊びながら学習" <> "<div class=\"seg\">"
        <> btn ("data-learn=\"online:on\" aria-pressed=\"" <> pressed on <> "\"") "オン" <> btn ("data-learn=\"online:off\" aria-pressed=\"" <> pressed (not on) <> "\"") "オフ"
        <> "</div></div>"
        <> slotsHtml curW s
        <> "<div class=\"chips\">"
        <> btn "class=\"chip all\" data-learn=\"bench\"" "腕前を測る"
        <> btn "class=\"chip all\" data-learn=\"random\"" "乱数から作り直す"
        <> "</div><p class=\"hint\">学習したゲーム：" <> show s.total <> "</p>"

-- | 項目の名前と、その説明（すべて開いて出す）
lab :: St -> String -> String -> String
lab _ k text =
  "<span class=\"llabel\">" <> text <> "</span>"
    <> "<p class=\"ldesc\">" <> fromMaybe "" (A.findMap (\t -> if fst t == k then Just (snd t) else Nothing) tips) <> "</p>"

-- | 詳しい説明（key と文）
tips :: Array (Tuple String String)
tips =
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

-- 「結果の保存先」の選択ボタン（学習中は変えられない）
destChip :: St -> Int -> String -> String
destChip s i name =
  "<button type=\"button\" class=\"chip\" data-learn=\"dest:" <> show i <> "\" aria-pressed=\"" <> (if s.dest == i then "true" else "false") <> "\""
    <> (if s.running then " disabled" else "") <> ">" <> name <> "</button>"

-- 「学習する重み」の選択ボタン
targetChip :: St -> Int -> String -> String
targetChip s i name =
  "<button type=\"button\" class=\"chip\" data-learn=\"target:" <> show i <> "\" aria-pressed=\"" <> (if (if i < 0 then isNothing s.target else s.target == Just i) then "true" else "false") <> "\""
    <> (if s.running then " disabled" else "") <> ">" <> name <> "</button>"

-- 保存してある重みの一覧（読み込む・削除）と、保存ボタン
-- | 「使う重み」「重みの保存」「ファイル」の部分の HTML（保存枠の一覧つき）
slotsHtml :: Array Number -> St -> String
slotsHtml cur s =
  "<div class=\"field\">" <> lab s "use" "使う重み" <> "<div class=\"chips\">"
    <> useChip (cur == initial) "data-learn=\"initial\"" "最初の重み"
    <> fold (A.mapWithIndex (\i sl -> useChip (sl.w == cur) ("data-learn=\"slot-load:" <> show i <> "\"") sl.name) s.slots)
    <> "</div></div>"
    <> "<div class=\"field\">" <> lab s "save" ("重みの保存（" <> show (A.length s.slots) <> "／" <> show slotMax <> "）")
    <> "<input type=\"text\" id=\"slotName\" class=\"slotname\" maxlength=\"" <> show slotNameMax <> "\" placeholder=\"名前（空なら日時と腕前）\" aria-label=\"保存する重みの名前\">"
    <> "<div class=\"chips\">"
    <> saveChip saveToNew "新しい枠"
    <> fold (A.mapWithIndex (\i sl -> saveChip i sl.name) s.slots)
    <> "</div>"
    <> "<div class=\"actions\"><button type=\"button\" class=\"main\" data-learn=\"slot-save\">今の重みを保存</button></div></div>"
    <> "<div class=\"field\">" <> lab s "file" "ファイル" <> "<div class=\"seg\">"
    <> A.foldMap (\f -> "<button type=\"button\" data-learn=\"fmt:" <> f.id <> "\" aria-pressed=\"" <> (if s.fmt == f.id then "true" else "false") <> "\">" <> f.name <> "</button>") formats
    <> "</div><div class=\"chips\">"
    <> "<button type=\"button\" class=\"chip all\" data-learn=\"export:cur\">書き出す</button>"
    <> "<button type=\"button\" class=\"chip all\" data-learn=\"import\"" <> (if s.running then " disabled" else "") <> ">読み込む</button>"
    <> (if s.fmt == "base64" then
          "</div><textarea id=\"b64Box\" class=\"b64box\" rows=\"4\" spellcheck=\"false\" placeholder=\"ここに base64 の文字を貼り付けて読み込みます\" aria-label=\"base64 の文字\">" <> s.b64 <> "</textarea>"
            <> "<div class=\"chips\"><button type=\"button\" class=\"chip all\" data-learn=\"b64:copy\">コピー</button>"
            <> "<button type=\"button\" class=\"chip all\" data-learn=\"b64:import\"" <> (if s.running then " disabled" else "") <> ">貼り付けを読み込む</button>"
        else "")
    <> "</div>"
    <> (if s.fileErr == "" then "" else "<p class=\"hint warn\" role=\"alert\">" <> s.fileErr <> "</p>")
    <> "</div>"
    <> (if A.null s.slots then "<p class=\"hint\">保存した重みはまだありません。</p>" else "<ul class=\"slots\">" <> fold (A.mapWithIndex row s.slots) <> "</ul>")
  where
  useChip on attr label =
    "<button type=\"button\" class=\"chip\" " <> attr <> " aria-pressed=\"" <> (if on then "true" else "false") <> "\"" <> (if s.running then " disabled" else "") <> ">" <> label <> "</button>"
  saveChip i label =
    "<button type=\"button\" class=\"chip\" data-learn=\"saveto:" <> show i <> "\" aria-pressed=\"" <> (if s.saveTo == i then "true" else "false") <> "\"" <> (if s.running && i >= 0 then " disabled" else "") <> ">" <> label <> "</button>"
  row i sl =
    "<li><span class=\"sn\">" <> sl.name <> "</span>"
      <> "<button type=\"button\" class=\"chip\" data-learn=\"export:" <> show i <> "\">書き出し</button>"
      <> (if s.delAsk == Just i then "<button type=\"button\" class=\"chip\" aria-pressed=\"true\" data-learn=\"slot-del:" <> show i <> "\">本当に削除</button>"
          else "<button type=\"button\" class=\"chip\" data-learn=\"slot-del:" <> show i <> "\">削除</button>")
      <> "</li>"

-- | 重みを保存枠に入れる（保存先が枠なら上書き、そうでなければ新しい枠）。keepName：上書きのとき名前を変えない
putSlot :: String -> Boolean -> Array Number -> String -> Effect Unit
putSlot name keepName w msg = do
  s <- Ref.read st
  now <- D.dateNow
  let
    entry = { name, t: now, w }
    overwrite = if s.saveTo >= 0 && not s.running then A.index s.slots s.saveTo else Nothing
    slots = case overwrite of
      Just old -> fromMaybe s.slots (A.updateAt s.saveTo (entry { name = if keepName then old.name else name }) s.slots)
      Nothing -> A.take slotMax (A.cons entry s.slots)
  Ref.modify_ (_ { slots = slots, delAsk = Nothing, saveTo = if isJust overwrite then s.saveTo else saveToNew, msg = if isJust overwrite then "枠に上書きしました" else msg }) st
  saveSlots slots

-- ファイル名に使う日時（例 20261219-1230）
-- 書き出すファイル名に付ける日時
fileStamp :: Number -> String
fileStamp t = Str.replaceAll (Str.Pattern "/") (Str.Replacement "") (Str.replaceAll (Str.Pattern ":") (Str.Replacement "") (Str.replaceAll (Str.Pattern " ") (Str.Replacement "-") (fmtDate t)))

-- ファイル名から拡張子を除く
-- 読み込んだファイル名の拡張子を外す（保存枠の名前にする）
stripExt :: String -> String
stripExt f = fromMaybe f (Str.stripSuffix (Str.Pattern extensions.json) f <|> Str.stripSuffix (Str.Pattern extensions.base64) f <|> Str.stripSuffix (Str.Pattern extensions.safetensors) f)

-- | 書き出すファイル名（ext は extensions の値）
fileName :: Number -> String -> String
fileName t ext = filePrefix <> fileStamp t <> ext

-- | 重みをファイルに書き出す（fmt は formats の id）
writeFile :: String -> Number -> String -> Array Number -> Effect Unit
writeFile fmt t name w
  | fmt == "base64" = downloadText (fileName t extensions.base64) (toBase64 (toSafetensors name w))
  | fmt == "safetensors" = downloadBytes (fileName t extensions.safetensors) (toSafetensors name w)
  | otherwise = downloadText (fileName t extensions.json) (toFile name w)

-- 保存枠の一覧を端末（localStorage の netslots）に保存する
saveSlots :: Array Slot -> Effect Unit
saveSlots = D.storeSet "netslots"

-- | 学習の条件
configOf :: Int -> TrainSettings -> T.Config
configOf players ts =
  T.defaultConfig
    { cols = ts.cols, rows = ts.rows, pieces = ts.pieces, pentoRatio = ts.pentoRatio, comboRate = ts.comboRate
    , players = players, delay = max 0 (round (ts.delayMs / learnConfig.moveMs)), eps = learnConfig.eps }

-- | ワーカーを用意する（なければ作る。並列の数は選んだ数、「自動」なら使える処理の数 − 1 で 1〜maxWorkers）。作れない環境では空
poolOf :: Effect (Array Worker)
poolOf = do
  s <- Ref.read st
  found <- cores
  let
    c = if found > 0 then found else fallbackCores
    n = if s.par > 0 then s.par else max 1 (min maxWorkers (c - 1))
  if A.length s.workers == n then pure s.workers
  else do
    -- 数が変わったときは作り直す（動いていないときだけ呼ばれる）
    for_ s.workers terminate
    ws <- A.catMaybes <$> traverse (const (toMaybe <$> newWorkerImpl)) (A.range 1 n)
    for_ (A.mapWithIndex Tuple ws) \(Tuple i w) -> onMsg w (onWorker i)
    Ref.modify_ (_ { workers = ws }) st
    pure ws

-- | ワーカーからの知らせ。type は progress（学習中の1秒ごと）・stopped（止めた）・bench（腕前の測定結果）。
-- | w は学習中の重み、games・moves・avg○○ は、そのワーカーが今回の学習で遊んだ数と平均
type Msg = { type :: String, w :: Array Number, games :: Int, moves :: Int, avgMoves :: Number, avgLines :: Number, win1 :: Number, survived :: Number }

-- | i 番目のワーカーからの知らせを、種類ごとに処理する（progress は gather、stopped は全員そろったら finish）
onWorker :: Int -> Msg -> Effect Unit
onWorker i m = do
  case m.type of
    "progress" -> do
      s <- Ref.read st
      when (s.running && A.null s.stops) (gather i m)
    "stopped" -> do
      s <- Ref.read st
      let stops = A.snoc s.stops m
      Ref.modify_ (_ { stops = stops }) st
      when (A.length stops >= A.length s.workers) (finish stops)
    "bench" -> do
      now <- D.perfNow
      Ref.modify_ (\s -> s { bench = Just { avgLines: m.avgLines, avgMoves: m.avgMoves, survived: m.survived }, benchTime = Just now, msg = if s.running then s.msg else "" }) st
      render
    _ -> pure unit

-- 並列のワーカーの重みを平均する。各ワーカーは別々に学習した重みを持ち、平均して配り直すことで1本の重みに合わせる（同じ形の配列を前提）
averageW :: Array Msg -> Array Number
averageW ms = case A.uncons ms of
  Nothing -> []
  Just { head, tail } ->
    let n = toNumber (1 + A.length tail)
    in A.mapWithIndex (\k x -> (x + sum (map (\m -> fromMaybe 0.0 (A.index m.w k)) tail)) / n) head.w

-- 知らせの数字の平均
mean :: (Msg -> Number) -> Array Msg -> Number
mean f ms = sum (map f ms) / toNumber (max 1 (A.length ms))

-- | 全部のワーカーの知らせがそろったら、重みを平均して配り直し、数字をまとめて表に出す
-- | （学習中の1秒ごとの知らせでは作り直さない。名前を打っている途中の入力欄が消えないように）
gather :: Int -> Msg -> Effect Unit
gather i m = do
  s0 <- Ref.read st
  let
    n = A.length s0.workers
    padded = if A.length s0.reports == n then s0.reports else A.replicate n Nothing
    reports = fromMaybe padded (A.updateAt i (Just m) padded)
  if A.all isJust reports then do
    let ms = A.catMaybes reports
        avg = averageW ms
        games = sum (map _.games ms)
    putWeights avg
    for_ s0.workers \w -> postMsg w { cmd: "setw", w: avg }
    now <- D.perfNow
    Ref.modify_ (_ { reports = A.replicate n Nothing, games = games, moves = sum (map _.moves ms), avgMoves = mean _.avgMoves ms, avgLines = mean _.avgLines ms, win1 = mean _.win1 ms, total = s0.total + (games - s0.games) }) st
    -- autoSaveMs ごとに保存（ページを閉じても続きから）
    when (now - s0.lastSave > autoSaveMs) do
      Ref.modify_ (_ { lastSave = now }) st
      save
    refresh
  else Ref.modify_ (_ { reports = reports }) st

-- | 全部のワーカーが止まったら、重みを平均して、止めた知らせを出す
finish :: Array Msg -> Effect Unit
finish ms = do
  putWeights (averageW ms)
  let games = sum (map _.games ms)
  Ref.modify_ (\s -> s { running = false, outTo = Nothing, reports = [], stops = [], total = s.total + (games - s.games), games = games, msg = "止めました（" <> show games <> "ゲーム学習）" }) st
  restoreOnline
  setWake false
  save
  Ref.read st >>= \s -> saveSlots s.slots -- 書き戻し先が保存した重みのときも残す
  render

-- 学習中は遊びながらの学習を止めている（重みを取り合わないように）。終わったら元に戻す
restoreOnline :: Effect Unit
restoreOnline = do
  s <- Ref.read st
  Ref.write s.wasOnline N.learnOn

-- | 学習画面のボタン。a は data-learn の値で、「種類:値」（online:on、players:3、par:2、saveto:1、dest:-3、target:0 など）
-- | か、決まった名前（start・stop・bench・initial・random・slot-save など）。
-- | 終わったら必ず render で画面を作り直す。
-- | （online：遊びながら学習のオン・オフ、players：人数、bench：腕前の測定、initial：最初の重み、random：乱数から作り直し）
action :: String -> TrainSettings -> Effect Unit
action a ts = do
  Ref.modify_ (_ { fileErr = "" }) st -- 次のボタンを押したら、読み込めなかった文は消す
  s <- Ref.read st
  case a of
    _ | Just v <- Str.stripPrefix (Str.Pattern "online:") a -> unless s.running do
      Ref.write (v == "on") N.learnOn
      D.storeSet "learn" (v == "on")
    _ | Just v <- Str.stripPrefix (Str.Pattern "awake:") a -> do
      let on = v == "on"
      Ref.modify_ (_ { awake = on }) st
      D.storeSet "learnawake" on
      when s.running (setWake on)
    "slot-save" -> saveCurrent s
    "export:cur" -> do
      cur <- N.current
      now <- D.dateNow
      writeFile s.fmt now "今の重み" cur
      Ref.modify_ (_ { msg = "今の重みをファイルに書き出しました" }) st
    _ | Just i <- idxOf "export:" a -> for_ (A.index s.slots i) \sl -> do
      writeFile s.fmt sl.t sl.name sl.w
      Ref.modify_ (_ { msg = "「" <> sl.name <> "」をファイルに書き出しました" }) st
    _ | Just v <- Str.stripPrefix (Str.Pattern "fmt:") a -> do
      let f = fmtOr v
      Ref.modify_ (_ { fmt = f }) st
      D.storeSet "learnfmt" f
    "b64:copy" -> copyWeights
    "b64:import" -> unless s.running pasteWeights
    "import" -> unless s.running importFile
    _ | Just i <- idxOf "slot-load:" a -> unless s.running (for_ (A.index s.slots i) loadSlot)
    _ | Just i <- idxOf "slot-del:" a -> deleteSlot s i
    _ | Just i <- idxOf "saveto:" a -> unless s.running do
      Ref.modify_ (_ { saveTo = i }) st
    _ | Just i <- idxOf "dest:" a -> unless s.running do
      Ref.modify_ (_ { dest = i }) st
    _ | Just i <- idxOf "target:" a -> unless s.running do
      Ref.modify_ (_ { target = if i < 0 then Nothing else Just i, bench = Nothing }) st
    _ | Just i <- idxOf "par:" a -> unless s.running do
      Ref.modify_ (_ { par = if i >= 0 && i <= maxWorkers then i else 0 }) st
      D.storeSet "learnpar" i
    _ | Just n <- idxOf "players:" a -> unless s.running do
      setPlayers (if n >= 1 && n <= maxPlayers then n else T.defaultConfig.players)
    "start" -> unless s.running (startTraining s ts)
    "stop" -> when s.running (for_ s.workers \w -> postMsg w { cmd: "stop" })
    "bench" -> unless s.running (runBench s ts)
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
  idxOf pre a' = Str.stripPrefix (Str.Pattern pre) a' >>= fromString
  setPlayers n = do
    Ref.modify_ (_ { players = n }) st
    D.storeSet "learnplayers" n

-- | 「今の重みを保存」：名前は、打ってあればそれと日時、空なら日時と学習したゲーム数・腕前
saveCurrent :: St -> Effect Unit
saveCurrent s = do
  typed <- toMaybe <$> D.byIdN "slotName" >>= maybe (pure "") D.getValue
  now <- D.dateNow
  cur <- N.current
  let
    lines = case s.bench of
      Just b -> "・" <> fix1 b.avgLines <> "ライン"
      Nothing -> ""
    auto = fmtDate now <> "（" <> show s.total <> "ゲーム" <> lines <> "）"
    name = if Str.trim typed == "" then auto else Str.trim typed <> "　" <> fmtDate now
  putSlot name (Str.trim typed == "") (N.copyOf cur) "今の重みを保存しました"

-- | 今の重みを base64 の文字にして、欄に出してコピーする
copyWeights :: Effect Unit
copyWeights = do
  cur <- N.current
  let text = toBase64 (toSafetensors "今の重み" cur)
  ok <- copyText text
  Ref.modify_ (_ { b64 = text, msg = if ok then "base64 の文字をコピーしました（" <> show (Str.length text) <> "文字）" else "コピーできませんでした。下の欄の文字を選んでコピーしてください" }) st

-- | 読み込めなかったことを、画面の上と読み込みのボタンの下に出す
cannotRead :: String -> Effect Unit
cannotRead text = Ref.modify_ (_ { msg = text, fileErr = text }) st

-- | 欄に貼り付けた base64 の文字を読み込む
pasteWeights :: Effect Unit
pasteWeights = do
  typed <- toMaybe <$> D.byIdN "b64Box" >>= maybe (pure "") D.getValue
  case fromBase64Text typed of
    Just r -> putSlot (if Str.trim r.name /= "" then r.name else "貼り付けた重み") false r.w "貼り付けた文字から読み込みました"
    Nothing -> cannotRead "この文字は読めません（base64 の safetensors ではないか、途中で切れています）"

-- | ファイルを選んで読み込む（選ぶのはあとになるので、読めたら・読めなければ、そのとき render する）
importFile :: Effect Unit
importFile =
  pickBytes \fname bytes -> case fromBytes bytes of
    Just r -> do
      let name = if Str.trim r.name /= "" then r.name else stripExt fname
      putSlot name false r.w "ファイルから読み込みました"
      render
    Nothing -> do
      cannotRead "このファイルは読めません（重みの形が合わないか、途中で切れています）"
      render

-- | 保存枠の重みを、今の重みにする
loadSlot :: Slot -> Effect Unit
loadSlot sl = do
  ok <- N.replace sl.w
  when ok do
    Ref.modify_ (_ { bench = Nothing, delAsk = Nothing, msg = "この重みを使います（" <> sl.name <> "）" }) st
    save

-- | 保存枠の削除：押し間違えないよう、2回目で消す（選んでいた枠の番号は、ずれを直す）
deleteSlot :: St -> Int -> Effect Unit
deleteSlot s i =
  if s.delAsk == Just i then do
    let slots = fromMaybe s.slots (A.deleteAt i s.slots)
    Ref.modify_ (_ { slots = slots, delAsk = Nothing, target = if s.target == Just i then Nothing else s.target, dest = if s.dest == i then destSame else if s.dest > i then s.dest - 1 else s.dest, saveTo = if s.saveTo == i then saveToNew else if s.saveTo > i then s.saveTo - 1 else s.saveTo, msg = "削除しました" }) st
    saveSlots slots
  else Ref.modify_ (_ { delAsk = Just i }) st

-- | 画面なしの学習を始める：結果の書き戻し先を決め、ワーカーに start を送る（遊びながらの学習は止める）
startTraining :: St -> TrainSettings -> Effect Unit
startTraining s ts = do
  ws <- poolOf
  if A.null ws then Ref.modify_ (_ { msg = "このブラウザでは、画面なしの学習ができません" }) st
  else do
    on <- Ref.read N.learnOn
    cur <- targetWeights s
    -- 結果の書き戻し先を決める（新しく保存なら、いまの学習元の重みで新しい枠を作る）
    now <- D.dateNow
    let
      fresh = s.dest == destNew
      slots = if fresh then A.cons { name: "学習 " <> fmtDate now, t: now, w: N.copyOf cur } s.slots else s.slots
      shift i = if fresh then i + 1 else i
      outTo
        | fresh = Just 0
        | s.dest == destSame = map shift s.target
        | s.dest == destCurrent = Nothing
        | otherwise = Just s.dest
    if fresh && A.length s.slots >= slotMax then Ref.modify_ (_ { msg = "保存枠がいっぱいです（" <> show slotMax <> "個）。不要な重みを削除してください" }) st
    else do
      Ref.write false N.learnOn
      Ref.modify_ (_ { slots = slots, target = map shift s.target, dest = if fresh then destSame else s.dest, outTo = outTo, running = true, wasOnline = on, games = 0, moves = 0, msg = "", reports = A.replicate (A.length ws) Nothing, stops = [] }) st
      setWake s.awake
      for_ (A.mapWithIndex Tuple ws) \(Tuple i w) ->
        postMsg w { cmd: "start", w: N.copyOf cur, cfg: configOf s.players ts, periodic: i == 0, k: A.length ws }

-- | 腕前を測る（1つのワーカーに頼み、結果は onWorker の bench で受け取る）
runBench :: St -> TrainSettings -> Effect Unit
runBench s ts = do
  ws <- poolOf
  for_ (A.head ws) \w -> do
    cur <- targetWeights s
    postMsg w { cmd: "bench", w: N.copyOf cur, cfg: configOf s.players ts, periodic: false, k: 1 }
    Ref.modify_ (_ { msg = "腕前を測っています…" }) st
