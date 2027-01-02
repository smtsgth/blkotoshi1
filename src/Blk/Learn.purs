-- | ニューラルネットCPUの学習（メニューの「ニューラルネットCPUの学習」）。
-- |  ・遊びながら学習：ふつうのゲームで、ニューラルネットCPUが自分の手から学ぶ（Blk.AIControl が行う。ここではオン・オフと保存）
-- |  ・画面なしの自己対戦：ワーカー（dist/trainworker.js）が盤面を描かずに高速で対戦して学ぶ
-- | 重みは「blk-net」に、名前を付けて残した重み（保存枠）は「blk-netslots」に保存する。最初の重みは Blk.Data.NetInit（形が合わなければ乱数）
module Blk.Learn
  ( init
  , opened
  , render
  , onRender
  , action
  , save
  , finished
  , keepTyped
  , mergeSlots
  , busy
  , localWeights
  , takeSlots
  , clipNames
  , TrainSettings
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as A
import Data.Foldable (fold, for_, lookup, sum, traverse_)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Data.Int (fromString, round, toNumber)
import Data.String as Str
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Nullable (notNull, null, toMaybe)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Foreign (unsafeToForeign)
import Foreign.Object as O
import Blk.Dom (fmtDate)
import Blk.Dom as D
import Blk.Net as N
import Blk.Net (fromBase64Text, fromBytes, toBase64, toFile, toSafetensors)
import Blk.Data.NetInit (initial)
import Blk.Engine (maxPlayers) -- 自己対戦の人数の上限は、本番の対戦と同じ
import Blk.AIControl (presetOf)
import Blk.Data.AI (AIParams, learnConfig, methodOne, methodReplay, methodSearch, methods, presets, replayBatch, searchWidth)
import Blk.Data.Text as Tx
import Blk.Data.Ui (acceptFiles, autoSaveMs, defaultFmt, extensions, fallbackCores, filePrefix, formats, foePoolMax, maxWorkers, revokeMs, slotMax, slotNameLimit, slotNameMax)
import Blk.Stats as S
import Blk.Settings (attr, button, disabledIf, getB, getI, getS, loadAIs, pressed)
import Blk.Train as T

-- | v が formats にある形式ならそのまま、なければ初期値
fmtOr :: String -> String
fmtOr v = if A.any (\f -> f.id == v) formats then v else defaultFmt

-- | n が自己対戦の人数の範囲（1〜maxPlayers）ならそのまま、外なら初期値
playersOr :: Int -> Int
playersOr n = if n >= 1 && n <= maxPlayers then n else T.defaultConfig.players

-- | n が並列の数の範囲（0〜maxWorkers）ならそのまま、外なら 0（自動）
parOr :: Int -> Int
parOr n = if n >= 0 && n <= maxWorkers then n else 0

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

-- | できなかったことの文を出す欄：重みの保存
errSave :: String
errSave = "save"

-- | できなかったことの文を出す欄：ファイル（読み込み・貼り付け・コピー）
errFile :: String
errFile = "file"

-- | できなかったことがないとき
noErr :: { at :: String, text :: String }
noErr = { at: "", text: "" }

-- | 対戦相手の選び方のうち、プリセットと保存枠でないもの：学習中の重み・今の重み・最初の重み
foeSame :: String
foeSame = "same"

-- | 席の選び方：候補（pool）から無作為
foeRandom :: String
foeRandom = "random"

foeCurrent :: String
foeCurrent = "cur"

foeInitial :: String
foeInitial = "initial"

-- | 対戦相手の選択肢。CPU は手で決めた式のプリセットと、調整画面でプリセットと違う設定にした人のもの。重みは今の重み・最初の重み・保存枠
foeChoices :: St -> Array { id :: String, name :: String }
foeChoices s =
  [ { id: foeSame, name: Tx.learn.foeSame } ]
    <> map (\p -> { id: p.id, name: p.name }) (A.filter (not <<< _.cfg.useNet) presets)
    <> A.catMaybes (A.mapWithIndex (\i p -> if isNothing (presetOf p) then Just { id: "custom:" <> show i, name: Tx.learn.custom (i + 1) } else Nothing) s.ais)
    <> [ { id: foeCurrent, name: Tx.learn.current }, { id: foeInitial, name: Tx.learn.initial } ]
    <> map (\sl -> { id: slotFoe sl, name: sl.name }) s.slots

slotFoe :: Slot -> String
slotFoe sl = "slot:" <> D.stringify sl.t

-- | i 番目の相手（0 が P2）に選んでいるもの（初めと、選んでいた枠が消えていたときは、無作為）
foeAt :: St -> Int -> String
foeAt s i =
  let id = fromMaybe foeRandom (A.index s.foes i)
  in if A.any (\c -> c.id == id) (foeChoices s) then id else foeRandom

-- | 無作為に割り当てる候補（消えた枠などは除く。1つも無ければ「自分と同じ」）
candidates :: St -> Array String
candidates s =
  let
    choices = foeChoices s -- 候補の数だけ作り直さない
    ids = A.take foePoolMax (A.filter (\id -> A.any (\c -> c.id == id) choices) s.pool)
  in if A.null ids then [ foeSame ] else ids

-- | 選んだ相手が打ち方に使うもの。CPU：手で決めた式の設定、Weights：重み（weightNow・weightInitial か、保存枠の番号）、Same：P1 と同じ重み
data Seat = Same | Cpu AIParams | Weights Int

-- | Weights の番号のうち、保存枠でないもの：今の重み・最初の重み
weightNow :: Int
weightNow = -1

weightInitial :: Int
weightInitial = -2

-- | 選んだ相手の中身。「ニューラルネット」のカスタムは、今の重み
seatOf :: St -> String -> Seat
seatOf s id
  | id == foeCurrent = Weights weightNow
  | id == foeInitial = Weights weightInitial
  | Just i <- A.findIndex (\x -> slotFoe x == id) s.slots = Weights i
  | Just p <- A.find (\x -> x.id == id) presets = Cpu p.cfg
  | Just p <- Str.stripPrefix (Str.Pattern "custom:") id >>= fromString >>= A.index s.ais = if p.useNet then Weights weightNow else Cpu p
  | otherwise = Same

-- | i 番目の席が学習するか。無作為と重みの席は「学習」釦で選ぶ。「自分と同じ」はいつも学習し、CPU は学習しない
seatLearns :: St -> Int -> Boolean
seatLearns s i = case seatKind s i of
  Fixed Same -> true
  Fixed (Cpu _) -> false
  _ -> not (fromMaybe false (A.index s.off i))

-- | i 番目の席の種類：無作為か、固定の相手
data Kind = Random | Fixed Seat

seatKind :: St -> Int -> Kind
seatKind s i =
  let id = foeAt s i
  in if id == foeRandom then Random else Fixed (seatOf s id)

-- | 画面側の設定から作る学習の条件（盤面の大きさ・出てくるブロック・おじゃま）
type TrainSettings = { cols :: Int, rows :: Int, pieces :: String, pentoRatio :: Number, comboRate :: Number, delayMs :: Number }

-- | 保存しておく重み（blk-netslots）。t は保存した時刻。名前は、打った名前と日時（空なら、日時と学習したゲーム数・腕前）。
-- | 読み込んだものはファイルの中の名前（無ければファイル名など）、Gist から受け取ったものは送ったときの名前、学習の結果を新しく保存したものは「学習 日時」
type Slot = { name :: String, t :: Number, w :: Array Number }

-- | 腕前の測定結果（平均ライン・平均手数・上限の手数まで続いた割合）と、測った重み w
type Bench = { w :: Array Number, avgLines :: Number, avgMoves :: Number, survived :: Number }

-- | 学習画面の状態（1つの Ref st に持つ）。ボタンを押すたびに action がこれを書き換えて、render が画面を作り直す
type St =
  { workers :: Array D.Worker, running :: Boolean
  , stopping :: Boolean -- 「止める」を押して、ワーカーが止まるのを待っているところ
  , players :: Int -- 自己対戦の人数（1〜maxPlayers）
  , reports :: Array (Maybe Msg), stops :: Array Msg -- 並列の各ワーカーからの、まだ平均していない知らせ
  , games :: Int, moves :: Int, avgMoves :: Number, avgLines :: Number, win1 :: Number
  , total :: Int -- これまでに学習したゲーム数（保存する）
  , bench :: Maybe Bench, msg :: String
  , err :: { at :: String, text :: String } -- できなかったことの文と、それを出す欄（errSave・errFile）。上の msg は、下の方を開いているときや学習中は見えないので、押したボタンの下にも出す
  , wasOnline :: Boolean, lastSave :: Number -- 「遊びながら学習」を、学習が終わったらオンに戻すか（始める前の値。学習中にボタンで変えられる）・前に自動で保存した時刻
  , target :: Maybe Int -- 学習する重み（Nothing：今の重み、Just i：保存した i 番目）
  , slots :: Array Slot -- 保存してある重み
  , ask :: String -- 1回押して確認待ちのボタン（"random"：乱数から作り直す、"initial"：最初の重みに戻す、"slot-load:番号"：保存枠の重みに切り替える、"slot-del:番号"：保存枠を削除する、""：無し。ほかのボタンを押すか、画面を開き直すと取り消し）
  , awake :: Boolean -- 学習中は画面を消さない（保存は blk-learnawake）
  , fmt :: String -- ファイルに書き出す形式（formats の id。保存は blk-learnfmt）
  , b64 :: String -- base64 の欄の文字（書き出した safetensors の中身か、貼り付けた文字）
  , slotName :: String -- 名前の欄に打っている文字
  , saveTo :: Int -- 「今の重みを保存」の保存先（saveToNew：新しい枠、i：保存した i 番目を上書き）
  , dest :: Int -- 学習結果の保存先（destSame：学習する重みと同じ、destCurrent：今の重み、destNew：新しく保存、i：保存した i 番目）
  , outTo :: Maybe Int -- 学習中の書き戻し先（Nothing：今の重み、Just i：保存した i 番目）
  , extras :: Array (Maybe (Maybe Int)) -- 学習中の、相手の重みの書き戻し先（ワーカーの重みの1番から順。書き方は outTo と同じで、学習させない重みは Nothing）
  , pool :: Array String -- 無作為に割り当てる候補（書き方は foes と同じ。最大 foePoolMax 個。保存は blk-learnpool）
  , off :: Array Boolean -- 「学習」釦を外した席（P2 から順。保存は blk-learnoff）
  , method :: String -- 学習の方法（Data/AI の methodOne・methodSearch・methodReplay。保存は blk-learnmethod）
  , ais :: Array AIParams -- CPU の調整画面の設定（P1 から順。対戦相手の「カスタム」に使う）
  , par :: Int -- 並列の数（0：自動。保存は blk-learnpar）
  , foes :: Array String -- P2 からの対戦相手（foeRandom なら候補から無作為。固定するときは foeSame・プリセットの id・「custom:番号」・foeCurrent・foeInitial・「slot:時刻」。保存は blk-learnfoes）
  }

-- | 学習画面の状態の本体（モジュール全体で1つ）
st :: Ref.Ref St
st = unsafePerformEffect do
  Ref.new
    { workers: [], reports: [], stops: [], running: false, stopping: false, players: T.defaultConfig.players, games: 0, moves: 0, avgMoves: 0.0, avgLines: 0.0, win1: T.evenRate T.defaultConfig.players
    , total: 0, bench: Nothing, msg: "", err: noErr, wasOnline: false, lastSave: 0.0, awake: true, fmt: defaultFmt, b64: "", slotName: "", saveTo: saveToNew, dest: destSame, outTo: Nothing, extras: [], method: methodOne, ais: [], pool: [], off: [], par: 0, foes: [], slots: [], ask: "", target: Nothing }

-- | 学習の方法の名前
methodName :: String -> String
methodName v
  | v == methodSearch = Tx.learn.searched
  | v == methodReplay = Tx.learn.replayed
  | otherwise = Tx.learn.oneStep

-- | 画面なしの学習をしている最中か
busy :: Effect Boolean
busy = Ref.read st <#> _.running

-- | この端末の重み：今の重み（id "0"、t は無い）と保存枠（id は保存した時刻）
localWeights :: Effect (Array { id :: String, name :: String, t :: Maybe Number, w :: Array Number })
localWeights = do
  cur <- N.current
  s <- Ref.read st
  pure $ A.cons { id: "0", name: Tx.learn.current, t: Nothing, w: N.copyOf cur }
    (s.slots <#> \sl -> { id: D.stringify sl.t, name: sl.name, t: Just sl.t, w: sl.w })

-- | ほかの端末の重みを、保存枠に足す。同じ中身の枠があれば足さない（送ると float32 になって数が少し変わるので、
-- | 送る形にそろえて比べる）。added：足した数、full：枠がいっぱいで入らなかったものがある。保存できなければ Nothing
takeSlots :: Array Slot -> Effect (Maybe { added :: Int, full :: Boolean })
takeSlots new = do
  s <- Ref.read st
  now <- D.dateNow
  let
    -- 重みが同じかは、Gist に送る形（float32）にして比べる（送ると桁が丸まるため）
    sent w = toBase64 (toSafetensors "" w)
    step acc sl
      | A.any (\x -> sent x.w == sent sl.w) acc.s.slots = acc
      | isFull acc.s = acc { full = true }
      | otherwise =
          -- 同じ時刻の別の重みがあれば、時刻をずらす（枠は時刻で見分ける）
          let t = if A.any (\x -> x.t == sl.t) acc.s.slots then now + toNumber acc.added else sl.t
          in acc { s = addSlot (sl { name = clipName sl.name, t = t }) acc.s, added = acc.added + 1 }
    -- new は新しい順なので、古いほうから足す
    out = A.foldl step { s, added: 0, full: false } (A.reverse new)
  ok <- saveSlots out.s.slots
  if ok then do
    Ref.write out.s st
    pure (Just { added: out.added, full: out.full })
  else pure Nothing

-- | 起動時：保存してある重み・設定を読む（重みが無いか形が合わなければ、最初から入れてある重み。それも合わなければ乱数）
init :: Effect Unit
init = do
  -- 重み：数の並びとして読めて、数が合うものだけを使う
  saved <- D.storeGet "net"
  let
    arr = saved >>= D.asArray <#> A.mapMaybe D.asNumber
  ok <- case arr of
    Just w -> N.replace w
    Nothing -> pure false
  unless ok useInitial
  -- ここから下は、設定と数字（保存していない・範囲の外なら初めの値）
  getB "learn" false >>= flip Ref.write N.learnOn
  -- 学習したゲーム数と、書き出す形式
  total <- getI "netgames" 0
  fmt <- fmtOr <$> getS "learnfmt" defaultFmt
  -- 人数。無ければ、古い保存（learnmode：true＝対戦、false＝ひとり）から決める
  versus <- getB "learnmode" true
  players <- playersOr <$> getI "learnplayers" (if versus then 2 else 1)
  awake <- getB "learnawake" true
  par <- parOr <$> getI "learnpar" 0
  foes <- D.storeGet "learnfoes" <#> \v -> map (fromMaybe foeRandom <<< D.asString) (A.take (maxPlayers - 1) (fromMaybe [] (v >>= D.asArray)))
  pool <- D.storeGet "learnpool" <#> \v -> A.take foePoolMax (A.mapMaybe D.asString (fromMaybe [] (v >>= D.asArray)))
  slots <- readSlots
  off <- D.storeGet "learnoff" <#> \v -> map (fromMaybe false <<< D.asBool) (A.take (maxPlayers - 1) (fromMaybe [] (v >>= D.asArray)))
  -- 学習の方法。以前の版は「探索つき」かどうかだけを blk-learnsearch に保存していた
  old <- getB "learnsearch" false
  method <- D.storeGet "learnmethod" <#> \v -> fromMaybe (if old then methodSearch else methodOne) (v >>= D.asString)
  Ref.modify_ (_ { off = off, method = if A.elem method methods then method else methodOne }) st
  Ref.modify_ (_ { total = total, fmt = fmt, players = players, awake = awake, par = par, foes = foes, pool = pool, slots = slots }) st

-- | 今の重みを、最初から入れてある重みにする（形が合わなければ乱数）
useInitial :: Effect Unit
useInitial = do
  ok <- N.replace initial
  unless ok useRandom

-- | 今の重みを、乱数で作り直す
useRandom :: Effect Unit
useRandom = N.fresh >>= void <<< N.replace

-- | 端末に保存してある重みの枠を読む（壊れているものは除く）
readSlots :: Effect (Array Slot)
readSlots = D.storeGet "netslots" <#> \v -> A.mapMaybe slot (A.take slotMax (fromMaybe [] (v >>= D.asArray)))
  where
  slot j = do
    name <- D.field j "name" >>= D.asString
    t <- D.field j "t" >>= D.asNumber
    w <- D.field j "w" >>= D.asArray <#> A.mapMaybe D.asNumber
    w' <- N.upgrade w -- 昔の形（入力や隠れのユニットが少なかったころ）の保存も、今の形に直して使う
    Just { name: clipName name, t, w: w' }

-- | 保存枠に入れる名前は、slotNameLimit 文字で切り詰める
clipName :: String -> String
clipName = Str.take slotNameLimit

-- | 保存枠の一覧（保存してある JSON の形）の名前を切り詰める。名前のほかは変えない（復元は JSON のまま書くので、ここを通す）
clipNames :: D.Json -> D.Json
clipNames v = maybe v (unsafeToForeign <<< map one) (D.asArray v)
  where
  one j = fromMaybe j do
    o <- D.asObject j
    name <- D.field j "name" >>= D.asString
    pure (unsafeToForeign (O.insert "name" (unsafeToForeign (clipName name)) o))

-- | 別のタブが保存枠を変えたら、こちらにも取り込む（取り込まないと、次にこちらで保存したとき、別のタブの変更が消える）。
-- | 同じ枠かは保存した時刻 t で見る（「今の重みを保存」で上書きした枠は t が変わるので、消えて、新しく足されたものとして扱う）。
-- | 学習中は、書き込んでいる枠を失わないように、足すだけにする（別のタブで消した枠も残る）
mergeSlots :: Effect Unit
mergeSlots = do
  new <- readSlots
  s <- Ref.read st
  let
    -- 保存した時刻 t の枠を探す（find）、あるか（has）
    find t = A.find (\x -> x.t == t)
    has t = A.any (\x -> x.t == t)
    -- 枠を1つ消す。選んでいる番号もずれるので dropSlot を通す
    drop x sl = maybe x (flip dropSlot x) (A.findIndex (\y -> y.t == sl.t) x.slots)
    -- ①別のタブで消えた枠を消す ②残った枠の名前や重みを新しくする ③増えた枠を足す
    kept = if s.running then s else A.foldl drop s (A.filter (\x -> not (has x.t new)) s.slots)
    same = if s.running then kept else kept { slots = map (\x -> fromMaybe x (find x.t new)) kept.slots }
    merged = A.foldl (flip addSlot) same (A.reverse (A.filter (\x -> not (has x.t s.slots)) new))
  -- 変わったときだけ書き換える（打っている途中の画面を、むだに作り直さない）
  when (map key merged.slots /= map key s.slots) do
    Ref.write merged st
    render
  where
  key x = Tuple x.t x.w

-- | 重みと学習したゲーム数を保存する（学習する重みか書き戻し先が保存枠のときは、保存枠も）
save :: Effect Unit
save = do
  w <- N.current
  D.storeSet "net" w
  s <- Ref.read st
  D.storeSet "netgames" s.total
  when (isJust s.target || isJust s.outTo || A.any (isJust <<< join) s.extras) (void (saveSlots s.slots))

-- | 学習の元にする重み（「今の重み」か、選んだ保存枠の重み）
targetWeights :: St -> Effect (Array Number)
targetWeights s = case s.target >>= A.index s.slots of
  Just sl -> pure sl.w
  Nothing -> N.current

-- | 学習した重みの並びを、それぞれの書き戻し先（0番は outTo、あとは extras。学習させない重みは書かない。保存枠の番号か、Nothing なら今の重み）に入れる
putWeights :: Array (Array Number) -> Effect Unit
putWeights nets = do
  s <- Ref.read st
  for_ (A.zip (A.cons (Just s.outTo) s.extras) nets) \(Tuple back w) -> for_ back case _ of
    Just i -> Ref.modify_ (\x -> x { slots = fromMaybe x.slots (A.modifyAt i (_ { w = w }) x.slots) }) st
    Nothing -> void (N.replace w)

-- | ゲームが終わったとき：遊びながら学習した分があれば保存する
finished :: Effect Unit
finished = do
  n <- Ref.read N.updates
  when (n > 0) do
    save
    Ref.write 0 N.updates

-- | 学習中の様子（ゲーム数・手数・平均）の文。止まっているときは、知らせか「止まっています」
statusText :: St -> String
statusText s =
  if s.running then
    Tx.learn.running <> (if A.length s.workers > 1 then Tx.learn.parallel (A.length s.workers) else "") <> Tx.learn.counts s.games s.moves <> "<br>"
      <> Tx.learn.average (S.num1 s.avgMoves) (S.num1 s.avgLines)
      <> (if s.players > 1 then Tx.learn.winRate (S.percent s.win1) else "")
  else if s.msg /= "" then D.esc s.msg
  else Tx.learn.stopped

-- | 腕前の文
benchText :: St -> String
benchText s = case s.bench of
  Just b -> Tx.learn.bench (S.num1 b.avgLines) (S.num1 b.avgMoves) (S.percent b.survived)
  Nothing -> Tx.learn.noBench

-- | 学習の様子（知らせの文も）と腕前の2行だけを書き直す（ボタンや入力欄は作り直さない。押している途中や打っている途中で入れ替わらないように）
refresh :: Effect Unit
refresh = do
  s <- Ref.read st
  toMaybe <$> D.byIdN "learnStatus" >>= \m -> for_ m (flip D.setHtml (statusText s))
  toMaybe <$> D.byIdN "learnBench" >>= \m -> for_ m (flip D.setHtml (benchText s))

-- | 学習の画面を開くとき：前に開いたときの、2回押しのボタンの確認待ち（ask）を取り消して、中身を作る
opened :: Effect Unit
opened = Ref.modify_ (_ { ask = "" }) st *> render

-- | 画面を作り直したあとにすること（onRender で決める）
afterRender :: Ref.Ref (Effect Unit)
afterRender = unsafePerformEffect (Ref.new (pure unit))

-- | 学習の画面を作り直すたびに f もする（Blk.Transfer の重みの欄を、保存枠に合わせる）
onRender :: Effect Unit -> Effect Unit
onRender f = Ref.write f afterRender

-- | メニューの「ニューラルネットCPUの学習」の中身を作り直す
render :: Effect Unit
render = do
  ais <- loadAIs
  Ref.modify_ (_ { ais = ais }) st
  s <- Ref.read st
  on <- if s.running then pure s.wasOnline else Ref.read N.learnOn -- 学習中は止めているので、終わったら戻す値を出す
  curW <- N.current
  join (Ref.read afterRender)
  toMaybe <$> D.byIdN "netUse" >>= traverse_ (flip D.setHtml (netHtml s curW on))
  box <- toMaybe <$> D.byIdN "learnBody"
  for_ box \e -> do
    -- 上から：様子と腕前、始める／止める、人数・並列の数、学習する重みと保存先、画面の点灯、遊びながら学習、
    -- 重みの保存枠とファイル（slotsHtml）、腕前を測る・乱数から作り直す
    D.setHtml e $
      -- 様子と腕前（学習中は、ここだけ refresh が書き直す）
      "<p class=\"record\" id=\"learnStatus\">" <> statusText s <> "</p>"
        <> "<p class=\"record sub\" id=\"learnBench\">" <> benchText s <> "</p>"
        -- 始める・止める（止めている途中は押せない）
        <> "<div class=\"actions\">"
        <> (if s.running then learnBtn "stop" (attr "class" "main" <> disabledIf s.stopping) Tx.learn.stop else learnBtn "start" (attr "class" "main") Tx.learn.start)
        <> "</div>"
        -- 学習の条件：人数・並列の数（0 は自動）。学習中は変えられない
        <> field "players" Tx.learn.players "seg"
          (A.foldMap (\n -> learnBtn ("players:" <> show n) (pressed (s.players == n) <> disabledIf s.running) (Tx.common.people n)) (A.range 1 maxPlayers))
        <> foesHtml s
        <> field "method" Tx.learn.method "seg"
          (A.foldMap (\v -> learnBtn ("method:" <> v) (pressed (s.method == v) <> disabledIf s.running) (methodName v)) methods)
        <> field "par" Tx.learn.par "seg"
          (A.foldMap (\n -> learnBtn ("par:" <> show n) (pressed (s.par == n) <> disabledIf s.running) (if n == 0 then Tx.learn.auto else show n)) (A.range 0 maxWorkers))
        -- どの重みから学習するか、結果をどこへ書くか
        <> field "target" Tx.learn.target "chips"
          (targetChip s targetCurrent Tx.learn.current <> fold (A.mapWithIndex (\i sl -> targetChip s i sl.name) s.slots))
        <> field "dest" Tx.learn.dest "chips"
          ( destChip s destSame Tx.learn.same <> destChip s destCurrent Tx.learn.current
              <> fold (A.mapWithIndex (\i sl -> destChip s i sl.name) s.slots) <> destChip s destNew Tx.learn.newSlot )
        -- オン・オフの設定
        <> field "awake" Tx.learn.awake "seg" (onOff "awake" s.awake)
        <> slotsHtml s
        -- 腕前を測る・乱数から作り直す（2回押し）と、学習したゲームの合計
        <> "<div class=\"chips\">"
        <> learnBtn "bench" (attr "class" "chip all" <> disabledIf s.running) Tx.learn.measure
        <> askBtn s "random" "chip all" s.running Tx.learn.randomize Tx.learn.reallyRandomize
        <> "</div><p class=\"hint\">" <> Tx.learn.total s.total <> "</p>"
    -- 打っていた文字を戻す（画面を作り直すと、欄が空になる）
    toMaybe <$> D.byIdN "slotName" >>= traverse_ (flip D.setValue s.slotName)
    toMaybe <$> D.byIdN "b64Box" >>= traverse_ (flip D.setValue s.b64)

-- | 「割り当て候補」と「対戦相手」の欄（1人なら出さない）。対戦相手は P2 から人数ぶんの折りたたみで、選ぶと閉じる
foesHtml :: St -> String
foesHtml s
  | s.players < 2 = ""
  | otherwise =
      field "pool" (Tx.learn.pool (A.length picked) foePoolMax) "chips"
        ( A.foldMap (\c -> let on = A.elem c.id picked in learnBtn ("pool:" <> c.id) (attr "class" "chip" <> pressed on <> disabledIf (s.running || (not on && A.length picked >= foePoolMax))) (D.esc c.name)) (foeChoices s) )
        <> field "foes" Tx.learn.foes "foes" (A.foldMap row (A.range 0 (s.players - 2)))
      where
      picked = candidates s
      choices = [ { id: foeRandom, name: Tx.learn.foeRandom } ] <> foeChoices s
      row i =
        let
          now = foeAt s i
          name = maybe "" _.name (A.find (\c -> c.id == now) choices)
        in
          "<div class=\"foerow\"><details class=\"fold foe\"><summary>P" <> show (i + 2) <> Tx.common.colon <> D.esc name <> "</summary><div class=\"chips\">"
            <> A.foldMap (\c -> slotChip s ("foe:" <> show i <> ":" <> c.id) (now == c.id) c.name) choices
            <> "</div></details>" <> learnToggle i <> "</div>"
      -- 席の右の「学習」釦。「自分と同じ」と CPU は変えられない
      learnToggle i =
        let
          fixedKind = case seatKind s i of
            Fixed Same -> true
            Fixed (Cpu _) -> true
            _ -> false
        in
          learnBtn ("seatlearn:" <> show i) (attr "class" "chip seatlearn" <> pressed (seatLearns s i) <> disabledIf (s.running || fixedKind)) Tx.learn.seatLearn

-- | CPU の調整画面に出す、全 CPU に共通のニューラルネットの項目：使う重みと、遊びながら学習
netHtml :: St -> Array Number -> Boolean -> String
netHtml s cur on =
  "<h3>" <> Tx.learn.netHeading <> "</h3>"
    <> item "use" Tx.learn.use "chips" (useChips s cur)
    <> item "online" Tx.learn.online "seg" (onOff "online" on)
  where
  -- 説明は、ほかの項目と同じく「？」の吹き出し
  item key title box inner =
    "<div class=\"param\"><span class=\"pname\"><label><b>" <> title <> "</b></label><details class=\"tip\" name=\"tip\"><summary aria-label=\"" <> Tx.menu.tipLabel title <> "\">" <> Tx.menu.tipMark <> "</summary></details></span>"
      <> "<div class=\"" <> box <> "\">" <> inner <> "</div><small class=\"bub\">" <> Str.joinWith "<br>" (fromMaybe [] (lookup key Tx.learnTips)) <> "</small></div>"

-- | 使う重みの選択：最初の重みと保存枠。今の重みと同じものに印が付く（2回押しで切り替わる）
useChips :: St -> Array Number -> String
useChips s cur =
  slotChip s "initial" (cur == initial) (askLabel s "initial" Tx.learn.initial Tx.learn.reallyInitial)
    <> fold (A.mapWithIndex (\i sl -> let a = "slot-load:" <> show i in slotChip s a (sl.w == cur) (askLabel s a sl.name Tx.learn.reallyUse)) s.slots)

-- | 打っている途中の名前と base64 の欄の文字を覚える（欄の文字が変わるたびに呼ぶ）
keepTyped :: Effect Unit
keepTyped = do
  name <- typedIn "slotName"
  b64 <- typedIn "b64Box"
  Ref.modify_ (\s -> s { slotName = fromMaybe s.slotName name, b64 = fromMaybe s.b64 b64 }) st

-- | id の欄に打ってある文字（欄が出ていなければ Nothing）
typedIn :: String -> Effect (Maybe String)
typedIn id = toMaybe <$> D.byIdN id >>= traverse D.getValue

-- | 読み込んだ重みに付ける名前（名前が書いていなければ d）
nameOr :: String -> String -> String
nameOr d name = if Str.trim name == "" then d else name

-- | 学習の画面のボタン。a は data-learn の値（action が受け取る）、more はほかの属性
learnBtn :: String -> String -> String -> String
learnBtn a more label = button (attr "data-learn" a <> more) label

-- | オン・オフの2つのボタン（data-learn は「kind:on」「kind:off」）
onOff :: String -> Boolean -> String
onOff kind on = learnBtn (kind <> ":on") (pressed on) Tx.common.on <> learnBtn (kind <> ":off") (pressed (not on)) Tx.common.off

-- | 項目の名前と、その説明の箇条書き（いつも出しておく）。key は learnTips の id
lab :: String -> String -> String
lab key title = "<span class=\"llabel\">" <> title <> "</span><ul class=\"ldesc\">" <> A.foldMap (\line -> "<li>" <> line <> "</li>") (fromMaybe [] (lookup key Tx.learnTips)) <> "</ul>"

-- | 項目の名前と説明の下に、ボタンを並べた欄（box は並べ方の class：seg か chips）
field :: String -> String -> String -> String -> String
field key title box inner = "<div class=\"field\">" <> lab key title <> "<div class=\"" <> box <> "\">" <> inner <> "</div></div>"

-- | 重みや保存先を選ぶボタン（学習中は押せない。枠の名前には打った文字が入るので D.esc する）
slotChip :: St -> String -> Boolean -> String -> String
slotChip s a on name = learnBtn a (attr "class" "chip" <> pressed on <> disabledIf s.running) (D.esc name)

-- | 2回押しで確かめるボタンの文字：ふだん（normal）と、1回押したあと（really）
askLabel :: St -> String -> String -> String -> String
askLabel s a normal really = if s.ask == a then really else normal

-- | 2回押しで確かめるボタン（cls：class、off：押せないか）。1回押したあとは、選んだときの見た目（太字。種類によっては強調色）になって、文字が変わる
askBtn :: St -> String -> String -> Boolean -> String -> String -> String
askBtn s a cls off normal really =
  learnBtn a (attr "class" cls <> disabledIf off <> (if s.ask == a then pressed true else "")) (askLabel s a normal really)

-- | 「結果の保存先」の選択ボタン（i は destSame・destCurrent・destNew か、枠の番号）
destChip :: St -> Int -> String -> String
destChip s i name = slotChip s ("dest:" <> show i) (s.dest == i) name

-- | 「学習する重み」の選択ボタン（i が負なら「今の重み」）
targetChip :: St -> Int -> String -> String
targetChip s i name = slotChip s ("target:" <> show i) (if i < 0 then isNothing s.target else s.target == Just i) name

-- | できなかったことの文（at の欄に出すものだけ。なければ空）
errHtml :: St -> String -> String
errHtml s at = if s.err.at == at then "<p class=\"hint warn\" role=\"alert\">" <> s.err.text <> "</p>" else ""

-- | 「重みの保存」「ファイル」の部分の HTML（保存枠の一覧つき）
slotsHtml :: St -> String
slotsHtml s =
  -- 重みの保存：名前の欄、保存先（新しい枠か、上書きする枠）、保存のボタン
  "<div class=\"field\">" <> lab "save" (Tx.learn.saveTitle (A.length s.slots) slotMax)
    <> "<input type=\"text\" id=\"slotName\" class=\"slotname\" maxlength=\"" <> show slotNameMax <> "\" placeholder=\"" <> Tx.learn.namePlaceholder <> "\" aria-label=\"" <> Tx.learn.nameLabel <> "\">"
    <> "<div class=\"chips\">"
    <> saveChip saveToNew Tx.learn.emptySlot
    <> fold (A.mapWithIndex (\i sl -> saveChip i sl.name) s.slots)
    <> "</div>"
    <> "<div class=\"actions\">" <> learnBtn "slot-save" (attr "class" "main") Tx.learn.saveCurrent <> "</div>"
    <> errHtml s errSave
    <> "</div>"
    -- ファイル：形式を選ぶボタンと、書き出し・読み込み
    <> "<div class=\"field\">" <> lab "file" Tx.learn.file <> "<div class=\"seg\">"
    <> A.foldMap (\f -> learnBtn ("fmt:" <> f.id) (pressed (s.fmt == f.id)) f.name) formats
    <> "</div><div class=\"chips\">"
    <> learnBtn "export:cur" (attr "class" "chip all") Tx.learn.writeFile
    <> learnBtn "import" (attr "class" "chip all" <> disabledIf s.running) Tx.learn.readFile
    -- base64 のときだけ、文字を貼り付ける欄と、コピー・貼り付けのボタン
    <> (if s.fmt == "base64" then
          "</div><textarea id=\"b64Box\" class=\"b64box\" rows=\"4\" spellcheck=\"false\" placeholder=\"" <> Tx.learn.b64Placeholder <> "\" aria-label=\"" <> Tx.learn.b64Label <> "\"></textarea>"
            <> "<div class=\"chips\">" <> learnBtn "b64:copy" (attr "class" "chip all") Tx.learn.copy
            <> learnBtn "b64:import" (attr "class" "chip all" <> disabledIf s.running) Tx.learn.paste
        else "")
    <> "</div>"
    <> errHtml s errFile
    <> "</div>"
    -- 保存枠の一覧
    <> (if A.null s.slots then "<p class=\"hint\">" <> Tx.learn.noSlots <> "</p>" else "<ul class=\"slots\">" <> fold (A.mapWithIndex row s.slots) <> "</ul>")
  where
  -- 「今の重みを保存」の保存先のボタン（学習中は新しい枠だけ選べる）
  saveChip i label =
    learnBtn ("saveto:" <> show i) (attr "class" "chip" <> pressed (s.saveTo == i) <> disabledIf (s.running && i >= 0)) (D.esc label)
  -- 保存枠1つの行：名前・書き出し・消す（2回押しで消える。学習の書き込み先は消せない）
  row i sl =
    "<li><span class=\"sn\">" <> D.esc sl.name <> "</span>"
      <> learnBtn ("export:" <> show i) (attr "class" "chip") Tx.learn.writeSlot
      <> askBtn s ("slot-del:" <> show i) "chip" (writing s i) Tx.learn.delete Tx.learn.reallyDelete
      <> "</li>"

-- | 新しい枠を先頭に足す（足せるかは、呼ぶ前に isFull で見る）
addSlot :: Slot -> St -> St
addSlot sl s = renumber (\k -> Just (k + 1)) s { slots = A.cons sl s.slots }

-- | i 番目の枠を消す
dropSlot :: Int -> St -> St
dropSlot i s = renumber gone s { slots = fromMaybe s.slots (A.deleteAt i s.slots) }
  where
  gone k = case compare k i of
    LT -> Just k
    EQ -> Nothing
    GT -> Just (k - 1)

-- | 枠を足したり消したりすると、ほかの枠の番号がずれる。選んでいる枠の番号を全部合わせる（合わせないと、別の枠に書き込んでしまう）。
-- | f：前の番号から新しい番号（消えた枠は Nothing。選んでいたら、初めの選び方に戻す）。番号の付いた確認待ち（ask）も、別の枠を指してしまうので取り消す
renumber :: (Int -> Maybe Int) -> St -> St
renumber f s = s
  { target = s.target >>= f, outTo = s.outTo >>= f, extras = map (map (_ >>= f)) s.extras, dest = move destSame s.dest, saveTo = move saveToNew s.saveTo, ask = "" }
  where
  -- 負の数は、枠ではない選び方（destNew など）
  move other k = if k < 0 then k else fromMaybe other (f k)

-- | 新しい枠を足せないか（slotMax 個まで）
isFull :: St -> Boolean
isFull s = A.length s.slots >= slotMax

-- | i 番目の枠に、いま学習の結果を書き込んでいるか
writing :: St -> Int -> Boolean
writing s i = s.running && (s.outTo == Just i || A.elem (Just (Just i)) s.extras)

-- | 「今の重みを保存」で選んだ、上書きする枠（「新しい枠」のときと、学習中は Nothing）
overwriting :: St -> Maybe Slot
overwriting s = if s.running then Nothing else A.index s.slots s.saveTo

-- | 重みを保存枠に入れる：「今の重みを保存」で選んだ枠（saveTo）に上書きするか、新しい枠を先頭に足す。学習中はいつも新しい枠にする。
-- | 枠がいっぱいのときや、端末の空きが足りなくて保存できないときは、何も変えずに、そのことを at の欄に出す。戻り値は、入れられたか。
-- | keepName：上書きのとき名前を変えない、done：新しい枠に入れたときの知らせ
putSlot :: { at :: String, name :: String, keepName :: Boolean, w :: Array Number, done :: String } -> Effect Boolean
putSlot p = do
  s <- Ref.read st
  now <- D.dateNow
  let entry = { name: clipName p.name, t: now, w: p.w }
  case overwriting s of
    -- 選んだ枠に上書き
    Just old -> do
      let slots = fromMaybe s.slots (A.updateAt s.saveTo (if p.keepName then entry { name = old.name } else entry) s.slots)
      change (_ { slots = slots, ask = "", msg = Tx.learn.overwritten })
    Nothing
      | isFull s -> cannot p.at (Tx.learn.full slotMax) *> pure false
      | otherwise -> change (addSlot entry >>> (_ { saveTo = saveToNew, msg = p.done }))
  where
  -- f で変えた状態を保存してみて、できたときだけ画面の状態にも反映する
  change f = do
    s <- f <$> Ref.read st
    ok <- saveSlots s.slots
    if ok then Ref.write s st else cannot p.at Tx.learn.noRoom
    pure ok

-- | 読み込んだファイル名の拡張子を外す（保存枠の名前にする）
stripExt :: String -> String
stripExt f = fromMaybe f (Str.stripSuffix (Str.Pattern extensions.json) f <|> Str.stripSuffix (Str.Pattern extensions.base64) f <|> Str.stripSuffix (Str.Pattern extensions.safetensors) f)

-- | 書き出すファイル名（ext は extensions の値）
fileName :: Number -> String -> String
fileName t ext = filePrefix <> D.fileStamp t <> ext

-- | 重みをファイルに書き出す（fmt は formats の id）
writeFile :: String -> Number -> String -> Array Number -> Effect Unit
writeFile fmt t name w
  | fmt == "base64" = D.downloadText revokeMs (fileName t extensions.base64) (toBase64 (toSafetensors name w))
  | fmt == "safetensors" = D.downloadBytes revokeMs (fileName t extensions.safetensors) (toSafetensors name w)
  | otherwise = D.downloadText revokeMs (fileName t extensions.json) (toFile name w)

-- | 保存枠の一覧を端末（localStorage の blk-netslots）に保存して、できたかを返す（空きが足りないと false）
saveSlots :: Array Slot -> Effect Boolean
saveSlots = D.storeTry "netslots"

-- | 学習の条件（おじゃまの遅れは、1手を learnConfig.moveMs として手数に直す）
configOf :: Int -> TrainSettings -> T.Config
configOf players ts =
  T.defaultConfig
    { cols = ts.cols, rows = ts.rows, pieces = ts.pieces, pentoRatio = ts.pentoRatio, comboRate = ts.comboRate
    , players = players, delay = max 0 (round (ts.delayMs / learnConfig.moveMs)), eps = learnConfig.eps }

-- | ワーカーを用意する（なければ作る。broken で捨てたあとも、ここで作り直す。並列の数は選んだ数、「自動」なら使える処理の数 − 1 で 1〜maxWorkers）。作れない環境では空
poolOf :: Effect (Array D.Worker)
poolOf = do
  s <- Ref.read st
  found <- D.cores
  let
    -- 並列の数が「自動」なら、処理の数から画面を動かすぶんの1つを残す（上限 maxWorkers）。
    -- 処理の数が分からないブラウザでは fallbackCores とみなす
    c = if found > 0 then found else fallbackCores
    n = if s.par > 0 then s.par else max 1 (min maxWorkers (c - 1))
  if A.length s.workers == n then pure s.workers
  else do
    -- 数が変わったときは作り直す（動いていないときだけ呼ばれる）
    for_ s.workers D.terminate
    ws <- A.catMaybes <$> traverse (const (toMaybe <$> D.newTrainWorker)) (A.range 1 n)
    for_ (A.mapWithIndex Tuple ws) \(Tuple i w) -> D.onMsg w (onWorker i) broken
    Ref.modify_ (_ { workers = ws }) st
    pure ws

-- | ワーカーからの知らせ。type は progress（学習中の1秒ごと）・stopped（止めた）・bench（腕前の測定結果）。
-- | progress と stopped の nets・games・moves は、そのワーカーが学習した重みと、今回の学習で遊んだ数。avg○○・win1 は最近の平均と P1 の勝率。
-- | bench では、nets が測った重み、games が測ったゲーム数、avg○○・survived が結果（種類ごとに、要る項目だけが入る）
type Msg = { type :: String, nets :: Array (Array Number), games :: Int, moves :: Int, avgMoves :: Number, avgLines :: Number, win1 :: Number, survived :: Number }

-- | i 番目のワーカーからの知らせを、種類ごとに処理する（progress は gather、stopped は全員そろったら finish）
onWorker :: Int -> Msg -> Effect Unit
onWorker i m = do
  case m.type of
    -- 学習の途中の知らせ。止めている途中（stopped が届き始めたあと）に来たものは使わない
    "progress" -> do
      s <- Ref.read st
      when (s.running && A.null s.stops) (gather i m)
    -- 止まった知らせ（最後の重みつき）。全部のワーカーのぶんがそろったら締める
    "stopped" -> do
      s <- Ref.read st
      let stops = A.snoc s.stops m
      Ref.modify_ (_ { stops = stops }) st
      when (A.length stops >= A.length s.workers) (finish stops)
    -- 腕前の結果
    "bench" -> do
      s0 <- Ref.read st
      cur <- targetWeights s0
      -- 測っている間に別の重みを選んでいたら、前の重みの結果は出さない（学習中は、始めと途中の重みを測っていて、どれも出す）
      let
        w = fromMaybe [] (A.head m.nets)
        shown = s0.running || w == cur
      Ref.modify_ (\s -> s { bench = if shown then Just { w, avgLines: m.avgLines, avgMoves: m.avgMoves, survived: m.survived } else s.bench, msg = if s.msg == Tx.learn.measuring then "" else s.msg }) st
      refresh -- 学習中にも来るので、画面は作り直さない（名前を打っている欄から外れてしまう）
    _ -> pure unit

-- | 並列のワーカーの重みを平均する。各ワーカーは別々に学習した重みを持ち、平均して配り直すことで1本の重みに合わせる（同じ形の配列を前提）
averageW :: Array (Array Number) -> Array Number
averageW ws = case A.uncons ws of
  Nothing -> []
  Just { head, tail } ->
    let n = toNumber (1 + A.length tail)
    in A.mapWithIndex (\k x -> (x + sum (map (\w -> fromMaybe 0.0 (A.index w k)) tail)) / n) head

-- | 全部のワーカーの知らせの重みを、並びの番号ごとに平均する
averageNets :: Array Msg -> Array (Array Number)
averageNets ms = A.mapWithIndex (\n _ -> averageW (A.mapMaybe (\m -> A.index m.nets n) ms)) (fromMaybe [] (_.nets <$> A.head ms))

-- | 知らせの数字の平均
mean :: (Msg -> Number) -> Array Msg -> Number
mean f ms = sum (map f ms) / toNumber (max 1 (A.length ms))

-- | 全部のワーカーの知らせがそろったら、重みを平均して配り直し、数字をまとめて表に出す
-- | （学習中の1秒ごとの知らせでは作り直さない。名前を打っている途中の入力欄が消えないように）
gather :: Int -> Msg -> Effect Unit
gather i m = do
  s0 <- Ref.read st
  let
    -- 届いた知らせを、ワーカーの番号の所に入れる（ワーカーの数が変わっていたら、入れ物を作り直す）
    n = A.length s0.workers
    padded = if A.length s0.reports == n then s0.reports else A.replicate n Nothing
    reports = fromMaybe padded (A.updateAt i (Just m) padded)
  -- 全部のワーカーから届くまでは、ためておくだけ
  if A.all isJust reports then do
    let ms = A.catMaybes reports
        avg = averageNets ms
        games = sum (map _.games ms)
    -- 平均した重みを今の重みにして、全部のワーカーに配り直す
    putWeights avg
    for_ s0.workers \w -> D.postMsg w { cmd: "setw", nets: avg }
    now <- D.perfNow
    Ref.modify_ (_ { reports = A.replicate n Nothing, games = games, moves = sum (map _.moves ms), avgMoves = mean _.avgMoves ms, avgLines = mean _.avgLines ms, win1 = mean _.win1 ms, total = s0.total + (games - s0.games) }) st
    -- autoSaveMs ごとに保存（ページを閉じても続きから）
    when (now - s0.lastSave > autoSaveMs) do
      Ref.modify_ (_ { lastSave = now }) st
      save
    refresh
  else Ref.modify_ (_ { reports = reports }) st

-- | 「止める」で全部のワーカーが止まったら、最後の重みを平均して入れ、学習を終わりにする（ended）
finish :: Array Msg -> Effect Unit
finish ms = do
  putWeights (averageNets ms)
  let games = sum (map _.games ms)
  ended games (Tx.learn.trained games)

-- | 学習の終わりの片づけ（止めたときの finish と、ワーカーが動かないときの broken が使う）：重みと数を保存し、text を出す
-- | （保存枠を保存できなければ、代わりにそのことを出す）。games は今回の学習で遊んだ数。重みは、呼ぶ前に putWeights で入れておく
ended :: Int -> String -> Effect Unit
ended games text = do
  Ref.modify_ (\s -> s { running = false, stopping = false, outTo = Nothing, extras = [], reports = [], stops = [], total = s.total + (games - s.games), games = games, msg = text }) st
  restoreOnline
  D.setWake false
  save
  ok <- Ref.read st >>= \s -> saveSlots s.slots -- 書き戻し先が保存した重みのときも残す
  unless ok (cannot errSave Tx.learn.noRoom)
  render

-- | ワーカーを読み込めなかったり、中でエラーが起きたりしたとき（1つでも）：知らせがそろわず「学習中」のまま止められなくなるので、
-- | ワーカーを全部捨てて終わりにする。重みは、gather が最後に平均したところまで残る（まだ1回もそろっていなければ、始める前のまま）。
-- | 腕前を測っているだけなら、知らせの文を替える
broken :: Effect Unit
broken = do
  s <- Ref.read st
  for_ s.workers D.terminate
  Ref.modify_ (_ { workers = [] }) st
  if s.running then ended s.games Tx.learn.broken
  else when (s.msg == Tx.learn.measuring) (tell Tx.learn.broken *> render)

-- | 学習中は遊びながらの学習を止めている（重みを取り合わないように）。終わったら元に戻す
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
  Ref.modify_ (_ { err = noErr }) st -- 次のボタンを押したら、できなかったことの文は消す
  ais <- loadAIs
  Ref.modify_ (_ { ais = ais }) st
  s <- Ref.read st
  Ref.modify_ (_ { ask = "" }) st -- 確認は、続けて押したときだけ有効（1回目なら、下でまた立てる）
  -- idle：学習中は受け付けない操作に付ける（使っている重みや、学習の条件が変わるため）
  let idle = unless s.running
  case a of
    _ | Just v <- after "online:" -> do
      -- 学習中は、終わったら戻す値のほうを変える
      if s.running then Ref.modify_ (_ { wasOnline = v == "on" }) st else Ref.write (v == "on") N.learnOn
      D.storeSet "learn" (v == "on")
    _ | Just v <- after "awake:" -> do
      let on = v == "on"
      Ref.modify_ (_ { awake = on }) st
      D.storeSet "learnawake" on
      when s.running (D.setWake on)
    -- 保存と、書き出し（今の重み・保存枠）
    "slot-save" -> saveCurrent s
    "export:cur" -> do
      cur <- N.current
      now <- D.dateNow
      writeFile s.fmt now Tx.learn.current cur
      tell Tx.learn.exportedCurrent
    _ | Just i <- idxOf "export:" -> for_ (A.index s.slots i) \sl -> do
      writeFile s.fmt sl.t sl.name sl.w
      tell (Tx.learn.exported sl.name)
    -- ファイルの形式、base64 のコピー・貼り付け、ファイルの読み込み
    _ | Just v <- after "fmt:" -> do
      let f = fmtOr v
      Ref.modify_ (_ { fmt = f }) st
      D.storeSet "learnfmt" f
    "b64:copy" -> copyWeights
    "b64:import" -> idle pasteWeights
    "import" -> idle importFile
    -- 今の重みを入れ替える・枠を消すボタンは、押し間違えると重みが消えるので、2回目で行う（askFirst）
    _ | Just i <- idxOf "slot-load:" -> idle (for_ (A.index s.slots i) \sl -> askFirst s (Just sl.w) (loadSlot sl))
    -- 学習の結果を書き込んでいる枠は、止めるまで消せない（ボタンも押せなくしてある）
    _ | Just i <- idxOf "slot-del:" -> unless (writing s i) (askFirst s Nothing (deleteSlot i))
    "initial" -> idle $ askFirst s (Just initial) (useInitial *> switched Tx.learn.resetInitial)
    "random" -> idle $ askFirst s Nothing (useRandom *> switched Tx.learn.resetRandom)
    -- 選ぶだけのボタン：保存先・結果の書き込み先・学習する重み（負の数は、枠ではない選び方の印）・並列の数・人数
    _ | Just i <- idxOf "saveto:" -> idle (Ref.modify_ (_ { saveTo = i }) st)
    _ | Just i <- idxOf "dest:" -> idle (Ref.modify_ (_ { dest = i }) st)
    _ | Just i <- idxOf "target:" -> idle (Ref.modify_ (_ { target = if i < 0 then Nothing else Just i, bench = Nothing }) st)
    _ | Just i <- idxOf "par:" -> idle do
      Ref.modify_ (_ { par = parOr i }) st
      D.storeSet "learnpar" (parOr i)
    -- 対戦相手：「foe:席:選択」（席は1桁）
    _ | Just v <- after "foe:", Just i <- fromString (Str.take 1 v) -> idle do
      let foes = map (\k -> if k == i then Str.drop 2 v else foeAt s k) (A.range 0 (maxPlayers - 2))
      Ref.modify_ (_ { foes = foes }) st
      D.storeSet "learnfoes" foes
    -- 候補の入れ外し（上限まで）
    _ | Just v <- after "pool:" -> idle do
      let
        now = candidates s
        pool = if A.elem v now then A.delete v now else A.take foePoolMax (A.snoc now v)
      Ref.modify_ (_ { pool = pool }) st
      D.storeSet "learnpool" pool
    _ | Just v <- after "method:" -> idle do
      Ref.modify_ (_ { method = v }) st
      D.storeSet "learnmethod" v
    -- 席の「学習」釦
    _ | Just i <- idxOf "seatlearn:" -> idle do
      let off = map (\k -> if k == i then seatLearns s k else fromMaybe false (A.index s.off k)) (A.range 0 (maxPlayers - 2))
      Ref.modify_ (_ { off = off }) st
      D.storeSet "learnoff" off
    _ | Just n <- idxOf "players:" -> idle do
      Ref.modify_ (_ { players = playersOr n }) st
      D.storeSet "learnplayers" (playersOr n)
    -- 始める・止める・腕前を測る
    "start" -> idle (startTraining s ts)
    -- 頼むのは1回だけ（2回頼むと「止めた」の知らせも2回来て、書き戻し先を忘れたあとに、今の重みへ書き込んでいた）
    "stop" -> when (s.running && not s.stopping) do
      Ref.modify_ (_ { stopping = true }) st
      for_ s.workers \w -> D.postMsg w { cmd: "stop" }
    "bench" -> idle (runBench s ts)
    _ -> pure unit
  render
  where
  -- 続けて2回押したときだけ go をする（1回目は、確認待ちにするだけ）。next：go のあとの重み（今と同じなら、消えるものが無いので聞かない）
  askFirst s next go = do
    cur <- N.current
    if s.ask == a || next == Just cur then go else Ref.modify_ (_ { ask = a }) st
  -- 「種類:値」の値を読む（after：文字のまま、idxOf：番号として）。種類が違えば Nothing
  after pre = Str.stripPrefix (Str.Pattern pre) a
  idxOf pre = after pre >>= fromString

-- | 「今の重みを保存」：名前は、打ってあればそれと日時、空なら日時と学習したゲーム数・腕前。
-- | 腕前は、今の重みそのものを測ってあるときだけ付ける（別の重みを測った数字は付けない）
saveCurrent :: St -> Effect Unit
saveCurrent s = do
  typed <- fromMaybe "" <$> typedIn "slotName"
  now <- D.dateNow
  cur <- N.current
  let
    -- 腕前は、測った重みが今の重みと同じときだけ、名前に入れる
    lines = case s.bench of
      Just b | b.w == cur -> Tx.learn.autoLines (S.num1 b.avgLines)
      _ -> ""
    auto = Tx.learn.autoName (fmtDate now) s.total lines
    name = if Str.trim typed == "" then auto else Tx.learn.namedAt (Str.trim typed) (fmtDate now)
  -- 上書きのとき、名前を打っていなければ、枠の元の名前のままにする（keepName）
  ok <- putSlot { at: errSave, name, keepName: Str.trim typed == "", w: N.copyOf cur, done: Tx.learn.saved }
  -- 保存できたら、打っていた名前の欄を空にする
  when ok (Ref.modify_ (_ { slotName = "" }) st)

-- | 今の重みを base64 の文字にして、欄に出してコピーする（コピーできたかはあとで分かるので、分かったときに知らせを出して render する）
copyWeights :: Effect Unit
copyWeights = do
  cur <- N.current
  let text = toBase64 (toSafetensors Tx.learn.current cur)
  Ref.modify_ (_ { b64 = text }) st
  D.copyText text \ok -> do
    if ok then tell (Tx.learn.copied (Str.length text))
    else cannot errFile Tx.learn.copyFailed
    render

-- | 画面の上の知らせを text にする（出すには、このあと render）
tell :: String -> Effect Unit
tell text = Ref.modify_ (_ { msg = text }) st

-- | できなかったことを、画面の上と、押したボタンの欄（at）に出す
cannot :: String -> String -> Effect Unit
cannot at text = Ref.modify_ (_ { msg = text, err = { at, text } }) st

-- | 欄に貼り付けた base64 の文字を読み込んで、保存枠に入れる（今の重みは変わらない）
pasteWeights :: Effect Unit
pasteWeights = do
  typed <- fromMaybe "" <$> typedIn "b64Box"
  case fromBase64Text typed of
    Just r -> do
      ok <- putSlot { at: errFile, name: nameOr Tx.learn.pastedName r.name, keepName: false, w: r.w, done: Tx.learn.pasted }
      when ok (Ref.modify_ (_ { b64 = "" }) st)
    Nothing -> cannot errFile Tx.learn.badText

-- | ファイルを選んで読み込み、保存枠に入れる（ファイルを選ぶのはあとになるので、読めたか読めなかったかが分かったときに render する）
importFile :: Effect Unit
importFile = do
  s <- Ref.read st
  -- 入れる枠がないときは、ファイルを選ぶ前に知らせる
  if isNothing (overwriting s) && isFull s then cannot errFile (Tx.learn.full slotMax)
  else D.pickBytes acceptFiles \fname bytes -> do
    case fromBytes bytes of
      Just r -> void (putSlot { at: errFile, name: nameOr (stripExt fname) r.name, keepName: false, w: r.w, done: Tx.learn.loaded })
      Nothing -> cannot errFile Tx.learn.badFile
    render

-- | 保存枠の重みを、今の重みにする
loadSlot :: Slot -> Effect Unit
loadSlot sl = do
  ok <- N.replace sl.w
  when ok (switched (Tx.learn.using sl.name))

-- | 今の重みを入れ替えたあと：前の重みの腕前を消して、知らせを出し、保存する
switched :: String -> Effect Unit
switched text = do
  Ref.modify_ (_ { bench = Nothing, msg = text }) st
  save

-- | i 番目の保存枠を消す
deleteSlot :: Int -> Effect Unit
deleteSlot i = do
  s <- Ref.modify (dropSlot i >>> (_ { msg = Tx.learn.deleted })) st
  void (saveSlots s.slots)

-- | 画面なしの学習を始める：重みの書き戻し先を決め、ワーカーに start を送る（遊びながらの学習は止める）
startTraining :: St -> TrainSettings -> Effect Unit
startTraining s ts = do
  ws <- poolOf
  let
    fresh = s.dest == destNew
    seats = if s.players < 2 then [] else A.range 0 (s.players - 2)
    chosen = map (foeAt s) seats
    -- 無作為の席があれば、候補の重みも使う
    drawn = if A.elem foeRandom chosen then candidates s else []
    -- 学習する席があるか（無作為の席）と、学習しない無作為の席があるか
    drawnOn = A.any (\i -> foeAt s i == foeRandom && seatLearns s i) seats
    drawnOff = A.any (\i -> foeAt s i == foeRandom && not (seatLearns s i)) seats
    -- 「最初の重み」は書き換えられないので、学習するときは新しい枠にする
    first = A.any (\i -> foeAt s i == foeInitial && seatLearns s i) seats || (drawnOn && A.elem foeInitial drawn)
    adds = (if fresh then 1 else 0) + (if first then 1 else 0)
  -- ワーカーを作れないか、新しい枠を足せないときは、始めずに知らせる
  if A.null ws then tell Tx.learn.noWorker
  else if A.length s.slots + adds > slotMax then tell (Tx.learn.full slotMax)
  else do
    on <- Ref.read N.learnOn
    cur <- targetWeights s
    now <- D.dateNow
    when first do
      -- 時刻は枠を見分けるのに使うので、下の新しい枠とずらす
      let sl = { name: Tx.learn.trainedName (fmtDate now), t: now + 1.0, w: initial }
      -- 次に始めたときは、続きから学習するように、選び方もその枠に変える
      let
        swap id = if id == foeInitial then slotFoe sl else id
        foes = map (\i -> if seatLearns s i then swap (foeAt s i) else foeAt s i) (A.range 0 (maxPlayers - 2))
        pool = if drawnOn then map swap (candidates s) else candidates s
      Ref.modify_ (addSlot sl >>> (_ { foes = foes, pool = pool })) st
      D.storeSet "learnfoes" foes
      D.storeSet "learnpool" pool
    -- 新しく保存：学習元の重みで新しい枠を作り、その枠を学習する。選び方もその枠に変えて、次に始めたときは続きから学習する
    -- （元の重みを選んだままにすると、次は元の重みに上書きしてしまう）
    when fresh do
      Ref.modify_ (addSlot { name: Tx.learn.trainedName (fmtDate now), t: now, w: N.copyOf cur } >>> (_ { target = Just 0, dest = destSame })) st
    -- 枠を足して番号がずれたあとの状態から、書き戻し先を決める
    s1 <- Ref.read st
    curNet <- N.current
    let
      out = outOf s1
      weightsAt (Tuple i _)
        | i == weightNow = N.copyOf curNet
        | i == weightInitial = initial
        | otherwise = maybe [] _.w (A.index s1.slots i)
      -- 相手1つ（learns：その席が学習するか）を学習の条件の形にして list に足し、使う重み（番号と learns）を used に集める。
      -- 学習する席の重みが P1 の書き戻し先と同じなら、P1 と一緒に学習する（0番）。学習しない席は、始めた時の写しで打つ
      step learns { used, list } id
        | id == foeRandom = { used, list: A.snoc list { cpu: null, net: -1, learns } }
        | otherwise = case seatOf s1 id of
            Same -> { used, list: A.snoc list { cpu: null, net: 0, learns } }
            Cpu p -> { used, list: A.snoc list { cpu: notNull p, net: 0, learns: false } }
            Weights i ->
              let
                entry = Tuple i learns
                add net more = { used: more, list: A.snoc list { cpu: null, net, learns } }
              in
                if learns && i == fromMaybe weightNow out then add 0 used
                else case A.elemIndex entry used of
                  Just k -> add (k + 1) used
                  Nothing -> add (A.length used + 1) (A.snoc used entry)
      -- 固定の席と、無作為の席の候補（学習する席用と、しない席用）。「最初の重み」は上で枠に変えたので、選び直した内容を読む
      fixed = A.foldl (\acc i -> step (seatLearns s1 i) acc (foeAt s1 i)) { used: [], list: [] } seats
      pooled = A.foldl (step true) { used: fixed.used, list: [] } (if drawnOn then candidates s1 else [])
      frozen = A.foldl (step false) { used: pooled.used, list: [] } (if drawnOff then candidates s1 else [])
      nets = A.cons (N.copyOf cur) (map weightsAt frozen.used)
      -- 書き戻し先（学習させない重みは、書かない）
      extras = map (\(Tuple i learns) -> if learns then Just (if i == weightNow then Nothing else Just i) else Nothing) frozen.used
    -- 学習中は、遊びながらの学習を止める（元の設定は wasOnline に覚えておき、終わったら戻す）
    Ref.write false N.learnOn
    Ref.modify_
      ( \x -> x
          { outTo = out, extras = extras, running = true, stopping = false, wasOnline = on, msg = ""
          , games = 0, moves = 0, avgMoves = 0.0, avgLines = 0.0, win1 = T.evenRate x.players
          , reports = A.replicate (A.length ws) Nothing, stops = []
          }
      )
      st
    D.setWake s.awake
    -- 全部のワーカーに、同じ重みと条件を渡して始める（腕前をときどき測るのは、最初の1つだけ）
    for_ (A.mapWithIndex Tuple ws) \(Tuple i w) ->
      D.postMsg w { cmd: "start", nets, cfg: (configOf s.players ts) { search = if s.method == methodSearch then searchWidth else 0, replay = if s.method == methodReplay then replayBatch else 0, foes = fixed.list, pool = pooled.list, poolFixed = frozen.list }, periodic: i == 0, k: A.length ws }

-- | 学習の結果を書き戻す枠（Nothing：今の重み）。「結果の保存先」の選び方で決まる
outOf :: St -> Maybe Int
outOf s
  | s.dest == destSame = s.target
  | s.dest == destCurrent = Nothing
  | otherwise = Just s.dest

-- | 「学習する重み」に選んだ重みの腕前を測る（1つのワーカーに頼み、結果は onWorker の bench で受け取る）
runBench :: St -> TrainSettings -> Effect Unit
runBench s ts = do
  ws <- poolOf
  for_ (A.head ws) \w -> do
    cur <- targetWeights s
    D.postMsg w { cmd: "bench", nets: [ N.copyOf cur ], cfg: configOf s.players ts, periodic: false, k: 1 }
    tell Tx.learn.measuring
