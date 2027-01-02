-- | 設定・成績・重みの保存と復元（メニューの「設定・成績・重みの保存と復元」）：設定・成績・重みをファイルか文字にして保存し、この端末や別の端末で復元する。
-- | 前半のファイル・文字での復元は、自動の同期をしない。復元すると、選んだ種類は足し合わせずに入れ替わる。
-- | 中身は localStorage の blk- で始まるもの（Gist のトークンなど Data/Ui の deviceKeys は除く）で、{"format": dataFormat, "v": 1, "data": {名前（blk- を除く）: 値}} の JSON。
-- | このファイルの後半は、Gist を置き場にする手動の送受信と、設定と成績の自動共有（前半の詰め方と入れ替え方を使う）。
module Blk.Transfer (bindTransfer, bindGist, bindSync) where

import Prelude

import Blk.Data.Text as Tx
import Blk.Data.Ui (dataExt, dataFilePrefix, dataFormat, dataVersion, revokeMs, deviceKeys, settingKeys, smallValueLimit, statsKeys, syncBaseKey, weightKeys)
import Blk.Dom as D
import Blk.Learn as Learn
import Blk.Replay as Rp
import Blk.Settings (bindKindChips, chosenKinds, el, onClick, putText, setHide, attr, button, onPick, pressed, putHtml, putPressed)
import Data.Array as A
import Data.Foldable (all, for_, traverse_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Nullable (toMaybe, Nullable, notNull, null)
import Data.String as Str
import Data.Traversable (for)
import Data.Tuple (Tuple(..), fst)
import Effect (Effect)
import Effect.Ref as Ref
import Foreign.Object as O
import Blk.Data.Ui as U
import Blk.Net (fromBase64Text, toBase64, toSafetensors)
import Data.Tuple.Nested ((/\))
import Blk.Menu as Menu
import Blk.Screen (App, inGame)
import Blk.Stats as S
import Control.Alt ((<|>))

-- | 保存してあるもの1つ（名前と値）
type Entry = Tuple String D.Json

-- | 名前から、保存・復元の種類（index.html の data-kind の値）。知らない名前は ""（どの種類にも入れない）
kindOf :: String -> String
kindOf k
  | A.elem k weightKeys = "weights"
  | A.elem k statsKeys || Str.take (Str.length Rp.prefix) k == Rp.prefix = "stats"
  | A.elem k settingKeys = "settings"
  | otherwise = ""

-- | 外から読んだ1つを受け付けるか：知っている名前で、この端末だけのものでなく、大きくなるはずのない値は長すぎない
acceptable :: String -> D.Json -> Boolean
acceptable k v =
  kindOf k /= "" && not (A.elem k deviceKeys)
    && (A.elem k [ "stats", "net", "netslots" ] || Str.take (Str.length Rp.prefix) k == Rp.prefix || Str.length (D.stringify v) <= smallValueLimit)

-- | 今この端末に保存してあるもののうち、kinds の種類のもの
readLocal :: Array String -> Effect (Array Entry)
readLocal kinds = do
  keys <- A.filter (\k -> A.elem (kindOf k) kinds && not (A.elem k deviceKeys)) <$> D.storeKeys ""
  A.catMaybes <$> for keys \k -> map (Tuple k) <$> D.storeGet k

-- | 保存する文字
pack :: Number -> Array Entry -> String
pack now entries = D.stringify { format: dataFormat, v: dataVersion, t: now, data: O.fromFoldable entries }

-- | 読み込んだ文字から、中身を取り出す（形が違う・版が違う・中身が無いときは Nothing）
unpack :: String -> Maybe (Array Entry)
unpack text = do
  j <- toMaybe (D.parseJson (Str.trim text))
  format <- D.field j "format" >>= D.asString
  v <- D.field j "v" >>= D.asNumber
  o <- D.field j "data" >>= D.asObject
  -- 知らない名前やトークンなどは、外から入れさせない
  let entries = A.filter (\(Tuple k x) -> acceptable k x) (O.toUnfoldable o)
  if format == dataFormat && v == toNumber dataVersion && not (A.null entries) then Just entries else Nothing

-- | この端末の kinds の種類を entries に入れ替えて、できたかを返す（空きが足りないときは、元に戻す）。
-- | 保存枠の名前は切り詰めて入れる
replace :: Array String -> Array Entry -> Effect Boolean
replace kinds raw = do
  let entries = raw <#> \(Tuple k v) -> Tuple k (if k == "netslots" then Learn.clipNames v else v)
  old <- readLocal kinds
  -- 自動共有で前にそろえた内容のうち、入れ替えた種類を忘れる。設定は、すべてこの端末で変えたことになる（相手の内容で
  -- 戻らない）。成績は、初めてのときと同じようにまとめる（入れ替えた分を「増えた分」にしない）
  saved <- D.storeGet syncBaseKey
  for_ (saved >>= D.asObject) \base ->
    D.storeSet syncBaseKey (O.filterKeys (\part -> not (A.elem part kinds)) base)
  for_ old (D.storeRemove <<< fst)
  done <- for entries \(Tuple k v) -> D.storeTry k v
  let ok = all identity done
  unless ok do
    for_ entries (D.storeRemove <<< fst)
    for_ old \(Tuple k v) -> D.storeSet k v
    -- 忘れた分も戻す（忘れたままだと、次の共有で、この端末の古い設定がほかの端末に広がる）
    for_ saved (D.storeSet syncBaseKey)
  pure ok

-- | 知らせの文
say :: String -> Effect Unit
say = putText "dataMsg"

-- | 選んである種類のうち、中身 entries にあるもの（復元で入れ替わる種類）
restorable :: Array Entry -> Effect (Array String)
restorable entries = A.filter (\k -> A.any (fst >>> kindOf >>> eq k) entries) <$> chosenKinds "dataKinds"

-- | ボタンを結びつける
bindTransfer :: Effect Unit
bindTransfer = do
  -- 読み込んで、復元するのを待っている中身
  pending <- Ref.new Nothing
  let
    -- pending（読み込んだ中身）→ offer（何が入れ替わるかを出す）→「この端末に復元する」で replace、の順に進む。
    -- 待っている中身について、何が入れ替わるかを出して、復元のボタンを出し入れする
    offer = Ref.read pending >>= case _ of
      Nothing -> setHide "dataApply" true
      Just entries -> do
        found <- restorable entries
        say (if A.null found then Tx.transfer.nothing else Tx.transfer.ready (Str.joinWith Tx.common.dot (map Tx.transfer.kind found)))
        setHide "dataApply" (A.null found)
    -- 貼り付けた文字かファイルの中身を受け取る（この時点では、まだ何も変えない）
    receive text = do
      let got = unpack text
      Ref.write got pending
      offer
      case got of
        Just _ -> el "dataBox" >>= flip D.setValue ""
        Nothing -> say Tx.transfer.bad
    -- 選んである種類の、保存する中身を作って go に渡す
    export go = do
      entries <- chosenKinds "dataKinds" >>= readLocal
      now <- D.dateNow
      if A.null entries then say Tx.transfer.empty else go now (pack now entries)
  -- 種類を選び直すと、待っている中身の知らせも変わる
  bindKindChips "dataKinds" offer
  onClick "dataSave" $ export \now text -> do
    D.downloadText revokeMs (dataFilePrefix <> D.fileStamp now <> dataExt) text
    say Tx.transfer.saved
  -- コピーできないときは、欄に出して、自分で選んでコピーしてもらう
  onClick "dataCopy" $ export \_ text -> D.copyText text \ok ->
    if ok then say (Tx.transfer.copied (Str.length text))
    else do
      el "dataBox" >>= flip D.setValue text
      say Tx.transfer.copyFailed
  onClick "dataPick" (D.pickBytes (dataExt <> ",application/json,text/plain") \_ bytes -> receive (D.decodeText bytes))
  onClick "dataPaste" (el "dataBox" >>= D.getValue >>= receive)
  onClick "dataApply" do
    learning <- Learn.busy
    entries <- fromMaybe [] <$> Ref.read pending
    -- 中身にある種類だけを入れ替える（保存していない種類は、この端末のものを残す）
    found <- restorable entries
    let
      take = A.filter (\e -> A.elem (kindOf (fst e)) found) entries
    -- 学習中は、ワーカーの重みがあとから上書きするので、止めてから
    if learning then say Tx.transfer.learning
    else unless (A.null found) do
      ok <- replace found take
      -- 起動し直して、読み込んだものを使う
      if ok then D.reload else say Tx.transfer.noRoom

-- ===== Gist での送受信 =====
--
-- | Gist での送受信（メニューの「設定・成績・重みの保存と復元」の中の「Gist（GitHub）で送受信・自動共有」。重みの送受信は、学習の画面の下にも同じものを出す）。持ち主の GitHub の非公開の Gist 1つを、端末の間の置き場にする。
-- | ファイルは、目印（marker）、自動共有のもの（後半の「自動共有」）、手動で送る設定と成績（前半の保存と同じ形式）、重み1つにつき1つ（safetensors を base64 にした文字。
-- | 名前は中に入る）。重みは選んで送り、選んで保存枠に受け取り、Gist から消せる。自動共有の通信も、ここの find・put・content を使う。
-- | 使うのは GitHub のトークン（gist の権限）。この端末の localStorage にだけ持ち、GitHub の API のほかには送らない
-- | （保存の中身にも入れない：Data/Ui の deviceKeys）。通信はすべて、あとで答えを受け取る形（k が続き）。
--
-- | 自動共有：設定と成績を、Gist の1つのファイル（syncFile）を通して端末の間でそろえる（重みは含めない）。
-- | 自動共有を入れたとき、起動したとき、画面に戻ったとき、この端末で変わったものがあるとき（syncEvery ごとに見る。ゲーム中はしない）に、
-- | Gist の内容と、この端末の内容と、前にそろえた内容（syncbase）の3つからまとめる。
-- | 端末に書くのは Gist への書き込みができてから（先に書くと、次に同じ分を2回足す）。通信中に変わった分は、その上に足す。
-- | 復元や手動の受け取りで入れ替えた種類は、前にそろえた内容から忘れる（前半の replace）。
-- | 同じ端末のタブどうしは、鍵（syncLock）で1つずつにする。2台がほぼ同時に書くと、先に書いたほうの増えた分が失われることがある

-- | Gist に置くファイルの集まり（名前 → 中身。null は、そのファイルを消す）
type Files = O.Object (Nullable { content :: String })

-- | Gist にある重み1つ（file はファイル名）
type Remote = { file :: String, name :: String, t :: Number, w :: Array Number }

-- | 画面の状態。busy：通信中、ask：2回押しの確認待ちのボタン、send・get：選んである重み、remote：Gist の一覧（まだ見ていなければ Nothing）
type St = { busy :: Boolean, ask :: String, send :: Array String, get :: Array String, remote :: Maybe (Array Remote) }

-- | 知らせの文（どちらの画面にも出す）
gistSay :: String -> Effect Unit
gistSay text = putText "gistMsg" text *> putText "netgMsg" text

-- | 重みの欄がある2か所：中の部品の id の頭と、それが入っている折りたたみの id。
-- | メニューの「設定・成績・重みの保存と復元」と、学習の画面（どちらにも同じ中身を出す）
panes :: Array { pre :: String, fold :: String }
panes = [ { pre: "gist", fold: "dataFold" }, { pre: "netg", fold: "netgFold" } ]

-- | 保存してある GitHub のトークン（無ければ空）
token :: Effect String
token = fromMaybe "" <<< (_ >>= D.asString) <$> D.storeGet U.tokenKey

-- | 通信がうまくいかなかったときの続き（返事の番号。つながらなければ 0）
type Fail = Int -> Effect Unit

-- | 返事の番号に合う、うまくいかなかったことの文（offline：つながらないときの文）
failText :: String -> Int -> String
failText offline status
  | refusedToken status = Tx.gist.badToken
  | status == 0 = offline
  | otherwise = Tx.gist.httpError status

-- | トークンが使えないという返事か
refusedToken :: Int -> Boolean
refusedToken status = status == 401 || status == 403

-- | GitHub の API を呼んで、JSON の返事を k に渡す
api :: String -> String -> String -> Fail -> (D.Json -> Effect Unit) -> Effect Unit
api method path body other k = do
  t <- token
  D.request
    { method, url: U.gistApi <> path, body, ms: U.gistTimeout
    , headers: O.fromFoldable [ Tuple "Authorization" ("Bearer " <> t), Tuple "Accept" "application/vnd.github+json" ]
    }
    \status text -> case toMaybe (D.parseJson text) of
      Just j | status >= 200 && status < 300 -> k j
      _ -> other status

-- | 使う Gist を探して k に渡す（無ければ Nothing）。前に使ったものを覚えていて、消えていたら、目印のファイルで探し直す
find :: Fail -> (Maybe D.Json -> Effect Unit) -> Effect Unit
find other k = do
  asked <- token
  saved <- (_ >>= D.asString) <$> D.storeGet U.gistIdKey
  let forget = D.storeRemove U.gistIdKey *> search asked 1
  case saved of
    Just id -> api "GET" ("/" <> id) "" (\status -> if status == 404 then forget else other status) \g ->
      if own g then k (Just g) else forget
    Nothing -> search asked 1
  where
  search asked page = api "GET" ("?per_page=" <> show U.gistPerPage <> "&page=" <> show page) "" other \j -> do
    let
      gists = fromMaybe [] (D.asArray j)
      mine g = isJust (D.field g "files" >>= \f -> D.field f U.gistMarker) && secret g
      next
        | A.length gists == U.gistPerPage && page < U.gistPages = search asked (page + 1)
        | otherwise = k Nothing
    tryEach asked next (A.mapMaybe (\g -> D.field g "id" >>= D.asString) (A.filter mine gists))
  -- 候補を順に読んで、自分で作った非公開の Gist を使う（フォークかどうかは、1つずつ読まないと分からない）
  tryEach asked next ids = case A.uncons ids of
    Nothing -> next
    Just { head: id, tail } -> do
      -- 返事を待つ間にトークンが入れ替わっていたら、見つけたのは前の持ち主の Gist：覚えずに、今のトークンで探し直す
      now <- token
      if now /= asked then find other k
      else api "GET" ("/" <> id) "" other \g ->
        if not (own g) then tryEach asked next tail
        else do
          current <- token
          if current /= asked then find other k
          else do
            D.storeSet U.gistIdKey id
            k (Just g)
  -- 非公開か
  secret g = (D.field g "public" >>= D.asBool) == Just false
  -- 置き場にしてよいか：非公開で、ほかの人の Gist のフォークでない（公開やフォークに書くと、成績などが人に読まれる）
  own g = secret g && isNothing (D.field g "fork_of" >>= D.asObject)

-- | Gist のファイルを書き換える（Gist がまだ無ければ、非公開で作る）。
-- | 自動共有と手動の送信（別のタブも）が同時に作ると Gist が2つでき、端末ごとに別のものを使いかねないので、
-- | 作るときは鍵を取り、順番が来たらもう一度探す
put :: Files -> Fail -> Effect Unit -> Effect Unit
put files other k = find other case _ of
  Just g -> update g other k
  Nothing -> D.withLock U.gistLock true \release -> do
    let failed status = release *> other status
    find failed case _ of
      Just g -> update g failed (release *> k)
      Nothing -> do
        asked <- token
        api "POST" "" (D.stringify { description: Tx.gist.description, public: false, files: O.insert U.gistMarker (notNull { content: Tx.gist.marker }) files }) failed \j -> do
          -- 作っている間にトークンが入れ替わっていたら、作った Gist は前の持ち主のものなので覚えない
          now <- token
          when (now == asked) (traverse_ (D.storeSet U.gistIdKey) (D.field j "id" >>= D.asString))
          release
          k
  where
  update g no ok = api "PATCH" ("/" <> fromMaybe "" (D.field g "id" >>= D.asString)) (D.stringify { files }) no \_ -> ok

-- | Gist g の name のファイルの中身を k に渡す（無ければ Nothing）。大きいファイルは返事で省かれるので、元の場所から読み直す
content :: D.Json -> String -> Fail -> (Maybe String -> Effect Unit) -> Effect Unit
content g name other k = case D.field g "files" >>= \f -> D.field f name of
  Nothing -> k Nothing
  Just f
    | (D.field f "truncated" >>= D.asBool) == Just true -> case D.field f "raw_url" >>= D.asString of
        -- トークンは付けない。行き先は GitHub の生のファイルの場所だけ
        Just url | Str.take (Str.length U.gistRaw) url == U.gistRaw ->
          D.request { method: "GET", url, body: "", ms: U.gistTimeout, headers: O.empty } \status text ->
            if status == 200 then k (Just text) else other status
        _ -> k Nothing
    | otherwise -> k (D.field f "content" >>= D.asString)

-- ===== 重みのファイル =====

-- | 重みを置くファイルの名前。t は保存枠を保存した時刻で、同じ枠を送り直すと同じファイルになる。
-- | 今の重みは保存した時刻が無いので送った時刻にする（送るたびに別のファイルになる）
weightFile :: Number -> String
weightFile t = U.gistWeightPrefix <> D.stringify t <> U.gistWeightExt

-- | ファイル名から、重みを保存した時刻を読む（重みのファイルでなければ Nothing）
timeOf :: String -> Maybe Number
timeOf n = Str.stripPrefix (Str.Pattern U.gistWeightPrefix) n >>= Str.stripSuffix (Str.Pattern U.gistWeightExt) >>= (D.parseJson >>> toMaybe) >>= D.asNumber

-- | Gist g の重みのファイルを1つずつ順に読んで、新しい順の一覧を k に渡す（中身が読めないファイルは飛ばす）
readWeights :: D.Json -> Fail -> (Array Remote -> Effect Unit) -> Effect Unit
readWeights g other k = go [] (A.filter (isJust <<< timeOf) (maybe [] O.keys (D.field g "files" >>= D.asObject)))
  where
  go acc rest = case A.uncons rest of
    Nothing -> k (A.sortWith (negate <<< _.t) acc)
    Just { head, tail } -> content g head other \text -> do
      let
        one = do
          w <- text >>= fromBase64Text
          t <- timeOf head
          pure { file: head, name: w.name, t, w: w.w }
      go (acc <> A.fromFoldable one) tail

-- ===== 画面の部品 =====

-- | 選ぶボタン1つ。v は押したときに action へ渡る値（"local:…" はこの端末の重み、"remote:…" は Gist の重み）
chip :: String -> Boolean -> String -> String
chip v on name = button (attr "class" "chip" <> attr "data-gist" v <> pressed on) (D.esc name)

-- | 「Gist の重み」の中身：まだ一覧を見ていなければ空、重みが無ければその知らせ、あれば選ぶボタンと「受け取る」「削除」
remoteHtml :: St -> String
remoteHtml s = case s.remote of
  Nothing -> ""
  Just [] -> "<p class=\"hint\">" <> Tx.gist.noWeights <> "</p>"
  Just found ->
    "<div class=\"chips\">" <> A.foldMap (\r -> chip ("remote:" <> r.file) (A.elem r.file s.get) r.name) found <> "</div>"
      <> "<div class=\"chips\">" <> act "take" Tx.gist.take Tx.gist.take <> act "delete" Tx.gist.delete Tx.gist.reallyDelete <> "</div>"
  where
  -- 押すとすることのボタン。確認待ちの間は b の文にする
  act v a b = button (attr "class" "chip all" <> attr "data-gist" v) (if s.ask == v then b else a)

-- | 覚えていた Gist と、自動共有で前にそろえた内容を忘れる（トークンを入れ直す・消すときは、持ち主が変わるかもしれない）
forgetGist :: Effect Unit
forgetGist = D.storeRemove U.gistIdKey *> D.storeRemove U.syncBaseKey

-- ===== 通信の始めと終わり =====

-- | 通信する操作に渡すもの。failed は通信がうまくいかなかったときの続きで、done と同じく通信を終える
type Ctx =
  { st :: Ref.Ref St
  , done :: String -> Effect Unit -- 通信を終える（文を出して、次のボタンを受け付ける）
  , failed :: Fail
  }

-- | 通信を始めて go をする。前の通信が終わっていないか、トークンが無ければ、知らせるだけ
start :: Ctx -> Effect Unit -> Effect Unit
start c go = do
  s <- Ref.read c.st
  t <- token
  if s.busy then gistSay Tx.gist.busy
  else if t == "" then gistSay Tx.gist.noToken
  else do
    Ref.modify_ (_ { busy = true }) c.st
    gistSay Tx.gist.working
    go

-- ===== 画面の更新 =====

-- | 「この端末の重み」を作り直す。中身が変わったときだけ書き換える（押そうとしているボタンが入れ替わらないように）。
-- | shown はいま出している中身
drawLocal :: Ref.Ref St -> Ref.Ref String -> Effect Unit
drawLocal st shown = do
  s <- Ref.read st
  local <- Learn.localWeights
  let html = A.foldMap (\x -> chip ("local:" <> x.id) (A.elem x.id s.send) x.name) local
  old <- Ref.read shown
  unless (html == old) do
    Ref.write html shown
    for_ panes \pane -> putHtml (pane.pre <> "Local") html

-- | 両方の欄を、今の様子（トークンの有無・自動共有・重みの一覧・確認待ち）に合わせる
renderPanes :: Ref.Ref St -> Ref.Ref String -> Effect Unit
renderPanes st shown = do
  s <- Ref.read st
  t <- token
  setHide "gistBody" (t == "")
  setHide "netgBody" (t == "")
  setHide "netgNone" (t /= "")
  setHide "gistForget" (t == "")
  auto <- (_ == Just true) <<< (_ >>= D.asBool) <$> D.storeGet U.autoSyncKey
  putPressed "gistAutoOn" auto
  putPressed "gistAutoOff" (not auto)
  putText "gistState" (if t == "" then Tx.gist.noToken else Tx.gist.hasToken)
  drawLocal st shown
  for_ panes \pane -> putHtml (pane.pre <> "Remote") (remoteHtml s)
  el "gistReceive" >>= flip D.setText (if s.ask == "receive" then Tx.gist.reallyReceive else Tx.gist.receive)

-- ===== 設定と成績（手動） =====

-- | 選んである設定・成績を、種類ごとの1つのファイルにして送る（同じ名前のファイルは置き換わる）
sendData :: Ctx -> Effect Unit
sendData c = start c do
  chosen <- chosenKinds "gistKinds"
  now <- D.dateNow
  files <- A.catMaybes <$> for chosen \kind -> do
    entries <- readLocal [ kind ]
    pure if A.null entries then Nothing else Just (Tuple (U.gistDataFile kind) (notNull { content: pack now entries }))
  if A.null files then c.done Tx.gist.nothing
  else put (O.fromFoldable files) c.failed (c.done Tx.gist.sent)

-- | 選んである種類を Gist から読み、この端末の内容と入れ替える
receiveData :: Ctx -> Effect Unit
receiveData c = start c do
  chosen <- chosenKinds "gistKinds"
  find c.failed case _ of
    Nothing -> c.done Tx.gist.noGist
    Just g -> readData c g [] chosen

-- | 種類 rest のファイルを順に読み、全部そろってから、この端末の内容と入れ替えて読み込み直す。
-- | 途中で失敗したら何も変えない。acc は読めた（種類, 中身）
readData :: Ctx -> D.Json -> Array (Tuple String (Array (Tuple String D.Json))) -> Array String -> Effect Unit
readData c g acc rest = case A.uncons rest of
  Nothing
    | A.null acc -> c.done Tx.gist.nothing
    | otherwise -> do
        learning <- Learn.busy
        if learning then c.done Tx.transfer.learning
        else do
          ok <- replace (map fst acc) (A.concatMap (\(Tuple _ e) -> e) acc)
          if ok then D.reload else c.done Tx.transfer.noRoom
  Just { head, tail } -> content g (U.gistDataFile head) c.failed \text ->
    case text >>= unpack <#> A.filter (\e -> kindOf (fst e) == head) of
      Just entries | not (A.null entries) -> readData c g (A.snoc acc (Tuple head entries)) tail
      _ -> readData c g acc tail

-- ===== 重みの操作 =====

-- | 選んである重みを、1つにつき1ファイルで送る。送ったら選択を外し、一覧は読み直すまで消す
sendWeights :: Ctx -> Effect Unit
sendWeights c = start c do
  s <- Ref.read c.st
  local <- Learn.localWeights
  now <- D.dateNow
  let
    files = A.filter (\x -> A.elem x.id s.send) local <#> \x ->
      let
        -- 今の重みは保存した時刻が無いので、送った時刻にする
        t = fromMaybe now x.t
        name = if isNothing x.t then Tx.gist.currentName (D.fmtDate now) else x.name
      in
        Tuple (weightFile t) (notNull { content: toBase64 (toSafetensors name x.w) })
  if A.null files then c.done Tx.gist.pick
  else put (O.fromFoldable files) c.failed do
    Ref.modify_ (_ { send = [], remote = Nothing, get = [] }) c.st
    c.done (Tx.gist.sentWeights (A.length files))

-- | Gist の重みの一覧を読んで出す
listWeights :: Ctx -> Effect Unit
listWeights c = start c do
  find c.failed case _ of
    Nothing -> do
      Ref.modify_ (_ { remote = Just [], get = [] }) c.st
      c.done Tx.gist.noGist
    Just g -> readWeights g c.failed \found -> do
      Ref.modify_ (_ { remote = Just found, get = [] }) c.st
      c.done (Tx.gist.listed (A.length found))

-- | 一覧で選んである重み
chosenRemote :: St -> Array Remote
chosenRemote s = A.filter (\r -> A.elem r.file s.get) (fromMaybe [] s.remote)

-- | 選んである Gist の重みを、この端末の保存枠に足す（通信はしない。今の重みは変えない）
takeWeights :: Ctx -> Effect Unit
takeWeights c = do
  s <- Ref.read c.st
  let picked = chosenRemote s
  if A.null picked then gistSay Tx.gist.pick
  else do
    r <- Learn.takeSlots (picked <#> \x -> { name: x.name, t: x.t, w: x.w })
    Ref.modify_ (_ { get = [] }) c.st
    Learn.render -- 学習の画面の保存枠にも出す
    gistSay case r of
      Nothing -> Tx.learn.noRoom
      Just { added, full } -> if full then Tx.gist.full added else Tx.gist.taken added

-- | 選んである重みのファイルを Gist から消す（中身を null にして書き換えると消える）。2回押しで
deleteWeights :: Ctx -> Effect Unit
deleteWeights c = do
  s <- Ref.read c.st
  let picked = chosenRemote s
  if A.null picked then gistSay Tx.gist.pick
  -- 1回目は確認待ちにするだけ
  else if s.ask /= "delete" then Ref.modify_ (_ { ask = "delete" }) c.st
  else start c do
    Ref.modify_ (_ { ask = "" }) c.st
    put (O.fromFoldable (picked <#> \r -> Tuple r.file (null :: Nullable { content :: String }))) c.failed do
      Ref.modify_ (\x -> x { get = [], remote = map (A.filter (\r -> not (A.elem r.file s.get))) x.remote }) c.st
      c.done (Tx.gist.deleted (A.length picked))

-- | 一覧の中のボタン（data-gist の値が v）：重みは選ぶ・外す、ほかは「受け取る」「削除」。
-- | 「削除」以外を押すと、削除の確認待ちは取り消す
pick :: Ctx -> String -> Effect Unit
pick c v = do
  unless (v == "delete") (Ref.modify_ (_ { ask = "" }) c.st)
  case after "local:", after "remote:" of
    Just id, _ -> Ref.modify_ (\s -> s { send = toggle id s.send }) c.st
    _, Just file -> Ref.modify_ (\s -> s { get = toggle file s.get }) c.st
    _, _ -> case v of
      "take" -> takeWeights c
      "delete" -> deleteWeights c
      _ -> pure unit
  where
  toggle x xs = if A.elem x xs then A.delete x xs else A.snoc xs x
  after p = Str.stripPrefix (Str.Pattern p) v

-- ===== ボタンの結びつけ =====

-- | トークンの「保存する」「消す」を結びつける（消すと自動共有も切る）。覚えていた一覧は忘れる
bindToken :: Ref.Ref St -> Effect Unit -> Effect Unit
bindToken st render = do
  onClick "gistKeep" do
    input <- el "gistToken"
    t <- Str.trim <$> D.getValue input
    unless (t == "") do
      D.storeSet U.tokenKey t
      forgetGist
      D.setValue input ""
      Ref.modify_ (_ { remote = Nothing, get = [] }) st
      gistSay Tx.gist.keptToken
      render
  onClick "gistForget" do
    D.storeRemove U.tokenKey
    D.storeRemove U.autoSyncKey
    forgetGist
    Ref.modify_ (_ { remote = Nothing, get = [], ask = "" }) st
    gistSay Tx.gist.forgot
    render

-- | メニューの Gist の欄と、学習の画面の重みの欄のボタンを結びつける（bindLearn の後に呼ぶ：学習の画面を開くボタンで、画面が出てから重みの欄を合わせる）。onAuto：自動共有を「する」にしたときにすること（今すぐそろえる）
bindGist :: Effect Unit -> Effect Unit
bindGist onAuto = do
  st <- Ref.new ({ busy: false, ask: "", send: [], get: [], remote: Nothing } :: St)
  shown <- Ref.new "" -- いま出している「この端末の重み」の中身
  let
    render = renderPanes st shown
    done text = do
      Ref.modify_ (_ { busy = false }) st
      gistSay text
      render
    ctx = { st, done, failed: done <<< failText Tx.gist.offline }
    -- 確認待ちを取り消す
    disarm = Ref.modify_ (_ { ask = "" }) st
    -- 確認待ちを取り消して go をし、描き直す
    press go = disarm *> go *> render

  -- 重みの欄のボタンは、メニューと学習の画面の両方に同じものを結びつける（折りたたみの開け閉めで確認待ちは取り消す）
  for_ panes \pane -> do
    el pane.fold >>= \fold -> D.on fold "toggle" \_ -> disarm *> render
    onPick pane.fold "gist" \v -> pick ctx v *> render
    onClick (pane.pre <> "Upload") (press (sendWeights ctx))
    onClick (pane.pre <> "List") (press (listWeights ctx))
  -- 学習の画面を作り直すとき（保存枠が増減したときを含む）は、選ぶ重みも合わせる
  Learn.onRender (drawLocal st shown)
  -- 学習の画面を開いたときは、トークンの有無などもそろえる
  onClick "learnOpen" render
  -- 手動で送る種類（設定・成績）
  bindKindChips "gistKinds" (disarm *> render)
  bindToken st render
  -- 自動共有の「する」「しない」。「する」にしたら、すぐそろえる
  for_ [ "gistAutoOn" /\ true, "gistAutoOff" /\ false ] \(id /\ on) -> onClick id do
    D.storeSet U.autoSyncKey on
    press (pure unit)
    when on onAuto
  -- 設定・成績の手動の送受信
  onClick "gistSend" (press (sendData ctx))
  onClick "gistReceive" do
    s <- Ref.read st
    -- 受け取ると入れ替わるので、2回押しで
    if s.ask /= "receive" then Ref.modify_ (_ { ask = "receive" }) st *> render
    else press (receiveData ctx)
  render

-- ===== 自動共有（設定と成績） =====

-- | そろえる中身：設定（名前 → 値）と成績
type Snap = { settings :: O.Object D.Json, stats :: S.Data }

-- | 前にそろえた内容。復元などで中身を入れ替えた種類は忘れてある（設定は空、成績は Nothing。Blk.Transfer の replace）
type Base = { settings :: O.Object D.Json, stats :: Maybe S.Data }

-- | そろえた中身を、次の「前にそろえた内容」の形にする（どの種類も忘れていない）
baseOf :: Snap -> Base
baseOf s = { settings: s.settings, stats: Just s.stats }

-- | base（初めてなら Nothing）から見て、この端末 l と相手 r をまとめる
merge :: Maybe Base -> Snap -> Snap -> Snap
merge base l r = { settings: O.fromFoldable (A.mapMaybe one names), stats: S.merge (base >>= _.stats) l.stats r.stats }
  where
  -- names：どちらかにある設定の名前
  names = A.sort (A.nub (O.keys l.settings <> O.keys r.settings))
  -- 設定は項目ごと：この端末で変えていればこの端末のもの、そうでなければ相手のもの。初めてのときは相手のもの
  one k =
    let
      x = O.lookup k l.settings
      y = O.lookup k r.settings
      won = case base of
        Just b | (D.canon <$> x) /= (D.canon <$> O.lookup k b.settings) -> x
        _ -> y <|> x
    in
      Tuple k <$> won

-- | 2つの中身が同じか（書く必要があるかを見る）
same :: Snap -> Snap -> Boolean
same a b = D.canon a == D.canon b

-- | 読んだ JSON から、そろえる中身を取り出す（この端末だけのものは、入っていても使わない）
snapOf :: D.Json -> Maybe Snap
snapOf j = do
  settings <- D.field j "settings" >>= D.asObject
  _ <- D.field j "stats" >>= D.asObject
  pure { settings: shared settings, stats: S.loadSaved (D.field j "stats") }

-- | 共有する設定だけにする（成績・重みと、この端末だけのものを除く）
shared :: O.Object D.Json -> O.Object D.Json
shared = O.filterWithKey (\k v -> kindOf k == "settings" && acceptable k v)

-- | この端末の今の中身
thisDevice :: App -> Effect Snap
thisDevice app = do
  settings <- O.fromFoldable <$> readLocal [ "settings" ]
  stats <- Ref.read app.stats
  pure { settings, stats }

-- | 前にそろえた内容を読む（忘れてある種類は、設定なら空、成績なら Nothing）
readBase :: Effect (Maybe Base)
readBase = (_ >>= base) <$> D.storeGet U.syncBaseKey
  where
  base j = D.asObject j $> { settings: shared (fromMaybe O.empty (D.field j "settings" >>= D.asObject)), stats: S.loadSaved <<< Just <$> D.field j "stats" }

-- | 自動共有をするか（「する」になっていて、トークンがある）
enabled :: Effect Boolean
enabled = do
  on <- (_ >>= D.asBool) <$> D.storeGet U.autoSyncKey
  t <- token
  pure (on == Just true && t /= "")

-- ===== 1回の共有の流れ =====
-- run（3つの中身を読んでまとめる）→ send（Gist に書く）→ store（端末に入れる）→ adopt（画面に出す）。
-- どこで終わっても finish を通して、鍵を返す

-- | 共有の間で持つもの
type SyncCtx =
  { app :: App
  , busy :: Ref.Ref Boolean -- この画面で共有の途中か（鍵の仕組みが無いブラウザでは、これだけが二重に走るのを止める）
  , refused :: Ref.Ref String -- 使えなかったトークン（入れ直すか読み込み直すまで、くり返さない）
  , release :: Ref.Ref (Effect Unit) -- 持っている鍵を返す
  }

-- | 自動共有の知らせを出す
syncSay :: String -> Effect Unit
syncSay = putText "gistSync"

-- | 共有を終える：知らせを出して、鍵を返す
finish :: SyncCtx -> String -> Effect Unit
finish c text = do
  Ref.write false c.busy
  syncSay text
  join (Ref.read c.release)

-- | 通信がうまくいかなかったとき
syncFailed :: SyncCtx -> Fail
syncFailed c status = do
  when (refusedToken status) (token >>= flip Ref.write c.refused)
  finish c (failText Tx.gist.syncOffline status)

-- | 共有を始める。reload：設定が変わっていたら、読み込み直して反映する（起動したときだけ）
run :: SyncCtx -> Boolean -> Effect Unit
run c reload = do
  running <- Ref.read c.busy
  on <- enabled
  t <- token
  bad <- Ref.read c.refused
  -- 2つのタブが同時にまとめると、同じ分を2回足すので、鍵を取れた1つだけが進む
  unless (running || not on || t == bad) $ D.withLock U.syncLock false \release -> do
    Ref.write release c.release
    Ref.write true c.busy
    base <- readBase
    mine <- thisDevice c.app
    -- Gist にまだ何も無いときは、この端末の中身をそのまま書く
    let first = send c reload mine mine Nothing O.empty
    find (syncFailed c) case _ of
      Nothing -> first
      Just g -> content g U.syncFile (syncFailed c) case _ of
        Nothing -> first
        Just body -> case remoteOf body of
          Just theirs -> send c reload mine (merge base mine theirs.snap) (Just theirs.snap) theirs.tapes
          -- 読めない中身（新しい版の形式など）は、上書きしない
          Nothing -> finish c Tx.gist.syncBad

-- | Gist のファイルの文字から、中身とリプレイを読む（形式か版が違えば Nothing）
remoteOf :: String -> Maybe { snap :: Snap, tapes :: O.Object D.Json }
remoteOf body = do
  j <- toMaybe (D.parseJson body)
  format <- D.field j "format" >>= D.asString
  v <- D.field j "v" >>= D.asNumber
  if format /= U.syncFormat || v /= toNumber U.syncVersion then Nothing
  else snapOf j <#> \snap -> { snap, tapes: fromMaybe O.empty (D.field j "replays" >>= D.asObject) }

-- | まとめた内容 merged を Gist に書いて（中身が同じなら書かない）、書けたら端末に入れる。
-- | mine はまとめる前のこの端末の中身、theirs は Gist の中身、tapes は Gist のリプレイ
send :: SyncCtx -> Boolean -> Snap -> Snap -> Maybe Snap -> O.Object D.Json -> Effect Unit
send c reload mine merged theirs tapes = do
  replays <- O.fromFoldable <<< A.catMaybes <$> for (S.replays merged.stats) \name -> do
    here <- D.storeGet (Rp.prefix <> name)
    pure (Tuple name <$> (here <|> O.lookup name tapes))
  let next = store c reload mine merged replays
  if map (same merged) theirs == Just true then next
  else do
    let body = D.stringify { format: U.syncFormat, v: U.syncVersion, settings: merged.settings, stats: merged.stats, replays }
    put (O.singleton U.syncFile (notNull { content: body })) (syncFailed c) next

-- | まとめた内容を端末に入れる
store :: SyncCtx -> Boolean -> Snap -> Snap -> O.Object D.Json -> Effect Unit
store c reload mine merged replays = do
  -- 通信中に切られていたら、端末は変えない
  on <- enabled
  if not on then finish c ""
  else do
    now <- thisDevice c.app
    -- 通信中に変わっていなければそのまま、変わっていれば、その分を足す
    let final = if same now mine then merged else merge (Just (baseOf mine)) now merged
    -- 先に、どの成績も使っていないリプレイを消して空きを作り、成績を保存する
    Rp.prune (S.replays final.stats <> S.replays now.stats)
    saved <- D.storeTry "stats" final.stats
    if not saved then do
      -- 端末は変えない。Gist には mine の分が入っているので、そろえた内容は mine にする（次も二重に足さず、相手の分も消えない）
      remember mine
      finish c Tx.gist.syncNoRoom
    else do
      remember merged
      adopt c reload final replays

-- | 次にまとめるときの「前にそろえた内容」を覚える。覚えられなければ忘れる（次は初めてのときと同じようにまとめる）
remember :: Snap -> Effect Unit
remember snap = do
  kept <- D.storeTry U.syncBaseKey snap
  unless kept (D.storeRemove U.syncBaseKey)

-- | 成績を保存できたあと：画面の成績・リプレイ・設定を final にする
adopt :: SyncCtx -> Boolean -> Snap -> O.Object D.Json -> Effect Unit
adopt c reload final replays = do
  -- 成績を差し替えて、使わなくなったリプレイを消し、この端末に無いものは Gist の分を入れる
  Ref.write final.stats c.app.stats
  Rp.prune (S.replays final.stats)
  for_ (S.replays final.stats) \name -> do
    here <- D.storeGet (Rp.prefix <> name)
    when (isNothing here) (for_ (O.lookup name replays) (D.storeTry (Rp.prefix <> name)))
  -- 設定は、違う項目だけ書き換える
  changed <- A.catMaybes <$> for (O.toUnfoldable final.settings) \(Tuple k v) -> do
    old <- D.storeGet k
    if map D.canon old == Just (D.canon v) then pure Nothing
    else do
      D.storeSet k v
      pure (Just k)
  -- 画面の記録を出し直して、そろえた時刻を知らせる
  Menu.renderRecord c.app
  time <- D.fmtDate <$> D.dateNow
  finish c (Tx.gist.synced time)
  -- 設定が変わったとき：起動した直後の最初の画面なら読み込み直し、そうでなければ次に開いたときに反映すると知らせる
  unless (A.null changed) do
    game <- inGame c.app
    first <- el "menuView" >>= flip D.matches ".hero"
    if reload && first && not game then D.reload else syncSay (Tx.gist.syncedLater time)

-- ===== いつ行うか =====

-- | ゲーム中でなく、この端末で前にそろえたときから変わっていればそろえる
tick :: SyncCtx -> Effect Unit
tick c = do
  on <- enabled
  game <- inGame c.app
  when (on && not game) do
    base <- readBase
    mine <- thisDevice c.app
    unless (D.canon base == D.canon (Just (baseOf mine))) (run c false)

-- | 自動共有を始める。返すのは「今すぐそろえる」
bindSync :: App -> Effect (Effect Unit)
bindSync app = do
  busy <- Ref.new false
  refused <- Ref.new ""
  release <- Ref.new (pure unit :: Effect Unit)
  let c = { app, busy, refused, release }
  void (D.setInterval_ U.syncEvery (tick c))
  D.onDoc "visibilitychange" \_ -> do
    hidden <- D.docHidden
    game <- inGame app
    unless (hidden || game) (run c false)
  run c true
  pure (run c false)
