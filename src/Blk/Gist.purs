-- | Gist での送受信（メニューの「設定・成績・重みの保存と復元」の中の「Gist（GitHub）で送受信・自動共有」。重みの送受信は、学習の画面の下にも同じものを出す）。持ち主の GitHub の非公開の Gist 1つを、端末の間の置き場にする。
-- | ファイルは、目印（marker）、自動共有のもの（Blk.Sync）、手動で送る設定と成績（Blk.Transfer と同じ形式）、重み1つにつき1つ（safetensors を base64 にした文字。
-- | 名前は中に入る）。重みは選んで送り、選んで保存枠に受け取り、Gist から消せる。自動共有の通信も、ここの find・put・content を使う。
-- | 使うのは GitHub のトークン（gist の権限）。この端末の localStorage にだけ持ち、GitHub の API のほかには送らない
-- | （保存の中身にも入れない：Data/Ui の deviceKeys）。通信はすべて、あとで答えを受け取る形（k が続き）。
module Blk.Gist (bindGist, Files, Fail, token, find, put, content, failText, refusedToken) where

import Prelude

import Blk.Data.Text as Tx
import Blk.Data.Ui as U
import Blk.Dom as D
import Blk.Learn as Learn
import Blk.Net (fromBase64Text, toBase64, toSafetensors)
import Blk.Settings (attr, bindKindChips, button, chosenKinds, el, onClick, onPick, pressed, putHtml, putPressed, putText, setHide)
import Blk.Transfer as T
import Data.Array as A
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Nullable (Nullable, notNull, null, toMaybe)
import Data.String as Str
import Data.Traversable (for)
import Data.Tuple (Tuple(..), fst)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Ref as Ref
import Foreign.Object as O

-- | Gist に置くファイルの集まり（名前 → 中身。null は、そのファイルを消す）
type Files = O.Object (Nullable { content :: String })

-- | Gist にある重み1つ（file はファイル名）
type Remote = { file :: String, name :: String, t :: Number, w :: Array Number }

-- | 画面の状態。busy：通信中、ask：2回押しの確認待ちのボタン、send・get：選んである重み、remote：Gist の一覧（まだ見ていなければ Nothing）
type St = { busy :: Boolean, ask :: String, send :: Array String, get :: Array String, remote :: Maybe (Array Remote) }

-- | 知らせの文（どちらの画面にも出す）
say :: String -> Effect Unit
say text = putText "gistMsg" text *> putText "netgMsg" text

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
  saved <- (_ >>= D.asString) <$> D.storeGet U.gistIdKey
  case saved of
    Just id -> api "GET" ("/" <> id) "" (\status -> if status == 404 then D.storeRemove U.gistIdKey *> search 1 else other status) (k <<< Just)
    Nothing -> search 1
  where
  search page = api "GET" ("?per_page=" <> show U.gistPerPage <> "&page=" <> show page) "" other \j -> do
    let
      gists = fromMaybe [] (D.asArray j)
      mine g = isJust (D.field g "files" >>= \f -> D.field f U.gistMarker)
    case A.find mine gists >>= \g -> D.field g "id" >>= D.asString of
      Just id -> do
        D.storeSet U.gistIdKey id
        api "GET" ("/" <> id) "" other (k <<< Just)
      Nothing
        | A.length gists == U.gistPerPage && page < U.gistPages -> search (page + 1)
        | otherwise -> k Nothing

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
      Nothing ->
        api "POST" "" (D.stringify { description: Tx.gist.description, public: false, files: O.insert U.gistMarker (notNull { content: Tx.gist.marker }) files }) failed \j -> do
          traverse_ (D.storeSet U.gistIdKey) (D.field j "id" >>= D.asString)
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

-- ===== ボタン =====

-- | メニューの Gist の欄と、学習の画面の重みの欄のボタンを結びつける（bindLearn の後に呼ぶ：学習の画面を開くボタンで、画面が出てから重みの欄を合わせる）。onAuto：自動共有を「する」にしたときにすること（今すぐそろえる）
bindGist :: Effect Unit -> Effect Unit
bindGist onAuto = do
  st <- Ref.new ({ busy: false, ask: "", send: [], get: [], remote: Nothing } :: St)
  shown <- Ref.new "" -- いま出している「この端末の重み」の中身
  let
    -- 「この端末の重み」を作り直す。中身が変わったときだけ書き換える（押そうとしているボタンが入れ替わらないように）
    drawLocal = do
      s <- Ref.read st
      local <- Learn.localWeights
      let html = A.foldMap (\x -> chip ("local:" <> x.id) (A.elem x.id s.send) x.name) local
      old <- Ref.read shown
      unless (html == old) do
        Ref.write html shown
        for_ panes \pane -> putHtml (pane.pre <> "Local") html

    -- 通信を終える（文を出して、次のボタンを受け付ける）
    done text = do
      Ref.modify_ (_ { busy = false }) st
      say text
      render

    -- うまくいかなかったとき：返事の番号に合う文を出して終える
    failed = done <<< failText Tx.gist.offline

    -- 一覧とトークンの様子を描き直す
    render = do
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
      drawLocal
      for_ panes \pane -> putHtml (pane.pre <> "Remote") (remoteHtml s)
      el "gistReceive" >>= flip D.setText (if s.ask == "receive" then Tx.gist.reallyReceive else Tx.gist.receive)

    -- 確認待ちを取り消す
    disarm = Ref.modify_ (_ { ask = "" }) st

    -- 通信を始める。前の通信が終わっていないか、トークンが無ければ、知らせるだけ
    start go = do
      s <- Ref.read st
      t <- token
      if s.busy then say Tx.gist.busy
      else if t == "" then say Tx.gist.noToken
      else do
        Ref.modify_ (_ { busy = true }) st
        say Tx.gist.working
        go

    -- 選んである設定・成績を、種類ごとの1つのファイルにして送る（同じ名前のファイルは置き換わる）
    sendData = start do
      chosen <- chosenKinds "gistKinds"
      now <- D.dateNow
      files <- A.catMaybes <$> for chosen \kind -> do
        entries <- T.readLocal [ kind ]
        pure if A.null entries then Nothing else Just (Tuple (U.gistDataFile kind) (notNull { content: T.pack now entries }))
      if A.null files then done Tx.gist.nothing
      else put (O.fromFoldable files) failed (done Tx.gist.sent)

    -- 選んである種類のファイルを順に読み、全部そろってから、この端末の内容と入れ替えて読み込み直す。
    -- 途中で失敗したら何も変えない。acc は読めた（種類, 中身）、go の引数はこれから読む種類
    receiveData = start do
      chosen <- chosenKinds "gistKinds"
      find failed case _ of
        Nothing -> done Tx.gist.noGist
        Just g -> do
          let
            go acc rest = case A.uncons rest of
              Nothing
                | A.null acc -> done Tx.gist.nothing
                | otherwise -> do
                    learning <- Learn.busy
                    if learning then done Tx.transfer.learning
                    else do
                      ok <- T.replace (map fst acc) (A.concatMap (\(Tuple _ e) -> e) acc)
                      if ok then D.reload else done Tx.transfer.noRoom
              Just { head, tail } -> content g (U.gistDataFile head) failed \text ->
                case text >>= T.unpack <#> A.filter (\e -> T.kindOf (fst e) == head) of
                  Just entries | not (A.null entries) -> go (A.snoc acc (Tuple head entries)) tail
                  _ -> go acc tail
          go [] chosen

    -- 選んである重みを、1つにつき1ファイルで送る。送ったら選択を外し、一覧は読み直すまで消す
    sendWeights = start do
      s <- Ref.read st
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
      if A.null files then done Tx.gist.pick
      else put (O.fromFoldable files) failed do
        Ref.modify_ (_ { send = [], remote = Nothing, get = [] }) st
        done (Tx.gist.sentWeights (A.length files))

    -- Gist の重みの一覧を読んで出す
    list = start do
      find failed case _ of
        Nothing -> do
          Ref.modify_ (_ { remote = Just [], get = [] }) st
          done Tx.gist.noGist
        Just g -> readWeights g failed \found -> do
          Ref.modify_ (_ { remote = Just found, get = [] }) st
          done (Tx.gist.listed (A.length found))

    -- 一覧で選んである重み
    chosenRemote s = A.filter (\r -> A.elem r.file s.get) (fromMaybe [] s.remote)

    -- 選んである Gist の重みを、この端末の保存枠に足す（通信はしない。今の重みは変えない）
    takeWeights = do
      s <- Ref.read st
      let picked = chosenRemote s
      if A.null picked then say Tx.gist.pick
      else do
        r <- Learn.takeSlots (picked <#> \x -> { name: x.name, t: x.t, w: x.w })
        Ref.modify_ (_ { get = [] }) st
        Learn.render -- 学習の画面の保存枠にも出す
        say case r of
          Nothing -> Tx.learn.noRoom
          Just { added, full } -> if full then Tx.gist.full added else Tx.gist.taken added

    -- 選んである重みのファイルを Gist から消す（中身を null にして書き換えると消える）。2回押しで
    deleteWeights = do
      s <- Ref.read st
      let picked = chosenRemote s
      if A.null picked then say Tx.gist.pick
      -- 1回目は確認待ちにするだけ
      else if s.ask /= "delete" then Ref.modify_ (_ { ask = "delete" }) st
      else start do
        disarm
        put (O.fromFoldable (picked <#> \r -> Tuple r.file (null :: Nullable { content :: String }))) failed do
          Ref.modify_ (\x -> x { get = [], remote = map (A.filter (\r -> not (A.elem r.file s.get))) x.remote }) st
          done (Tx.gist.deleted (A.length picked))

    -- 一覧の中のボタン（data-gist の値が v）：重みは選ぶ・外す、ほかは「受け取る」「削除」。
    -- 「削除」以外を押すと、削除の確認待ちは取り消す
    action v = do
      let
        toggle x xs = if A.elem x xs then A.delete x xs else A.snoc xs x
        after p = Str.stripPrefix (Str.Pattern p) v
      unless (v == "delete") (Ref.modify_ (_ { ask = "" }) st)
      case after "local:", after "remote:" of
        Just id, _ -> Ref.modify_ (\s -> s { send = toggle id s.send }) st
        _, Just file -> Ref.modify_ (\s -> s { get = toggle file s.get }) st
        _, _ -> case v of
          "take" -> takeWeights
          "delete" -> deleteWeights
          _ -> pure unit
      render

  -- 重みの欄のボタンは、メニューと学習の画面の両方に同じものを結びつける（折りたたみの開け閉めで確認待ちは取り消す）
  for_ panes \pane -> do
    el pane.fold >>= \fold -> D.on fold "toggle" \_ -> disarm *> render
    onPick pane.fold "gist" action
    onClick (pane.pre <> "Upload") (disarm *> sendWeights *> render)
    onClick (pane.pre <> "List") (disarm *> list *> render)
  -- 学習の画面を作り直すとき（保存枠が増減したときを含む）は、選ぶ重みも合わせる
  Learn.onRender drawLocal
  -- 学習の画面を開いたときは、トークンの有無などもそろえる
  onClick "learnOpen" render
  -- 手動で送る種類（設定・成績）
  bindKindChips "gistKinds" (disarm *> render)
  -- トークン：保存する、消す（消すと自動共有も切る）
  onClick "gistKeep" do
    input <- el "gistToken"
    t <- Str.trim <$> D.getValue input
    unless (t == "") do
      D.storeSet U.tokenKey t
      forgetGist
      D.setValue input ""
      Ref.modify_ (_ { remote = Nothing, get = [] }) st
      say Tx.gist.keptToken
      render
  onClick "gistForget" do
    D.storeRemove U.tokenKey
    D.storeRemove U.autoSyncKey
    forgetGist
    Ref.modify_ (_ { remote = Nothing, get = [], ask = "" }) st
    say Tx.gist.forgot
    render
  -- 自動共有の「する」「しない」。「する」にしたら、すぐそろえる
  for_ [ "gistAutoOn" /\ true, "gistAutoOff" /\ false ] \(id /\ on) -> onClick id do
    D.storeSet U.autoSyncKey on
    disarm
    render
    when on onAuto
  -- 設定・成績の手動の送受信
  onClick "gistSend" (disarm *> sendData *> render)
  onClick "gistReceive" do
    s <- Ref.read st
    -- 受け取ると入れ替わるので、2回押しで
    if s.ask /= "receive" then Ref.modify_ (_ { ask = "receive" }) st *> render
    else disarm *> receiveData *> render
  render
