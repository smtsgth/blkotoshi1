-- | 設定・成績・重みの保存と復元（メニューの「設定・成績・重みの保存と復元」）：設定・成績・重みをファイルか文字にして、別の端末で読み込む。
-- | ここでは自動の同期はしない。読み込むと、選んだ種類は足し合わせずに入れ替わる。
-- | Gist を置き場にする手動の送受信（Blk.Gist）は、ここの詰め方と入れ替え方を使う（設定と成績の自動共有は Blk.Sync）。
-- | 中身は localStorage の blk- で始まるもの（Gist のトークンなど Data/Ui の deviceKeys は除く）で、{"format": dataFormat, "v": 1, "data": {名前（blk- を除く）: 値}} の JSON。
module Blk.Transfer (bindTransfer, kindOf, readLocal, pack, unpack, replace) where

import Prelude

import Blk.Data.Text as Tx
import Blk.Data.Ui (dataExt, dataFilePrefix, dataFormat, dataVersion, revokeMs, deviceKeys, statsKeys, syncBaseKey, weightKeys)
import Blk.Dom as D
import Blk.Learn as Learn
import Blk.Replay as Rp
import Blk.Settings (el, onClick, putText, setHide)
import Data.Array as A
import Data.Foldable (all, for_, traverse_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (toMaybe)
import Data.String as Str
import Data.Traversable (for)
import Data.Tuple (Tuple(..), fst)
import Effect (Effect)
import Effect.Ref as Ref
import Foreign.Object as O

-- | 保存してあるもの1つ（名前と値）
type Entry = Tuple String D.Json

-- | 名前から、保存・復元の種類（index.html の data-kind の値）
kindOf :: String -> String
kindOf k
  | A.elem k weightKeys = "weights"
  | A.elem k statsKeys || Str.take (Str.length Rp.prefix) k == Rp.prefix = "stats"
  | otherwise = "settings"

-- | 今この端末に保存してあるもののうち、kinds の種類のもの
readLocal :: Array String -> Effect (Array Entry)
readLocal kinds = do
  keys <- A.filter (\k -> A.elem (kindOf k) kinds && not (A.elem k deviceKeys)) <$> D.storeKeys ""
  A.catMaybes <$> for keys \k -> map (Tuple k) <$> D.storeGet k

-- | 書き出す文字
pack :: Number -> Array Entry -> String
pack now entries = D.stringify { format: dataFormat, v: dataVersion, t: now, data: O.fromFoldable entries }

-- | 読み込んだ文字から、中身を取り出す（形が違う・版が違う・中身が無いときは Nothing）
unpack :: String -> Maybe (Array Entry)
unpack text = do
  j <- toMaybe (D.parseJson (Str.trim text))
  format <- D.field j "format" >>= D.asString
  v <- D.field j "v" >>= D.asNumber
  o <- D.field j "data" >>= D.asObject
  -- トークンなどは、外から入れさせない
  let entries = A.filter (\e -> not (A.elem (fst e) deviceKeys)) (O.toUnfoldable o)
  if format == dataFormat && v == toNumber dataVersion && not (A.null entries) then Just entries else Nothing

-- | この端末の kinds の種類を entries に入れ替えて、できたかを返す（空きが足りないときは、元に戻す）
replace :: Array String -> Array Entry -> Effect Boolean
replace kinds entries = do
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

-- | 選んである種類（押し込んであるボタン）
selected :: Effect (Array String)
selected = do
  chips <- D.queryAll "#dataKinds [aria-pressed=true]"
  A.mapMaybe toMaybe <$> for chips \c -> D.getData c "kind"

-- | 知らせの文
say :: String -> Effect Unit
say = putText "dataMsg"

-- | ボタンを結びつける
bindTransfer :: Effect Unit
bindTransfer = do
  -- 読み込んで、入れ替えるのを待っている中身
  pending <- Ref.new Nothing
  let
    -- 待っている中身のうち、選んである種類。何が入れ替わるかを出して、入れ替えのボタンを出し入れする
    offer = Ref.read pending >>= case _ of
      Nothing -> setHide "dataApply" true
      Just entries -> do
        kinds <- selected
        let found = A.filter (\k -> A.any (fst >>> kindOf >>> eq k) entries) kinds
        say (if A.null found then Tx.transfer.nothing else Tx.transfer.ready (Str.joinWith Tx.common.dot (map Tx.transfer.kind found)))
        setHide "dataApply" (A.null found)
    receive text = do
      let got = unpack text
      Ref.write got pending
      offer
      case got of
        Just _ -> el "dataBox" >>= flip D.setValue ""
        Nothing -> say Tx.transfer.bad
    -- 書き出す中身を作って go に渡す
    export go = do
      entries <- selected >>= readLocal
      now <- D.dateNow
      if A.null entries then say Tx.transfer.empty else go now (pack now entries)
  D.queryAll "#dataKinds button" >>= traverse_ \b -> D.on b "click" \_ -> do
    on <- D.matches b "[aria-pressed=true]"
    D.setAttr b "aria-pressed" (if on then "false" else "true")
    offer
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
    kinds <- selected
    -- 中身にある種類だけを入れ替える（書き出していない種類は、この端末のものを残す）
    let
      found = A.filter (\k -> A.any (fst >>> kindOf >>> eq k) entries) kinds
      take = A.filter (\e -> A.elem (kindOf (fst e)) found) entries
    -- 学習中は、ワーカーの重みがあとから上書きするので、止めてから
    if learning then say Tx.transfer.learning
    else unless (A.null found) do
      ok <- replace found take
      -- 起動し直して、読み込んだものを使う
      if ok then D.reload else say Tx.transfer.noRoom
