-- | 設定・成績・重みの保存と復元（メニューの「設定・成績・重みの保存と復元」）：設定・成績・重みをファイルか文字にして保存し、この端末や別の端末で復元する。
-- | ここでは自動の同期はしない。復元すると、選んだ種類は足し合わせずに入れ替わる。
-- | Gist を置き場にする手動の送受信（Blk.Gist）は、ここの詰め方と入れ替え方を使う（設定と成績の自動共有も Blk.Gist）。
-- | 中身は localStorage の blk- で始まるもの（Gist のトークンなど Data/Ui の deviceKeys は除く）で、{"format": dataFormat, "v": 1, "data": {名前（blk- を除く）: 値}} の JSON。
module Blk.Transfer (bindTransfer, kindOf, readLocal, pack, unpack, replace) where

import Prelude

import Blk.Data.Text as Tx
import Blk.Data.Ui (dataExt, dataFilePrefix, dataFormat, dataVersion, revokeMs, deviceKeys, statsKeys, syncBaseKey, weightKeys)
import Blk.Dom as D
import Blk.Learn as Learn
import Blk.Replay as Rp
import Blk.Settings (bindKindChips, chosenKinds, el, onClick, putText, setHide)
import Data.Array as A
import Data.Foldable (all, for_)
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
  -- トークンなどは、外から入れさせない
  let entries = A.filter (\e -> not (A.elem (fst e) deviceKeys)) (O.toUnfoldable o)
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
