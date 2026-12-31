-- | 自動共有：設定と成績を、Gist の1つのファイル（syncFile）を通して端末の間でそろえる（重みは含めない）。
-- | 自動共有を入れたとき、起動したとき、画面に戻ったとき、この端末で変わったものがあるとき（syncEvery ごとに見る。ゲーム中はしない）に、
-- | Gist の内容と、この端末の内容と、前にそろえた内容（syncbase）の3つからまとめる。
-- | 端末に書くのは Gist への書き込みができてから（先に書くと、次に同じ分を2回足す）。通信中に変わった分は、その上に足す。
-- | 復元や手動の受け取りで入れ替えた種類は、前にそろえた内容から忘れる（Blk.Transfer の replace）。
-- | 同じ端末のタブどうしは、鍵（syncLock）で1つずつにする。2台がほぼ同時に書くと、先に書いたほうの増えた分が失われることがある
module Blk.Sync (bindSync) where

import Prelude

import Blk.Data.Text as Tx
import Blk.Data.Ui as U
import Blk.Dom as D
import Blk.Gist as G
import Blk.Menu as Menu
import Blk.Replay as Rp
import Blk.Screen (App, inGame)
import Blk.Settings (el, putText)
import Blk.Stats as S
import Blk.Transfer as T
import Control.Alt ((<|>))
import Data.Array as A
import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Nullable (notNull, toMaybe)
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref as Ref
import Foreign.Object as O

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
shared = O.filterKeys (\k -> T.kindOf k == "settings" && not (A.elem k U.deviceKeys))

-- | この端末の今の中身
local :: App -> Effect Snap
local app = do
  settings <- O.fromFoldable <$> T.readLocal [ "settings" ]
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
  t <- G.token
  pure (on == Just true && t /= "")

-- ===== 1回の共有の流れ =====
-- run（3つの中身を読んでまとめる）→ send（Gist に書く）→ store（端末に入れる）→ adopt（画面に出す）。
-- どこで終わっても finish を通して、鍵を返す

-- | 共有の間で持つもの
type Ctx =
  { app :: App
  , busy :: Ref.Ref Boolean -- この画面で共有の途中か（鍵の仕組みが無いブラウザでは、これだけが二重に走るのを止める）
  , refused :: Ref.Ref String -- 使えなかったトークン（入れ直すか読み込み直すまで、くり返さない）
  , release :: Ref.Ref (Effect Unit) -- 持っている鍵を返す
  }

-- | 自動共有の知らせを出す
say :: String -> Effect Unit
say = putText "gistSync"

-- | 共有を終える：知らせを出して、鍵を返す
finish :: Ctx -> String -> Effect Unit
finish c text = do
  Ref.write false c.busy
  say text
  join (Ref.read c.release)

-- | 通信がうまくいかなかったとき
failed :: Ctx -> G.Fail
failed c status = do
  when (G.refusedToken status) (G.token >>= flip Ref.write c.refused)
  finish c (G.failText Tx.gist.syncOffline status)

-- | 共有を始める。reload：設定が変わっていたら、読み込み直して反映する（起動したときだけ）
run :: Ctx -> Boolean -> Effect Unit
run c reload = do
  running <- Ref.read c.busy
  on <- enabled
  t <- G.token
  bad <- Ref.read c.refused
  -- 2つのタブが同時にまとめると、同じ分を2回足すので、鍵を取れた1つだけが進む
  unless (running || not on || t == bad) $ D.withLock U.syncLock false \release -> do
    Ref.write release c.release
    Ref.write true c.busy
    base <- readBase
    mine <- local c.app
    -- Gist にまだ何も無いときは、この端末の中身をそのまま書く
    let first = send c reload mine mine Nothing O.empty
    G.find (failed c) case _ of
      Nothing -> first
      Just g -> G.content g U.syncFile (failed c) case _ of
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
send :: Ctx -> Boolean -> Snap -> Snap -> Maybe Snap -> O.Object D.Json -> Effect Unit
send c reload mine merged theirs tapes = do
  replays <- O.fromFoldable <<< A.catMaybes <$> for (S.replays merged.stats) \name -> do
    here <- D.storeGet (Rp.prefix <> name)
    pure (Tuple name <$> (here <|> O.lookup name tapes))
  let next = store c reload mine merged replays
  if map (same merged) theirs == Just true then next
  else do
    let body = D.stringify { format: U.syncFormat, v: U.syncVersion, settings: merged.settings, stats: merged.stats, replays }
    G.put (O.singleton U.syncFile (notNull { content: body })) (failed c) next

-- | まとめた内容を端末に入れる
store :: Ctx -> Boolean -> Snap -> Snap -> O.Object D.Json -> Effect Unit
store c reload mine merged replays = do
  -- 通信中に切られていたら、端末は変えない
  on <- enabled
  if not on then finish c ""
  else do
    now <- local c.app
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
adopt :: Ctx -> Boolean -> Snap -> O.Object D.Json -> Effect Unit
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
    if reload && first && not game then D.reload else say (Tx.gist.syncedLater time)

-- ===== いつ行うか =====

-- | ゲーム中でなく、この端末で前にそろえたときから変わっていればそろえる
tick :: Ctx -> Effect Unit
tick c = do
  on <- enabled
  game <- inGame c.app
  when (on && not game) do
    base <- readBase
    mine <- local c.app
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
