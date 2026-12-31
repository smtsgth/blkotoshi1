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

-- | 自動共有を始める。返すのは「今すぐそろえる」
bindSync :: App -> Effect (Effect Unit)
bindSync app = do
  -- この画面で共有の途中か（鍵の仕組みが無いブラウザでは、これだけが二重に走るのを止める）
  busy <- Ref.new false
  -- トークンが使えないときは、入れ直すか読み込み直すまで、くり返さない
  refused <- Ref.new ""
  -- 持っている鍵を返す
  release <- Ref.new (pure unit :: Effect Unit)
  let
    say = putText "gistSync"

    -- 1回の共有の流れ：run（3つの中身を読んでまとめる）→ send（Gist に書く）→ apply（端末に入れる）→ adopt（画面に出す）。
    -- どこで終わっても finish を通して、鍵を返す

    -- 共有を終える：知らせを出して、鍵を返す
    finish text = do
      Ref.write false busy
      say text
      join (Ref.read release)

    -- 通信がうまくいかなかったとき
    failed status = do
      when (G.refusedToken status) (G.token >>= flip Ref.write refused)
      finish (G.failText Tx.gist.syncOffline status)

    -- reload：設定が変わっていたら、読み込み直して反映する（起動したときだけ）
    run reload = do
      running <- Ref.read busy
      on <- enabled
      t <- G.token
      bad <- Ref.read refused
      -- 2つのタブが同時にまとめると、同じ分を2回足すので、鍵を取れた1つだけが進む
      unless (running || not on || t == bad) $ D.withLock U.syncLock false \done -> do
        Ref.write done release
        Ref.write true busy
        base <- readBase
        mine <- local app
        G.find failed case _ of
          Nothing -> send reload mine mine Nothing O.empty
          Just g -> G.content g U.syncFile failed \text -> case text of
            Nothing -> send reload mine mine Nothing O.empty
            Just body -> case toMaybe (D.parseJson body) of
              Just j
                | (D.field j "format" >>= D.asString) == Just U.syncFormat
                , (D.field j "v" >>= D.asNumber) == Just (toNumber U.syncVersion)
                , Just theirs <- snapOf j ->
                    send reload mine (merge base mine theirs) (Just theirs) (fromMaybe O.empty (D.field j "replays" >>= D.asObject))
              -- 読めない中身（新しい版の形式など）は、上書きしない
              _ -> finish Tx.gist.syncBad

    -- まとめた内容 merged を Gist に書いて（中身が同じなら書かない）、書けたら端末に入れる
    send reload mine merged theirs tapes = do
      replays <- A.catMaybes <$> for (S.replays merged.stats) \name -> do
        here <- D.storeGet (Rp.prefix <> name)
        pure (Tuple name <$> (here <|> O.lookup name tapes))
      let done = apply reload mine merged (O.fromFoldable replays)
      if map (same merged) theirs == Just true then done
      else do
        let body = D.stringify { format: U.syncFormat, v: U.syncVersion, settings: merged.settings, stats: merged.stats, replays: O.fromFoldable replays }
        G.put (O.singleton U.syncFile (notNull { content: body })) failed done

    apply reload mine merged replays = do
      -- 通信中に切られていたら、端末は変えない
      on <- enabled
      if not on then finish ""
      else do
        now <- local app
        -- 通信中に変わっていなければそのまま、変わっていれば、その分を足す
        let final = if same now mine then merged else merge (Just (baseOf mine)) now merged
        -- 先に、どの成績も使っていないリプレイを消して空きを作り、成績を保存する
        Rp.prune (S.replays final.stats <> S.replays now.stats)
        saved <- D.storeTry "stats" final.stats
        if not saved then do
          -- 端末は変えない。Gist には mine の分が入っているので、そろえた内容は mine にする（次も二重に足さず、相手の分も消えない）
          remember mine
          finish Tx.gist.syncNoRoom
        else do
          remember merged
          adopt reload final replays

    -- 次にまとめるときの「前にそろえた内容」。覚えられなければ忘れる（次は初めてのときと同じようにまとめる）
    remember snap = do
      kept <- D.storeTry U.syncBaseKey snap
      unless kept (D.storeRemove U.syncBaseKey)

    -- 成績を保存できたあと：画面の成績・リプレイ・設定を final にする
    adopt reload final replays = do
      Ref.write final.stats app.stats
      Rp.prune (S.replays final.stats)
      for_ (S.replays final.stats) \name -> do
        here <- D.storeGet (Rp.prefix <> name)
        when (isNothing here) (for_ (O.lookup name replays) (D.storeTry (Rp.prefix <> name)))
      changed <- A.catMaybes <$> for (O.toUnfoldable final.settings) \(Tuple k v) -> do
        old <- D.storeGet k
        if map D.canon old == Just (D.canon v) then pure Nothing
        else do
          D.storeSet k v
          pure (Just k)
      Menu.renderRecord app
      time <- D.fmtDate <$> D.dateNow
      finish (Tx.gist.synced time)
      unless (A.null changed) do
        game <- inGame app
        first <- el "menuView" >>= flip D.matches ".hero"
        if reload && first && not game then D.reload else say (Tx.gist.syncedLater time)

    -- ゲーム中でなく、この端末で前にそろえたときから変わっていればそろえる
    tick = do
      on <- enabled
      game <- inGame app
      when (on && not game) do
        base <- readBase
        mine <- local app
        unless (D.canon base == D.canon (Just (baseOf mine))) (run false)

  void (D.setInterval_ U.syncEvery tick)
  D.onDoc "visibilitychange" \_ -> do
    hidden <- D.docHidden
    game <- inGame app
    unless (hidden || game) (run false)
  run true
  pure (run false)
