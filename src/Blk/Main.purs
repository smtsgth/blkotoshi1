-- | 全体のつなぎ役：メニュー、ゲーム進行、プレイヤー間の攻撃、順位、画面の配置と高さ
module Blk.Main (main) where

import Prelude

import Blk.AIControl (ParamKind(..))
import Blk.AIControl as AC
import Blk.AttackFx as AF
import Blk.Look as BG
import Blk.Canvas as C
import Blk.Dom as D
import Blk.Effects as F
import Blk.Engine (Event(..), Game, Step)
import Blk.Engine as E
import Blk.Input as Input
import Blk.Settings (closestN, dataOf, el, fixed2, garbageRules, getB, getI, getN, idx, intOf, jsNum, loadAIs, loadSettings, numOf, ruleNow, targetOf, upTo)
import Blk.Learn as Learn
import Blk.Perf as Perf
import Blk.Look as Look
import Blk.Render as R
import Blk.Sound as Snd
import Blk.Stats as S
import Blk.Look as T
import Data.Array as A
import Data.Foldable (all, for_)
import Data.Int (floor, toNumber)
import Data.Int.Bits ((.|.))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Nullable (toMaybe)
import Data.Number as N
import Data.String as Str
import Data.Traversable (for)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Random (random)
import Effect.Unsafe (unsafePerformEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Blk.Menu (adjust, applyTheme, changeSize, closeAI, closeLearn, openLearn, fmtParam, garbageHtml, hideOverlay, modifyAI, openAI, renderAI, renderGarbage, renderMenu, renderPresets, renderRecord, renderSound, saveAIs, saveSound, seg, setGarbage, showOverlay, unsafeHead)
import Blk.Screen (App, applyHelp, Player, aiBudget, aiCfg, aiLabel, applySkin5, boardRect, buzz, callout, clearPlayers, closeZoom, draw, firefoxMaxRatio, goZoom, heard, holdCount, inGame, isHumanSlot, layout, maybe', nameOf, openZoom, paint, resetCallouts, setSize, sfx, showZoomPos, traverse_, vibrate)

-- ===== 進行 =====
-- 全体の流れ：start でゲームを作る → loop が毎フレーム「時間を進める・AI を動かす・脱落を判定する・描く」を繰り返す
-- → 決着がつくと finish（結果の画面）。1手ごとの処理は Blk.Engine が「新しい状態＋起きたこと（Event）」で返し、
-- ここではその Event に応じて音・振動・攻撃などを行う。プレイヤーは Player（盤面の状態 game を Ref で持つ）。

-- | エンジンの結果（新しい状態と起きたこと）を受けて、状態を入れ替え、起きたことを1つずつ onEvent で処理する
runStep :: App -> Player -> Step -> Effect Unit
runStep app p st = do
  Ref.write st.game p.game
  for_ st.events (onEvent app p)

-- | 移動・回転・HOLD のような「できないこともある」操作。成功したら状態を入れ替えて true、できなければ何もせず false
tryStep :: Player -> (Game -> Maybe Game) -> Effect Boolean
tryStep p f = do
  g <- Ref.read p.game
  case f g of
    Just g' -> Ref.write g' p.game *> pure true
    Nothing -> pure false

-- | エンジンが知らせた「起きたこと」に応じた反応：
-- |  Locked＝着地（演出・効果音。消した行数・連続で音を変える）、Garbage＝おじゃまがせり上がった、
-- |  LevelUp＝レベルが上がった、Cleared＝行を消した（振動）、Attack＝攻撃を送る（attack へ）。
-- |  効果音は heard（その盤面の音を鳴らしてよいか。人の盤面か、AI だけの観戦のとき）で絞る
onEvent :: App -> Player -> Event -> Effect Unit
onEvent app p = case _ of
  Locked info -> do
    F.onLock p.fx info
    when p.human (sfx app (if info.hard then "hard" else "lock"))
    hd <- heard app p
    when (info.cleared > 0 && hd) (sfx app ("clear" <> show (min info.cleared 4)))
    when (info.combo >= 2 && hd) (Snd.play app.sound "combo" false info.combo) -- 続くほど音が高くなる
  Garbage n -> do
    F.onGarbage p.fx n
    hd <- heard app p
    when hd (sfx app "garbage")
    when p.human (vibrate app [ 40 ])
  LevelUp _ -> when p.human (sfx app "levelup")
  -- 振動も消した行数で変える
  Cleared n -> when (p.human && p.i == 0) (vibrate app (fromMaybe [ 0 ] (idx buzz (min n 4))))
  Attack lines -> attack app p lines

-- | 攻撃（lines 段のおじゃま）を、まだ残っているほかのプレイヤーからランダムに1人へ送る。
-- | 受け取った側の game に E.receive で待機おじゃまを足し、送る演出（AttackFx）を出す
attack :: App -> Player -> Int -> Effect Unit
attack app p lines = do
  ps <- Ref.read app.players
  targets <- A.filterA (\q -> if q.i == p.i then pure false else not <<< _.over <$> Ref.read q.game) ps
  unless (A.null targets) do
    r <- random
    let t = fromMaybe p (idx targets (floor (r * toNumber (A.length targets))))
    Ref.modify_ (E.receive lines) t.game
    hd <- heard app p
    when hd (sfx app "attack")
    -- 送った演出：送った側に「P3へ +2」、受け取る盤面へ飛ばし、届いたら受け取った側がはじける
    s <- Ref.read app.set
    unless (s.attackFx == "none") do
      o <- Ref.read app.fxo
      when o.text (nameOf app t.i >>= F.sent p.fx lines)
      from <- boardRect app p.i
      to <- boardRect app t.i
      AF.send app.attack s.attackFx from to lines (F.hit t.fx lines)

-- | AI が盤面を動かすときの窓口（人の操作と違って音は鳴らさない）
handleOf :: App -> Player -> AC.Handle
handleOf app p =
  { game: Ref.read p.game
  , move: \dx -> tryStep p (E.move dx)
  , rotate: tryStep p E.rotate
  , hold: tryStep p (E.hold (-1))
  , hardDrop: Ref.read p.game >>= runStep app p <<< E.hardDrop
  , softDrop: Ref.read p.game >>= runStep app p <<< E.softDrop
  }

-- | ゲームを始める：設定（人数・ブロックの種類・盤面の大きさ・おじゃま）から、人数ぶんの Player を作る。
-- | 人以外のプレイヤーには AI（AC.newCtl）をつける。乱数のたねはプレイヤーごとに別（同じ並びにならないように）。
-- | 最後に表示を整えて、毎フレームの loop を始める
start :: App -> Effect Unit
start app = do
  clearPlayers app -- 前のゲームのワーカーを止める
  s <- Ref.read app.set
  let rule = ruleNow s
  setSize app rule.cols rule.rows
  sz <- Ref.read app.size
  let n = s.count
  Ref.write (Just { n, mode: if n == 1 then s.mode else "vs", target: if n == 1 then targetOf s s.mode else 0, rule }) app.match
  Ref.write 0.0 app.playTime
  let
    cfg =
      { cols: sz.cols, rows: sz.rows, holdCount: s.hold, garbageDelay: s.garbageDelay, comboRate: s.comboRate
      , pieces: if A.any (\x -> x.id == s.pieces) E.pieceSets then s.pieces else "tetro"
      , pentoRatio: max 0.0 (min 1.0 (toNumber s.pentoRatio / 100.0))
      }
  ps <- for (upTo 0 (n - 1)) \i -> do
    r <- random
    game <- Ref.new (E.newGame cfg (floor (r * 2147483648.0) .|. 1))
    fx <- F.newFx app.fxo
    ai <- Ref.new Nothing
    rank <- Ref.new Nothing
    let p = { i, game, human: isHumanSlot s i, fx, ai, rank }
    unless p.human do
      ctl <- AC.newCtl (handleOf app p) (aiCfg app i) true
      Ref.write (Just ctl) ai
    F.setOnCallout fx (callout i)
    pure p
  Ref.write ps app.players
  Ref.write true app.running
  Ref.write false app.paused
  Ref.write 0.0 app.elapsed
  Ref.write 0.0 app.rushT
  closeZoom app
  AF.clear app.attack
  resetCallouts
  sfx app "start"
  hideOverlay app
  pads <- el "pads"
  D.toggleClass pads "off" (not (maybe' false _.human (A.head ps)))
  layout app
  D.perfNow >>= flip Ref.write app.last
  D.raf (loop app)

-- | 描いたフレームの数（小さい盤面を30fpsにするため、奇数・偶数を見る）
frameCount :: Ref Int
frameCount = unsafePerformEffect (Ref.new 0)

-- | 毎フレームの処理（requestAnimationFrame から呼ばれる）。順に：
-- |  ①前のフレームからの経過時間 dt を出す（100ms を超えたら100msとみなす。タブを離れたあとに一気に進まないため）
-- |  ②攻撃の演出を進める ③各プレイヤーについて、演出の時間を進め、AI に考えさせ（ワーカーがなければ画面側で）、エンジンを dt 進める
-- |  ④対戦なら自動せり上がり（rush） ⑤脱落した人に順位をつける ⑥盤面を描く（変わったところだけ）
-- |  ⑦終わり（一人用の目標・全員脱落・自分が脱落）なら finish、そうでなければ次のフレームを予約
loop :: App -> Number -> Effect Unit
loop app now = do
  running <- Ref.read app.running
  paused <- Ref.read app.paused
  when (running && not paused) do
    t0f <- D.perfNow
    last <- Ref.read app.last
    let dt = min 100.0 (now - last)
    Ref.write now app.last
    Ref.modify_ (_ + dt) app.playTime
    AF.update app.attack dt
    AF.draw app.attack
    -- AI は普段はワーカーで同時に考える。ワーカーが使えない環境では画面側で考え、
    -- 1フレームで考えすぎないよう、長く待っている AI から順に考える（必ず1人は考える）
    t0 <- D.perfNow
    thought <- Ref.new false
    ps <- Ref.read app.players
    keyed <- for ps \p -> do
      ai <- Ref.read p.ai
      ws <- maybe' (pure 0.0) AC.waitSince ai
      pure { p, k: if ws == 0.0 then infinity else ws }
    for_ (map _.p (A.sortBy (comparing _.k) keyed)) \p -> do
      F.update p.fx dt
      g <- Ref.read p.game
      unless g.over do
        Ref.read p.ai >>= for_ <@> \ai -> do
          w <- AC.hasWorker ai
          np <- AC.needsPlan ai
          th' <- Ref.read thought
          t1 <- D.perfNow
          let
            mustThink = not w && np
            canThink = not th' || t1 - t0 < aiBudget
          AC.update ai dt canThink
          when (mustThink && canThink) (Ref.write true thought)
        Ref.read p.game >>= runStep app p <<< E.update dt
    let n = A.length ps
    when (n > 1) (rush app dt)
    -- 脱落した人に順位をつける（同時なら同じ順位）
    alive <- A.filterA (\p -> isNothing <$> Ref.read p.rank) ps
    out <- A.filterA (\p -> _.over <$> Ref.read p.game) alive
    for_ out \p -> do
      Ref.write (Just (A.length alive - A.length out + 1)) p.rank
      unless p.human (sfx app "out")
      Ref.read p.ai >>= for_ <@> AC.died
    left <- A.filterA (\p -> isNothing <$> Ref.read p.rank) ps
    p0 <- D.perfNow
    -- 小さい盤面は、設定が30fpsなら2フレームに1回だけ描く（見た目はほとんど変わらず、描く量が減る）
    frame <- Ref.modify (_ + 1) frameCount
    fps <- _.miniFps <$> Ref.read app.set
    paint app (fps == 30 && frame `mod` 2 == 1)
    p1 <- D.perfNow
    Perf.frame (now - last) (p1 - t0f) (p1 - p0)
    m <- Ref.read app.match
    pt <- Ref.read app.playTime
    me <- for (A.head ps) \p -> { p, g: _, r: _ } <$> Ref.read p.game <*> Ref.read p.rank
    let
      meOver = maybe' false _.g.over me
      -- 一人用のモード：目標の行数を消した、または時間になったら終わり
      solo = case m, me of
        Just x, Just q | n == 1 && not q.g.over ->
          if x.mode == "sprint" && q.g.lines >= x.target then Just (pure unit)
          else if x.mode == "ultra" && pt >= toNumber x.target * 60000.0 then Just (Ref.write (toNumber x.target * 60000.0) app.playTime)
          else Nothing
        _, _ -> Nothing
    case solo of
      Just fix -> fix *> finish app true
      Nothing ->
        if (n == 1 && meOver) || (n > 1 && A.length left <= 1) || (n > 1 && maybe' false (\q -> q.p.human && isJust q.r) me) then finish app false
        else D.raf (loop app)
  where
  infinity = N.infinity

-- | 自動せり上がり。経過時間 elapsed が rushStart を過ぎたら、rushEvery ごとに、生き残っている全員へ rows 段を送る。
-- | rows は20秒ごとに1段ずつ増える。rushStart が 0 のときは何もしない。最初の1回だけ「おじゃまタイム！」を出す
-- | 長引いた対戦の決着用：一定時間後、全員の下から定期的にせり上がる。段数はだんだん増える
rush :: App -> Number -> Effect Unit
rush app dt = do
  set <- Ref.read app.set
  let rushStart = set.rushStart
      rushEvery = set.rushEvery
  Ref.modify_ (_ + dt) app.elapsed
  elapsed <- Ref.read app.elapsed
  unless (rushStart <= 0.0 || elapsed < rushStart) do
    ps <- Ref.read app.players
    r0 <- Ref.read app.rushT
    when (r0 == 0.0) do
      for_ ps \p -> F.say p.fx "おじゃまタイム！" true 1.0 false
      sfx app "rush"
    Ref.modify_ (_ + dt) app.rushT
    r <- Ref.read app.rushT
    when (r >= rushEvery) do
      Ref.write 1.0 app.rushT
      let rows = 1 + floor ((elapsed - rushStart) / 20000.0)
      for_ ps \p -> do
        g <- Ref.read p.game
        unless g.over (Ref.write (E.receive rows g) p.game)

-- | 成績に記録する、1ゲームぶんの数字
gameInfo :: Game -> S.GameInfo
gameInfo g =
  { score: g.score, lines: g.lines, placed: g.placed, maxCombo: g.maxCombo
  , quads: fromMaybe 0 (idx g.clearCounts 4), pentas: fromMaybe 0 (idx g.clearCounts 5) }

-- | 成績を端末（localStorage の blk-stats）に保存する
saveStats :: App -> Effect Unit
saveStats app = Ref.read app.stats >>= D.storeSet "stats"

-- | ゲームの終わり。対戦なら順位を決めて（最後の1人は1位）、人なら成績に記録し、結果の画面（順位・数字）を出す。
-- | 1位が2人以上なら引き分け。一人用は finishSolo へ。
-- | done：一人用のモードで目標まで遊びきったか（ラインを消しきった・時間になった）
finish :: App -> Boolean -> Effect Unit
finish app done = do
  Ref.write false app.running
  Learn.finished
  ps <- Ref.read app.players
  let n = A.length ps
  left <- A.filterA (\p -> isNothing <$> Ref.read p.rank) ps
  when (n > 1 && A.length left == 1) (for_ left \p -> Ref.write (Just 1) p.rank)
  draw app
  for_ (A.head ps) \me ->
    if n == 1 then finishSolo app me done
    else do
      ranks <- for ps \p -> Ref.read p.rank
      myRank <- fromMaybe 0 <$> Ref.read me.rank
      g <- Ref.read me.game
      -- 最後の2人が同時に詰まったときは引き分け（1位が2人以上）
      let tie = A.length (A.filter (_ == Just 1) ranks) > 1
      title <-
        if me.human then do
          m <- Ref.read app.match
          pt <- Ref.read app.playTime
          now <- D.dateNow
          for_ m \x -> do
            Ref.modify_ (S.recordVs now { n, rank: myRank, tie: tie && myRank == 1, game: gameInfo g, ms: pt, rule: x.rule }) app.stats
            saveStats app
          vibrate app (if myRank == 1 then [ 40, 60, 40 ] else [ 200 ])
          sfx app (if myRank == 1 then "win" else "lose")
          pure if myRank == 1 then (if tie then "引き分け" else "あなたの優勝！") else "あなたは " <> show myRank <> "位"
        else do
          let w = A.findIndex (_ == Just 1) ranks
          sfx app "win"
          pure case w of
            Just wi | not tie -> "P" <> show (wi + 1) <> " の優勝"
            _ -> "引き分け"
      showOverlay app "result" title ""
      showRanking app
      showResultStats app me false Nothing

-- | 一人用の結果。モード（sprint・ultra・endless）ごとのタイトルを決め、人なら記録して、新記録かどうかを画面に出す
finishSolo :: App -> Player -> Boolean -> Effect Unit
finishSolo app me done = do
  g <- Ref.read me.game
  m <- Ref.read app.match
  pt <- Ref.read app.playTime
  let
    mode = maybe' "endless" _.mode m
    target = maybe' 0 _.target m
    label = S.modeLabel mode target
    title = case mode of
      "sprint" -> if done then "クリア！" else "ゲームオーバー"
      "ultra" -> if done then "タイムアップ！" else "ゲームオーバー"
      _ -> "ゲームオーバー"
  res <-
    if me.human then case m of
      Just x -> do
        now <- D.dateNow
        d <- Ref.read app.stats
        let r = S.recordSolo now { mode, target, rule: x.rule, game: gameInfo g, ms: pt, done } d
        Ref.write r.data app.stats
        saveStats app
        pure (Just { isNew: r.isNew, best: toMaybe r.rec.best })
      Nothing -> pure Nothing
    else pure Nothing
  let isNew = maybe' false _.isNew res
  showOverlay app "result" title ((if me.human then "" else "AI・") <> label <> (if isNew then "　★新記録！" else ""))
  showResultStats app me true res
  vibrate app (if done then [ 40, 60, 40 ] else [ 200 ])
  sfx app (if done || isNew then "win" else "lose")

-- | 結果の数字（数字と決まった文字だけ）
showResultStats :: App -> Player -> Boolean -> Maybe { isNew :: Boolean, best :: Maybe Number } -> Effect Unit
showResultStats app p solo res = do
  g <- Ref.read p.game
  m <- Ref.read app.match
  pt <- Ref.read app.playTime
  let
    mode = maybe' "vs" _.mode m
    isNew = maybe' false _.isNew res
    row k v hot = "<div class=\"srow" <> (if hot then " hot" else "") <> "\"><span>" <> k <> "</span><b>" <> v <> "</b></div>"
    rows =
      (if solo && mode == "sprint" then [ row "タイム" (S.fmtTime pt 2) isNew ] else [])
        <> [ row "得点" (S.num g.score) (solo && mode /= "sprint" && isNew), row "行数" (S.num g.lines) false ]
        <> (if not solo || mode == "endless" then [ row "時間" (S.fmtTime pt 1) false ] else [])
        <> [ row "置いたブロック" (S.num g.placed <> "<small>（1秒に" <> fixed2 (toNumber g.placed / max 1.0 (pt / 1000.0)) <> "個）</small>") false
           , row "4行消し" (show (fromMaybe 0 (idx g.clearCounts 4)) <> "回") false
           ]
        <> (if g.cfg.pieces /= "tetro" then [ row "5行消し" (show (fromMaybe 0 (idx g.clearCounts 5)) <> "回") false ] else [])
        <> [ row "最大の連続" (show g.maxCombo <> "連続") false ]
        <> case res of
          Just r -> [ row "ベスト" (maybe' "—" (\b -> if mode == "sprint" then S.fmtTime b 2 else S.num (floor (b + 0.5)) <> "点") r.best) false ]
          Nothing -> []
  e <- el "resultStats"
  D.setHtml e ((if p.human then "" else "<p class=\"hint\">AIの結果は記録しません</p>") <> Str.joinWith "" rows)
  D.setHidden e false

-- | 結果の画面の順位表（順位の小さい順。まだ残っている人は「残り」）
showRanking :: App -> Effect Unit
showRanking app = do
  ps <- Ref.read app.players
  rows <- for ps \p -> do
    r <- Ref.read p.rank
    g <- Ref.read p.game
    nm <- nameOf app p.i
    lb <- aiLabel app p.i
    pure { k: fromMaybe 0 r, html: "\n    <li><b>" <> maybe' "残り" (\x -> show x <> "位") r <> "</b><span>" <> nm <> (if p.human then "" else "（" <> lb <> "）") <> "</span><span class=\"num\">" <> show g.lines <> "ライン</span></li>" }
  e <- el "ranking"
  D.setHtml e (A.foldMap _.html (A.sortBy (comparing _.k) rows))
  D.setHidden e false

-- | 一時停止：loop は止まり（running かつ paused でない間だけ回る）、メニューを出す
pause :: App -> Effect Unit
pause app = do
  running <- Ref.read app.running
  paused <- Ref.read app.paused
  when (running && not paused) do
    Ref.write true app.paused
    sfx app "pause"
    showOverlay app "pause" "一時停止" "AIの調整はそのまま反映されます。人数や1人めの変更は「最初から」で反映されます。"

-- | 再開：時間の基準（last）を今にそろえて、loop を動かし直す（止めていた間が経過時間にならないように）
resume :: App -> Effect Unit
resume app = do
  running <- Ref.read app.running
  paused <- Ref.read app.paused
  when (running && paused) do
    Ref.write false app.paused
    sfx app "resume"
    hideOverlay app
    D.perfNow >>= flip Ref.write app.last
    D.raf (loop app)

-- | 人の操作。slot は HOLD の枠（-1 なら空いている枠か先頭）
act :: App -> String -> Int -> Effect Unit
act app a slot = do
  running <- Ref.read app.running
  paused <- Ref.read app.paused
  ps <- Ref.read app.players
  for_ (A.head ps) \me -> do
    g <- Ref.read me.game
    when (running && not paused && me.human && not g.over) do
      case a of
        "left" -> tryStep me (E.move (-1)) >>= flip when (sfx app "move")
        "right" -> tryStep me (E.move 1) >>= flip when (sfx app "move")
        "down" -> do
          runStep app me (E.softDrop g)
          g' <- Ref.read me.game
          when (g'.pieceId == g.pieceId && g'.piece.y > g.piece.y) (sfx app "soft")
        "rotate" -> tryStep me E.rotate >>= flip when (sfx app "rotate")
        "drop" -> runStep app me (E.hardDrop g)
        "hold" -> tryStep me (E.hold slot) >>= flip when (sfx app "hold")
        _ -> pure unit
      -- 描くのは毎フレームの paint に任せる（キャンバスは次のフレームで画面に出るので、ここで描いても早くならない。
      -- 前はここで全部描き直していて、ソフトドロップの連打などで重かった）

-- ===== 画面の高さ =====
-- | アプリの中の表示では、ページを入れる枠が「実際に見えている範囲」より高いことがある
-- | （窓の高さを測っても枠の高さしか分からない）。そこで、ページ全体を覆う見えない目印を置き、
-- | 画面に実際に映っている部分の大きさを調べて、ゲームをその範囲に収める
-- | 見えている範囲の高さ（--app-h）と上の位置（--app-top）を CSS の変数に入れる。画面の配置はこの変数で決まる
applyAppHeight :: App -> Effect Unit
applyAppHeight app = do
  v <- Ref.read app.vis
  let
    known = v.h > 120.0 && v.h < v.winH - 2.0 -- 見えている範囲が分かればそちらを使う
    h = if known then v.h else v.winH
    top = if known then v.top else 0.0
  when (h > 0.0) (D.rootVar "--app-h" (show (N.round h # floor') <> "px"))
  D.rootVar "--app-top" (show (N.round top # floor') <> "px")
  where
  floor' = floor

-- | 窓の高さを測り直して、applyAppHeight でゲームの高さを合わせ直す
fitAppHeight :: App -> Effect Unit
fitAppHeight app = do
  h <- D.viewportHeight
  Ref.modify_ (_ { winH = h }) app.vis
  applyAppHeight app

-- ===== 起動 =====

-- | 起動：①ブラウザごとの調整（Firefox は画素の倍率を抑える）②保存してある設定・成績・重みを読む
-- | ③画面全体の状態（App）を作る ④ボタン・タッチ・キーを、それぞれの処理に結びつける ⑤最初のメニューを出す。
-- | App の中身は、設定（set）、演出（fxo）、音（snd）、AI の設定（ais）、成績（stats）、プレイヤー（players）、
-- | 進み具合（running・paused・elapsed・playTime）など。どれも Ref（あとから書き換えられる箱）で、画面の各部分が共有する
main :: Effect Unit
main = do
  ua <- D.userAgent
  when (Str.contains (Str.Pattern "Firefox/") ua) (C.setMaxRatio firefoxMaxRatio *> Perf.setBitmap true)
  Perf.init -- ?perf で計測表示、?dpr=数 で倍率の上限
  Learn.init -- ニューラルネットの重み（保存してあるもの）を読む
  getB "perf" false >>= \on -> unless (not on) (Perf.setShown true)
  set <- loadSettings >>= Ref.new
  reduce <- D.reducedMotion
  fxo <- (D.mergeTyped (F.defaultFx reduce) <$> D.storeGet "fx") >>= Ref.new
  snd <- (D.mergeTyped { sfx: 0.7, bgm: 0.4, soft: 0.6, track: "soyokaze", inst: "bell" } <$> D.storeGet "sound") >>= Ref.new
  ais <- loadAIs >>= Ref.new
  -- 前の版の記録（一人用のベスト・対戦の勝敗）も引き継ぐ
  rawStats <- D.storeGet "stats"
  oldBest <- getN "best" 0.0
  oldWin <- getI "win" 0
  oldGames <- getI "games" 0
  stats <- Ref.new (S.load (D.fromJson rawStats) { best: oldBest, win: oldWin, games: oldGames })
  theme <- Ref.new (unsafeHead T.themes)
  sound <- Snd.newSound (Ref.read snd <#> \s -> { sfx: s.sfx, bgm: s.bgm, soft: s.soft, inst: s.inst })
  attackEl <- el "fxLayer"
  attackFx <- AF.newAttackFx attackEl
  players <- Ref.new []
  views <- Ref.new []
  zoomIdx <- Ref.new Nothing
  zoomViews <- Ref.new []
  painted <- Ref.new []
  zpainted <- Ref.new []
  running <- Ref.new false
  paused <- Ref.new false
  last <- Ref.new 0.0
  editing <- Ref.new 0
  elapsed <- Ref.new 0.0
  rushT <- Ref.new 0.0
  match <- Ref.new Nothing
  playTime <- Ref.new 0.0
  s0 <- Ref.read set
  size <- Ref.new (E.clampSize s0.cols s0.rows)
  clearArmed <- Ref.new 0.0
  lastTag <- Ref.new ""
  measuring <- Ref.new false
  vis <- Ref.new { winH: 0.0, top: 0.0, h: 0.0 }
  let
    app =
      { set, fxo, snd, ais, stats, theme, sound, attack: attackFx, players, views, zoomIdx, zoomViews, painted, zpainted, running, paused, last
      , editing, elapsed, rushT, match, playTime, size, clearArmed, lastTag, measuring, vis }
    whenIdle f = do
      game <- inGame app
      unless game f

  -- AI の調整画面：スライダーやスイッチを動かすたびに、その CPU の設定を更新して保存する。
  -- プリセットのボタンは、決まった設定を一度に入れる。「全AIにこの設定を使う」は、今の設定を全員に写す
  paramList <- el "paramList"
  D.on paramList "input" \e -> do
    let t = D.target e
    key <- fromMaybe "" <<< toMaybe <$> D.getData t "key"
    i <- Ref.read app.editing
    for_ (A.find (\p -> p.key == key) AC.params) \p -> do
      case p.kind of
        Toggle tg -> D.getChecked t >>= \v -> modifyAI app i (tg.set v)
        Slider sl -> do
          v <- numOf <$> D.getValue t
          modifyAI app i (sl.set v)
          el ("out-" <> key) >>= flip D.setText (fmtParam sl.step sl.unit v)
      saveAIs app
      renderPresets app
  presetSeg <- el "presetSeg"
  D.on presetSeg "click" \e -> do
    b <- closestN (D.target e) "[data-preset]"
    k <- maybe' (pure Nothing) (\x -> dataOf x "preset") b
    for_ k \id -> do
      i <- Ref.read app.editing
      modifyAI app i (const (AC.makeConfig id))
      saveAIs app
      renderAI app
  copyAll <- el "copyAll"
  D.on copyAll "click" \_ -> do
    i <- Ref.read app.editing
    src <- aiCfg app i
    Ref.modify_ (map (const src)) app.ais
    saveAIs app
    D.setText copyAll "全AIに反映しました"
    void (D.setTimeout_ 1400 (D.setText copyAll "全AIにこの設定を使う"))
  el "aiBack" >>= \b -> D.on b "click" \_ -> closeAI app
  el "aiDone" >>= \b -> D.on b "click" \_ -> closeAI app

  -- メニューのボタン：押されたボタンの data-○○ 属性を見て、何の設定かを決める（1つの listener で全部受ける）。
  -- 人数・モード・ブロックの種類・色・見た目・演出・音など、押した項目の値を設定（set）に入れて保存し、メニューを描き直す
  menuView <- el "menuView"
  D.on menuView "click" \e -> do
    mb <- closestN (D.target e) "button"
    for_ mb \b -> do
      let d = dataOf b
      count <- d "count"
      mode <- d "mode"
      target <- d "target"
      pcol <- d "pcol"
      pieces <- d "pieces"
      next <- d "next"
      hold <- d "hold"
      p1 <- d "p1"
      tune <- d "tune"
      themeId <- d "themeId"
      bg <- d "bg"
      skin5 <- d "skin5"
      skin <- d "skin"
      atkShake <- d "atkShake"
      atk <- d "atk"
      fx <- d "fx"
      perf <- d "perf"
      minifps <- d "minifps"
      help <- d "help"
      let
        restart = whenIdle (clearPlayers app *> layout app)
      case unit of
        _
          | Just v <- count -> do
              Ref.modify_ (_ { count = intOf v }) app.set
              D.storeSet "count" (intOf v)
              renderMenu app
              restart
          | Just v <- mode -> do
              Ref.modify_ (_ { mode = v }) app.set -- モードは次のゲームから
              D.storeSet "mode" v
              renderMenu app
              restart
          | Just v <- target -> do
              s <- Ref.read app.set
              if s.mode == "sprint" then do
                Ref.write s { sprintLines = intOf v } app.set
                D.storeSet "sprintLines" (intOf v)
              else do
                Ref.write s { ultraMin = intOf v } app.set
                D.storeSet "ultraMin" (intOf v)
              renderMenu app
              restart
          | Just v <- pcol -> do
              let on = v == "true" -- 色はすぐ変わる
              Ref.modify_ (_ { pentoColor = on }) app.set
              D.storeSet "pentoColor" on
              Look.setPentoColors on
              applySkin5 app
              renderMenu app
              draw app
          | Just v <- pieces -> do
              Ref.modify_ (_ { pieces = v }) app.set -- 次のゲームから
              D.storeSet "pieces" v
              renderMenu app
          | Just v <- next -> do
              Ref.modify_ (_ { next = intOf v }) app.set -- 表示数はプレイ中でもすぐ変わる
              D.storeSet "next" (intOf v)
              renderMenu app
              layout app
          | Just v <- hold -> do
              Ref.modify_ (_ { hold = intOf v }) app.set -- HOLD の数は次のゲームから
              D.storeSet "hold" (intOf v)
              renderMenu app
              restart
          | Just v <- p1 -> do
              Ref.modify_ (_ { p1 = v }) app.set
              D.storeSet "p1" v
              renderMenu app
              restart
          | Just v <- tune -> openAI app (intOf v)
          | Just v <- themeId -> applyTheme app v
          | Just v <- bg -> do
              bodyEl <- D.body
              b' <- BG.applyBackground v bodyEl 1.0
              Ref.modify_ (_ { bg = b'.id }) app.set
              D.storeSet "bg" b'.id
              renderMenu app
          | Just v <- skin5 -> do
              Ref.modify_ (_ { skin5 = v }) app.set
              D.storeSet "skin5" v
              applySkin5 app
              renderMenu app
              draw app
          | Just v <- skin -> do
              Ref.modify_ (_ { skin = v }) app.set
              D.storeSet "skin" v
              renderMenu app
              draw app
          | Just v <- atkShake -> do
              Ref.modify_ (_ { atkShake = numOf v }) app.fxo -- プレイ中でもすぐ反映
              Ref.read app.fxo >>= D.storeSet "fx"
              renderMenu app
          | Just v <- atk -> do
              Ref.modify_ (_ { attackFx = v }) app.set
              D.storeSet "attackFx" v
              renderMenu app
          | Just v <- help -> do
              Ref.modify_ (_ { help = v == "1" }) app.set
              D.storeSet "help" (v == "1")
              applyHelp app
              renderMenu app
          | Just v <- minifps -> do
              Ref.modify_ (_ { miniFps = intOf v }) app.set
              D.storeSet "miniFps" (intOf v)
              renderMenu app
              draw app
          | Just pv <- perf -> do
              let on = pv == "1"
              Perf.setShown on
              D.storeSet "perf" on
              renderMenu app
          | Just v <- fx -> do
              o <- Ref.read app.fxo
              let
                o' =
                  if v == "*" then
                    let on = not (all (\x -> F.getOpt x.key o) F.fxOptions) in A.foldl (\acc x -> F.setOpt x.key on acc) o F.fxOptions
                  else F.setOpt v (not (F.getOpt v o)) o
              Ref.write o' app.fxo
              D.storeSet "fx" o'
              renderMenu app
          | otherwise -> pure unit
  el "startBtn" >>= \b -> D.on b "click" \_ -> start app
  -- 学習の画面：開くときに中身を作り、中のボタンは data-learn 属性で Learn.action に渡す
  -- ニューラルネットCPUの学習：開いたときに中身を作る
  el "learnOpen" >>= \b -> D.on b "click" \_ -> Learn.render *> openLearn
  el "learnBack" >>= \b -> D.on b "click" \_ -> closeLearn app
  learnView <- el "learnView"
  D.on learnView "click" \e -> do
    mb <- closestN (D.target e) "button"
    for_ mb \b -> do
      learn <- dataOf b "learn"
      for_ learn \v -> do
        s <- Ref.read app.set
        sz <- Ref.read app.size
        Learn.action v
          { cols: sz.cols, rows: sz.rows, pieces: s.pieces, pentoRatio: toNumber s.pentoRatio / 100.0
          , comboRate: s.comboRate, delayMs: s.garbageDelay }
  Learn.render
  -- 成績：開いたときに中身を作る。「すべて消す」は押し間違えないよう2回押しで
  statsBox <- el "statsBox"
  D.on statsBox "toggle" \_ -> do
    open <- D.isOpen statsBox
    when open do
      s <- Ref.read app.set
      d <- Ref.read app.stats
      el "statsBody" >>= flip D.setHtml (S.html d (ruleNow s))
  statsClear <- el "statsClear"
  D.on statsClear "click" \_ -> do
    now <- D.dateNow
    armed <- Ref.read app.clearArmed
    if now - armed > 3000.0 then do
      Ref.write now app.clearArmed
      D.setText statsClear "もう一度押すと消えます"
      void $ D.setTimeout_ 3100 do
        t <- D.dateNow
        a <- Ref.read app.clearArmed
        when (t - a >= 3000.0) (D.setText statsClear "成績をすべて消す")
    else do
      Ref.write 0.0 app.clearArmed
      Ref.write S.empty app.stats
      saveStats app
      D.setText statsClear "消しました"
      void (D.setTimeout_ 1400 (D.setText statsClear "成績をすべて消す"))
      renderMenu app
  -- 盤面をタップすると拡大（観戦用。人が操作している盤面は拡大しない）
  -- 盤面をタップすると拡大（自分が操作している盤面は除く）。拡大中はタップで戻る
  arena <- el "arena"
  D.on arena "click" \e -> do
    let t = D.target e
    inZoom <- closestN t "#zoom"
    onSide <- closestN t ".side"
    pane <- closestN t ".pane"
    case inZoom, onSide, pane of
      Just _, _, _ -> closeZoom app
      _, Just _, _ -> pure unit -- HOLD・NEXT の帯は拡大しない
      _, _, Just pe -> do
        i <- maybe' 0 intOf <$> dataOf pe "i"
        ps <- Ref.read app.players
        unless (maybe' false _.human (idx ps i)) (openZoom app i)
      _, _, _ -> pure unit
  -- 再開・一時停止。ページが裏に回ったとき（別のアプリに切り替えたとき）は、自動で一時停止して音も止める
  el "resumeBtn" >>= \b -> D.on b "click" \_ -> resume app
  el "pauseBtn" >>= \b -> D.on b "click" \_ -> pause app
  D.onDoc "visibilitychange" \_ -> do
    hidden <- D.docHidden
    if hidden then pause app *> Snd.suspend sound else Snd.resume sound

  -- 最初のタップで音を使えるようにし、BGM を流し始める
  D.onDocCaptureUntil "pointerdown" \_ -> do
    ok <- Snd.unlock sound
    when ok do
      has <- Snd.hasBgm sound
      s <- Ref.read app.snd
      when (not has && s.track /= "off") (Snd.setBgm sound s.track)
    pure ok
  sfxGrid <- el "sfxGrid"
  D.setHtml sfxGrid (seg Snd.sfxList \x -> "<button type=\"button\" class=\"chip\" data-sfx=\"" <> x.id <> "\">" <> x.name <> "</button>")
  D.on sfxGrid "click" \e -> do
    b <- closestN (D.target e) "[data-sfx]"
    k <- maybe' (pure Nothing) (\x -> dataOf x "sfx") b
    for_ k \id -> do
      ok <- Snd.unlock sound
      when ok (Snd.play sound id true 0)
  bgmSeg <- el "bgmSeg"
  D.on bgmSeg "click" \e -> do
    b <- closestN (D.target e) "[data-track]"
    k <- maybe' (pure Nothing) (\x -> dataOf x "track") b
    for_ k \id -> do
      Ref.modify_ (_ { track = id }) app.snd
      saveSound app
      renderSound app
      ok <- Snd.unlock sound
      when ok (Snd.setBgm sound id) -- "off" なら止まる
  instSeg <- el "instSeg"
  D.on instSeg "click" \e -> do
    b <- closestN (D.target e) "[data-inst]"
    k <- maybe' (pure Nothing) (\x -> dataOf x "inst") b
    for_ k \id -> do
      Ref.modify_ (_ { inst = id }) app.snd
      saveSound app
      renderSound app
      ok <- Snd.unlock sound
      when ok (Snd.play sound "clear3" true 0 *> Snd.play sound "rotate" true 0) -- 試しに鳴らす
  for_ [ "bgmVol" /\ "bgm", "sfxVol" /\ "sfx", "softVol" /\ "soft" ] \(id /\ k) -> do
    input <- el id
    D.on input "input" \_ -> do
      raw <- D.getValue input
      let v = numOf raw / 100.0
      Ref.modify_ (\s -> if k == "bgm" then s { bgm = v } else if k == "sfx" then s { sfx = v } else s { soft = v }) app.snd
      el (k <> "Out") >>= flip D.setText raw
      Snd.applyVolume sound
      saveSound app
  -- やわらかさ・効果音の音量を決めたら、試しに鳴らす
  for_ [ "softVol", "sfxVol" ] \id -> el id >>= \input -> D.on input "change" \_ -> do
    ok <- Snd.unlock sound
    when ok (Snd.play sound "clear2" true 0 *> Snd.play sound "hard" true 0)
  -- メニューのボタンを押したときの音（スタート・再開はそれぞれの音を鳴らす）
  overlay <- el "overlay"
  D.on overlay "click" \e -> do
    b <- closestN (D.target e) "button"
    for_ b \be -> do
      skip <- D.matches be "#startBtn, #resumeBtn, [data-sfx]"
      unless skip (sfx app "tap")
  renderSound app

  -- HOLD の枠をタップすると、その枠と入れ替える
  side0 <- el "side0"
  D.on side0 "pointerdown" \e -> do
    vs <- Ref.read app.views
    ps <- Ref.read app.players
    for_ (idx vs 0) \v -> when (isJust v.sctx && maybe' false _.human (A.head ps)) do
      r <- D.rect side0
      hc <- holdCount app
      let slot = R.holdSlotAt (D.clientY e - r.top) v.u hc
      when (slot >= 0) (D.preventDefault e *> act app "hold" slot)

  -- おじゃまのルール：Settings.garbageRules の表から、スライダーと −／＋ボタンの部品を作る（項目を足すときは表に1行足すだけ）
  el "garbageVols" >>= flip D.setHtml (A.foldMap garbageHtml garbageRules)
  tipT <- Ref.new Nothing
  let
    showTip r = do
      for_ garbageRules \q -> el (q.id <> "Tip") >>= flip D.setHidden (q.key /= r.key)
      Ref.read tipT >>= for_ <@> D.clearTimeout_
      t <- D.setTimeout_ 5000 (for_ garbageRules \q -> el (q.id <> "Tip") >>= flip D.setHidden true)
      Ref.write (Just t) tipT
  for_ garbageRules \r -> do
    el (r.id <> "In") >>= \input -> D.on input "input" \_ ->
      D.getValue input >>= \v -> setGarbage app r (numOf v) *> showTip r
    D.queryAll ("[data-tip=\"" <> r.key <> "\"]") >>= traverse_ \b -> D.on b "click" \_ -> showTip r
    D.queryAll ("[data-reset=\"" <> r.key <> "\"]") >>= traverse_ \b -> D.on b "click" \_ -> setGarbage app r r.def *> showTip r
  -- −／＋ボタン：押しっぱなしで続けて変わる
  for_ garbageRules \r -> D.queryAll ("[data-adj=\"" <> r.key <> "\"]") >>= traverse_ \b -> do
    t1 <- Ref.new Nothing
    t2 <- Ref.new Nothing
    let
      stopRep = do
        Ref.read t1 >>= for_ <@> D.clearTimeout_
        Ref.read t2 >>= for_ <@> D.clearInterval_
    D.on b "pointerdown" \e -> do
      D.preventDefault e
      d <- maybe' 0.0 numOf <$> dataOf b "d"
      let go = adjust app r d *> showTip r
      go
      t <- D.setTimeout_ 400 (D.setInterval_ 60 go >>= \i -> Ref.write (Just i) t2)
      Ref.write (Just t) t1
    for_ [ "pointerup", "pointerleave", "pointercancel" ] \ev -> D.on b ev \_ -> stopRep
  renderGarbage app

  -- 盤面の大きさ
  el "colsIn" >>= \input -> D.on input "input" \_ -> do
    v <- intOf <$> D.getValue input
    s <- Ref.read app.set
    changeSize app v s.rows
  el "rowsIn" >>= \input -> D.on input "input" \_ -> do
    v <- intOf <$> D.getValue input
    s <- Ref.read app.set
    changeSize app s.cols v
  el "sizeReset" >>= \b -> D.on b "click" \_ -> changeSize app 10 20 *> renderMenu app
  zpages <- el "zpages"
  D.on zpages "click" \e -> closestN (D.target e) ".zpage" >>= \z -> when (isJust z) (closeZoom app) -- 盤面をタップで閉じる
  el "zclose" >>= \b -> D.on b "click" \_ -> closeZoom app
  el "zprev" >>= \b -> D.on b "click" \_ -> goZoom app (-1)
  el "znext" >>= \b -> D.on b "click" \_ -> goZoom app 1
  D.onPassive zpages "scroll" \_ -> do
    sl <- D.getScrollLeft zpages
    cw <- D.clientWidth zpages
    zi <- Ref.read app.zoomIdx
    ps <- Ref.read app.players
    let i = floor (N.round (sl / cw))
    case zi of
      Just z | i /= z && isJust (idx ps i) -> Ref.write (Just i) app.zoomIdx *> showZoomPos app
      _ -> pure unit
  -- 拡大中、自分が操作していなければ左右キーで切り替え（ゲームのキーより先に受け取る）
  D.onDoc "keydown" \e -> do
    zi <- Ref.read app.zoomIdx
    ps <- Ref.read app.players
    when (isJust zi && not (maybe' false _.human (A.head ps))) do
      case D.key e of
        "ArrowLeft" -> goZoom app (-1)
        "ArrowRight" -> goZoom app 1
        "Escape" -> closeZoom app *> D.stopImmediate e -- 一時停止まではしない
        _ -> pure unit

  buttons <- D.queryAll "[data-act]"
  p1 <- el "p1"
  Input.bindControls
    { buttons
    , surface: p1
    , cellSize: Ref.read app.views <#> \vs -> maybe' 20.0 (\v -> if v.cell == 0.0 then 20.0 else v.cell) (A.head vs)
    , act: \a -> act app a (-1)
    , pause: Ref.read app.paused >>= \p -> if p then resume app else pause app
    -- メニューが開いている間は、キーをゲームに使わない（スライダーやボタンをキーで操作できるように）
    , active: not <$> D.hasClass overlay "on"
    }

  -- 5マスの割合（4マス＋5マスのとき、次のゲームから）
  el "ratioIn" >>= \input -> D.on input "input" \_ -> do
    v <- intOf <$> D.getValue input
    Ref.modify_ (_ { pentoRatio = v }) app.set
    D.storeSet "pentoRatio" v
    el "ratioOut" >>= flip D.setText (show v <> "%")
    renderRecord app

  -- 画面の高さ：窓の大きさや向きが変わるたびに、ゲームの高さを合わせ直す（アプリ内の表示では枠が見えている範囲より高いことがある）
  fitAppHeight app
  D.onWindow "resize" (fitAppHeight app)
  D.onViewportResize (fitAppHeight app)
  D.onWindow "orientationchange" (void (D.setTimeout_ 300 (fitAppHeight app)))
  D.watchVisible \top h -> do
    Ref.modify_ (_ { top = top, h = h }) app.vis
    applyAppHeight app

  -- 起動
  s1 <- Ref.read app.set
  Look.setPentoColors s1.pentoColor
  applySkin5 app
  setSize app s1.cols s1.rows
  bodyEl <- D.body
  b0 <- BG.applyBackground s1.bg bodyEl 1.0 -- 表に無い id なら無地に戻す
  Ref.modify_ (_ { bg = b0.id }) app.set
  applyTheme app s1.theme
  applyHelp app
  showOverlay app "menu" "ブロック落とし" ""
  layout app
  D.onResizeObs arena (layout app)
  -- 名前欄の高さが変わったら（文字の読み込みや文字の大きさの設定）配置し直す
  pane0 <- D.closest p1 ".pane"
  for_ (toMaybe pane0) \pe -> D.queryIn pe ".tag" >>= \tn -> for_ (toMaybe tn) \tag ->
    D.onResizeObs tag do
      w <- D.offsetWidth tag
      h <- D.offsetHeight tag
      let key = jsNum w <> "x" <> jsNum h
      lastKey <- Ref.read app.lastTag
      unless (key == lastKey) (Ref.write key app.lastTag *> layout app)
  D.fontsReady (F.clearTextCache *> R.clearLabelCache *> layout app)
