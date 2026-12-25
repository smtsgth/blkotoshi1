-- | 全体のつなぎ役：ゲームの進行（毎フレームの処理）、プレイヤー間の攻撃、順位と結果、
-- | 起動（保存してある設定を読み、ボタンなどの結びつけを呼び出して、最初の画面を出す）、
-- | ボタン・タッチ・キーボードの入力
module Blk.Main (main) where

import Prelude

import Data.Array as A
import Data.Foldable (for_, lookup, traverse_)
import Data.Int (floor, toNumber)
import Data.Int.Bits ((.|.))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Nullable (toMaybe)
import Data.Number as N
import Data.String as Str
import Data.Traversable (for)
import Effect (Effect)
import Effect.Random (random)
import Effect.Unsafe (unsafePerformEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Blk.AIControl as AC
import Blk.Data.Game (rushRampMs)
import Blk.Data.Look (textScale)
import Blk.Data.Text as Tx
import Blk.Data.Ui (buzz, defaultSound, defaults, holdRepeat, keys, pauseKeys, repeats, swipe, vibes)
import Blk.Dom as D
import Blk.Effects as F
import Blk.Engine (Event(..), Game, Step)
import Blk.Engine as E
import Blk.Learn as Learn
import Blk.Look as Look
import Blk.Menu (applyTheme, hideOverlay, saveStats, showOverlay)
import Blk.Menu as Menu
import Blk.Perf as Perf
import Blk.Render as R
import Blk.Screen (App, Player, aiBudget, aiCfg, aiLabel, applyHelp, applySkin5, bindAppHeight, bindZoom, boardRect, callout, clearPlayers, closeZoom, draw, firefoxMaxRatio, heard, holdCount, isHumanSlot, layout, nameOf, paint, playing, resetCallouts, setSize, sfx, vibrate, watchLayout)
import Blk.Settings (el, fixed2, getB, getI, getN, loadAIs, loadSettings, onClick, ruleNow, targetOf, upTo)
import Blk.Sound as Snd
import Blk.Stats as S

-- ===== 進行の内部の値（手ざわりや見た目の値は Blk.Data） =====

-- | 1フレームで進める時間の上限(ms)。タブを離れたあとに、一気に進まないように
maxFrameMs :: Number
maxFrameMs = 100.0

-- | 画面の描き換えはおよそ毎秒この回数（小さい盤面を描く速さ miniFps が小さいときは、その分だけ描くのを飛ばす）
screenFps :: Int
screenFps = 60

-- | 盤面の大きさがまだ決まっていないときの、スワイプの基準にする1マス(px)
fallbackCell :: Number
fallbackCell = 20.0

-- | 自動せり上がりのあと、次の間隔を数え始める値(ms)（0 は「まだ始まっていない」の意味なので、1 から）
rushRestart :: Number
rushRestart = 1.0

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
-- |  効果音は、着地とレベルアップは人の盤面だけ、ほかは heard（人の盤面。全員 AI なら、拡大中の盤面か P1）のときに鳴らす
onEvent :: App -> Player -> Event -> Effect Unit
onEvent app p = case _ of
  Locked info -> do
    F.onLock p.fx info
    when p.human (sfx app (if info.hard then "hard" else "lock"))
    hd <- heard app p
    when (info.cleared > 0 && hd) (sfx app ("clear" <> show (min info.cleared E.tetrisLines))) -- 4行以上は同じ音
    when (info.combo >= E.comboFrom && hd) (Snd.play app.sound "combo" false info.combo) -- 続くほど音が高くなる
  Garbage n -> do
    F.onGarbage p.fx n
    hd <- heard app p
    when hd (sfx app "garbage")
    when p.human (vibrate app vibes.garbage)
  LevelUp _ -> when p.human (sfx app "levelup")
  -- 振動も消した行数で変える
  Cleared n -> when (p.human && p.i == 0) (vibrate app (fromMaybe [ 0 ] (A.index buzz (min n (A.length buzz - 1)))))
  Attack lines -> attack app p lines

-- | 攻撃（lines 段のおじゃま）を、まだ残っているほかのプレイヤーからランダムに1人へ送る。
-- | 受け取った側の game に E.receive で待機おじゃまを足し、送る演出（AttackFx）を出す
attack :: App -> Player -> Int -> Effect Unit
attack app p lines = do
  ps <- Ref.read app.players
  targets <- A.filterA (\q -> if q.i == p.i then pure false else not <<< _.over <$> Ref.read q.game) ps
  unless (A.null targets) do
    r <- random
    let t = fromMaybe p (A.index targets (floor (r * toNumber (A.length targets))))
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
      F.sendShot app.attack s.attackFx from to lines (F.hit t.fx lines)

-- | AI が盤面を動かすときの窓口（人の操作と違って、動かしたときの音は鳴らさない。置いたあとの演出や音は runStep でつく）
handleOf :: App -> Player -> AC.Handle
handleOf app p =
  { game: Ref.read p.game
  , move: \dx -> tryStep p (E.move dx)
  , rotate: tryStep p E.rotate
  , hold: tryStep p (E.hold E.anySlot)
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
      , pieces: if A.any (\x -> x.id == s.pieces) E.pieceSets then s.pieces else defaults.pieces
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
  F.clearShots app.attack
  resetCallouts
  sfx app "start"
  hideOverlay app
  pads <- el "pads"
  D.toggleClass pads "off" (not (maybe false _.human (A.head ps)))
  layout app
  D.perfNow >>= flip Ref.write app.last
  D.raf (loop app)

-- | 進めたフレームの数（小さい盤面を何フレームかに1回だけ描くとき、どのフレームで描くかを決める）
frameCount :: Ref Int
frameCount = unsafePerformEffect (Ref.new 0)

-- | 毎フレームの処理（requestAnimationFrame から呼ばれる）。順に：
-- |  ①前のフレームからの経過時間 dt を出す（maxFrameMs まで）
-- |  ②攻撃の演出を進める ③各プレイヤーを進める（stepPlayers） ④対戦なら自動せり上がり（rush）
-- |  ⑤脱落した人に順位をつける（rankOut） ⑥盤面を描く（変わったところだけ） ⑦終わりか、次のフレームを予約するか（nextFrame）
loop :: App -> Number -> Effect Unit
loop app now = do
  live <- playing app
  when live do
    t0f <- D.perfNow
    last <- Ref.read app.last
    let dt = min maxFrameMs (now - last)
    Ref.write now app.last
    Ref.modify_ (_ + dt) app.playTime
    F.updateShots app.attack dt
    F.drawShots app.attack
    ps <- Ref.read app.players
    stepPlayers app dt ps
    when (A.length ps > 1) (rush app dt)
    rankOut app ps
    p0 <- D.perfNow
    -- 小さい盤面は、設定の速さが画面の描き換えより遅いぶん、描くのを飛ばす（30fps なら2フレームに1回。見た目はほとんど変わらず、描く量が減る）
    frame <- Ref.modify (_ + 1) frameCount
    fps <- _.miniFps <$> Ref.read app.set
    paint app (frame `mod` max 1 (screenFps / fps) /= 0)
    p1 <- D.perfNow
    Perf.frame (now - last) (p1 - t0f) (p1 - p0)
    nextFrame app ps

-- | 各プレイヤーの演出を進め、AI に考えさせ、ゲームを dt 進める。
-- | AI は普段はワーカーで同時に考える。ワーカーが使えない環境では画面側で考え、
-- | 1フレームで考えすぎないよう、長く待っている AI から順に考える（必ず1人は考える）
stepPlayers :: App -> Number -> Array Player -> Effect Unit
stepPlayers app dt ps = do
  t0 <- D.perfNow
  thought <- Ref.new false
  keyed <- for ps \p -> do
    ai <- Ref.read p.ai
    ws <- maybe (pure 0.0) AC.waitSince ai
    pure { p, k: if ws == 0.0 then N.infinity else ws }
  for_ (map _.p (A.sortBy (comparing _.k) keyed)) \p -> do
    F.update p.fx dt
    g <- Ref.read p.game
    unless g.over do
      Ref.read p.ai >>= traverse_ \ai -> do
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

-- | 脱落した人に順位をつける（同時なら同じ順位）
rankOut :: App -> Array Player -> Effect Unit
rankOut app ps = do
  alive <- A.filterA (\p -> isNothing <$> Ref.read p.rank) ps
  out <- A.filterA (\p -> _.over <$> Ref.read p.game) alive
  for_ out \p -> do
    Ref.write (Just (A.length alive - A.length out + 1)) p.rank
    unless p.human (sfx app "out")
    Ref.read p.ai >>= traverse_ AC.died

-- | 終わりなら finish、そうでなければ次のフレームを予約する。
-- | 終わり：一人用は、目標まで遊んだか詰まったとき。対戦は、残りが1人以下になったか、人が脱落したとき
nextFrame :: App -> Array Player -> Effect Unit
nextFrame app ps = do
  let n = A.length ps
  left <- A.filterA (\p -> isNothing <$> Ref.read p.rank) ps
  m <- Ref.read app.match
  pt <- Ref.read app.playTime
  me <- for (A.head ps) \p -> { p, g: _, r: _ } <$> Ref.read p.game <*> Ref.read p.rank
  let
    meOver = maybe false _.g.over me
    -- 一人用のモード：目標の行数を消した、または時間になったら終わり
    solo = case m, me of
      Just x, Just q | n == 1 && not q.g.over ->
        if x.mode == "sprint" && q.g.lines >= x.target then Just (pure unit)
        else if x.mode == "ultra" && pt >= S.ultraLimit x.target then Just (Ref.write (S.ultraLimit x.target) app.playTime)
        else Nothing
      _, _ -> Nothing
  case solo of
    Just fix -> fix *> finish app true
    Nothing ->
      if (n == 1 && meOver) || (n > 1 && A.length left <= 1) || (n > 1 && maybe false (\q -> q.p.human && isJust q.r) me) then finish app false
      else D.raf (loop app)

-- | 自動せり上がり（長引いた対戦の決着用）。経過時間 elapsed が rushStart を過ぎたら、rushEvery ごとに、生き残っている全員へ
-- | rows 段を送る。rows は rushRampMs ごとに1段ずつ増える。最初の1回だけ「おじゃまタイム！」を出す。rushStart が 0 なら何もしない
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
      for_ ps \p -> F.say p.fx Tx.board.rush true textScale.rush false
      sfx app "rush"
    Ref.modify_ (_ + dt) app.rushT
    r <- Ref.read app.rushT
    when (r >= rushEvery) do
      Ref.write rushRestart app.rushT
      let rows = 1 + floor ((elapsed - rushStart) / rushRampMs)
      for_ ps \p -> do
        g <- Ref.read p.game
        unless g.over (Ref.write (E.receive rows g) p.game)

-- | 成績に記録する、1ゲームぶんの数字
gameInfo :: Game -> S.GameInfo
gameInfo g =
  { score: g.score, lines: g.lines, placed: g.placed, maxCombo: g.maxCombo
  , quads: fromMaybe 0 (A.index g.clearCounts E.tetrisLines), pentas: fromMaybe 0 (A.index g.clearCounts E.pentaLines) }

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
          vibrate app (if myRank == 1 then vibes.win else vibes.lose)
          sfx app (if myRank == 1 then "win" else "lose")
          pure if myRank == 1 then (if tie then Tx.common.tie else Tx.result.youWin) else Tx.result.youRank myRank
        else do
          let w = A.findIndex (_ == Just 1) ranks
          sfx app "win"
          pure case w of
            Just wi | not tie -> Tx.result.winner (Tx.common.player wi)
            _ -> Tx.common.tie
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
    mode = maybe "endless" _.mode m
    target = maybe 0 _.target m
    label = S.modeLabel mode target
    title = case mode of
      "sprint" -> if done then Tx.result.clear else Tx.result.over
      "ultra" -> if done then Tx.result.timeUp else Tx.result.over
      _ -> Tx.result.over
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
  let isNew = maybe false _.isNew res
  showOverlay app "result" title ((if me.human then "" else Tx.result.aiPrefix) <> label <> (if isNew then Tx.result.newRecord else ""))
  showResultStats app me true res
  vibrate app (if done then vibes.win else vibes.lose)
  sfx app (if done || isNew then "win" else "lose")

-- | 結果の画面の数字の表（数字と決まった文字だけ。打った文字は入らない）。solo：一人用か、
-- | res：新記録かとベスト（記録しなかったとき、対戦のときは Nothing）
showResultStats :: App -> Player -> Boolean -> Maybe { isNew :: Boolean, best :: Maybe Number } -> Effect Unit
showResultStats app p solo res = do
  g <- Ref.read p.game
  m <- Ref.read app.match
  pt <- Ref.read app.playTime
  let
    mode = maybe "vs" _.mode m
    isNew = maybe false _.isNew res
    info = gameInfo g
    row k v hot = "<div class=\"srow" <> (if hot then " hot" else "") <> "\"><span>" <> k <> "</span><b>" <> v <> "</b></div>"
    rows =
      (if solo && mode == "sprint" then [ row Tx.common.time (S.fmtTime pt 2) isNew ] else [])
        <> [ row Tx.common.score (S.num info.score) (solo && mode /= "sprint" && isNew), row Tx.common.lines (S.num info.lines) false ]
        <> (if not solo || mode == "endless" then [ row Tx.result.elapsed (S.fmtTime pt 1) false ] else [])
        <> [ row Tx.common.placed (S.num info.placed <> "<small>" <> Tx.result.perSecond (fixed2 (toNumber info.placed / max 1.0 (pt / 1000.0))) <> "</small>") false
           , row Tx.common.quads (Tx.common.times (show info.quads)) false
           ]
        <> (if g.cfg.pieces /= "tetro" then [ row Tx.common.pentas (Tx.common.times (show info.pentas)) false ] else [])
        <> [ row Tx.common.maxCombo (Tx.common.chain info.maxCombo) false ]
        <> case res of
          Just r -> [ row Tx.common.best (maybe Tx.common.dash (\b -> if mode == "sprint" then S.fmtTime b 2 else Tx.common.points (S.num (floor (b + 0.5)))) r.best) false ]
          Nothing -> []
  e <- el "resultStats"
  D.setHtml e ((if p.human then "" else "<p class=\"hint\">" <> Tx.result.aiNotRecorded <> "</p>") <> Str.joinWith "" rows)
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
    pure { k: fromMaybe 0 r, html: "\n    <li><b>" <> maybe Tx.result.alive Tx.common.rank r <> "</b><span>" <> nm <> (if p.human then "" else Tx.result.strength lb) <> "</span><span class=\"num\">" <> Tx.common.lineCount (show g.lines) <> "</span></li>" }
  e <- el "ranking"
  D.setHtml e (A.foldMap _.html (A.sortBy (comparing _.k) rows))
  D.setHidden e false

-- | 一時停止：loop は止まり（running かつ paused でない間だけ回る）、メニューを出す
pause :: App -> Effect Unit
pause app = do
  live <- playing app
  when live do
    Ref.write true app.paused
    sfx app "pause"
    showOverlay app "pause" Tx.menu.pauseTitle Tx.menu.pauseNote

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

-- | 人の操作。slot は HOLD の枠（E.anySlot なら空いている枠か先頭）
act :: App -> String -> Int -> Effect Unit
act app a slot = do
  live <- playing app
  ps <- Ref.read app.players
  for_ (A.head ps) \me -> do
    g <- Ref.read me.game
    when (live && me.human && not g.over) do
      case a of
        "left" -> tryStep me (E.move (-1)) >>= flip when (sfx app "move")
        "right" -> tryStep me (E.move 1) >>= flip when (sfx app "move")
        "down" -> do
          runStep app me (E.softDrop g)
          g' <- Ref.read me.game
          when (g'.pieceId == g.pieceId && g'.piece.y > g.piece.y) (sfx app "soft")
        "rotate" -> tryStep me E.rotate >>= flip when (sfx app "rotate")
        "rotateLeft" -> tryStep me E.rotateLeft >>= flip when (sfx app "rotate")
        "drop" -> runStep app me (E.hardDrop g)
        "hold" -> tryStep me (E.hold slot) >>= flip when (sfx app "hold")
        _ -> pure unit
      -- 描くのは毎フレームの paint に任せる（キャンバスは次のフレームで画面に出るので、ここで描いても早くならない。
      -- 前はここで全部描き直していて、ソフトドロップの連打などで重かった）

-- ===== 起動 =====

-- | 起動：①ブラウザごとの調整と下準備 ②保存してある設定・成績を読んで、画面全体の状態（App）を作る
-- | ③ボタン・タッチ・キーを、それぞれの処理に結びつける（画面ごとの bind〜） ④最初のメニューを出す
main :: Effect Unit
main = do
  prepare
  app <- newApp
  Menu.bindAI app
  Menu.bindMenu app
  onClick "startBtn" (start app)
  Menu.bindLearn app
  Menu.bindStats app
  bindPause app
  Menu.bindSound app
  bindHoldTap app
  Menu.bindGarbage app
  Menu.bindSizes app
  bindZoom app -- 拡大中の左右キーはゲームのキーより先に受け取るので、bindKeys より前に結びつける
  bindKeys app
  bindAppHeight app
  showFirst app

-- | 下準備：ブラウザごとの調整（Firefox は画素の倍率を抑え、作り置きの絵を ImageBitmap にする）、計測表示、ニューラルネットの重みの読み込み
prepare :: Effect Unit
prepare = do
  ua <- D.userAgent
  when (Str.contains (Str.Pattern "Firefox/") ua) (D.setMaxRatio firefoxMaxRatio *> Perf.setBitmap true)
  Perf.init -- ?perf で計測表示、?dpr=数 で倍率の上限
  Learn.init -- ニューラルネットの重み（保存してあるもの）を読む
  getB "perf" false >>= \on -> when on (Perf.setShown true)

-- | 保存してある設定・成績を読んで、画面全体の状態（App）を作る。
-- | App の中身は、設定（set）、演出（fxo）、音（snd）、AI の設定（ais）、成績（stats）、プレイヤー（players）、
-- | 進み具合（running・paused・elapsed・playTime）など。どれも Ref（あとから書き換えられる箱）で、画面の各部分が共有する
newApp :: Effect App
newApp = do
  set <- loadSettings >>= Ref.new
  reduce <- D.reducedMotion
  fxo <- (D.mergeTyped (F.defaultFx reduce) <$> D.storeGet "fx") >>= Ref.new
  snd <- (D.mergeTyped defaultSound <$> D.storeGet "sound") >>= Ref.new
  ais <- loadAIs >>= Ref.new
  -- 前の版の記録（一人用のベスト・対戦の勝敗）も引き継ぐ
  rawStats <- D.storeGet "stats"
  oldBest <- getN "best" 0.0
  oldWin <- getI "win" 0
  oldGames <- getI "games" 0
  stats <- Ref.new (S.load rawStats { best: oldBest, win: oldWin, games: oldGames })
  theme <- Ref.new Look.sodaTheme
  sound <- Snd.newSound (Ref.read snd <#> \s -> { sfx: s.sfx, bgm: s.bgm, soft: s.soft, inst: s.inst })
  attackFx <- el "fxLayer" >>= F.newAttackFx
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
  pure
    { set, fxo, snd, ais, stats, theme, sound, attack: attackFx, players, views, zoomIdx, zoomViews, painted, zpainted, running, paused, last
    , editing, elapsed, rushT, match, playTime, size, clearArmed, lastTag, measuring, vis }

-- | 再開・一時停止のボタン。ページが裏に回ったとき（別のアプリに切り替えたとき）は、自動で一時停止して音も止める
bindPause :: App -> Effect Unit
bindPause app = do
  onClick "resumeBtn" (resume app)
  onClick "pauseBtn" (pause app)
  D.onDoc "visibilitychange" \_ -> do
    hidden <- D.docHidden
    if hidden then pause app *> Snd.suspend app.sound else Snd.resume app.sound

-- | HOLD の枠をタップすると、その枠と入れ替える
bindHoldTap :: App -> Effect Unit
bindHoldTap app = do
  side0 <- el "side0"
  D.on side0 "pointerdown" \e -> do
    vs <- Ref.read app.views
    ps <- Ref.read app.players
    for_ (A.index vs 0) \v -> when (isJust v.sctx && maybe false _.human (A.head ps)) do
      r <- D.rect side0
      hc <- holdCount app
      let slot = R.holdSlotAt (D.clientY e - r.top) v.u hc
      when (slot >= 0) (D.preventDefault e *> act app "hold" slot)

-- | 操作ボタン・盤面のスワイプ・キーボード（中身は下の bindControls）
bindKeys :: App -> Effect Unit
bindKeys app = do
  buttons <- D.queryAll "[data-act]"
  p1 <- el "p1"
  overlay <- el "overlay"
  bindControls
    { buttons
    , surface: p1
    , cellSize: Ref.read app.views <#> \vs -> maybe fallbackCell (\v -> if v.cell == 0.0 then fallbackCell else v.cell) (A.head vs)
    , piece: Ref.read app.players >>= \ps -> maybe (pure 0) (\me -> _.pieceId <$> Ref.read me.game) (A.head ps)
    , act: \a -> act app a E.anySlot
    , pause: Ref.read app.paused >>= \p -> if p then resume app else pause app
    -- メニューが開いている間は、キーをゲームに使わない（スライダーやボタンをキーで操作できるように）
    , active: not <$> D.hasClass overlay "on"
    }

-- ===== 入力 =====
-- ボタン・盤面のタッチ・キーボードを「操作名」に変えて act に渡す。くり返しの間隔・スワイプの距離・キーの表は Blk.Data.Ui にある

-- | piece：今落ちているブロックの番号（はらう途中で固定されて、次のブロックに変わったかを見分ける）
-- | active：キーをゲームに使ってよいか（メニューが開いている間は使わない）
type Controls =
  { buttons :: Array D.Element
  , surface :: D.Element
  , cellSize :: Effect Number
  , piece :: Effect Int
  , act :: String -> Effect Unit
  , pause :: Effect Unit
  , active :: Effect Boolean
  }

-- | 入力を結びつける。操作は文字（left・right・down・rotate（右回り）・rotateLeft（左回り）・drop・hold）にして、c.act に渡す。
-- | ①ボタン：押した瞬間に1回。repeats の操作は、押し続けていれば holdRepeat のとおりにくり返す
-- | ②盤面のタッチ：最後に触れた指（マウス）だけを追う。
-- |   動かさずに離せば回転（盤面の左半分は左回り、右半分は右回り）。指が1マス進むごとに移動、下へは1マスの swipe.down 倍で1段下げ、
-- |   下へ素早くはらうと一気に落下、上へずらすと HOLD（1回のタッチで1回）。距離と時間は swipe のとおり。
-- |   はらう途中でも1段下げは出るので、そこで固定されたら、次のブロックは下げも落としもしない
-- | ③キーボード：keys の表のとおり。押しっぱなしのくり返しは repeats の操作だけ。pauseKeys は一時停止（文字を打つ欄では効かない）
bindControls :: Controls -> Effect Unit
bindControls c = bindButtons c *> bindSurface c *> bindKeyboard c

-- | ボタン：押しっぱなしで連続入力
bindButtons :: Controls -> Effect Unit
bindButtons c = do
  for_ c.buttons \b -> do
    a <- fromMaybe "" <<< toMaybe <$> D.getData b "act"
    t1 <- Ref.new Nothing
    t2 <- Ref.new Nothing
    let
      stop = do
        Ref.read t1 >>= for_ <@> D.clearTimeout_
        Ref.read t2 >>= for_ <@> D.clearInterval_
        D.toggleClass b "hold" false
    D.on b "pointerdown" \e -> do
      D.preventDefault e
      stop -- 前の指のくり返しを止めてから始める（指2本で押すと、止められないくり返しが残った）
      D.toggleClass b "hold" true
      c.act a
      when (A.elem a repeats) do
        t <- D.setTimeout_ holdRepeat.delay do
          i <- D.setInterval_ holdRepeat.every (c.act a)
          Ref.write (Just i) t2
        Ref.write (Just t) t1
    for_ [ "pointerup", "pointerleave", "pointercancel" ] \ev -> D.on b ev \_ -> stop
    D.on b "contextmenu" D.preventDefault

-- | 盤面：タップで回転（左半分は左回り・右半分は右回り）、左右スワイプで移動、下スワイプで落下、素早く下へはらうと一気に落下、上スワイプでHOLD
bindSurface :: Controls -> Effect Unit
bindSurface c = do
  -- id：追っている指。sx・sy：次の1歩を測り始める所。x0・y0・t0・piece：触れた所・時刻と、そのとき落ちていたブロック
  st <- Ref.new { id: 0, sx: Nothing, sy: 0.0, x0: 0.0, y0: 0.0, t0: 0.0, piece: 0, moved: false, held: false }
  let
    -- 追っている指のときだけ f をする（置いたままの指のわずかな動きで、ブロックが横に動いていた）
    tracked e f = do
      s <- Ref.read st
      when (D.pointerId e == s.id) (for_ s.sx (f s))
    release = Ref.modify_ (_ { sx = Nothing }) st
  D.on c.surface "pointerdown" \e -> do
    now <- D.dateNow
    piece <- c.piece
    let x = D.clientX e
    let y = D.clientY e
    Ref.write { id: D.pointerId e, sx: Just x, sy: y, x0: x, y0: y, t0: now, piece, moved: false, held: false } st
  D.on c.surface "pointermove" \e -> tracked e \s sx ->
    -- マウスを盤面の外で離すと pointerup が来ないので、押していないのに動いたら、そこで終わりにする
    if D.pointerType e == "mouse" && D.buttons e == 0 then release
    else do
      cell <- c.cellSize
      let
        x = D.clientX e
        y = D.clientY e
        dx = x - sx
        dy = y - s.sy
        step = max cell swipe.minStep
        down = step * swipe.down
      -- 1歩動いたら、もう一方の向きはそこから測り直す（指の向きがぶれても、横の移動中に HOLD や下げ、
      -- 下げている間に横の移動にならないように）。余りは次の1歩に残す（速くなぞっても、指の分だけ動くように）
      if dy >= down && dy > N.abs dx then do
        let n = floor (dy / down)
        for_ (A.range 1 n) \_ -> do
          -- 触れてすぐ（はらっている途中かもしれない）は、固定されて次のブロックになっていたら下げない
          now <- D.dateNow
          piece <- c.piece
          when (now - s.t0 >= swipe.flickMs || piece == s.piece) (c.act "down")
        Ref.modify_ (_ { sx = Just x, sy = s.sy + toNumber n * down, moved = true }) st
      else if dy <= -step * swipe.up && N.abs dy > N.abs dx && not s.held then do
        c.act "hold"
        Ref.modify_ (_ { sx = Just x, held = true, moved = true }) st
      else when (N.abs dx >= step) do
        let n = floor (N.abs dx / step)
        for_ (A.range 1 n) \_ -> c.act (if dx > 0.0 then "right" else "left")
        Ref.modify_ (_ { sx = Just (sx + (if dx > 0.0 then step else -step) * toNumber n), sy = y, moved = true }) st
  D.on c.surface "pointerup" \e -> tracked e \s _ -> do
    now <- D.dateNow
    let
      dx = D.clientX e - s.x0
      dy = D.clientY e - s.y0
      -- はらい：すぐ離し、触れた所から下へ（横より縦に大きく）離れている。
      -- 1段下げた所（sy）から測ると、下げながらはらったぶんが引かれて、ほとんど当たらない
      flick = now - s.t0 < swipe.flickMs && dy > swipe.flickPx && dy > N.abs dx
    if flick then do
      piece <- c.piece
      when (piece == s.piece) (c.act "drop")
    else when (not s.moved) do
      r <- D.rect c.surface
      c.act (if s.x0 < r.left + r.width / 2.0 then "rotateLeft" else "rotate")
    release
  D.on c.surface "pointercancel" \e -> tracked e \_ _ -> release

-- | キーボード
bindKeyboard :: Controls -> Effect Unit
bindKeyboard c = do
  D.onDoc "keydown" \e -> do
    let k = D.key e
    ok <- c.active
    case lookup k keys of
      -- 押しっぱなしのくり返しは、続けて動く操作だけに使う（Space を押し続けると、何個も落ちていた）
      Just a | ok -> D.preventDefault e *> unless (D.keyRepeat e && not (A.elem a repeats)) (c.act a)
      _ -> do
        -- 名前などを打っている欄では、p で再開しない
        typing <- D.matches (D.target e) "input[type=text], textarea"
        when (A.elem k pauseKeys && not typing && not (D.keyRepeat e)) c.pause

-- ===== 最初の画面 =====

-- | 起動して最初の画面：保存してある色や背景を反映して、メニューを出し、盤面を配置する
showFirst :: App -> Effect Unit
showFirst app = do
  s <- Ref.read app.set
  Look.setPentoColors s.pentoColor
  applySkin5 app
  setSize app s.cols s.rows
  bodyEl <- D.body
  b <- Look.applyBackground s.bg bodyEl 1.0 -- 表に無い id なら無地に戻す
  Ref.modify_ (_ { bg = b.id }) app.set
  applyTheme app s.theme
  applyHelp app
  showOverlay app "menu" Tx.appName ""
  layout app
  watchLayout app
