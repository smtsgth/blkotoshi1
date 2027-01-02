-- | 全体のつなぎ役：ゲームの進行（毎フレームの処理）、プレイヤー間の攻撃、順位と結果、リプレイの再生、
-- | 起動（保存してある設定を読み、ボタンなどの結びつけを呼び出して、最初の画面を出す）、
-- | ボタン・タッチ・キーボードの入力
module Blk.Main (main) where

import Prelude

import Data.Array as A
import Data.Foldable (for_, lookup, maximum, traverse_)
import Data.Int (floor, toNumber)
import Data.Int.Bits ((.|.))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Nullable (toMaybe)
import Data.Number as N
import Data.Number.Format (toString)
import Data.String as Str
import Data.Traversable (for)
import Effect (Effect)
import Effect.Random (random)
import Effect.Unsafe (unsafePerformEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Blk.AIControl as AC
import Blk.Data.Game (replayVersion, rushRampMs, seedRange, stepMs, sprint, ultra, endless, piecesTetro)
import Blk.Data.Look (textScale)
import Blk.Data.Text as Tx
import Blk.Data.Ui
  ( aiBudget, blockedKeys, buzz, defaultSound, defaults, fallbackCell, firefoxMaxRatio, holdRepeat, keyRepeat, keys, maxFrameMs, pauseKeys, repeats, replaySpeeds
  , replayTailMs, screenFps, swipe, tapClickMs, timeDigits, vibes, warmMs )
import Blk.Dom as D
import Blk.Effects as F
import Blk.Engine (Event(..), Game, Step)
import Blk.Engine as E
import Blk.Learn as Learn
import Blk.Look as Look
import Blk.Menu (hideOverlay, saveStats, setTheme, showOverlay)
import Blk.Demo (bindDemo)
import Blk.Menu as Menu
import Blk.Perf as Perf
import Blk.Render as R
import Blk.Replay as Rp
import Blk.Screen (App, Player, aiCfg, aiLabel, applyHelp, applySkin5, bindAppHeight, bindZoom, boardRect, callout, clearPlayers, closeZoom, draw, hasHuman, heard, inGame, holdCount, isHumanSlot, isReplay, layout, nameOf, p1Human, paint, playing, resetCallouts, setSize, sfx, vibrate, watchLayout)
import Blk.Settings (closestN, dataOf, el, fixed2, focusOn, getB, getI, getN, loadAIs, loadSettings, newRepeater, onClick, putText, ruleNow, setHide, targetOf, upTo)
import Blk.Sound as Snd
import Blk.Sync (bindSync)
import Blk.Gist (bindGist)
import Blk.Transfer (bindTransfer)
import Blk.Stats as S

-- ===== 進行の目印の値（調整できる値は Blk.Data） =====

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

-- | 盤面への操作（移動・回転・HOLD・落下・おじゃまの受け取り）は、すべてここを通して、リプレイ用に記録する。
-- | できないことをしようとしたときは、何もせず false
doOp :: App -> Player -> Rp.Op -> Effect Boolean
doOp app p op = do
  g <- Ref.read p.game
  case Rp.run op g of
    Just st -> do
      Ref.modify_ (Rp.note op) p.rec
      runStep app p st
      pure true
    Nothing -> pure false

-- | 盤面を stepMs だけ進める（詰まった盤面は進めない）
tickBoard :: App -> Player -> Effect Unit
tickBoard app p = do
  g <- Ref.read p.game
  unless g.over do
    Ref.modify_ Rp.advanced p.rec
    runStep app p (E.update stepMs g)

-- | 経った時間 dt を stepMs ごとに区切って、盤面を何回進めるかを返す（余りは次に回す）
ticks :: App -> Number -> Effect Int
ticks app dt = do
  total <- (_ + dt) <$> Ref.read app.acc
  let n = floor (total / stepMs)
  Ref.write (total - toNumber n * stepMs) app.acc
  pure n

-- | n 回くり返す
times :: Int -> Effect Unit -> Effect Unit
times n f = for_ (upTo 1 n) \_ -> f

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
  Attack lines -> do
    watching <- isReplay app
    unless watching (attack app p lines) -- リプレイでは、受け取った側の記録から出す

-- | 攻撃（lines 段のおじゃま）を、まだ残っているほかのプレイヤーからランダムに1人へ送る。
-- | 受け取った側の game に待機おじゃまを足し、送る演出（showShot）を出す
attack :: App -> Player -> Int -> Effect Unit
attack app p lines = do
  ps <- Ref.read app.players
  targets <- A.filterA (\q -> if q.i == p.i then pure false else not <<< _.over <$> Ref.read q.game) ps
  unless (A.null targets) do
    r <- random
    let t = fromMaybe p (A.index targets (floor (r * toNumber (A.length targets))))
    void (doOp app t (Rp.Receive lines (Just p.i)))
    showShot app p t lines

-- | おじゃまを送った演出：送った側に「P3へ +2」、受け取る盤面へ飛ばし、届いたら受け取った側がはじける
showShot :: App -> Player -> Player -> Int -> Effect Unit
showShot app p t lines = do
  -- 音は、聞かせる盤面（人の盤面。全員 AI なら、拡大している盤面か P1）が送ったときだけ
  hd <- heard app p
  when hd (sfx app "attack")
  s <- Ref.read app.set
  unless (s.attackFx == "none") do
    o <- Ref.read app.fxo
    -- 送った側の盤面に、相手の名前と段数を出す
    when o.text (nameOf app t.i >>= F.sent p.fx lines)
    from <- boardRect app p.i
    to <- boardRect app t.i
    -- 送った盤面から相手の盤面へ飛ばす（届いたときに F.hit で相手の盤面を揺らす）
    F.sendShot app.attack s.attackFx from to lines (F.hit t.fx lines)

-- | AI が盤面を動かすときの窓口（人の操作と違って、動かしたときの音は鳴らさない。置いたあとの演出や音は onEvent でつく）
handleOf :: App -> Player -> AC.Handle
handleOf app p =
  { game: Ref.read p.game
  , move: \dx -> doOp app p (Rp.Move dx)
  , rotate: doOp app p Rp.Rotate
  , hold: doOp app p (Rp.Hold E.anySlot)
  , hardDrop: void (doOp app p Rp.Hard)
  , softDrop: void (doOp app p Rp.Soft)
  }

-- | ゲームを始める：設定（人数・ブロックの種類・盤面の大きさ・おじゃま）から、人数ぶんの Player を作る。
-- | 人以外のプレイヤーには AI（AC.newCtl）をつける。乱数のたねはプレイヤーごとに別（同じ並びにならないように）。
-- | 最後に表示を整えて、毎フレームの loop を始める
start :: App -> Effect Unit
start app = do
  clearPlayers app -- 前のゲームのワーカーを止める
  Ref.write Nothing app.replay
  s <- Ref.read app.set
  -- 盤面の大きさは、ここで今の設定にする（ゲーム中に変えても、次のゲームから）
  let rule = ruleNow s
  setSize app rule.cols rule.rows
  sz <- Ref.read app.size
  let n = s.count
  -- このゲームの人数・モード・目標・ルール（途中で設定を変えても、これは変わらない）
  Ref.write (Just { n, mode: if n == 1 then s.mode else "vs", target: if n == 1 then targetOf s s.mode else 0, rule }) app.match
  let
    cfg =
      { cols: sz.cols, rows: sz.rows, holdCount: s.hold, garbageDelay: s.garbageDelay, comboRate: s.comboRate
      , pieces: if A.any (\x -> x.id == s.pieces) E.pieceSets then s.pieces else defaults.pieces
      , pentoRatio: max 0.0 (min 1.0 (toNumber s.pentoRatio / 100.0))
      }
  -- 1人ずつ作る。乱数の種は人ごとに違い、CPU には考える役（ctl）を付ける
  ps <- for (upTo 0 (n - 1)) \i -> do
    r <- random
    p <- newPlayer app cfg i (floor (r * seedRange) .|. 1) (isHumanSlot s i)
    unless p.human do
      ctl <- AC.newCtl (handleOf app p) (aiCfg app i) true
      Ref.write (Just ctl) p.ai
    pure p
  Ref.write ps app.players
  begin app ps

-- | 1人ぶんの部品を作る（seed：乱数のたね）
newPlayer :: App -> E.Cfg -> Int -> Int -> Boolean -> Effect Player
newPlayer app cfg i seed human = do
  game <- Ref.new (E.newGame cfg seed)
  fx <- F.newFx app.fxo
  ai <- Ref.new Nothing
  rank <- Ref.new Nothing
  rec <- Ref.new (Rp.newRec seed)
  F.setOnCallout fx (callout i)
  pure { i, game, human, fx, ai, rank, rec }

-- | プレイヤーがそろったら（遊ぶときもリプレイも）、盤面を出して動かし始める
begin :: App -> Array Player -> Effect Unit
begin app ps = do
  -- 状態と時計を、始めの値にする
  Ref.write true app.running
  Ref.write false app.paused
  Ref.write 0.0 app.elapsed
  Ref.write 0.0 app.rushT
  Ref.write 0.0 app.playTime
  Ref.write Nothing app.stopped
  Ref.write (stepMs / 2.0) app.acc -- 画面の描き換えの間隔が揺れても、1フレームに1回ずつ進むように
  -- 前のゲームの残り（拡大表示・飛んでいるおじゃま・連続の表示）を片付ける
  closeZoom app
  F.clearShots app.attack
  resetCallouts
  Snd.unlock app.sound >>= flip when (Snd.play app.sound "start" true 0) -- 最初のタップで始めたときも鳴るように、force で予約する（sfx だと、音が動き始める前なので鳴らない）
  -- 画面を対戦にする：操作ボタンは P1 が人のときだけ、リプレイなら下のボタンを出して、盤面を並べ直して動かし始める
  hideOverlay app
  pads <- el "pads"
  D.toggleClass pads "off" (not (p1Human ps))
  watching <- isReplay app
  watchMode watching
  when watching (updateReplayBar app)
  layout app
  run app

-- | 毎フレームの処理を動かし始める（動かし直す）
run :: App -> Effect Unit
run app = do
  gen <- Ref.modify (_ + 1) app.loopGen
  D.perfNow >>= flip Ref.write app.last
  D.raf (loop app gen)

-- | 進めたフレームの数（小さい盤面を何フレームかに1回だけ描くとき、どのフレームで描くかを決める）
frameCount :: Ref Int
frameCount = unsafePerformEffect (Ref.new 0)

-- | 毎フレームの処理（requestAnimationFrame から呼ばれる）。順に：
-- |  ①前のフレームからの経過時間 dt を出す（maxFrameMs まで）
-- |  ②攻撃の演出を進める ③各プレイヤーを進める（stepPlayers） ④対戦なら自動せり上がり（rush）
-- |  ⑤脱落した人に順位をつける（rankOut） ⑥盤面を描く（変わったところだけ） ⑦終わりか、次のフレームを予約するか（nextFrame）。
-- | リプレイのときは、③④の代わりに記録した操作をし（replayStep）、⑦は replayNext で決める
loop :: App -> Int -> Number -> Effect Unit
loop app gen now = do
  live <- playing app
  cur <- Ref.read app.loopGen
  -- 一時停止したか、run が動かし直していたら、この続きはここで終わる
  when (live && gen == cur) do
    -- dt：前の回からの時間(ms)。止まっていたあとに一気に進まないよう、maxFrameMs まで
    t0f <- D.perfNow
    last <- Ref.read app.last
    let dt = min maxFrameMs (now - last)
    Ref.write now app.last
    F.updateShots app.attack dt
    F.drawShots app.attack
    ps <- Ref.read app.players
    pb <- Ref.read app.replay
    -- リプレイなら記録どおりに、そうでなければ普通に進める
    case pb of
      Just x -> replayStep app dt ps x
      Nothing -> do
        Ref.modify_ (_ + dt) app.playTime
        stepPlayers app dt ps
        when (A.length ps > 1) (rush app dt)
    -- 詰まった盤面に順位を付けてから、描く
    rankOut app ps
    p0 <- D.perfNow
    -- 小さい盤面は、設定の速さが画面の描き換えより遅いぶん、描くのを飛ばす（30fps なら2フレームに1回。見た目はほとんど変わらず、描く量が減る）
    frame <- Ref.modify (_ + 1) frameCount
    fps <- _.miniFps <$> Ref.read app.set
    paint app (frame `mod` max 1 (screenFps / fps) /= 0)
    p1 <- D.perfNow
    -- 計測表示の数字
    Perf.frame (now - last) (p1 - t0f) (p1 - p0)
    -- 終わっていなければ、次の回を予約する
    again <- if isJust pb then replayNext app dt ps else nextFrame app ps
    when again (D.raf (loop app gen))

-- | 各プレイヤーの演出を進め、AI に考えさせ、ゲームを dt ぶん（stepMs ごとに区切って）進める。
-- | AI は普段はワーカーで同時に考える。ワーカーが使えない環境では画面側で考え、
-- | 1フレームで考えすぎないよう、長く待っている AI から順に考える（必ず1人は考える）
stepPlayers :: App -> Number -> Array Player -> Effect Unit
stepPlayers app dt ps = do
  -- n：この1フレームで、ゲームを何回（stepMs ずつ）進めるか。thought：画面側で、もう誰かが考えたか
  n <- ticks app dt
  t0 <- D.perfNow
  thought <- Ref.new false
  -- 待っている時間の長い AI から順に（待っていない人は最後）
  keyed <- for ps \p -> do
    ai <- Ref.read p.ai
    ws <- maybe (pure 0.0) AC.waitSince ai
    pure { p, k: if ws == 0.0 then N.infinity else ws }
  -- 演出はゲームが終わった人も進める。AI とゲームは、まだ残っている人だけ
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
          -- mustThink：画面側で考える必要がある、canThink：このフレームで考えてよい
          mustThink = not w && np
          canThink = not th' || t1 - t0 < aiBudget
        -- AI が操作を決めて動かしてから、時間を進める
        AC.update ai dt canThink
        when (mustThink && canThink) (Ref.write true thought)
      times n (tickBoard app p)

-- | まだ順位が決まっていない人（いま詰まったばかりの人も、rankOut が順位をつけるまでは入る）
unranked :: Array Player -> Effect (Array Player)
unranked = A.filterA \p -> isNothing <$> Ref.read p.rank

-- | 脱落した人に順位をつける（同時なら同じ順位）
rankOut :: App -> Array Player -> Effect Unit
rankOut app ps = do
  alive <- unranked ps
  out <- A.filterA (\p -> _.over <$> Ref.read p.game) alive
  for_ out \p -> do
    Ref.write (Just (A.length alive - A.length out + 1)) p.rank
    unless p.human (sfx app "out")
    Ref.read p.ai >>= traverse_ AC.died

-- | 終わりなら finish、そうでなければ true（次のフレームも動かす）。
-- | 終わり：一人用は、目標まで遊んだか詰まったとき。対戦は、残りが1人以下になったか、人が脱落したとき
nextFrame :: App -> Array Player -> Effect Boolean
nextFrame app ps = do
  let n = A.length ps
  -- left：まだ順位が付いていない盤面、me：1人目とその状態と順位
  left <- unranked ps
  m <- Ref.read app.match
  pt <- Ref.read app.playTime
  me <- for (A.head ps) \p -> { p, g: _, r: _ } <$> Ref.read p.game <*> Ref.read p.rank
  let
    meOver = maybe false _.g.over me
    -- 一人用のモード：目標の行数を消した、または時間になったら終わり
    solo = case m, me of
      Just x, Just q | n == 1 && not q.g.over ->
        if x.mode == sprint.id && q.g.lines >= x.target then Just (pure unit)
        else if x.mode == ultra.id && pt >= S.ultraLimit x.target then Just (Ref.write (S.ultraLimit x.target) app.playTime)
        else Nothing
      _, _ -> Nothing
  -- 目標まで遊んだ → 終わり（達成）。それ以外は、詰まったか決着したかを見る
  case solo of
    Just fix -> fix *> finish app true $> false
    Nothing ->
      -- 1人なら詰まったら、対戦なら残り1人以下か、人の順位が付いたら（脱落）終わり
      if (n == 1 && meOver) || (n > 1 && A.length left <= 1) || (n > 1 && maybe false (\q -> q.p.human && isJust q.r) me) then finish app false $> false
      else pure true

-- | 自動せり上がり（長引いた対戦の決着用）。経過時間 elapsed が rushStart を過ぎたら、rushEvery ごとに、生き残っている全員へ
-- | rows 段を送る。rows は、せり上がりが始まってから rushRampMs ごとに1段ずつ増える（一時停止中に設定を変えて途中から始めても、1段から）。
-- | 始まるときに「おじゃまタイム！」を出す（最初にせり上がるのは、その rushEvery あと）。rushStart が 0 なら何もしない
rush :: App -> Number -> Effect Unit
rush app dt = do
  set <- Ref.read app.set
  -- rushStart：自動せり上がりを始めるまでの時間（0 なら無し）、rushEvery：そのあと送る間隔（どちらも ms）
  let rushStart = set.rushStart
      rushEvery = set.rushEvery
  Ref.modify_ (_ + dt) app.elapsed
  elapsed <- Ref.read app.elapsed
  if rushStart <= 0.0 || elapsed < rushStart then Ref.write 0.0 app.rushT -- 途中で切ったり、開始を先に延ばしたりしたら、次は1段から数え直す
  else do
    ps <- Ref.read app.players
    r0 <- Ref.read app.rushT
    -- いま始まった（または、いったん切ってまた始まった）：知らせを出して、段数を数え始める
    when (r0 == 0.0) do
      showRush app
      Ref.write elapsed app.rushFrom
    Ref.modify_ (_ + dt) app.rushT
    r <- Ref.read app.rushT
    -- 間隔が来た：段数を決めて、生き残っている全員に送る
    when (r >= rushEvery) do
      -- 段数は、始まってから rushRampMs ごとに1段ずつ増える
      Ref.write rushRestart app.rushT
      from <- Ref.read app.rushFrom
      let rows = 1 + floor ((elapsed - from) / rushRampMs)
      for_ ps \p -> do
        g <- Ref.read p.game
        unless g.over (void (doOp app p (Rp.Receive rows Nothing)))

-- | 自動せり上がりが始まる知らせ：全員の盤面に「おじゃまタイム！」を出して、音を鳴らす（リプレイでも使う）
showRush :: App -> Effect Unit
showRush app = do
  Ref.read app.players >>= traverse_ \p -> F.say p.fx Tx.board.rush true textScale.rush false
  sfx app "rush"

-- | 成績に記録する、1ゲームぶんの数字
gameInfo :: Game -> S.GameInfo
gameInfo g =
  { score: g.score, lines: g.lines, placed: g.placed, maxCombo: g.maxCombo
  , quads: fromMaybe 0 (A.index g.clearCounts E.tetrisLines), pentas: fromMaybe 0 (A.index g.clearCounts E.pentaLines) }

-- | ゲームの終わり。進行を止め、対戦なら最後の1人を1位にして、最後の盤面を描く。
-- | 成績への記録と結果の画面は、一人用は finishSolo、対戦は finishVs がする。
-- | done：一人用のモードで目標まで遊びきったか（ラインを消しきった・時間になった）
finish :: App -> Boolean -> Effect Unit
finish app done = do
  Ref.write false app.running
  Learn.finished
  dropStopped app -- 中断で記録した行は、結果の行に置き換える
  ps <- Ref.read app.players
  settleLast ps
  draw app
  for_ (A.head ps) \me -> if A.length ps == 1 then finishSolo app me done else finishVs app ps me

-- | 対戦で、まだ順位の決まっていない人が最後の1人だけなら、1位にする（リプレイの終わりにも使う）
settleLast :: Array Player -> Effect Unit
settleLast ps = do
  left <- unranked ps
  when (A.length ps > 1 && A.length left == 1) (for_ left \p -> Ref.write (Just 1) p.rank)

-- | 対戦の結果：記録して、題名・順位・数字を出す。1位が2人以上なら引き分け。
-- | me は P1（人が遊んだか、CPU だけかで、記録する所と題名が違う）
finishVs :: App -> Array Player -> Player -> Effect Unit
finishVs app ps me = do
  ranks <- for ps \p -> Ref.read p.rank
  -- 最後の2人が同時に詰まったときは引き分け（1位が2人以上）
  let tie = A.length (A.filter (_ == Just 1) ranks) > 1
  -- 題名は、人が遊んだか、CPU だけかで決め方が違う
  title <- if me.human then byHuman tie else byCpu tie (A.findIndex (_ == Just 1) ranks)
  showOverlay app "result" title ""
  showRanking app
  showResultStats app me false Nothing
  where
  n = A.length ps
  -- 人が遊んだ対戦：成績とリプレイを残し、勝ち負けの音と振動を出す
  byHuman tie = do
    myRank <- fromMaybe 0 <$> Ref.read me.rank
    g <- Ref.read me.game
    void $ record app ps \x -> only (S.recordVs x.now { n, rank: myRank, tie: tie && myRank == 1, game: gameInfo g, ms: x.ms, rule: x.rule, replay: x.replay })
    vibrate app (if myRank == 1 then vibes.win else vibes.lose)
    sfx app (if myRank == 1 then "win" else "lose")
    pure if myRank == 1 then (if tie then Tx.common.tie else Tx.result.youWin) else Tx.result.youRank myRank
  -- CPU だけの対戦：勝った CPU（first 番目）を題名に出し、「CPUのゲーム」に残す
  byCpu tie first = do
    sfx app "win"
    label <- maybe (pure "") (aiLabel app) first
    let winner = if tie then Nothing else first
    recordCpu app ps (Tx.common.versus n <> Tx.common.space <> maybe Tx.common.tie (\i -> Tx.stats.cpuWinner (Tx.common.player i) label) winner)
    pure (maybe Tx.common.tie (Tx.result.winner <<< Tx.common.player) winner)

-- | 一人用の結果。モード（sprint・ultra・endless）ごとのタイトルを決め、人なら記録して新記録かどうかを画面に出す。CPU なら「CPUのゲーム」の一覧に残す
finishSolo :: App -> Player -> Boolean -> Effect Unit
finishSolo app me done = do
  g <- Ref.read me.game
  m <- Ref.read app.match
  pt <- Ref.read app.playTime
  let
    mode = maybe endless.id _.mode m
    target = maybe 0 _.target m
    label = S.modeLabel mode target
    -- 題名：最後まで遊べたか、途中で詰まったか
    title
      | mode == sprint.id && done = Tx.result.clear
      | mode == ultra.id && done = Tx.result.timeUp
      | otherwise = Tx.result.over
  -- 記録する。res：新記録かどうかと、これまでのベスト（CPU のときは無し）
  res <-
    if me.human then record app [ me ] \x d ->
      let
        r = S.recordSolo x.now { mode, target, rule: x.rule, game: gameInfo g, ms: x.ms, done, replay: x.replay } d
      in
        { state: r.data, value: { isNew: r.isNew, best: toMaybe r.rec.best } }
    else do
      strength <- aiLabel app me.i
      recordCpu app [ me ] (label <> Tx.common.space <> S.soloResult { mode, target, game: gameInfo g, ms: pt, done } <> Tx.result.strength strength)
      pure Nothing
  -- 結果の画面：題名とモードの名前（CPU なら印、新記録ならその知らせ）、数字の表
  let isNew = maybe false _.isNew res
  showOverlay app "result" title ((if me.human then "" else Tx.result.aiPrefix) <> label <> (if isNew then Tx.result.newRecord else ""))
  showResultStats app me true res
  vibrate app (if done then vibes.win else vibes.lose)
  sfx app (if done || isNew then "win" else "lose")

-- | 成績に残すときに要るもの：今の時刻・遊んだ時間(ms)・ルール・保存したリプレイの名前（保存できなければ Nothing）
type Saved = { now :: Number, ms :: Number, rule :: S.Rule, replay :: Maybe String }

-- | 今のゲームを成績に残す：リプレイを保存し、f で成績に足し、端末に保存する。f の value を返す
-- | （ゲームの決まり（match）が無ければ、何もせずに Nothing）
record :: forall a. App -> Array Player -> (Saved -> S.Data -> { state :: S.Data, value :: a }) -> Effect (Maybe a)
record app ps f = do
  m <- Ref.read app.match
  ms <- Ref.read app.playTime
  now <- D.dateNow
  for m \x -> do
    replay <- saveReplay app ps
    out <- Ref.modify' (f { now, ms, rule: x.rule, replay }) app.stats
    keepStats app
    pure out

-- | record に渡す f で、返すものが無いとき
only :: (S.Data -> S.Data) -> S.Data -> { state :: S.Data, value :: Unit }
only f d = { state: f d, value: unit }

-- | CPU だけのゲームを、成績の「CPUのゲーム」にリプレイ付きで残す
recordCpu :: App -> Array Player -> String -> Effect Unit
recordCpu app ps text = void $ record app ps \x -> only (S.recordCpu x.now { text, rule: x.rule, replay: x.replay })

-- | 中断したゲームもリプレイ付きで残す（まだ1つも置いていないときは残さない）。
-- | やり直すのもページを閉じるのも一時停止を通るので、一時停止のときに呼ぶ。再開して終われば、結果の行に置き換わる
recordStopped :: App -> Effect Unit
recordStopped app = do
  ps <- Ref.read app.players
  games <- for ps \p -> Ref.read p.game
  m <- Ref.read app.match
  -- まだ誰も1つも置いていなければ、記録しない
  for_ (A.head ps) \me -> unless (A.all (\g -> g.placed == 0) games) do
    strength <- if me.human then pure "" else Tx.result.strength <$> aiLabel app me.i
    for_ m \x -> for_ (A.head games) \g -> do
      let
        lines = Tx.common.lineCount (show g.lines)
        -- 一覧に出す文（対戦：人数と、P1 が人なら行数。一人用：モードと、得点か行数。CPU なら強さも）
        result
          | x.n > 1 = Tx.common.versus x.n <> (if me.human then Tx.common.dot <> lines else "")
          | otherwise =
              S.modeLabel x.mode x.target <> Tx.common.space
                <> (if x.mode == sprint.id then lines else Tx.common.points (S.num g.score))
                <> strength
      -- 前に一時停止したときの行があれば、置き換える
      dropStopped app
      at <- record app ps \r d ->
        { state: S.recordStopped r.now { human: me.human, text: result <> Tx.stats.stopped, rule: r.rule, replay: r.replay } d, value: r.now }
      Ref.write at app.stopped

-- | このゲームを中断で記録していたら、その行を成績から外す（このあと記録し直して保存する）
dropStopped :: App -> Effect Unit
dropStopped app = do
  Ref.read app.stopped >>= traverse_ \t -> Ref.modify_ (S.dropAt t) app.stats
  Ref.write Nothing app.stopped

-- | 今のゲームをリプレイとして保存して、その名前を返す（保存できなければ Nothing）
saveReplay :: App -> Array Player -> Effect (Maybe String)
saveReplay app ps = do
  m <- Ref.read app.match
  pt <- Ref.read app.playTime
  now <- D.dateNow
  -- ルールの設定は全員同じなので、1人目のものを残す
  cfg <- for (A.head ps) \me -> _.cfg <$> Ref.read me.game
  -- 盤面ごとに、乱数の種・操作の記録・終わった所。CPU は強さの名前も残す（再生のときに出す）
  boards <- for ps \p -> do
    r <- Ref.read p.rec
    label <- if p.human then pure "" else aiLabel app p.i
    pure { seed: r.seed, human: p.human, label, log: r.log, end: r.tick }
  -- 名前は保存した時刻。空きが無くて保存できなければ Nothing
  case m, cfg of
    Just x, Just c -> do
      let id = toString now
      ok <- Rp.save id { v: replayVersion, cfg: c, mode: x.mode, target: x.target, time: pt, boards }
      pure (if ok then Just id else Nothing)
    _, _ -> pure Nothing

-- | 成績から使わなくなったリプレイを消して、成績を保存する
keepStats :: App -> Effect Unit
keepStats app = do
  ids <- S.replays <$> Ref.read app.stats
  Rp.prune ids -- 先に消して、空きを作ってから保存する
  ok <- saveStats app
  -- 空きが足りないときは、いちばん新しいリプレイ（名前は時刻）をあきらめて、成績だけでも残す（その行の ▶ は「再生できません」になる）
  unless ok (Rp.prune (A.filter (\x -> Just x /= maximum ids) ids) *> void (saveStats app))

-- | 結果の画面の数字の表（数字と決まった文字だけ。打った文字は入らない）。solo：一人用か、
-- | res：新記録かとベスト（記録しなかったとき、対戦のときは Nothing）
showResultStats :: App -> Player -> Boolean -> Maybe { isNew :: Boolean, best :: Maybe Number } -> Effect Unit
showResultStats app p solo res = do
  g <- Ref.read p.game
  m <- Ref.read app.match
  -- 遊んだ時間(ms)
  pt <- Ref.read app.playTime
  let
    mode = maybe "vs" _.mode m
    isNew = maybe false _.isNew res
    info = gameInfo g
    -- 表の1行（hot：新記録なので目立たせる）
    row k v hot = S.statRow hot k v ""
    -- モードによって出す行を変える：タイム（ライン消し）、得点・行数、遊んだ時間（対戦とエンドレス）、置いた数…
    rows =
      (if solo && mode == sprint.id then [ row Tx.common.time (S.fmtTime pt timeDigits.result) isNew ] else [])
        <> [ row Tx.common.score (S.num info.score) (solo && mode /= sprint.id && isNew), row Tx.common.lines (S.num info.lines) false ]
        <> (if not solo || mode == endless.id then [ row Tx.result.elapsed (S.fmtTime pt timeDigits.live) false ] else [])
        <> [ row Tx.common.placed (S.num info.placed <> "<small>" <> Tx.result.perSecond (fixed2 (toNumber info.placed / max 1.0 (pt / 1000.0))) <> "</small>") false
           , row Tx.common.quads (Tx.common.times (show info.quads)) false
           ]
        -- 5マスのブロックが出るルールのときだけ、5行消しの回数を出す
        <> (if g.cfg.pieces /= piecesTetro then [ row Tx.common.pentas (Tx.common.times (show info.pentas)) false ] else [])
        <> [ row Tx.common.maxCombo (Tx.common.chain info.maxCombo) false ]
        -- 一人用の記録をしたときは、ベスト（ライン消しは時間、ほかは得点）
        <> case res of
          Just r -> [ row Tx.common.best (maybe Tx.common.dash (\b -> if mode == sprint.id then S.fmtTime b timeDigits.result else Tx.common.points (S.num (floor (b + 0.5)))) r.best) false ]
          Nothing -> []
  -- AI が操作したゲームは、記録に入らないことを添える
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
    -- k：並べる順（順位。まだ決まっていない人は 0 で先頭）、html：その人の1行（リプレイの強さの名前は、保存してあった文字なので D.esc する）
    pure { k: fromMaybe 0 r, html: "\n    <li><b>" <> maybe Tx.result.alive Tx.common.rank r <> "</b><span>" <> nm <> (if p.human then "" else Tx.result.strength (D.esc lb)) <> "</span><span class=\"num\">" <> Tx.common.lineCount (show g.lines) <> "</span></li>" }
  e <- el "ranking"
  -- 順位の順に並べる
  D.setHtml e (A.foldMap _.html (A.sortBy (comparing _.k) rows))
  D.setHidden e false

-- | 一時停止：loop は止まり（running かつ paused でない間だけ回る）、そこまでを中断として記録して（recordStopped）、メニューを出す。リプレイでは、その場で止めるだけ
pause :: App -> Effect Unit
pause app = do
  live <- playing app
  when live do
    Ref.write true app.paused
    Ref.read app.replay >>= case _ of
      -- リプレイ：いまの場面を描き直して、操作の欄（再生・停止の印）を直す
      Just _ -> draw app *> updateReplayBar app
      -- 対戦：中断の記録を残してから（そのまま閉じても残るように）、一時停止の画面を出す
      Nothing -> do
        recordStopped app
        sfx app "pause"
        showOverlay app "pause" Tx.menu.pauseTitle Tx.menu.pauseNote

-- | 再開：時間の基準（last）を今にそろえて、loop を動かし直す（止めていた間が経過時間にならないように）。
-- | 最後まで見たリプレイは、始めから再生する
resume :: App -> Effect Unit
resume app = do
  running <- Ref.read app.running
  paused <- Ref.read app.paused
  when (running && paused) do
    Ref.read app.replay >>= case _ of
      -- 最後まで見たリプレイは、始めから再生し直す
      Just x | x.ended -> startReplay app x.tape x.speed
      x -> do
        Ref.write false app.paused
        -- リプレイはメニューを出していないので、操作の欄だけ直す
        if isJust x then updateReplayBar app
        else sfx app "resume" *> hideOverlay app
        run app

-- | 人の操作。slot は HOLD の枠（E.anySlot なら空いている枠か先頭）
act :: App -> String -> Int -> Effect Unit
act app a slot = do
  live <- playing app
  watching <- isReplay app
  ps <- Ref.read app.players
  -- 人が操作できるのは P1 だけ。進んでいるゲームで、まだ負けていないときに限る（リプレイ中は受け付けない）
  for_ (A.head ps) \me -> do
    g <- Ref.read me.game
    when (live && not watching && me.human && not g.over) do
      let
        -- 操作の名前（ボタンの data-act やキーの表）を、記録に残す形の操作（Replay の Op）にする
        op = case a of
          "left" -> Just (Rp.Move (-1))
          "right" -> Just (Rp.Move 1)
          "down" -> Just Rp.Soft
          "rotate" -> Just Rp.Rotate
          "rotateLeft" -> Just Rp.RotateLeft
          "drop" -> Just Rp.Hard
          "hold" -> Just (Rp.Hold slot)
          _ -> Nothing
      -- できた操作だけ音を鳴らす（壁に当たって動けなかったときは鳴らさない）。g は操作の前の盤面
      for_ op \o -> do
        done <- doOp app me o
        when done (opSound app me o g)
      -- 描くのは毎フレームの paint に任せる（キャンバスは次のフレームで画面に出るので、ここで描いても早くならない。
      -- 前はここで全部描き直していて、ソフトドロップの連打などで重かった）

-- | 人の操作の音。before は操作する前の盤面（1段下げは、下がったときだけ鳴らす。一気に落とす音は着地で鳴る）
opSound :: App -> Player -> Rp.Op -> Game -> Effect Unit
opSound app p op before = case op of
  Rp.Move _ -> sfx app "move"
  Rp.Rotate -> sfx app "rotate"
  Rp.RotateLeft -> sfx app "rotate"
  Rp.Hold _ -> sfx app "hold"
  Rp.Soft -> do
    g <- Ref.read p.game
    when (g.pieceId == before.pieceId && g.piece.y > before.piece.y) (sfx app "soft")
  _ -> pure unit

-- ===== リプレイ =====
-- 成績の ▶ で startReplay。盤面は遊んだときと同じ Player で、AI は付けず、記録した操作を同じ回数だけ進めたところで行う

-- | 成績の ▶（data-replay）と、リプレイ中の下のボタン
bindReplay :: App -> Effect Unit
bindReplay app = do
  -- ▶：対戦中でなければ、記録を読んで再生する（消えている・版が違うなら、その旨を出す）
  body <- el "statsBody"
  D.on body "click" \e -> do
    -- ▶ は作り直すので、入れ物で受ける
    button <- closestN (D.target e) "[data-replay]"
    for_ button \b -> do
      name <- dataOf b "replay"
      busy <- inGame app
      unless busy do
        maybe (pure Nothing) Rp.load name >>= case _ of
          Just tape -> startReplay app tape (fromMaybe 1 (A.head replaySpeeds))
          Nothing -> putText "replayMsg" Tx.stats.replayGone
  -- 下のボタン：再生／一時停止、速さ（押すたびに次へ）、始めから、閉じる
  -- 再生中の一時停止は、ふだんの一時停止と同じ仕組み
  onClick "repPlay" do
    paused <- Ref.read app.paused
    if paused then resume app else pause app
  onClick "repSpeed" do
    Ref.modify_ (map \x -> x { speed = fromMaybe 1 (A.index replaySpeeds ((fromMaybe 0 (A.elemIndex x.speed replaySpeeds) + 1) `mod` A.length replaySpeeds)) }) app.replay
    updateReplayBar app
  onClick "repRestart" (Ref.read app.replay >>= traverse_ \x -> startReplay app x.tape x.speed)
  onClick "repClose" (closeReplay app)

-- | リプレイを始めから再生する
startReplay :: App -> Rp.Tape -> Int -> Effect Unit
startReplay app tape speed = do
  clearPlayers app
  s <- Ref.read app.set
  setSize app tape.cfg.cols tape.cfg.rows
  Ref.write (Just { n: A.length tape.boards, mode: tape.mode, target: tape.target, rule: ruleNow s }) app.match
  Ref.write (Just (Rp.playback speed tape)) app.replay
  ps <- for (A.mapWithIndex (\i b -> { i, b }) tape.boards) \x -> newPlayer app tape.cfg x.i x.b.seed x.b.human
  Ref.write ps app.players
  begin app ps

-- | リプレイを閉じて、メニューの成績に戻る（盤面の大きさは、設定の値に戻す）
closeReplay :: App -> Effect Unit
closeReplay app = do
  -- 再生を止めて、盤面と人を片づける
  Ref.write false app.running
  Ref.write false app.paused
  Ref.write Nothing app.replay
  clearPlayers app
  s <- Ref.read app.set
  setSize app s.cols s.rows
  -- 画面に残っている弾・拡大表示・消去の枠を消し、リプレイ用の表示をやめる
  F.clearShots app.attack
  closeZoom app
  resetCallouts
  watchMode false
  -- メニューを出して、押した ▶ のあった成績の欄まで動かす
  showOverlay app "menu" Tx.appName ""
  layout app
  el "statsBox" >>= D.scrollIntoView
  focusOn "#statsBox > summary" -- キーで続けられるように

-- | 操作ボタンと、リプレイのボタンを入れ替える
watchMode :: Boolean -> Effect Unit
watchMode on = do
  body <- D.body
  D.toggleClass body "replay" on
  setHide "pads" on
  setHide "replayBar" (not on)

-- | 再生／一時停止と速さのボタンの文字
updateReplayBar :: App -> Effect Unit
updateReplayBar app = do
  paused <- Ref.read app.paused
  Ref.read app.replay >>= traverse_ \x -> do
    play <- el "repPlay"
    D.setText play (if paused then Tx.replay.play else Tx.replay.pause)
    D.setAttr play "aria-label" (if paused then Tx.replay.playLabel else Tx.replay.pauseLabel)
    putText "repSpeed" (Tx.replay.speed x.speed)

-- | リプレイの1フレーム：速さのぶんだけ、盤面を進める
replayStep :: App -> Number -> Array Player -> Rp.Playback -> Effect Unit
replayStep app dt ps x = do
  for_ ps \p -> F.update p.fx dt
  n <- ticks app dt
  times (n * x.speed) do
    Ref.modify_ (map \y -> y { tick = y.tick + 1 }) app.replay
    for_ ps (replayBoard app)
  Ref.read app.replay >>= traverse_ \y -> Ref.write (min y.tape.time (toNumber y.tick * stepMs)) app.playTime

-- | 盤面を1回ぶん再生する：今の回数までに記録した操作をして、盤面を進める
replayBoard :: App -> Player -> Effect Unit
replayBoard app p = do
  replayOps app p
  r <- Ref.read p.rec
  Ref.read app.replay >>= traverse_ \x -> for_ (A.index x.tape.boards p.i) \b ->
    when (r.tick < b.end) (tickBoard app p)

-- | 今の回数までに記録した操作を、順にする
replayOps :: App -> Player -> Effect Unit
replayOps app p = do
  r <- Ref.read p.rec
  Ref.read app.replay >>= traverse_ \x -> do
    let k = fromMaybe 0 (A.index x.next p.i)
    for_ (A.index x.entries p.i >>= flip A.index k) \entry -> when (entry.t <= r.tick) do
      Ref.modify_ (map \y -> y { next = fromMaybe y.next (A.updateAt p.i (k + 1) y.next) }) app.replay
      replayOp app p entry.op
      replayOps app p

-- | 記録した操作を1つする（遊んだときと同じ音と演出を出す）
replayOp :: App -> Player -> Rp.Op -> Effect Unit
replayOp app p op = do
  g <- Ref.read p.game
  -- 操作をして、起きたことの演出を出す
  for_ (Rp.run op g) \st -> do
    runStep app p st
    when p.human (opSound app p op g)
  -- おじゃまを受け取る操作は、送った人から飛ぶ演出も出す
  case op of
    Rp.Receive n (Just from) -> do
      ps <- Ref.read app.players
      for_ (A.index ps from) \sender -> showShot app sender p n
    Rp.Receive _ Nothing -> do
      x <- Ref.read app.replay
      unless (maybe true _.rushed x) do -- 最初の自動せり上がりで「おじゃまタイム！」
        Ref.modify_ (map _ { rushed = true }) app.replay
        showRush app
    _ -> pure unit

-- | 記録をすべて再生し終えたら、少し待って（演出が終わるまで）止める。そうでなければ true（次のフレームも動かす）
replayNext :: App -> Number -> Array Player -> Effect Boolean
replayNext app dt ps = Ref.read app.replay >>= case _ of
  Nothing -> pure false
  Just x -> do
    -- 盤面ごとに、終わったか（詰まった、または記録の終わりまで進んで、操作も残っていない）
    done <- for ps \p -> do
      g <- Ref.read p.game
      r <- Ref.read p.rec
      pure (g.over || maybe true (\b -> r.tick >= b.end) (A.index x.tape.boards p.i)
        && fromMaybe 0 (A.index x.next p.i) >= maybe 0 A.length (A.index x.entries p.i))
    -- tail：全部の盤面が終わってからの時間。replayTailMs までは動かし続ける（演出を見せる）
    if not (A.all identity done) then pure true
    else if x.tail < replayTailMs then Ref.write (Just x { tail = x.tail + dt }) app.replay $> true
    -- 終わり：最後の1人を1位にして、止まった状態にする（▶ でまた始めから見られる）
    else do
      settleLast ps
      Ref.write x.tape.time app.playTime
      Ref.write (Just x { ended = true }) app.replay
      Ref.write true app.paused
      draw app
      updateReplayBar app
      pure false

-- ===== 起動 =====

-- | 起動：①ブラウザごとの調整と下準備 ②保存してある設定・成績を読んで、画面全体の状態（App）を作る
-- | ③ボタン・タッチ・キーを、それぞれの処理に結びつける（画面ごとの bind〜） ④最初のメニューを出す
main :: Effect Unit
main = do
  prepare
  app <- newApp
  -- メニュー（CPU の調整・設定）とスタート、学習・成績・リプレイ
  Menu.bindAI app
  Menu.bindMenu app
  onClick "startBtn" (start app)
  Menu.bindLearn app
  Menu.bindStats app
  bindReplay app
  -- 一時停止・音・HOLD のタップ、おじゃまと盤面の大きさ
  bindPause app
  Menu.bindSound app
  bindHoldTap app
  Menu.bindGarbage app
  Menu.bindSizes app
  bindZoom app -- 拡大中の Esc は一時停止より先に受け取るので、bindKeys より前に結びつける
  bindKeys app
  -- 画面の高さの変化、ほかのタブとの保存のやりとり、ルール説明の実演
  bindAppHeight app
  bindTabs app
  bindDemo app
  bindTransfer
  showFirst app
  -- 自動共有は、最初の画面を出してから（取り込んだ設定を反映するときは、読み込み直す）
  syncNow <- bindSync app
  bindGist syncNow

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
-- | 進み具合（running・paused・elapsed・playTime）、リプレイ（replay）など。どれも Ref（あとから書き換えられる箱）で、画面の各部分が共有する
newApp :: Effect App
newApp = do
  -- 設定・演出・音・AI。保存が無い項目や、形の合わない項目は、初期値で補う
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
  -- テーマは仮のもの（このあと showFirst が、保存してあるテーマにする）
  theme <- Ref.new Look.sodaTheme
  sound <- Snd.newSound (Ref.read snd <#> \s -> { sfx: s.sfx, bgm: s.bgm, soft: s.soft, inst: s.inst })
  attackFx <- el "fxLayer" >>= F.newAttackFx
  -- ここから下は、ゲームや画面の状態の初めの値（意味は Screen の App に書いてある）
  -- 人・描く先・拡大表示と、前に描いたときの様子
  players <- Ref.new []
  views <- Ref.new []
  zoomIdx <- Ref.new Nothing
  zoomViews <- Ref.new []
  painted <- Ref.new []
  zpainted <- Ref.new []
  -- 進み具合と時計（running・paused・last ほか）、AI の調整画面で開いている人（editing）
  running <- Ref.new false
  paused <- Ref.new false
  last <- Ref.new 0.0
  editing <- Ref.new 0
  elapsed <- Ref.new 0.0
  rushT <- Ref.new 0.0
  rushFrom <- Ref.new 0.0
  match <- Ref.new Nothing
  playTime <- Ref.new 0.0
  -- 盤面の大きさ（保存してある値を、決まった範囲に収める）
  s0 <- Ref.read set
  size <- Ref.new (E.clampSize s0.cols s0.rows)
  -- 確かめ待ち・配置の測り直しに使う覚え書き・見えている高さ
  clearArmed <- Ref.new 0.0
  lastTag <- Ref.new ""
  measuring <- Ref.new false
  vis <- Ref.new { winH: 0.0, top: 0.0, h: 0.0 }
  stopped <- Ref.new Nothing
  laid <- Ref.new { w: 0.0, h: 0.0 }
  -- 見ているリプレイ、まだ進めていない時間の余り、くり返しの世代
  replay <- Ref.new Nothing
  acc <- Ref.new 0.0
  loopGen <- Ref.new 0
  pure
    { set, fxo, snd, ais, stats, theme, sound, attack: attackFx, players, views, laid, zoomIdx, zoomViews, painted, zpainted, running, paused, last
    , editing, elapsed, rushT, rushFrom, match, playTime, size, clearArmed, lastTag, measuring, vis
    , stopped, replay, acc, loopGen }

-- | 再開・一時停止のボタン（一時停止は、指で押して click が来ないときも止める）。ページが裏に回ったとき（別のアプリに切り替えたとき）は、観戦やリプレイも含めて自動で一時停止し、音も止める。
-- | 別の窓に移っただけのときは、人が遊んでいるゲームだけ一時停止する（音は止めず、BGM は一時停止中の小さい音で続く）
bindPause :: App -> Effect Unit
bindPause app = do
  onClick "resumeBtn" (resume app)
  onClick "pauseBtn" (pause app)
  -- 指で押したとき、ブラウザが click を出さないことがある（盤面をはらった直後の1秒ほどと、ほかの指が画面に触れているとき）。
  -- ボタンの上で指を離して tapClickMs たっても click が来ていなければ、ここで止める。
  -- 離してすぐには止めない（あとから来る click が、出たばかりのメニューに当たるため）。click で止まっていれば、pause は何もしない。
  -- 指はボタンの外へずらしても pointerup がここに届くので、離した所がボタンの上かを見る（外なら、押すのをやめたと見なす）。
  -- マウスは click がいつも来るうえ、よそで押してここで離しただけでも pointerup が来るので、除く（ペンは指と同じに扱う）
  el "pauseBtn" >>= \b -> D.on b "pointerup" \e -> when (D.pointerType e /= "mouse") do
    r <- D.rect b
    let
      x = D.clientX e - r.left
      y = D.clientY e - r.top
    when (x >= 0.0 && x <= r.width && y >= 0.0 && y <= r.height) (void (D.setTimeout_ tapClickMs (pause app)))
  D.onDoc "visibilitychange" \_ -> do
    hidden <- D.docHidden
    if hidden then pause app *> Snd.suspend app.sound else Snd.resume app.sound
  -- 別の窓に移ったとき（画面は見えたまま）：人のゲームは、キーが届かないまま進まないように止める。観戦とリプレイは、見ながらほかのことができるように続ける
  D.onWindow "blur" do
    human <- hasHuman app
    watching <- isReplay app
    when (human && not watching) (pause app)

-- | 別のタブが成績や重みの保存枠を変えたら、こちらにも取り込む
-- | （取り込まないと、次にこちらで保存したとき、別のタブで増えたぶんが消える）
bindTabs :: App -> Effect Unit
bindTabs app = D.onWindow "storage" do
  raw <- D.storeGet "stats"
  when (isJust raw) do
    Ref.write (S.loadSaved raw) app.stats
    Menu.renderRecord app
  Learn.mergeSlots

-- | HOLD の枠をタップ（左クリック）すると、その枠と入れ替える
bindHoldTap :: App -> Effect Unit
bindHoldTap app = do
  side0 <- el "side0"
  D.on side0 "pointerdown" \e -> do
    vs <- Ref.read app.views
    ps <- Ref.read app.players
    -- P1 を人が操作していて、HOLD の帯が出ているときだけ
    for_ (A.index vs 0) \v -> when (D.mainButton e && isJust v.sctx && p1Human ps) do
      r <- D.rect side0
      hc <- holdCount app
      -- 触れた高さから、何番目の枠かを出す（枠の外なら -1 で、何もしない）
      let slot = R.holdSlotAt (D.clientY e - r.top) v.u hc
      when (slot >= 0) (D.preventDefault e *> act app "hold" slot)

-- | 操作ボタン・盤面のスワイプ・キーボード（中身は下の bindControls）
bindKeys :: App -> Effect Unit
bindKeys app = do
  buttons <- D.queryAll "[data-act]"
  p1 <- el "p1"
  overlay <- el "overlay"
  bindControls
    -- 操作ボタンと、はらう面（P1 の盤面）
    { buttons
    , surface: p1
    -- いまの1マスの大きさ（はらった距離を、何マスぶんかに直すため。まだ描いていなければ仮の値）
    , cellSize: Ref.read app.views <#> \vs -> maybe fallbackCell (\v -> if v.cell == 0.0 then fallbackCell else v.cell) (A.head vs)
    -- いま落ちているブロックの番号
    , piece: Ref.read app.players >>= \ps -> maybe (pure 0) (\me -> _.pieceId <$> Ref.read me.game) (A.head ps)
    , act: \a -> act app a E.anySlot
    -- メニューが出ていて、調整か学習の画面を開いているときは、それを閉じてメニューに戻るだけ（前は、画面が消えてゲームが急に再開していた）
    , pause: do
        menu <- D.hasClass overlay "on"
        closed <- if menu then Menu.closeSub app else pure false
        paused <- Ref.read app.paused
        unless closed (if paused then resume app else pause app)
    -- メニューが開いている間・リプレイ・観戦中は、キーをゲームに使わない（スライダーやボタンをキーで操作できるように）
    , active: do
        menu <- D.hasClass overlay "on"
        watching <- isReplay app
        human <- hasHuman app
        pure (not menu && not watching && human)
    }

-- ===== 入力 =====
-- ボタン・盤面のタッチ・キーボードを「操作名」に変えて act に渡す。くり返しの間隔・スワイプの距離・キーの表は Blk.Data.Ui にある

-- | piece：今落ちているブロックの番号（はらう途中で固定されて、次のブロックに変わったかを見分ける）
-- | active：キーをゲームに使ってよいか（メニューが開いている間・リプレイ・観戦中は使わない。一時停止のキーは、そのときも効く）
-- | pause：一時停止のキーを押したとき（一時停止・再開。調整か学習の画面が開いていれば、それを閉じるだけ）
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
-- |   （①②とも、マウスは左ボタンだけ）
-- | ③キーボード：keys の表のとおり。repeats の操作は、押し続けていれば keyRepeat のとおりにくり返す。pauseKeys は c.pause（一時停止・再開など。文字を打つ欄では効かない）。
-- |   Ctrl・Alt・Command と一緒のキーは、どちらにも使わない
bindControls :: Controls -> Effect Unit
bindControls c = bindButtons c *> bindSurface c *> bindKeyboard c

-- | ボタン：押しっぱなしで連続入力
bindButtons :: Controls -> Effect Unit
bindButtons c = do
  -- ボタンごとに、data-act の操作をする。repeats にある操作は、押している間くり返す
  for_ c.buttons \b -> do
    a <- fromMaybe "" <<< toMaybe <$> D.getData b "act"
    again <- newRepeater holdRepeat
    let stop = again.stop *> D.toggleClass b "hold" false
    D.on b "pointerdown" \e -> when (D.mainButton e) do
      D.preventDefault e
      stop -- 前の指で押していたぶんを終えてから、押し直しとして始める
      D.toggleClass b "hold" true
      c.act a
      when (A.elem a repeats) (again.start (c.act a))
    for_ [ "pointerup", "pointerleave", "pointercancel" ] \ev -> D.on b ev \_ -> stop
    D.on b "contextmenu" D.preventDefault

-- | 追っている指の様子。id：その指。sx・sy：次の1歩を測り始める所（追っていなければ sx は Nothing）。
-- | x0・y0・t0・piece：触れた所・時刻と、そのとき落ちていたブロック。moved：1歩でも動いたか、held：HOLD したか
type Drag = { id :: Int, sx :: Maybe Number, sy :: Number, x0 :: Number, y0 :: Number, t0 :: Number, piece :: Int, moved :: Boolean, held :: Boolean }

-- | 指が動いた：前の1歩から決まった距離（向きごとに違う）以上動いていれば、下げる・HOLD・横へ動かすのどれかをする。
-- | e：今の指の位置、s：追っている指の様子、sx：次の1歩を測り始める所の横（s.sx の中身）
dragMove :: Controls -> Ref.Ref Drag -> D.Event -> Drag -> Number -> Effect Unit
dragMove c st e s sx = do
  cell <- c.cellSize
  let
    x = D.clientX e
    y = D.clientY e
    -- dx・dy：前の1歩からの動き。step：横に1マス動かすのに要る距離（マスが小さくても minStep は要る）、down：1段下げるのに要る距離
    dx = x - sx
    dy = y - s.sy
    step = max cell swipe.minStep
    down = step * swipe.down
  -- 1歩動いたら、もう一方の向きはそこから測り直す（指の向きがぶれても、横の移動中に HOLD や下げ、
  -- 下げている間に横の移動にならないように）。余りは次の1歩に残す（速くなぞっても、指の分だけ動くように）
  -- 下へ：動いた距離のぶんだけ、1段ずつ下げる
  if dy >= down && dy > N.abs dx then do
    let n = floor (dy / down)
    for_ (A.range 1 n) \_ -> do
      -- 触れてすぐ（はらっている途中かもしれない）は、固定されて次のブロックになっていたら下げない
      now <- D.dateNow
      piece <- c.piece
      when (now - s.t0 >= swipe.flickMs || piece == s.piece) (c.act "down")
    Ref.modify_ (_ { sx = Just x, sy = s.sy + toNumber n * down, moved = true }) st
  -- 上へ：HOLD（1回触れている間に1回だけ）
  else if dy <= -step * swipe.up && N.abs dy > N.abs dx && not s.held then do
    c.act "hold"
    Ref.modify_ (_ { sx = Just x, held = true, moved = true }) st
  -- 横へ：動いた距離のぶんだけ、1マスずつ動かす
  else when (N.abs dx >= step) do
    let n = floor (N.abs dx / step)
    for_ (A.range 1 n) \_ -> c.act (if dx > 0.0 then "right" else "left")
    Ref.modify_ (_ { sx = Just (sx + (if dx > 0.0 then step else -step) * toNumber n), sy = y, moved = true }) st

-- | 指を離した：はらいなら一気に落とし、動かしていなければ回す
dragEnd :: Controls -> D.Event -> Drag -> Effect Unit
dragEnd c e s = do
  now <- D.dateNow
  let
    dx = D.clientX e - s.x0
    dy = D.clientY e - s.y0
    -- はらい：すぐ離し、触れた所から下へ（横より縦に大きく）離れている。
    -- 1段下げた所（sy）から測ると、下げながらはらったぶんが引かれて、ほとんど当たらない
    flick = now - s.t0 < swipe.flickMs && dy > swipe.flickPx && dy > N.abs dx
  -- はらいは、触れたときのブロックがまだ落ちているときだけ、一気に落とす
  if flick then do
    piece <- c.piece
    when (piece == s.piece) (c.act "drop")
  -- 動かさずに離した＝タップ：触れた所が左半分か右半分かで、回す向きを変える
  else when (not s.moved) do
    r <- D.rect c.surface
    c.act (if s.x0 < r.left + r.width / 2.0 then "rotateLeft" else "rotate")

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
  D.on c.surface "pointerdown" \e -> when (D.mainButton e) do
    D.capturePointer c.surface e -- マウスは盤面の外に出ると動きが届かず、ブロックが止まっていた（指はもともと届く）
    now <- D.dateNow
    piece <- c.piece
    let x = D.clientX e
    let y = D.clientY e
    Ref.write { id: D.pointerId e, sx: Just x, sy: y, x0: x, y0: y, t0: now, piece, moved: false, held: false } st
  D.on c.surface "pointermove" \e -> tracked e \s sx ->
    -- 窓の外で離したときなど、マウスの pointerup が来ないことがあるので、押していないのに動いたら、そこで終わりにする
    if D.pointerType e == "mouse" && D.buttons e == 0 then release
    else dragMove c st e s sx
  D.on c.surface "pointerup" \e -> tracked e \s _ -> dragEnd c e s *> release
  D.on c.surface "pointercancel" \e -> tracked e \_ _ -> release

-- | キーボード。押しっぱなしのくり返しは、パソコンのキーリピートに任せずに自分でする
-- | （キーリピートは、ほかのキーを押すと止まる。← を押したまま回転すると、移動が止まっていた）。
-- | くり返しは左右（side）と下（down）で1つずつ。左右は、あとから押したほうだけをくり返す
bindKeyboard :: Controls -> Effect Unit
bindKeyboard c = do
  side <- newHeld
  down <- newHeld
  let
    heldOf a = if a == "down" then down else side
    release h = h.again.stop *> Ref.write "" h.code
    press e a = do
      let h = heldOf a
      code <- Ref.read h.code
      unless (D.keyRepeat e && code == D.code e) do -- もう自分でくり返しているので、OS のくり返しは使わない（押したまま再開したときなどは、OS のくり返しから始める）
        Ref.write (D.code e) h.code
        c.act a
        h.again.start (c.act a)
  D.onDoc "keyup" \e -> for_ [ side, down ] \h -> do
    code <- Ref.read h.code
    when (code == D.code e) (release h)
  D.onWindow "blur" (release side *> release down) -- くり返しは自分で止まるが、押していたキーも忘れる（窓を移ると、離しても知らせが来ない）
  D.onDoc "keydown" \e -> unless (D.withModifier e) do -- Ctrl+C や Ctrl+P は、ブラウザに任せる
    let k = D.key e
    ok <- c.active
    case lookup k keys of
      -- くり返すのは、続けて動く操作だけ（Space を押し続けると、何個も落ちていた）
      Just a | ok -> D.preventDefault e *> if A.elem a repeats then press e a else unless (D.keyRepeat e) (c.act a)
      -- 何もしないが、ブラウザにも渡さない（ページ内検索が開くと、窓を移ったときと同じように一時停止する）
      _ | ok && A.elem k blockedKeys -> D.preventDefault e
      _ -> do
        -- 名前などを打っている欄では、p で再開しない
        typing <- D.matches (D.target e) "input[type=text], input[type=password], textarea"
        when (A.elem k pauseKeys && not typing && not (D.keyRepeat e)) c.pause
  where
  -- くり返しと、それを始めたキー（code。押していなければ空）
  newHeld = { again: _, code: _ } <$> newRepeater keyRepeat <*> Ref.new ""

-- ===== 最初の画面 =====

-- | 起動して最初の画面：保存してある色や背景を反映して、メニューを出し、盤面を配置する
showFirst :: App -> Effect Unit
showFirst app = do
  s <- Ref.read app.set
  -- 見た目の設定を先に反映してから、最初の画面を出して盤面を並べる
  Look.setPentoColors s.pentoColor
  applySkin5 app
  setSize app s.cols s.rows
  bodyEl <- D.body
  b <- Look.applyBackground s.bg bodyEl 1.0 -- 表に無い id なら無地に戻す
  Ref.modify_ (_ { bg = b.id }) app.set
  setTheme app s.theme
  applyHelp app
  showOverlay app "menu" Tx.appName ""
  layout app
  watchLayout app
  -- 音の準備は、画面が出てから（起動を遅くしないため）
  void (D.setTimeout_ warmMs (Snd.warm app.sound))
