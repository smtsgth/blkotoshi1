-- | ルール説明の実演：小さな盤面2つ（あなたと相手）を、本物のエンジンで台本どおりに動かして、項目を1つずつ続けて見せる。
-- | 台本・文・時間・見た目の値は Blk.Data.Demo にある。
-- | 盤面のキャンバス2枚の上に、名前・枠・吹き出し・飛ぶおじゃまを描く透明なキャンバスを重ねる
module Blk.Demo (bindDemo) where

import Blk.Data.Game (piecesTetro)
import Prelude

import Data.Array as A
import Data.Foldable (foldl, for_, maximum)
import Data.Int (floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Nullable (notNull)
import Data.Number (cos, pi)
import Data.String as Str
import Data.String.CodeUnits as CU
import Data.Traversable (for)
import Effect (Effect)
import Effect.Ref as Ref
import Blk.Data.Demo (Cue(..), Mark, Side(..), Spot(..), demoRule, items, markLook, pace, place, shotBall, speeds, start)
import Blk.Data.Text as Tx
import Blk.Dom as D
import Blk.Effects as F
import Blk.Engine (Event(..), Game)
import Blk.Engine as E
import Blk.Look (Theme)
import Blk.Render as R
import Blk.Screen (App, skinNow)
import Blk.Settings (el, getN, intOf, jsNum, numOf, onClick, onPick, putHtml, putText, px, segBtn, upTo)

-- ===== 進み方（盤面の計算だけ。画面には触らない） =====

-- | 2つの盤面
type Sim = { you :: Game, foe :: Game }

-- | その側の盤面
gameOf :: Side -> Sim -> Game
gameOf You s = s.you
gameOf Foe s = s.foe

-- | その側の盤面だけを変える
onSide :: Side -> (Game -> Game) -> Sim -> Sim
onSide You f s = s { you = f s.you }
onSide Foe f s = s { foe = f s.foe }

-- | 反対の側
other :: Side -> Side
other You = Foe
other Foe = You

-- | 始めの盤面（台本の並びのとおりにブロックが出る）
first :: Sim
first = { you: make start.you, foe: make start.foe }
  where
  make s =
    let
      -- 最初に落ちてくるブロック（台本の先頭）と、その出る位置
      kind = fromMaybe "" (A.head s.kinds)
      at = E.spawnAt demoRule.cols kind
      -- 台本の1行（. が空き、ほかの字はブロックの名前）を、盤面の1行にする
      row r = map (\c -> if c == '.' then "" else CU.singleton c) (CU.toCharArray r)
      g = E.newGame { cols: demoRule.cols, rows: demoRule.rows, holdCount: 0, garbageDelay: demoRule.delay, comboRate: demoRule.comboRate, pieces: piecesTetro, pentoRatio: 0.0 } s.seed
    in
      -- 台本の盤面は下の数行だけなので、上に空の行を足す。NEXT は台本の2番目から
      g { board = A.replicate (demoRule.rows - A.length s.board) (A.replicate demoRule.cols "") <> map row s.board
        , queue = A.drop 1 s.kinds
        , piece = { kind, cells: E.cellsOf kind, x: at.x, y: at.y, rot: 0 } }

-- | 置くまでの操作：rot 回まわしてから、x まで1マスずつ動かす
steps :: Int -> Int -> Game -> Array (Game -> Maybe Game)
steps rot x g = A.replicate rot E.rotate <> shift (foldl (\a f -> fromMaybe a (f a)) g (A.replicate rot E.rotate))
  where
  shift g' = let d = x - g'.piece.x in A.replicate (if d < 0 then -d else d) (E.move (if d < 0 then -1 else 1))

-- | Put を始めてから t ミリ秒後の盤面と、固定するときになったか
putAt :: Int -> Int -> Number -> Game -> { game :: Game, done :: Boolean }
putAt rot x t g0 =
  let
    -- ops：置くまでの操作（回す・動かす）、n：始めの間（pace.ready）のあと、ここまでに済んでいる操作の数
    ops = steps rot x g0
    n = max 0 (floor ((t - pace.ready) / pace.step))
    -- 済んだ操作をしたところまでの盤面（できない操作は飛ばす）
    g = foldl (\a f -> fromMaybe a (f a)) g0 (A.take n ops)
    -- 操作がすべて済んでから落ち始める。fallen：落ち始めてからの時間で落ちる段数、way：下までの段数、down：実際に落とす段数
    fallen = floor ((t - pace.ready - toNumber (A.length ops + 1) * pace.step) / pace.fall)
    way = E.ghostY g - g.piece.y
    down = if n > A.length ops then max 0 (min way fallen) else 0
  in
    { game: g { piece = g.piece { y = g.piece.y + down } }
    -- 下に着いてから、さらに pace.land だけ待って固定する
    , done: n > A.length ops && toNumber (fallen - way) * pace.fall >= pace.land }

-- | おじゃまを受け取る（相手の攻撃も、全員へのおじゃまも同じ）
receive :: Int -> Game -> Game
receive = E.receive

-- | 「遅れ」の時間が過ぎた
ready :: Game -> Game
ready g = g { clock = g.clock + demoRule.delay }

-- | 台本の1つを、動きを見せずに一度に進める（項目を選んで飛ぶとき）
skip :: Sim -> Cue -> Sim
skip s = case _ of
  Put side rot x ->
    let
      r = E.hardDrop (foldl (\a f -> fromMaybe a (f a)) (gameOf side s) (steps rot x (gameOf side s)))
    in
      foldl (\a n -> onSide (other side) (receive n) a) (onSide side (const r.game) s) (A.mapMaybe attackOf r.events)
  Ready side -> onSide side ready s
  Rush n -> rushAll n s
  _ -> s

-- | 全員におじゃま（すぐにせり上がれる）
rushAll :: Int -> Sim -> Sim
rushAll n = onSide You (ready <<< receive n) <<< onSide Foe (ready <<< receive n)

-- | 相手へ送る段数（送る出来事でなければ Nothing）
attackOf :: Event -> Maybe Int
attackOf = case _ of
  Attack n -> Just n
  _ -> Nothing

-- | i 番目の項目の始めの盤面
simAt :: Int -> Sim
simAt i = foldl (\s it -> foldl skip s it.cues) first (A.take i items)

-- ===== 実演の状態 =====

-- | item：いまの項目、cues：残りの台本（先頭が進行中）、t：先頭を始めてからの時間(ms。速さを掛けて進む)、beat：枠の点滅の時間(ms。速さは掛けない)、
-- | sim：先頭を始める前の盤面（置いている途中の動きは入っていない。nowGame で出す）、
-- | playing：動かしているか、ended：最後まで見せたか
type Show = { item :: Int, cues :: Array Cue, t :: Number, beat :: Number, sim :: Sim, playing :: Boolean, ended :: Boolean }

-- | i 番目の項目の始め
showAt :: Int -> Show
showAt i = { item: i, cues: cuesOf i, t: 0.0, beat: 0.0, sim: simAt i, playing: true, ended: false }

-- | i 番目の項目の台本（始めに少し間を置く）
cuesOf :: Int -> Array Cue
cuesOf i = [ Wait pace.item ] <> maybe [] _.cues (A.index items i)

-- | 選んだ速さの保存の鍵（blk-demospeed）
speedKey :: String
speedKey = "demospeed"

-- | 盤面1つの部品：キャンバス、演出、止まっている部分の作り置き
type Pane = { cv :: D.Element, fx :: F.Fx, layer :: Ref.Ref (Maybe R.Layer) }

-- | 配置：1マスの大きさ、それぞれの盤面の左端、全体の幅と高さ、描く道具（盤面2つと、上に重ねるもの）、
-- | look：この配置を決めたときの見た目と画面の様子（変わったら決め直す）
type Plan = { cell :: Number, x :: Side -> Number, w :: Number, h :: Number, you :: D.Ctx, foe :: D.Ctx, top :: D.Ctx, look :: String }

-- | 実演の部品を結びつける。ルール説明の折り畳みが開いている間（幅が 0 でない間）だけ毎フレーム動き、閉じるかメニューが隠れると止まる
bindDemo :: App -> Effect Unit
bindDemo app = do
  stage <- el "demoStage"
  top <- el "demoTop"
  you <- pane "demoYou"
  foe <- pane "demoFoe"
  reduce <- D.reducedMotion
  st <- Ref.new ((showAt 0) { playing = not reduce }) -- 動きを減らす設定の端末では、「続き」か項目の番号を押すまで動かさない
  saved <- getN speedKey speeds.def
  speed <- Ref.new (if A.elem saved speeds.list then saved else speeds.def)
  plan <- Ref.new Nothing
  looping <- Ref.new false
  last <- Ref.new 0.0
  let
    -- 項目 i の始めへ飛ぶ
    go i = Ref.write (showAt i) st *> caption st
    -- 毎フレーム。折り畳みを閉じた・別の画面にした（幅が 0）なら、くり返しをやめる（また見えたら wake が始める）
    frame now = do
      w <- D.clientWidth stage
      if w <= 0.0 then Ref.write false looping
      else do
        t0 <- Ref.read last
        Ref.write now last
        seen <- onScreen stage
        -- 見えている間だけ進めて描く（スクロールで外れている間は、待つだけ）
        when seen do
          th <- Ref.read app.theme
          sk <- skinNow app
          pl <- planFor stage top you foe (th.id <> sk.id) w plan
          s0 <- Ref.read st
          k <- Ref.read speed
          -- real：前のフレームからの時間（しばらく止まっていたあとに一気に進まないよう、上限をかける）
          let real = max 0.0 (min pace.frame (now - t0))
          when s0.playing do
            Ref.modify_ (\x -> x { beat = x.beat + real }) st -- 点滅は、速さを上げてもちらつかないように、いつも同じ速さ
            advance { you, foe } (speeds.base * k * real) st
          s <- Ref.read st
          -- 項目が変わったか、最後まで見終わったら、見出しと説明の文を直す
          when (s.item /= s0.item || s.ended /= s0.ended) (caption st)
          -- 2つの盤面を描き、その上に枠・吹き出し・飛ぶ玉（drawTop）を重ねる
          for_ [ { side: You, p: you, ctx: pl.you }, { side: Foe, p: foe, ctx: pl.foe } ] \b ->
            R.drawBoard b.ctx (notNull (nowGame b.side s)) demoRule.cols demoRule.rows pl.cell th sk (putting b.side s) (notNull b.p.fx) b.p.layer
          drawTop pl th s
        D.raf frame
    -- 速さのボタン（選んでいるものに印を付ける）
    showSpeed = do
      k <- Ref.read speed
      putHtml "demoSpeed" (A.foldMap (\x -> segBtn "speed" (jsNum x) (x == k) (Tx.demo.speed (jsNum x))) speeds.list)
    -- くり返しを始める（もう動いていれば何もしない）。実演の大きさが変わったとき＝折り畳みを開いたときにも呼ばれる
    wake = do
      on <- Ref.read looping
      unless on (Ref.write true looping *> D.raf frame)
  -- 項目の番号、速さ、「止める・続き」のボタン
  onPick "demoSeg" "rule" (go <<< intOf)
  onPick "demoSpeed" "speed" \v -> do -- 途中で変えても、いまの場面から続ける
    Ref.write (numOf v) speed
    D.storeSet speedKey (numOf v)
    showSpeed
  onClick "demoPlay" do
    s <- Ref.read st
    if s.ended then go 0 else Ref.write (s { playing = not s.playing }) st *> caption st
  D.onResizeObs stage wake
  caption st
  showSpeed
  where
  -- 盤面1つぶんの部品：キャンバス・演出・作り置き
  pane id = { cv: _, fx: _, layer: _ } <$> el id <*> F.newFx app.fxo <*> Ref.new Nothing

-- | 実演の半分以上（画面より高いときは、画面の半分以上）が見えているか。折り畳みを開いてすぐや、スクロールして見えない間は、進めずに待つ
onScreen :: D.Element -> Effect Boolean
onScreen stage = do
  r <- D.rect stage
  h <- D.viewportHeight
  pure ((min h (r.top + r.height) - max 0.0 r.top) * 2.0 >= min h r.height)

-- | 項目の番号のボタン・見出し・説明・再生のボタンを、いまの項目に合わせる
caption :: Ref.Ref Show -> Effect Unit
caption st = do
  s <- Ref.read st
  putHtml "demoSeg" (A.foldMap (\i -> segBtn "rule" (show i) (i == s.item) (show (i + 1))) (upTo 0 (A.length items - 1)))
  for_ (A.index items s.item) \it -> do
    putText "demoTitle" (Tx.demo.title (s.item + 1) it.title)
    putText "demoText" it.text
  putText "demoPlay" (if s.ended then Tx.demo.again else if s.playing then Tx.demo.stop else Tx.demo.play)

-- | いまの配置。幅・画面の高さ・画素の倍率・テーマ・見た目のどれかが変わったときだけ、決め直す
planFor :: D.Element -> D.Element -> Pane -> Pane -> String -> Number -> Ref.Ref (Maybe { w :: Number, p :: Plan }) -> Effect Plan
planFor stage top you foe look0 w ref = do
  d <- D.pixelRatio
  vh <- D.viewportHeight
  old <- Ref.read ref
  -- 前と比べる印：テーマと見た目・画素の倍率・画面の高さ（幅は別に比べる）
  let look = look0 <> show d <> "/" <> show vh
  case old of
    Just o | o.w == w && o.p.look == look -> pure o.p
    _ -> do
      let
        cols = toNumber demoRule.cols
        -- 2つの盤面が、幅にも高さにも入る大きさのマスにする
        byWidth = (w - place.edge * 2.0) / (cols * 2.0 + place.gap)
        byHeight = (vh * place.tall - place.head - place.edge) / toNumber demoRule.rows
        cell = max 1.0 (min place.maxCell (toNumber (floor (min byWidth byHeight))))
        -- bw・bh：盤面の幅と高さ、left：2つ合わせて真ん中に来るときの、左の盤面の左端（画素の途中にならないよう切り捨てる）
        bw = cols * cell
        bh = toNumber demoRule.rows * cell
        left = toNumber (floor ((w - bw * 2.0 - place.gap * cell) / 2.0))
        -- それぞれの盤面の左端
        x = case _ of
          You -> left
          Foe -> left + bw + toNumber (floor (place.gap * cell))
        -- 実演の全体の高さ（名前の場所＋盤面＋下の余白）
        h = place.head + bh + place.edge
      -- キャンバスを置き直す（大きさを変えると絵が消えるので、作り置きも捨てる）
      ctxs <- for [ { p: you, side: You }, { p: foe, side: Foe } ] \b -> do
        D.setStyle b.p.cv "left" (px (x b.side))
        D.setStyle b.p.cv "top" (px place.head)
        Ref.write Nothing b.p.layer
        D.sizeOpaque (D.toCanvas b.p.cv) bw bh
      -- 全体の高さを決めて、上に重ねるキャンバスを同じ大きさにする
      D.setStyle stage "height" (px h)
      topCtx <- D.sizeCanvas (D.toCanvas top) w h
      let p = { cell, x, w, h, you: fromMaybe topCtx (A.index ctxs 0), foe: fromMaybe topCtx (A.index ctxs 1), top: topCtx, look }
      Ref.write (Just { w, p }) ref
      pure p

-- | dt ミリ秒（速さを掛けたあと）だけ進める（台本の先頭が終わったら次へ。項目の終わりなら次の項目へ、最後なら止める）
advance :: { you :: Pane, foe :: Pane } -> Number -> Ref.Ref Show -> Effect Unit
advance panes dt st = do
  F.update panes.you.fx dt
  F.update panes.foe.fx dt
  s <- Ref.modify (\x -> x { t = x.t + dt }) st
  let
    fxOf side = if side == You then panes.you.fx else panes.foe.fx
    -- 台本の次へ進む。more：次の前に差し込むもの、sim：進んだあとの盤面
    next more sim = Ref.write (s { cues = more <> A.drop 1 s.cues, t = 0.0, sim = sim }) st
  case A.head s.cues of
    -- 台本を使い切った：次の項目へ。最後の項目なら止まる
    Nothing ->
      if s.item + 1 < A.length items then Ref.write (s { item = s.item + 1, cues = cuesOf (s.item + 1), t = 0.0 }) st
      else Ref.write (s { playing = false, ended = true }) st
    -- 置く：固定するときになったら、本物の Engine で落とし、演出を出す。送る段があれば、飛ばす場面（Shot）を差し込む
    Just (Put side rot x) -> do
      let r = putAt rot x s.t (gameOf side s.sim)
      when r.done do
        let landed = E.hardDrop r.game
        for_ landed.events case _ of
          Locked info -> F.onLock (fxOf side) info
          Garbage n -> F.onGarbage (fxOf side) n
          _ -> pure unit
        next (map (Shot side) (A.mapMaybe attackOf landed.events) <> [ Wait pace.after ]) (onSide side (const landed.game) s.sim)
    -- 飛ばす：届いたら、受け取る側の予告に足す
    Just (Shot side n) -> when (s.t >= pace.shot) do
      F.hit (fxOf (other side)) n
      next [] (onSide (other side) (receive n) s.sim)
    -- 見せる・待つ：決まった時間がたったら次へ
    Just (Look _ ms) -> when (s.t >= ms) (next [] s.sim)
    Just (Wait ms) -> when (s.t >= ms) (next [] s.sim)
    -- 時間のかからないもの
    -- Ready：「遅れ」の時間が過ぎたことにする（予告のおじゃまが、せり上がれるようになる）。Rush：両方の盤面に、すぐせり上がれるおじゃまを送る
    Just (Ready side) -> next [] (onSide side ready s.sim)
    Just (Rush n) -> next [] (rushAll n s.sim)

-- | いま見せる盤面（置いている途中なら、動かしているところ）
nowGame :: Side -> Show -> Game
nowGame side s = case A.head s.cues of
  Just (Put who rot x) | who == side -> (putAt rot x s.t (gameOf side s.sim)).game
  _ -> gameOf side s.sim

-- | その盤面に、いまブロックを置いているか（落ちる先の影を出す）
putting :: Side -> Show -> Boolean
putting side s = case A.head s.cues of
  Just (Put who _ _) -> who == side
  _ -> false

-- ===== 盤面の上に重ねる表示 =====

-- | 盤面の名前（いま動かしている側は強調色）と連続の数、枠と吹き出し、飛ぶおじゃま
drawTop :: Plan -> Theme -> Show -> Effect Unit
drawTop pl th s = do
  let c = pl.top
  D.clearRect c 0.0 0.0 (pl.w + 1.0) (pl.h + 1.0)
  D.font c (D.roundedFont place.name)
  D.textAlign c "center"
  D.textBaseline c "middle"
  -- 盤面の上の名前
  for_ [ You, Foe ] \side -> do
    let combo = (gameOf side s.sim).combo
    D.fillStyle c (if putting side s then th.acc else th.ink)
    D.fillText c
      ((if side == You then Tx.board.you else Tx.demo.foe) <> (if combo >= E.comboFrom then Tx.common.space <> Tx.common.chain combo else ""))
      (pl.x side + toNumber demoRule.cols * pl.cell / 2.0) (place.head / 2.0)
  -- いまの場面に合わせて重ねる（吹き出しは、枠の上に来るように全部の枠のあとで）
  case A.head s.cues of
    Just (Look marks _) -> do
      for_ marks \m -> drawFrame pl th s m
      for_ marks \m -> when (m.text /= "") (drawBubble pl th s m)
    Just (Shot side n) -> drawShot pl th side n (min 1.0 (s.t / pace.shot))
    _ -> pure unit

-- | 枠で囲む所(px)。おじゃまの予告は、帯と段数の札の全体
spotRect :: Plan -> Show -> Spot -> { x :: Number, y :: Number, w :: Number, h :: Number }
spotRect pl s = case _ of
  Cells side x y w h -> { x: pl.x side + toNumber x * pl.cell, y: place.head + toNumber y * pl.cell, w: toNumber w * pl.cell, h: toNumber h * pl.cell }
  Bar side ->
    let
      n = max 1 (E.pending (gameOf side s.sim))
    in
      let b = R.pendingBox pl.cell demoRule.rows n in
      { x: pl.x side, y: place.head + b.y, w: b.w, h: toNumber demoRule.rows * pl.cell - b.y }

-- | 注目する所の枠（ゆっくり点滅する。どの色の上でも見えるように、外側にカードと同じ色の縁を付ける）
drawFrame :: Plan -> Theme -> Show -> Mark -> Effect Unit
drawFrame pl th s m = do
  let
    c = pl.top
    r = spotRect pl s m.spot
    -- 外へ広げる量
    g = case m.spot of
      Bar _ -> markLook.barGrow
      Cells _ _ _ _ _ -> markLook.grow
    -- 点滅の濃さ（0〜1 をゆっくり行き来する）
    wave = (1.0 + cos (s.beat / markLook.beat * 2.0 * pi)) / 2.0
    -- 枠の形。下で、縁（太い線）を先に引き、その上に強調色の枠を重ねる
    path = D.beginPath c *> D.roundRect c (r.x - g) (r.y - g) (r.w + g * 2.0) (r.h + g * 2.0) markLook.round
  path
  -- 縁（点滅しない）
  D.strokeStyle c th.panel
  D.lineWidth c markLook.edge
  D.stroke c
  -- 強調色の枠（いちばん薄いときでも markLook.dim は残す）
  D.alpha c (markLook.dim + (1.0 - markLook.dim) * wave)
  path
  D.strokeStyle c th.acc
  D.lineWidth c markLook.line
  D.stroke c
  D.alpha c 1.0

-- | 吹き出し：枠の上（入らなければ下）に、枠を指す三角を付けて出す。どちらにも入らなければ、枠の中の上寄りに三角なしで出す。
-- | 左右は実演の幅からはみ出さないように寄せる
drawBubble :: Plan -> Theme -> Show -> Mark -> Effect Unit
drawBubble pl th s m = do
  let
    c = pl.top
    r = spotRect pl s m.spot
    rows = Str.split (Str.Pattern "\n") m.text
  D.font c (D.roundedFont markLook.font)
  widths <- for rows (D.measure c)
  let
    -- 吹き出しの大きさ
    w = fromMaybe 0.0 (maximum widths) + markLook.padX * 2.0
    h = toNumber (A.length rows) * markLook.row + markLook.padY * 2.0
    -- cx：枠の真ん中、x：はみ出さないように寄せた吹き出しの左端
    cx = r.x + r.w / 2.0
    x = max 1.0 (min (pl.w - w - 1.0) (cx - w / 2.0))
    -- 枠の上・下に出すときの、吹き出しの上端
    above = r.y - markLook.tail - h
    below = r.y + r.h + markLook.tail
    -- up：上に出せるか、inside：上にも下にも入らないので、枠の中に出すか
    up = above >= 0.0
    inside = not up && below + h > pl.h
    y = if up then above else if inside then r.y + markLook.tail * 2.0 else below
    -- 三角の先（枠の端）と、根もと（吹き出しに 1px 重ねて、すき間を出さない）
    tip = if up then r.y - markLook.grow else r.y + r.h + markLook.grow
    root = if up then y + h - 1.0 else y + 1.0
    -- 三角の根もとの真ん中（吹き出しの角の丸みにかからないように）
    tx = max (x + markLook.corner * 2.0) (min (x + w - markLook.corner * 2.0) cx)
  -- 吹き出しの地（文字の色で塗り、字はパネルの色で抜く）
  D.fillStyle c th.ink
  D.beginPath c
  D.roundRect c x y w h markLook.corner
  D.fill c
  -- 三角
  unless inside do
    D.beginPath c
    D.moveTo c (tx - markLook.tailHalf) root
    D.lineTo c (tx + markLook.tailHalf) root
    D.lineTo c cx tip
    D.fill c
  -- 文字（1行ずつ、真ん中ぞろえ）
  D.fillStyle c th.panel
  D.textAlign c "center"
  for_ (A.mapWithIndex { i: _, row: _ } rows) \q ->
    D.fillText c q.row (x + w / 2.0) (y + markLook.padY + (toNumber q.i + 0.5) * markLook.row)

-- | 送ったおじゃまの玉（中に段数。k：進み具合 0〜1）。送った側の盤面の下から、受け取る側の帯まで、山なりに飛ぶ
drawShot :: Plan -> Theme -> Side -> Int -> Number -> Effect Unit
drawShot pl th side n k = do
  let
    c = pl.top
    bottom = place.head + (toNumber demoRule.rows - 1.0) * pl.cell
    -- 出る所（送った側の盤面の真ん中）と、着く所（受け取る側の左端の帯）
    from = pl.x side + toNumber demoRule.cols * pl.cell / 2.0
    to = pl.x (other side) + pl.cell * 0.5
    -- 動き始めと終わりをゆっくりにする
    ease u = u * u * (3.0 - 2.0 * u)
    -- 進み具合 u のときの位置
    at u =
      let
        e = ease (max 0.0 u)
      in
        { x: from + (to - from) * e, y: bottom - shotBall.arc * pl.cell * 4.0 * e * (1.0 - e) }
    -- 玉1つ（a：濃さ、scale：大きさの倍率）
    ball u a scale = do
      let p = at u
      D.alpha c a
      D.beginPath c
      D.circle c p.x p.y (shotBall.size * pl.cell * scale)
      D.fill c
  D.fillStyle c th.acc
  -- 尾：少し前の位置に、うしろほど小さく薄い玉を置く
  for_ (A.reverse (upTo 1 shotBall.tail)) \i -> do
    let f = 1.0 - toNumber i / toNumber (shotBall.tail + 1)
    ball (k - toNumber i * shotBall.gap) (shotBall.alpha * f) (shotBall.min + (1.0 - shotBall.min) * f)
  ball k 1.0 1.0
  D.alpha c 1.0
  D.fillStyle c th.panel
  D.font c (D.roundedFont (shotBall.text * pl.cell))
  D.textAlign c "center"
  let p = at k
  D.fillText c (Tx.demo.sent n) p.x p.y
