-- | 描画だけを扱う（ゲームの状態は読むだけで変えない）。帯の寸法や見本の絵などの値は Blk.Data.Look にある
module Blk.Render
  ( module Exports -- 帯の寸法（boxW・boxH・labelH・sepH）
  , drawBoard
  , pendingBox
  , clearLabelCache
  , Layer
  , drawSide
  , sideUnits
  , sideWidth
  , holdSlotAt
  , drawSample
  , drawSample5
  , drawTitle
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (for_, maximum, minimum)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int (floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object as O
import Blk.Dom as D
import Blk.Dom (same)
import Blk.Data.Look (boxH, boxW, labelH, sepH) as Exports
import Blk.Data.Look
  ( boxGap, boxH, boxW, ghostAlpha, gridInk, labelCacheMax, labelFont, labelH, miniFit, miniRadius, overVeil, pendingBar, sample, sample5, sampleCell
  , sepH, spriteCacheMax, titleArt, titleCell, usedHoldAlpha )
import Blk.Data.Text as Tx
import Blk.Effects as Fx
import Blk.Engine (Game, ghostY, pending, pendingReady, cellsOf)
import Blk.Look (Skin, Theme, colorOf, fillStar, skinFor, unknownColor)
import Blk.Perf as Perf
import Blk.Settings (upTo)

-- ===== ブロック1マスの絵 =====

-- | 1マスの絵の作り置き。見た目・色・大きさ・画素の倍率ごとに一度だけ描いて使い回す（毎回描くより速い）
sprites :: Ref.Ref (O.Object D.Image)
sprites = unsafePerformEffect (Ref.new O.empty)

-- | 見た目（skin）と色で描いた、大きさ s の1マスの絵（あれば使い回し、なければ描いて作り置き）。
-- | 絵を探すのにも時間がかかるので、同じ絵を何マスも置くときは、1回だけ呼んで使い回す
cellImage :: Skin -> Number -> String -> Effect D.Image
cellImage skin s color = do
  d <- D.pixelRatio
  let key = skin.id <> "|" <> color <> "|" <> show s <> "|" <> show d
  cache <- Ref.read sprites
  -- 1マスの絵は、見た目・色・大きさ・画素の倍率ごとに1回だけ描いて使い回す
  case O.lookup key cache of
    Just img -> pure img
    Nothing -> do
      sp <- D.sprite s d
      skin.draw sp.ctx 0.0 0.0 s color
      -- 増えすぎたら作り直す
      Ref.write (O.insert key sp.img (if O.size cache > spriteCacheMax then O.empty else cache)) sprites
      -- できあがったら ImageBitmap に差し替える
      bm <- Perf.bitmapOn
      when bm $ D.toBitmap sp.img \b -> Ref.modify_ (\o -> if O.member key o then O.insert key b o else o) sprites
      pure sp.img

-- | ブロック t の絵を、見た目とテーマから選んで用意する
pieceImage :: Theme -> Skin -> Number -> String -> Effect D.Image
pieceImage theme skin s t = do
  sk <- skinFor skin t
  col <- colorOf theme t
  cellImage sk s col

-- | 盤面の止まっている部分（背景・方眼・置かれたブロック）の作り置き。
-- | 置かれたブロックが変わったとき（置いた・消した・せり上がった）だけ描き直し、ふだんは1枚の絵として写す
-- | img：写す絵（cv そのもの、または Perf.bitmapOn のときは cv から作った ImageBitmap）、cv と ctx：描き直す先
type Layer = { board :: Array (Array String), w :: Number, h :: Number, img :: D.Image, cv :: D.Image, ctx :: D.Ctx }

-- | 盤面の止まっている部分を描くのに要るもの：1マスの大きさ(px)、テーマ、見た目、盤面のマス数
type BoardLook = { cell :: Number, theme :: Theme, skin :: Skin, cols :: Int, rows :: Int }

-- | 背景・方眼・置かれたブロックの作り置きを返す。置かれたブロックが変わっていれば、描き直してから返す
staticImage :: BoardLook -> Game -> Ref.Ref (Maybe Layer) -> Effect D.Image
staticImage look g layerRef = do
  let
    w = toNumber look.cols * look.cell
    h = toNumber look.rows * look.cell
  cur <- Ref.read layerRef
  case cur of
    -- 盤面（同じ配列）も大きさも前のままなら、作り置きをそのまま使う
    Just l | same l.board g.board && l.w == w && l.h == h -> pure l.img
    _ -> do
      -- 大きさが同じなら、前のキャンバスに描き足す
      sp <- case cur of
        Just l | l.w == w && l.h == h -> pure { img: l.cv, ctx: l.ctx }
        _ -> D.layer w h
      -- 前の作り置きがあれば、変わった行だけ描き直す（置いただけなら数行）。なければ全部描く
      -- （画素の倍率が端数のときは、行のつなぎ目に細い筋が出るので、全部描く）
      dpr <- D.pixelRatio
      case cur of
        Just l | l.w == w && l.h == h && A.length l.board == A.length g.board && toNumber (floor dpr) == dpr ->
          forWithIndex_ g.board \y row -> when (A.index l.board y /= Just row) (drawBaseRow sp.ctx look g.board y)
        _ -> drawBase sp.ctx look g.board
      Ref.write (Just { board: g.board, w, h, img: sp.img, cv: sp.img, ctx: sp.ctx }) layerRef
      -- 絵を ImageBitmap にして差し替える設定のとき。できるのは少しあとなので、その間に盤面が変わっていたら使わない
      bm <- Perf.bitmapOn
      when bm $ D.toBitmap sp.img \b ->
        Ref.modify_ (map \l -> if same l.board g.board then l { img = b } else l) layerRef
      pure sp.img

-- | 背景・方眼・置かれたブロックを全部描く
drawBase :: D.Ctx -> BoardLook -> Array (Array String) -> Effect Unit
drawBase c look board = do
  let
    cell = look.cell
    w = toNumber look.cols * cell
    h = toNumber look.rows * cell
  D.fillStyle c look.theme.board
  -- 背景（端に細いすき間が出ないよう、1px 大きく塗る）
  D.fillRect c 0.0 0.0 (w + 1.0) (h + 1.0)
  -- 方眼：全部の線を1つの道にまとめて、1回で引く（0.5 は、1px の線を画素の真ん中に合わせるため）
  gridPen c look
  for_ (upTo 1 (look.cols - 1)) \x -> D.moveTo c (toNumber x * cell + 0.5) 0.0 *> D.lineTo c (toNumber x * cell + 0.5) h
  for_ (upTo 1 (look.rows - 1)) \y -> D.moveTo c 0.0 (toNumber y * cell + 0.5) *> D.lineTo c w (toNumber y * cell + 0.5)
  D.stroke c
  forWithIndex_ board (drawRowCells c look)

-- | 方眼の線を引き始める用意（色と太さ）。全体を描く drawBase と1行だけ直す drawBaseRow で、線が同じになるように共通にしている
gridPen :: D.Ctx -> BoardLook -> Effect Unit
gridPen c look = D.strokeStyle c (look.theme.ink <> gridInk) *> D.lineWidth c 1.0 *> D.beginPath c

-- | 1行だけ描き直す（背景・方眼・その行のブロック）。変わった行だけ直すとき用
drawBaseRow :: D.Ctx -> BoardLook -> Array (Array String) -> Int -> Effect Unit
drawBaseRow c look board y = do
  let
    cell = look.cell
    w = toNumber look.cols * cell
    y0 = toNumber y * cell
  D.fillStyle c look.theme.board
  -- 背景（いちばん下の行だけは、drawBase と同じに 1px 下まで塗る）
  D.fillRect c 0.0 y0 (w + 1.0) (cell + (if y == look.rows - 1 then 1.0 else 0.0))
  -- この行にかかる方眼（縦の線と、行の上の横線。いちばん上の行には横線が無い）
  gridPen c look
  for_ (upTo 1 (look.cols - 1)) \x -> D.moveTo c (toNumber x * cell + 0.5) y0 *> D.lineTo c (toNumber x * cell + 0.5) (y0 + cell)
  when (y >= 1) (D.moveTo c 0.0 (y0 + 0.5) *> D.lineTo c w (y0 + 0.5))
  D.stroke c
  drawRowCells c look y (fromMaybe [] (A.index board y))

-- | y 行目に置かれたブロックを描く
drawRowCells :: D.Ctx -> BoardLook -> Int -> Array String -> Effect Unit
drawRowCells c look y row = forWithIndex_ row \x t ->
  when (t /= "") do
    img <- pieceImage look.theme look.skin look.cell t
    D.drawImage c img (toNumber x * look.cell) (toNumber y * look.cell) look.cell look.cell

-- | 盤面。game が無いときは空の盤面を描く。ghost：落ちる先を薄く出すか。
-- | layer：止まっている部分の作り置き（色や見た目を変えたら、呼ぶ側が Nothing にして作り直させる）
drawBoard :: D.Ctx -> Nullable Game -> Int -> Int -> Number -> Theme -> Skin -> Boolean -> Nullable Fx.Fx -> Ref.Ref (Maybe Layer) -> Effect Unit
drawBoard ctx gameN colsI rowsI cell theme skin ghost fxN layerRef = do
  let
    look = { cell, theme, skin, cols: colsI, rows: rowsI }
    game = toMaybe gameN
    fx = toMaybe fxN
    cols = toNumber colsI
    rows = toNumber rowsI
    w = cols * cell
    h = rows * cell
  -- 揺れているぶんだけ、中身をずらして描く
  o <- case fx of
    Just f -> Fx.offset f cell
    Nothing -> pure { x: 0.0, y: 0.0 }
  -- 下地を塗る。ゲーム中で揺れていなければ、このあと貼る絵が盤面をすき間なく覆うので塗らない（同じ広さを2回描かないように）。
  -- 1 ずつ大きく塗る：画素の倍率が端数のとき、端の画素まで塗りきる（盤面のキャンバスは不透明なので、塗り残すと黒が混ざる）
  unless (isJust game && o.x == 0.0 && o.y == 0.0) do
    D.fillStyle ctx theme.board
    D.fillRect ctx 0.0 0.0 (w + 1.0) (h + 1.0)
  D.save ctx
  D.translate ctx o.x o.y
  -- 止まっている部分（升目と、置かれたブロック）は、作り置きの絵を貼る
  case game of
    Nothing -> drawBase ctx look []
    Just g -> staticImage look g layerRef >>= D.paste ctx
  -- その上に、動く部分：落ちているブロック・おじゃまの予告・演出
  for_ game \g -> do
    unless g.over (drawPiece ctx theme skin cell ghost g)
    drawPending ctx theme cell rowsI g
  for_ fx \f -> Fx.draw f ctx cell theme colsI rowsI
  D.restore ctx
  -- 終わった盤面は暗くする（揺れには合わせず、盤面いっぱいに）
  for_ game \g -> when g.over do
    D.fillStyle ctx overVeil
    D.fillRect ctx 0.0 0.0 w h

-- | 落ちているブロック（ghost なら、落ちる先も薄く出す）
drawPiece :: D.Ctx -> Theme -> Skin -> Number -> Boolean -> Game -> Effect Unit
drawPiece ctx theme skin cell ghost g = do
  let p = g.piece
  img <- pieceImage theme skin cell p.kind
  let
    -- 4〜5マスを、いちばん上の行が y になるように置く（盤面より上のマスは描かない）
    put y = for_ p.cells \c -> when (y + c.y >= 0) $ D.drawImage ctx img (toNumber (p.x + c.x) * cell) (toNumber (y + c.y) * cell) cell cell
  -- 落ちる先（ゴースト）を薄く描いてから、本体を描く
  when ghost do
    D.alpha ctx ghostAlpha
    put (ghostY g)
    D.alpha ctx 1.0
  put p.y

-- | 受け取ったせり上がりの予告：盤面の左端の帯（1段ずつ区切る。濃い部分：もうせり上がる段　薄い部分：遅れて待っている段）と、
-- | その上の合計の段数の札（もうせり上がる段があれば強調色で塗り、待っている段だけなら白抜き）。
-- | どの色のブロックの上でも見えるように、帯と札は、下を盤面の色で塗ってから描く
drawPending :: D.Ctx -> Theme -> Number -> Int -> Game -> Effect Unit
drawPending ctx theme cell rows g = do
  let
    -- all：予告の全部の段数（盤面の高さまで）、ready：そのうち、もうせり上がる段数
    all = min (pending g) rows
    ready = min (pendingReady g) all
    -- box：帯と札の寸法、edge：まわりの縁の太さ、top：札の下端
    box = pendingBox cell rows all
    pb = pendingBar
    edge = max pb.edgeMin (cell * pb.edge)
    top = box.y + box.tag
    -- 下から i 段目の上端
    y0 i = toNumber (rows - i) * cell
  when (all > 0) do
    D.fillStyle ctx theme.board
    -- 帯：盤面の色で下地を塗ってから、1段ずつ（段の間を split だけあける）
    D.fillRect ctx 0.0 (toNumber (rows - all) * cell - edge) (box.bar + edge) (toNumber all * cell + edge)
    D.fillStyle ctx theme.acc
    for_ (upTo 1 all) \i -> do
      D.alpha ctx (if i <= ready then 1.0 else pb.waiting)
      D.fillRect ctx 0.0 (y0 i + pb.split) box.bar (cell - pb.split)
    D.alpha ctx 1.0
    -- 札
    let round = box.tag * pb.round
    D.fillStyle ctx theme.board
    D.beginPath ctx
    D.roundRect ctx 0.0 box.y (box.w + edge) (box.tag + edge) round
    D.fill ctx
    D.beginPath ctx
    D.roundRect ctx (edge / 2.0) (box.y + edge / 2.0) (box.w - edge) (box.tag - edge) round
    -- もうせり上がる段があれば塗りつぶし、無ければ枠だけ
    if ready > 0 then D.fillStyle ctx theme.acc *> D.fill ctx
    else D.strokeStyle ctx theme.acc *> D.lineWidth ctx edge *> D.stroke ctx
    -- 合計の段数
    D.fillStyle ctx (if ready > 0 then theme.panel else theme.ink)
    D.font ctx (D.roundedFont box.font)
    D.textAlign ctx "center"
    D.textBaseline ctx "middle"
    D.fillText ctx (show all) (box.w / 2.0) (top - box.tag / 2.0)

-- | 予告の置き場所と大きさ(px)：y は札の上端（帯の上。盤面からはみ出すなら、盤面の上端）、w は札の幅、tag は札の高さ、bar は帯の幅、font は札の文字
pendingBox :: Number -> Int -> Int -> { y :: Number, w :: Number, tag :: Number, bar :: Number, font :: Number }
pendingBox cell rows n =
  let
    font = max pendingBar.fontMin (cell * pendingBar.font)
    tag = font * pendingBar.height
    digits = if n >= 10 then 2.0 else 1.0
  in
    { y: max 0.0 (toNumber (rows - n) * cell - tag)
    , w: font * (digits * pendingBar.digit + pendingBar.pad * 2.0)
    , tag, bar: max pendingBar.min (cell * pendingBar.width), font }

-- ===== HOLD と NEXT の帯（盤面の横） =====
-- u は小さいブロック1マスの大きさ。枠は横 boxW マス×縦 boxH マス

-- | 枠の中の高さ（枠の下にすき間を残す）
boxInner :: Number
boxInner = boxH - boxGap

-- | 帯の高さ（u の何倍か）
sideUnits :: Int -> Int -> Number
sideUnits next hold =
  (if hold > 0 then labelH + toNumber hold * boxH + (if next > 0 then sepH else 0.0) else 0.0)
    + (if next > 0 then labelH + toNumber next * boxH else 0.0)

-- | 横の帯の幅（単位 u から画素へ）
sideWidth :: Number -> Number
sideWidth u = boxW * u

-- | HOLD の何番目の枠か（枠の外なら -1）。y は帯の上端からのピクセル
holdSlotAt :: Number -> Number -> Int -> Int
holdSlotAt y u hold =
  let
    i = floor ((y / u - labelH) / boxH)
  in
    if hold > 0 && y / u >= labelH && i < hold then i else -1

-- | 小さな枠（盤面の色の角丸）を描き、その中にブロック t を小さく描く（HOLD・NEXT 用。t が空なら枠だけ。a：透明度）
drawMini :: D.Ctx -> String -> Number -> Number -> Number -> Theme -> Skin -> Number -> Effect Unit
drawMini ctx t x y u theme skin a = do
  -- 枠
  D.fillStyle ctx theme.board
  D.beginPath ctx
  D.roundRect ctx x y (boxW * u) (boxInner * u) (min miniRadius.max (u * miniRadius.scale))
  D.fill ctx
  when (t /= "") do
    let
      cells = cellsOf t
      xs = map _.x cells
      ys = map _.y cells
      -- ブロックの形の左上と、幅・高さ（マス）
      minX = fromMaybe 0 (minimum xs)
      minY = fromMaybe 0 (minimum ys)
      w = toNumber (fromMaybe 0 (maximum xs) - minX + 1)
      h = toNumber (fromMaybe 0 (maximum ys) - minY + 1)
      k = u * min 1.0 (min (miniFit.w / w) (miniFit.h / h)) -- 5マスのブロックは枠に入るよう少し小さく
      -- 枠の真ん中に来るように置く
      ox = x + (boxW * u - w * k) / 2.0
      oy = y + (boxInner * u - h * k) / 2.0
    -- 1マスの絵を、マスの数だけ並べる
    img <- pieceImage theme skin k t
    D.alpha ctx a
    for_ cells \c -> D.drawImage ctx img (ox + toNumber (c.x - minX) * k) (oy + toNumber (c.y - minY) * k) k k
    D.alpha ctx 1.0

-- | HOLD と NEXT の帯。full：見出しも描く（false なら枠の中だけ描き直す。見出しはゲーム中変わらないうえ、
-- | 文字の設定（font）が重いので、配置や見た目が変わったときだけ描く）
drawSide :: D.Ctx -> Nullable Game -> Number -> Theme -> Skin -> Int -> Int -> Boolean -> Effect Unit
drawSide ctx gameN u theme skin next hold full = do
  let
    game = toMaybe gameN
    w = boxW * u
  -- full のとき：全体を消し、見出しの文字の設定をする（lf：見出しの字の大きさと、いちばん長い見出しの幅）
  when full (D.clearRect ctx 0.0 0.0 (w + 1.0) (sideUnits next hold * u + 2.0))
  lf <- if full then labelFit ctx u w else pure { fs: 0.0, m: 0.0 }
  when full do
    D.font ctx (D.roundedFont lf.fs)
    D.textBaseline ctx "middle"
    D.textAlign ctx "left"
  let showLabel = full && lf.m <= w - labelFont.showPad -- 入りきらないほど小さい盤面では見出しを出さない
  -- 上から順に描いていくときの、いまの高さ
  yRef <- Ref.new 0.0
  let
    -- 見出し1つ（出さないときも、場所はあける）
    label text = do
      y <- Ref.read yRef
      when showLabel do
        D.fillStyle ctx theme.dim
        D.fillText ctx text labelFont.x (y + labelH * u * 0.5)
      Ref.write (y + labelH * u) yRef
    -- ブロックの枠1つ
    slot t a = do
      y <- Ref.read yRef
      -- 描き直すときは枠のところだけ消す。画素の境目まで広げ、上の見出しの字にはかからないようにする
      unless full do
        d <- D.pixelRatio
        let
          y0 = toNumber (floor (y * d)) / d
          y1 = y + boxInner * u
        D.clearRect ctx 0.0 y0 (w + 1.0) (y1 - y0 + 1.0 / d)
      drawMini ctx t 0.0 y u theme skin a
      Ref.write (y + boxH * u) yRef
  -- HOLD の見出しと枠。NEXT もあれば、間をあける
  when (hold > 0) do
    label Tx.board.hold
    for_ (A.range 0 (hold - 1)) \i -> do
      let
        t = fromMaybe "" (game >>= \g -> A.index g.holds i)
        -- このブロックでもう HOLD を使っていれば、薄く出す
        a = case game of
          Just g | not g.canHold -> usedHoldAlpha
          _ -> 1.0
      slot t a
    when (next > 0) $ Ref.modify_ (_ + sepH * u) yRef
  -- NEXT の見出しと枠
  when (next > 0) do
    label Tx.board.next
    for_ (A.range 0 (next - 1)) \i -> slot (fromMaybe "" (game >>= \g -> A.index g.queue i)) 1.0

-- ===== メニューの見本と、題名の絵 =====

-- | T と O などを並べて描く（4マスの見た目。絵は Blk.Data.Look の sample）
drawSample :: D.Canvas -> Skin -> Theme -> Effect Unit
drawSample cv skin theme = do
  ctx <- D.sizeCanvas cv (sampleCell * sample.w) (sampleCell * sample.h)
  for_ sample.cells \p -> skin.draw ctx (p.x * sampleCell) (p.y * sampleCell) sampleCell (fromMaybe unknownColor (O.lookup p.t theme.blocks))

-- | F と I5 を5マスの色で描く（5マスの見た目。絵は sample5）
drawSample5 :: D.Canvas -> Skin -> Theme -> Effect Unit
drawSample5 cv skin theme = do
  ctx <- D.sizeCanvas cv (sampleCell * sample5.w) (sampleCell * sample5.h)
  for_ sample5.cells \p -> do
    col <- colorOf theme p.t
    skin.draw ctx (p.x * sampleCell) (p.y * sampleCell) sampleCell col

-- | 最初の画面の題名の上の絵（値は Blk.Data.Look の titleArt）
drawTitle :: D.Canvas -> Skin -> Theme -> Effect Unit
drawTitle cv skin theme = do
  let c = titleCell
  ctx <- D.sizeCanvas cv (c * titleArt.w) (c * titleArt.h)
  -- ブロック（形と色は、いま選んでいる見た目とテーマ）
  for_ titleArt.cells \p -> skin.draw ctx (p.x * c) (p.y * c) c (fromMaybe unknownColor (O.lookup p.t theme.blocks))
  D.fillStyle ctx theme.acc
  for_ titleArt.stars \p -> fillStar ctx (p.x * c) (p.y * c) (p.r * c) -- きらめき

-- | labelFit の結果の作り置き（帯の幅ごと。鍵は、幅を決める1マスの大きさ u）
labelFits :: Ref.Ref (O.Object { fs :: Number, m :: Number })
labelFits = unsafePerformEffect (Ref.new O.empty)

-- | HOLD・NEXT の見出しの文字の大きさ fs と、そのときの幅 m。帯の幅 w に入る大きさにする（細い帯でも切れないように）。
-- | 決めるのに何回も測るので、作り置きして使い回す（labelFits）
labelFit :: D.Ctx -> Number -> Number -> Effect { fs :: Number, m :: Number }
labelFit ctx u w = do
  -- 文字の幅を測るのは重いので、1マスの大きさ u ごとに覚える
  cache <- Ref.read labelFits
  case O.lookup (show u) cache of
    Just x -> pure x
    Nothing -> do
      x <- fit (max labelFont.min (u * labelFont.scale))
      Ref.write (O.insert (show u) x (if O.size cache > labelCacheMax then O.empty else cache)) labelFits
      pure x
  where
  -- 入るまで、文字を少しずつ小さくする
  fit fs = do
    m <- widest fs
    if fs > labelFont.floor && m > w - labelFont.fitPad then fit (fs - labelFont.step) else pure { fs, m }
  -- 2つの見出しの、広いほうの幅
  widest fs = do
    D.font ctx (D.roundedFont fs)
    max <$> D.measure ctx Tx.board.hold <*> D.measure ctx Tx.board.next

-- | 字体が変わったとき（読み込みが終わったとき）に捨てる
clearLabelCache :: Effect Unit
clearLabelCache = Ref.write O.empty labelFits
