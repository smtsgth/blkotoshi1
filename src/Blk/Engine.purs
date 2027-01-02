-- | ゲームのルールと、その土台になるブロックの形・色・回転（画面や入力には関わらない）。
-- | 形やルールの数は Blk.Data.Game にある。状態（Game）はふつうの値で、操作するたびに新しい Game と「起きたこと」（Event）の一覧を返す
module Blk.Engine
  ( module Blk.Data.Game -- ブロックの形やルールの数は、ここからも使える
  , Size
  , Cfg
  , Piece
  , Garb
  , Game
  , LockInfo
  , Event(..)
  , Step
  , pieceSetName
  , clampSize
  , maxPieceLen
  , pentaLines
  , speedAt
  , comboBonus
  , attackFor
  , offsetGarbage
  , takeGarbage
  , totalGarbage
  , newGame
  , speed
  , ghostY
  , move
  , rotate
  , rotateLeft
  , softDrop
  , hardDrop
  , update
  , hold
  , anySlot
  , holdPreview
  , receive
  , pending
  , pendingReady
  , Pt
  , pento
  , types
  , cellsOf
  , colorKey
  , rotateCells
  , spawnAt
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (maximum, minimum, any, foldl, sum)
import Data.Maybe (fromMaybe, Maybe(..))
import Data.Tuple (Tuple(..))
import Foreign.Object as O
import Data.Int (floor, round, toNumber)
import Data.Int.Bits (shl, xor, zshr)
import Blk.Data.Game (attackTable, comboFrom, defaultSize, dropPoints, fallTime, garbageMark, kicks, linesPerLevel, lockDelay, maxPlayers, maxResets, maxRise, mixBagSize, pentoColorKeys, pieceSets, points, queueLen, shapeList, sizeLimits, spawnMinBox, tetrisLines, tetro, piecesMix, piecesPento)

-- ===== ブロックの形・色・回転 =====

-- | マスの位置（左上を原点）
type Pt = { x :: Int, y :: Int }

-- | ブロックの名前から、マスの並びを引く表
shapes :: O.Object (Array Pt)
shapes = O.fromFoldable (map (\s -> Tuple s.name s.cells) shapeList)

-- | 全部のブロックの名前（4マス7種＋5マス18種）
types :: Array String
types = map _.name shapeList

-- | 5マスのブロックの名前
pento :: Array String
pento = A.filter (\t -> not (A.elem t tetro)) types

-- | ブロックのマスの並び（知らない名前なら空）
cellsOf :: String -> Array Pt
cellsOf t = fromMaybe [] (O.lookup t shapes)

-- | 回転の基準にする四角の大きさ（形が入る正方形の一辺）
boxOf :: String -> Int
boxOf t = 1 + fromMaybe 0 (maximum (A.concatMap (\c -> [ c.x, c.y ]) (cellsOf t)))

-- | 5マスのブロックの色は、テーマにある7色から借りる（どれを借りるかは pentoColorKeys）
colorKey :: String -> String
colorKey t = fromMaybe t (O.lookup t pentoColorKeys)

-- | 時計回りに回す: (x, y) → (n-1-y, x)
rotateCells :: String -> Array Pt -> Array Pt
rotateCells t cells
  | t == "O" = cells
  | otherwise = let n = boxOf t in map (\c -> { x: n - 1 - c.y, y: c.x }) cells

-- | 出てくる位置（左右は形の入る四角で中央にそろえ、上は形のいちばん上の段を盤面の上端に合わせる）
spawnAt :: Int -> String -> Pt
spawnAt cols t = { x: (cols - max (boxOf t) spawnMinBox) / 2, y: -(fromMaybe 0 (minimum (map _.y (cellsOf t)))) }

-- ===== ルール =====

-- | ブロックの種類の名前
pieceSetName :: String -> String
pieceSetName id = fromMaybe "" (_.name <$> A.find (\p -> p.id == id) pieceSets)

-- | いちばん長い形の長さ（5マスの棒で5）
maxPieceLen :: Int
maxPieceLen = fromMaybe 0 (maximum (map boxOf types))

-- | 盤面の大きさ
type Size = { cols :: Int, rows :: Int }

-- | 盤面の大きさを範囲内にする
clampSize :: Int -> Int -> Size
clampSize c r = { cols: clamp sizeLimits.cols.min sizeLimits.cols.max c, rows: clamp sizeLimits.rows.min sizeLimits.rows.max r }

-- | ゲームの決まりごと
-- | holdCount: HOLD の枠の数（0 なら HOLD なし）
-- | garbageDelay: 受け取ったおじゃまがせり上がれるようになるまでの時間(ms)
-- | comboRate: 連続消去のおじゃまボーナス倍率（追加段数 = 切り捨て(倍率 ×（連続回数 − 1))）
-- | pieces: 出てくるブロックの組み合わせ（tetro / mix / pento）
-- | pentoRatio: 「4マス＋5マス」のときの5マスの割合（0〜1）
type Cfg =
  { cols :: Int
  , rows :: Int
  , holdCount :: Int
  , garbageDelay :: Number
  , comboRate :: Number
  , pieces :: String
  , pentoRatio :: Number
  }

-- | 動かしているブロック：種類・マス・位置・回転の向き
type Piece = { kind :: String, cells :: Array Pt, x :: Int, y :: Int, rot :: Int }

-- | まだせり上がっていないおじゃま（at: せり上がれる時刻）
type Garb = { n :: Int, at :: Number }

-- | 盤面の1マスは、ブロックの種類の文字（空きは ""、おじゃまは "G"）
type Game =
  { cfg :: Cfg
  , board :: Array (Array String) -- 盤面（上の行が先頭）。1マスはブロックの種類の文字
  , bag :: Array String -- 今の「1セット」の残り（ここから queue に補充する）
  , queue :: Array String -- これから出てくるブロック（NEXT。AI の先読みにも使う）
  , score :: Int
  , lines :: Int -- 消した行の合計
  , level :: Int -- linesPerLevel ライン消すごとに1上がり、落ちる速さと得点が増える
  , incoming :: Array Garb -- まだせり上がっていないおじゃま（古い順）
  , clock :: Number -- このゲームの経過時間(ms)。おじゃまの「せり上がれる時刻」と比べる
  , over :: Boolean -- 負け（新しいブロックが出せない・せり上がりで押し出された）
  , pieceId :: Int -- 何個目のブロックか（AI が「新しいブロックか」を見分けるのに使う）
  , combo :: Int -- 連続で消している回数（消せなかったら 0）
  , maxCombo :: Int
  , placed :: Int -- 置いたブロックの数
  , clearCounts :: Array Int -- 一度に消した行数ごとの回数（添字＝行数、5以上は5にまとめる）
  , holds :: Array String -- HOLD の枠（空きは ""）
  , canHold :: Boolean -- このブロックでまだ HOLD していないか
  , piece :: Piece -- いま動かしているブロック
  , gravityT :: Number -- 次の1段に落ちるまでにたまった時間
  , lockT :: Number -- 着地してからの時間（lockDelay で固定）
  , resets :: Int -- 着地後に動かして固定を延ばした回数
  , seed :: Int -- 乱数の種（Game の中に持つので、同じ状態からは同じ結果になる）
  }

-- | 置いたときの様子（演出用）。colors は rows と同じ順の、消えた行の中身
type LockInfo =
  { cells :: Array Pt
  , rows :: Array Int
  , colors :: Array (Array String)
  , cleared :: Int
  , hard :: Boolean
  , combo :: Int
  }

-- | 操作の結果として起きたこと。画面側（Main.onEvent）が、演出・音・攻撃の送信に使う
data Event
  = Locked LockInfo
  | Attack Int -- 相手に送る段数
  | Cleared Int -- 消したライン数
  | Garbage Int -- せり上がった段数
  | LevelUp Int -- レベルが上がった（上がったあとのレベル）

-- | 1回の操作の結果：新しい状態と、起きたことの一覧
type Step = { game :: Game, events :: Array Event }

-- | 5行消し（いちばん長い形でだけ消せる、一度に消せる上限）の行数
pentaLines :: Int
pentaLines = maxPieceLen

-- | 配列の i 番目（範囲外は d）
at :: forall a. a -> Array a -> Int -> a
at d xs i = fromMaybe d (A.index xs i)

-- ===== 乱数（xorshift。状態に種を持たせて、同じ関数が同じ結果を返すように） =====
nextSeed :: Int -> Int
nextSeed s0 =
  let
    s1 = s0 `xor` (s0 `shl` 13)
    s2 = s1 `xor` (s1 `zshr` 17)
  in
    s2 `xor` (s2 `shl` 5)

-- | 0 以上 n 未満の整数と、次の種
randInt :: Int -> Int -> { v :: Int, seed :: Int }
randInt n s =
  let
    s' = nextSeed s
    r = toNumber s' / 4294967296.0 + 0.5 -- 0〜1
  in
    { v: max 0 (min (n - 1) (floor (r * toNumber n))), seed: s' }

-- | 乱数の種で配列を並べ替える（Fisher-Yates）。次の種も返す
shuffle :: forall a. Array a -> Int -> { xs :: Array a, seed :: Int }
shuffle xs0 seed0 = go (A.length xs0 - 1) xs0 seed0
  where
  -- 後ろの i 番目から順に、0〜i 番目のどれかと入れ替えていく
  go i xs s
    | i <= 0 = { xs, seed: s }
    | otherwise =
        let
          r = randInt (i + 1) s
          a = at' xs i
          b = at' xs r.v
          xs' = fromMaybe xs (A.updateAt i b xs >>= A.updateAt r.v a)
        in
          go (i - 1) xs' r.seed
  -- i 番目。範囲の外にはならないが、型の上で値が要るので、そのときは先頭を返す
  at' xs i = case A.index xs i of
    Just v -> v
    Nothing -> unsafeHead xs
  unsafeHead xs = case A.head xs of
    Just v -> v
    Nothing -> unsafeHead xs

-- ===== 盤面 =====
-- 空の1行
emptyRow :: Int -> Array String
emptyRow cols = A.replicate cols ""

-- 空の盤面
emptyBoard :: Size -> Array (Array String)
emptyBoard s = A.replicate s.rows (emptyRow s.cols)

-- (x, y) のマスの中身（空きは ""）。範囲の外は読まない決まりで、呼ぶ側（collides）が先に壁として扱う
cell :: Array (Array String) -> Int -> Int -> String
cell b x y = at "" (at [] b y) x

-- | ブロック（cells）を (x, y) に置くと、盤面や壁（左右と下。上は空き）と重なるか
collides :: Size -> Array (Array String) -> Array Pt -> Int -> Int -> Boolean
collides s b cells x y = any hit cells
  where
  hit c =
    let
      px = x + c.x
      py = y + c.y
    in
      px < 0 || px >= s.cols || py >= s.rows || (py >= 0 && cell b px py /= "")

-- | (x, y) から真下に落としたとき、止まる y
dropY :: Size -> Array (Array String) -> Array Pt -> Int -> Int -> Int
dropY s b cells x y = if collides s b cells x (y + 1) then y else dropY s b cells x (y + 1)

-- | 盤面の大きさ
size :: Game -> Size
size g = { cols: g.cfg.cols, rows: g.cfg.rows }

-- | そのレベルで1マス落ちるまでのミリ秒（fallTime）
speedAt :: Int -> Number
speedAt level = max fallTime.fastest (fallTime.start - toNumber (level - 1) * fallTime.step)

-- | いまのゲームで1マス落ちるまでのミリ秒
speed :: Game -> Number
speed g = speedAt g.level

-- | 着地しているか（1段下に動けないか）
grounded :: Game -> Boolean
grounded g = collides (size g) g.board g.piece.cells g.piece.x (g.piece.y + 1)

-- | 一気に落としたときの y（ゴースト＝落下位置の影の表示にも使う）
ghostY :: Game -> Int
ghostY g = dropY (size g) g.board g.piece.cells g.piece.x g.piece.y

-- ===== 出てくるブロック =====
-- | xs を並べ替えた束を、need 個以上になるまで続けて作る（同じ形がかたよらないよう、種類を一巡ずつ使う）
manySets :: forall a. Int -> Array a -> Int -> { xs :: Array a, seed :: Int }
manySets need xs = go []
  where
  go acc s
    | A.length acc >= need = { xs: acc, seed: s }
    | otherwise = let r = shuffle xs s in go (acc <> r.xs) r.seed

-- | 1セットずつ、順番をシャッフルして出す。4マス：7種　5マス：18種
-- | 混ぜる：mixBagSize 個のうち、割合ぶんを5マス、残りを4マスにする
refill :: Game -> Game
refill g =
  let
    -- 4マスだけ・5マスだけは、全種類ひと組を並べ替えた順に出す（同じ種類がいつまでも出ないことがない）。
    -- 混ぜるときは、割合どおりの数を選んで並べ替える
    set
      | g.cfg.pieces == piecesPento = shuffle pento g.seed
      | g.cfg.pieces == piecesMix =
        let
          -- 5マスのブロックの数
          n5 = round (toNumber mixBagSize * g.cfg.pentoRatio)
          -- 足りるだけ何セットも並べた中から、必要な数を取って混ぜる
          five = manySets mixBagSize pento g.seed
          four = manySets mixBagSize tetro five.seed
          picked = A.take n5 five.xs <> A.take (mixBagSize - n5) four.xs
        in
          shuffle picked four.seed
      | otherwise = shuffle tetro g.seed
  in
    g { bag = set.xs, seed = set.seed }

-- | 袋から1つ取る（空なら補充する）。袋の後ろから取る
takeFromBag :: Game -> { kind :: String, game :: Game }
takeFromBag g0 =
  let
    g = if A.null g0.bag then refill g0 else g0
  in
    case A.unsnoc g.bag of
      Just { init, last } -> { kind: last, game: g { bag = init } }
      Nothing -> { kind: "I", game: g }

-- | queue（NEXT）を、先の分（queueLen+1 個）まで袋から補充する
fillQueue :: Game -> Game
fillQueue g
  | A.length g.queue >= queueLen + 1 = g
  | otherwise = let t = takeFromBag g in fillQueue (t.game { queue = A.snoc t.game.queue t.kind })

-- | 盤面の中央、いちばん上の段から出す。fromHold があれば、それを出す（HOLD との入れ替え）
-- | （位置は spawnAt。出した場所で重なったら負け）
spawn :: String -> Game -> Game
spawn fromHold g0 =
  let
    -- NEXT を補充してから、先頭を取り出す（HOLD から出すときは、NEXT は減らない）
    g1 = fillQueue g0
    { kind, g2 } =
      if fromHold /= "" then { kind: fromHold, g2: g1 }
      else { kind: at "I" g1.queue 0, g2: g1 { queue = A.drop 1 g1.queue } }
    cells = cellsOf kind
    { x, y } = spawnAt g2.cfg.cols kind
    piece = { kind, cells, x, y, rot: 0 }
    -- 新しいブロックには新しい番号（pieceId）を付け、落下と固定の時計を 0 から始める
    g3 = g2 { piece = piece, pieceId = g2.pieceId + 1, gravityT = 0.0, lockT = 0.0, resets = 0 }
  in
    -- 出た所で重なれば、詰まり（負け）
    if collides (size g3) g3.board cells x y then g3 { over = true } else g3

-- | 新しいゲーム。seed は乱数の種（0 以外）
newGame :: Cfg -> Int -> Game
newGame cfg seed =
  spawn ""
    { cfg
    -- 盤面と、これから出るブロック（bag：混ぜた残り、queue：NEXT に見える順番）
    , board: emptyBoard { cols: cfg.cols, rows: cfg.rows }
    , bag: []
    , queue: []
    , score: 0
    , lines: 0
    , level: 1
    -- 受け取ったおじゃま（せり上がるまで待つ）と、その時間を測る時計
    , incoming: []
    , clock: 0.0
    , over: false
    -- 何個目のブロックか（spawn が進めるので、最初は 1 から）
    , pieceId: 0
    , combo: 0
    , maxCombo: 0
    , placed: 0
    , clearCounts: A.replicate (pentaLines + 1) 0
    -- HOLD の枠（空は ""）と、このブロックでまだ HOLD できるか
    , holds: A.replicate cfg.holdCount ""
    , canHold: true
    -- 仮のブロック。すぐ spawn が本物に替える
    , piece: { kind: "I", cells: [], x: 0, y: 0, rot: 0 }
    -- 落下・固定までの時間と、固定を延ばした回数
    , gravityT: 0.0
    , lockT: 0.0
    , resets: 0
    , seed: if seed == 0 then 1 else seed
    }

-- ===== 操作 =====
-- 移動や回転をしたら、固定までの時間を戻す（1つのブロックにつき maxResets 回まで。無限に延ばせないように）。
-- 落ちている間の操作も回数に数えるので、空中でたくさん動かすと、着地後は延ばせなくなる
touched :: Game -> Game
touched g = if g.resets < maxResets then g { lockT = 0.0, resets = g.resets + 1 } else g

-- | 横に動かす。動けたら Just
move :: Int -> Game -> Maybe Game
move dx g
  | g.over || collides (size g) g.board g.piece.cells (g.piece.x + dx) g.piece.y = Nothing
  | otherwise = Just (touched (g { piece = g.piece { x = g.piece.x + dx } }))

-- | 時計回りに回す。回した形が重なるときは、左右・上に少しずらして（キック）入れば回す。回せたら Just
rotate :: Game -> Maybe Game
rotate = turn 1 kicks

-- | 反時計回りに回す。右回りの鏡写しになるように、ずらして試す順は左右を逆にする
rotateLeft :: Game -> Maybe Game
rotateLeft = turn 3 (map (\k -> k { kx = -k.kx }) kicks)

-- 時計回りに q 回（3 回なら反時計回りに1回）まわした形を、ks の順にずらして、入るところに置く
turn :: Int -> Array { kx :: Int, ky :: Int } -> Game -> Maybe Game
turn q ks g
  | g.over = Nothing
  | otherwise =
      let
        p = g.piece
        -- 回したあとのマスの並び
        r = foldl (\c _ -> rotateCells p.kind c) p.cells (A.range 1 q)
      in
        -- 入る場所が見つかれば、そこへ置く（touched：動かしたので、固定までの時間を測り直す）。どこにも入らなければ回せない
        case A.find (\k -> not (collides (size g) g.board r (p.x + k.kx) (p.y + k.ky))) ks of
          Just k -> Just (touched (g { piece = p { cells = r, x = p.x + k.kx, y = p.y + k.ky, rot = (p.rot + q) `mod` 4 } }))
          Nothing -> Nothing

-- | 1段下げる（得点は dropPoints.soft）。すでに着地していれば、そこで固定する
softDrop :: Game -> Step
softDrop g
  | g.over = { game: g, events: [] }
  | grounded g = lock false g
  | otherwise = { game: g { piece = g.piece { y = g.piece.y + 1 }, score = g.score + dropPoints.soft, gravityT = 0.0 }, events: [] }

-- | 一気に落として固定する（落ちた段数×dropPoints.hard 点）
hardDrop :: Game -> Step
hardDrop g
  | g.over = { game: g, events: [] }
  | otherwise =
      let
        y = ghostY g
      in
        lock true (g { score = g.score + (y - g.piece.y) * dropPoints.hard, piece = g.piece { y = y } })

-- | まだせり上がっていないおじゃまの合計段数
pending :: Game -> Int
pending g = totalGarbage g.incoming

-- | せり上がれる時刻になったおじゃまの合計段数
pendingReady :: Game -> Int
pendingReady g = sum (map (\x -> if x.at <= g.clock then x.n else 0) g.incoming)

-- | 時間 dt(ms) を進める。着地していなければ、たまった時間に応じて重力で落とす（speed ごとに1段）。
-- | 着地していれば、固定までの時間 lockT を進め、lockDelay を超えたら固定する
update :: Number -> Game -> Step
update dt g0
  | g0.over = { game: g0, events: [] }
  | otherwise =
      let
        -- おじゃまの「遅れ」を測る時計は、着地していても進める
        g = g0 { clock = g0.clock + dt }
      in
        -- 着地している：固定までの時間を進める
        if grounded g then
          let
            g' = g { lockT = g.lockT + dt }
          in
            if g'.lockT >= lockDelay then lock false g' else { game: g', events: [] }
        -- 浮いている：固定までの時間は数え直し
        else { game: fall (g { lockT = 0.0, gravityT = g.gravityT + dt }), events: [] }
  where
  -- たまった時間が1段ぶんに足りなくなるか、着地するまで、1段ずつ落とす
  fall g
    | g.gravityT >= speed g && not (grounded g) = fall (g { gravityT = g.gravityT - speed g, piece = g.piece { y = g.piece.y + 1 } })
    | otherwise = g

-- | 盤面にブロックを置く（はみ出したら Nothing）
place :: Array (Array String) -> Piece -> Maybe (Array (Array String))
place b p
  -- 1マスでも盤面より上に出ていたら、置けない
  | any (\c -> p.y + c.y < 0) p.cells = Nothing
  | otherwise = Just (foldl put b p.cells)
  where
  -- 1マスを、ブロックの名前で書き込む
  put bd c =
    let
      y = p.y + c.y
      x = p.x + c.x
    in
      fromMaybe bd (A.modifyAt y (\row -> fromMaybe row (A.updateAt x p.kind row)) bd)

-- | ブロックを固定して、そのあとの処理をまとめて行う。順に：
-- |  ①盤面に置く（置けなければ負け）②そろった行を消す ③連続（combo）・得点・レベルを更新
-- |  ④攻撃の段数（消した行数の表＋連続ボーナス）を出し、まず自分に溜まったおじゃまを打ち消して、残りを相手へ（Attack）
-- |  ⑤何も消せなかったときは、せり上がれるおじゃまをせり上げる ⑥次のブロックを出す。
-- |  hard：一気に落としての固定か（演出に使う）
lock :: Boolean -> Game -> Step
lock hard g0 = case place g0.board g0.piece of
  -- ①置けなければ負け
  Nothing -> { game: g0 { over = true }, events: [] }
  Just placed ->
    let
      sz = size g0
      -- ②そろった行（rows：番号、colors：消えるマスの並び。演出に使う）を除き、上に同じ数だけ空の行を足す
      full row = not (A.elem "" row)
      rows = A.filter (\y -> full (at [] placed y)) (A.range 0 (sz.rows - 1))
      colors = map (\y -> at [] placed y) rows
      kept = A.filter (not <<< full) placed
      cleared = sz.rows - A.length kept
      board = A.replicate cleared (emptyRow sz.cols) <> kept
      -- ③連続の回数（消せなければ 0 に戻る）
      combo = if cleared > 0 then g0.combo + 1 else 0
      -- 盤面と、置いた数・何行消しを何回したか・いちばん長い連続を更新する
      g1 = g0
        { board = board
        , placed = g0.placed + 1
        , clearCounts = if cleared > 0 then fromMaybe g0.clearCounts (A.modifyAt (min cleared pentaLines) (_ + 1) g0.clearCounts) else g0.clearCounts
        , combo = combo
        , maxCombo = max g0.maxCombo combo
        }
      p = g0.piece
      -- 演出と音に渡す、この固定の様子（置いたマスの位置など）
      info = { cells: map (\c -> { x: p.x + c.x, y: p.y + c.y }) p.cells, rows, colors, cleared, hard, combo }
      -- 消したら得点とレベルを足す。レベルは、消した行の合計 linesPerLevel 行ごとに1つ上がる。得点は、上がる前のレベルを掛ける
      lvl = if cleared > 0 then (g1.lines + cleared) / linesPerLevel + 1 else g1.level
      g2 =
        if cleared > 0 then g1 { lines = g1.lines + cleared, score = g1.score + at 0 points (min cleared pentaLines) * g1.level, level = lvl }
        else g1
      evClear = if cleared > 0 then (if lvl > g1.level then [ LevelUp lvl ] else []) <> [ Cleared cleared ] else []
      -- 攻撃：消した行数の段数＋連続ボーナス。まず自分に溜まったおじゃまを古い順に打ち消し、残りを相手へ
      atk0 = attackFor g2.cfg.comboRate cleared combo
      cancel = offsetGarbage atk0 g2.incoming
      g3 = g2 { incoming = cancel.incoming }
      evAtk = if cancel.left > 0 then [ Attack cancel.left ] else []
      -- 消せなかったときは、せり上がれるおじゃまをせり上げる
      gb = if cleared == 0 && pendingReady g3 > 0 then applyGarbage g3 else { game: g3, events: [] }
      -- ⑥ HOLD をまた使えるようにして、次のブロックを出す（せり上がりで負けたら出さない）
      g4 = gb.game { canHold = true }
      g5 = if g4.over then g4 else spawn "" g4
    in
      { game: g5, events: [ Locked info ] <> evClear <> evAtk <> gb.events }

-- | せり上がれる時刻になったおじゃまを、古い順に一度に maxRise 段まで、盤面の下から押し上げる。
-- | 各段は1か所だけ空き（位置は乱数）。押し上げて上の行が押し出されたら負け
applyGarbage :: Game -> Step
applyGarbage g =
  let
    -- せり上がれる分（最大 maxRise 段）と、残り
    take = takeGarbage (\x -> x.at <= g.clock) g.incoming
    -- 空きの列を乱数で1つ選び、そこだけ空いた行を作る（1回のせり上がりの中では、どの段も同じ列が空く）
    r = randInt g.cfg.cols g.seed
    row = fromMaybe (A.replicate g.cfg.cols garbageMark) (A.updateAt r.v "" (A.replicate g.cfg.cols garbageMark))
    n = take.n
    -- 上に押し出される行に1マスでも残っていたら、負け
    gone = A.take n g.board
    topOut = any (\rw -> any (_ /= "") rw) gone
    board = A.drop n g.board <> A.replicate n row
  in
    { game: g { incoming = take.rest, seed = r.seed, board = board, over = g.over || topOut }
    , events: [ Garbage n ]
    }

-- | HOLD したときの枠の動き：出てくるもの（out。空なら次のブロックが出る）と、そのあとの枠の中身。
-- | slot を指定するとその枠と入れ替える。指定がなければ空いた枠へ。全部埋まっていれば一番古い枠と入れ替える
swapHold :: Int -> Game -> { out :: String, holds :: Array String }
swapHold slot g =
  let
    cur = g.piece.kind
  in
    if slot >= 0 && slot < g.cfg.holdCount then { out: at "" g.holds slot, holds: fromMaybe g.holds (A.updateAt slot cur g.holds) }
    else case A.elemIndex "" g.holds of
      Just i -> { out: "", holds: fromMaybe g.holds (A.updateAt i cur g.holds) }
      Nothing -> { out: at "" g.holds 0, holds: A.snoc (A.drop 1 g.holds) cur }

-- | HOLD の枠を指定しないとき（空いた枠へ。全部埋まっていれば一番古い枠と入れ替える）
anySlot :: Int
anySlot = -1

-- | HOLD：今のブロックを枠にしまい、枠にあったブロック（空なら次のブロック）を出す（枠の選び方は swapHold）。
-- | 1つのブロックにつき1回まで
hold :: Int -> Game -> Maybe Game
hold slot g
  | g.over || g.cfg.holdCount == 0 || not g.canHold = Nothing
  | otherwise =
      let
        r = swapHold slot g
        g' = spawn r.out (g { holds = r.holds })
      in
        Just (g' { canHold = false })

-- | HOLD したら次に出てくるブロック（kind と、その次から rest）と、そのあとの HOLD の枠（AIが比べるため）
holdPreview :: Game -> { kind :: String, rest :: Array String, holds :: Array String }
holdPreview g =
  let
    r = swapHold anySlot g
  in
    if r.out == "" then { kind: at "" g.queue 0, rest: A.drop 1 g.queue, holds: r.holds }
    else { kind: r.out, rest: g.queue, holds: r.holds }

-- ===== 攻撃とおじゃまの計算（本番と学習（Blk.Train）で同じものを使う） =====
-- おじゃまは段数 n を持つレコードならよい（本番は時刻 at、学習は手数 age を合わせて持つ）

-- | 連続消去のおじゃまのボーナス段数：切り捨て(倍率 ×（連続回数 − 1））
comboBonus :: Number -> Int -> Int
comboBonus rate combo = floor (rate * toNumber (combo - 1) + 1.0e-9)

-- | 消した行数と連続回数から送る段数（消していなければ 0）
attackFor :: Number -> Int -> Int -> Int
attackFor rate cleared combo =
  if cleared > 0 then at 0 attackTable (min cleared pentaLines) + comboBonus rate combo else 0

-- | 攻撃 a 段で、溜まったおじゃまを古い順に打ち消す。打ち消しきれずに残った攻撃（left）と、残ったおじゃま（incoming）を返す
offsetGarbage :: forall r. Int -> Array { n :: Int | r } -> { left :: Int, incoming :: Array { n :: Int | r } }
offsetGarbage a xs = case A.uncons xs of
  Just { head, tail } | a > 0 ->
    let
      k = min a head.n
    in
      if head.n - k == 0 then offsetGarbage (a - k) tail
      else { left: a - k, incoming: A.cons (head { n = head.n - k }) tail }
  _ -> { left: a, incoming: xs }

-- | せり上がれる（ready が true の）おじゃまを、古い順に maxRise 段まで取り出す。取り出した段数 n と、残り rest を返す
takeGarbage :: forall r. ({ n :: Int | r } -> Boolean) -> Array { n :: Int | r } -> { n :: Int, rest :: Array { n :: Int | r } }
takeGarbage ready = go 0
  where
  -- m：ここまでに取り出した段数
  go m xs = case A.uncons xs of
    Just { head, tail } | m < maxRise && ready head ->
      let
        -- この1件から取り出す段数。全部取れたら次の1件へ、途中で上限になったら、残りの段数を戻して終わり
        k = min (maxRise - m) head.n
      in
        if head.n - k == 0 then go (m + k) tail
        else { n: m + k, rest: A.cons (head { n = head.n - k }) tail }
    -- 上限に届いたか、まだせり上がれないものに当たったら終わり（順番は飛ばさない）
    _ -> { n: m, rest: xs }

-- | 溜まっているおじゃまの合計段数
totalGarbage :: forall r. Array { n :: Int | r } -> Int
totalGarbage xs = sum (map _.n xs)

-- | おじゃまを受け取る（遅れのぶん、せり上がれるのは後になる）。溜まる合計は盤面の段数までで、こえたぶんは捨てる
receive :: Int -> Game -> Game
receive n0 g =
  let
    n = min n0 (g.cfg.rows - pending g)
  in
    if n > 0 then g { incoming = A.snoc g.incoming { n, at: g.clock + g.cfg.garbageDelay } } else g
