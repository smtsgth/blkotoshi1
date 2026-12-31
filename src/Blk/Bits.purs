-- | ビット盤面の部品：盤面を「1行＝ビットの並び」にして、置く・消す・高さや穴を数える。
-- | AI の思考（Blk.AI）とニューラルネット（Blk.Net）、学習用の自己対戦（Blk.Train）が使う。
-- | 速さのため、よく呼ぶ処理はループを関数の外に出し、引数をまとめて渡す形（FnN）にしている
module Blk.Bits
  ( Form
  , Env
  , Place
  , mkEnv
  , mkEnvDedup
  , toBits
  , ix
  , dropAt
  , placements
  , topFrom
  , uniqBoards
  , colHeight
  , holesFrom
  , sumFrom
  , bumpFrom
  , maxFrom
  , wellFrom
  , riseGarbage
  ) where

import Prelude

import Control.Monad.ST as ST
import Data.Array as A
import Data.Array.ST as STA
import Data.Foldable (foldl, maximum, minimum)
import Data.Function.Uncurried (Fn2, Fn5, Fn6, mkFn2, mkFn5, runFn2, runFn5, runFn6)
import Data.Int.Bits (complement, shl, shr, (.&.), (.|.))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Ord (abs)
import Data.Tuple (Tuple(..))
import Foreign.Object as O
import Blk.Engine (Pt, cellsOf, kicks, maxPieceLen, rotateCells, spawnAt, types)

-- ===== ビット盤面 =====
-- 盤面は「行の配列」で、1行は整数1つ。x 列目のマスが埋まっていれば、下から x 番目のビットが 1。
-- 例）幅10の行 0b0000000101 は、0列目と2列目だけ埋まっている。配列の添字 0 が盤面のいちばん上の行。
-- 行を整数にすると、「そろったか」は full（全ビット1）との比較1回、「重なるか」は AND 1回で調べられる

-- | ブロックを1つの向きで見た形。
-- |  r：回した回数、minX／maxX：左右にずらせる範囲（形が盤面からはみ出さない x の最小・最大）、
-- |  dys：形が占める行の相対位置（上から 0,1,2…）、masks：その行ごとの埋まりマス（x=0 を基準にしたビット）
type Form = { r :: Int, minX :: Int, maxX :: Int, dys :: Array Int, masks :: Array Int }

-- | 盤面の大きさごとに1度だけ作る表。
-- |  full：1行が全部埋まった値、colBits：各列のビット（1 `shl` x）、forms：ブロックの種類ごとの、向きごとの Form、
-- |  turns：回した順の全部の向き（添字＝回した回数。置き場所まで回せるかを調べる）、spawns：出てくる位置
type Env =
  { cols :: Int, rows :: Int, full :: Int, colBits :: Array Int
  , forms :: O.Object (Array Form), turns :: O.Object (Array Form), spawns :: O.Object Pt
  }

-- | 盤面の大きさに合わせて、形の表を作る（AI が使う。回しても同じ向きも別の置き方として数える）
mkEnv :: Int -> Int -> Env
mkEnv = mkEnvWith false

-- | 置き場所の重複（回しても同じ形）をなくした表。学習用（置き場所が減って速い。AI の動きは変えないよう、AI は使わない）
mkEnvDedup :: Int -> Int -> Env
mkEnvDedup = mkEnvWith true

-- | ビット盤面用の環境（列数・行数・各ブロックの回転ごとの形）を作る。dedup：同じ形の回転を省くか
mkEnvWith :: Boolean -> Int -> Int -> Env
mkEnvWith dedup cols rows =
  { cols, rows, full: (1 `shl` cols) - 1, colBits: map (1 `shl` _) (A.range 0 (cols - 1))
  , forms: table formsOf
  , turns: table turnsOf
  , spawns: table (spawnAt cols)
  }
  where
  -- ブロックの種類ごとに f で作った値を、名前で引ける表にする
  table :: forall a. (String -> a) -> O.Object a
  table f = O.fromFoldable (map (\t -> Tuple t (f t)) types)
  -- 回した順の全部の向き（省かない。置き場所まで回せるかを、順に調べるため）
  turnsOf t = A.mapWithIndex (\r cs -> mkForm r cs) (rotations t)
  -- dedup のとき、回した形が前と同じ（回転しても重なる形。I・S・Z など）なら、置き場所が重複するので1つにする
  formsOf t = (if dedup then A.nubByEq (\a b -> norm a == norm b) else identity) (turnsOf t)
  -- 左端が 0 列目に来るようにそろえた形（向きどうしを比べるため）
  norm f = map (\m -> m `shr` (-f.minX)) f.masks
  -- 回した形を順に（O は回しても同じなので1つだけ）
  rotations t =
    let
      c0 = cellsOf t
      c1 = rotateCells t c0
      c2 = rotateCells t c1
      c3 = rotateCells t c2
    in
      if t == "O" then [ c0 ] else [ c0, c1, c2, c3 ]
  -- マスの並びから、1つの向きの形（Form）を作る。r：回した回数
  mkForm :: Int -> Array Pt -> Form
  mkForm r cells =
    let
      xs = map _.x cells
      ys = map _.y cells
      -- 形の上端と下端の行
      y0 = fromMaybe 0 (minimum ys)
      y1 = fromMaybe 0 (maximum ys)
      -- 形の上端〜下端の各行（dys）と、その行で埋まる列のビット（masks）を作る。minX は x=0 基準にするため左端を引いた値
      dys = A.range y0 y1
      masks = map (\dy -> foldl (\m c -> if c.y == dy then m .|. (1 `shl` c.x) else m) 0 cells) dys
    in
      { r, minX: -(fromMaybe 0 (minimum xs)), maxX: cols - 1 - fromMaybe 0 (maximum xs), dys, masks }

-- | 盤面（文字の2次元配列。空きは ""）をビットの並びにする
toBits :: Array (Array String) -> Array Int
toBits = map (\row -> A.foldr (\c m -> (m `shl` 1) .|. (if c == "" then 0 else 1)) 0 row)

-- | ビットを x 列ぶん右（正）か左（負）へずらす。形のビット（x=0 基準）を、置く位置 x に合わせるのに使う
shifted :: Fn2 Int Int Int
shifted = mkFn2 \m x -> if x >= 0 then m `shl` x else m `shr` (-x)

-- 範囲内と分かっているところで使う（配列をそのまま読む）
foreign import ix :: Fn2 (Array Int) Int Int

-- 落とす・書き込む・行を消す、の数の計算のループ（Bits.js）。判断は持たず、数の計算だけ
--  fallImpl：形が当たるまで1段ずつ落として、止まった y を返す（引数：行数・盤面・dys・masks・x・調べ始める y）
--  placeImpl：止まった位置に形を書き込んだ新しい盤面を返す
--  clearImpl：そろった行を消して、上に空き行を足した盤面を返す
foreign import fallImpl :: Fn6 Int (Array Int) (Array Int) (Array Int) Int Int Int
foreign import placeImpl :: Fn5 (Array Int) (Array Int) (Array Int) Int Int (Array Int)
foreign import clearImpl :: Fn2 (Array Int) Int (Array Int)

-- 盤面 b が前のどれかと同じ要素を除く（順番はそのまま）
foreign import uniqImpl :: forall r. Array { b :: Array Int | r } -> Array { b :: Array Int | r }

-- ===== 速さのため =====
-- よく呼ぶ処理は、ループを関数の外に出し（呼ぶたびに関数を作らないように）、
-- 引数をまとめて渡す形（FnN）にしている

-- 形を (x, y) に置いたとき、形の i 段目以降が盤面と重なるか、底を抜けるか（形の上から順に調べる）
hitsFrom :: Int -> Array Int -> Form -> Int -> Int -> Int -> Boolean
hitsFrom rows b form x y i
  | i >= A.length form.dys = false
  | otherwise =
      let
        py = y + runFn2 ix form.dys i
      in
        if py >= rows then true
        else if py >= 0 && (runFn2 ix b py .&. runFn2 shifted (runFn2 ix form.masks i) x) /= 0 then true
        else hitsFrom rows b form x y (i + 1)

-- | 形を (x, y) に置くと盤面と重なる（または底を抜ける）か
hits :: Fn5 Env (Array Int) Form Int Int Boolean
hits = mkFn5 \env b form x y -> hitsFrom env.rows b form x y 0

-- | いちばん上の埋まっている行（空なら rows）
topFrom :: Int -> Array Int -> Int -> Int
topFrom rows b y = if y >= rows || runFn2 ix b y /= 0 then y else topFrom rows b (y + 1)

-- | いちばん高いブロックのある行
topRow :: Env -> Array Int -> Int
topRow env b = topFrom env.rows b 0

-- | 出てきた位置 p から、回転（エンジンと同じずらし方）→横移動の順で、r 回回した向きの列 x まで動かせるか。
-- | 動かせるなら、そこでの段（落とし始める y）を返す。順番はエンジンの rotate・move と、AIControl の操作と同じ
reach :: Env -> Array Int -> Array Form -> Pt -> Int -> Int -> Maybe Int
reach env b turns p r x =
  -- まず出てきた位置に置けるかを見て、回してから横へ動かす（実際の操作と同じ順）。
  -- 戻り値は動かし終えた高さ（届かなければ Nothing）
  if fits 0 p.x p.y then turn 0 p.x p.y r else Nothing
  where
  n = A.length turns
  -- 向き i で (px, py) に置けるか（壁の内側で、重ならない）
  fits i px py = case A.index turns i of
    Just f -> px >= f.minX && px <= f.maxX && not (runFn5 hits env b f px py)
    Nothing -> false
  -- あと k 回、時計回りに回す（i：いまの向き）。kicks を順に試し、最初に入った所へずらす
  turn i px py k
    | k == 0 = slide i px py
    | otherwise =
        let
          j = (i + 1) `mod` n
        in
          case A.find (\d -> fits j (px + d.kx) (py + d.ky)) kicks of
            Just d -> turn j (px + d.kx) (py + d.ky) (k - 1)
            Nothing -> Nothing
  -- x に着くまで、1マスずつ横へ。途中でぶつかれば届かない
  slide i px py
    | px == x = Just py
    | otherwise =
        let
          nx = if px < x then px + 1 else px - 1
        in
          if fits i nx py then slide i nx py else Nothing

-- | 形を x 列の y0 の段（重ならないと分かっている段）から落として置き、そろった行を消した盤面と、消した行数を返す。
-- | 置けない（盤面の上にはみ出す）なら Nothing
dropAt :: Fn5 Env (Array Int) Form Int Int (Maybe { b :: Array Int, cleared :: Int })
dropAt = mkFn5 \env b form x y0 ->
  let
    -- これ以上落ちない段
    y = runFn6 fallImpl env.rows b form.dys form.masks x y0
  in
    -- 形のいちばん上の行が盤面より上なら、置けない
    if y + runFn2 ix form.dys 0 < 0 then Nothing
    else
      let
        -- 形を書き込んでから、そろった行を数える（消す行が無ければ、詰め直しはしない）
        nb = runFn5 placeImpl b form.dys form.masks x y
        cleared = countFull env.full nb 0 0
      in
        Just
          { b: if cleared > 0 then runFn2 clearImpl nb env.full else nb
          , cleared
          }

-- そろっている行（full と等しい行）の数
countFull :: Int -> Array Int -> Int -> Int -> Int
countFull full b i k = if i >= A.length b then k else countFull full b (i + 1) (if runFn2 ix b i == full then k + 1 else k)

-- 立っているビットの数（m .&. (m-1) は、いちばん下の1を消す）
bitCountFrom :: Int -> Int -> Int
bitCountFrom m n = if m == 0 then n else bitCountFrom (m .&. (m - 1)) (n + 1)

-- 列の高さ：上から見て、その列に初めてブロックがある段
colHeight :: Int -> Array Int -> Int -> Int -> Int
colHeight rows b bit y = if y >= rows then 0 else if (runFn2 ix b y .&. bit) /= 0 then rows - y else colHeight rows b bit (y + 1)

-- 穴：上にブロックがある空きマス
holesFrom :: Int -> Int -> Array Int -> Int -> Int -> Int -> Int
holesFrom rows full b y covered n =
  if y >= rows then n
  else
    let
      row = runFn2 ix b y
    in
      holesFrom rows full b (y + 1) (covered .|. row) (n + bitCountFrom ((complement row) .&. covered .&. full) 0)

-- 高さの合計
sumFrom :: Array Int -> Int -> Int -> Int
sumFrom h x t = if x >= A.length h then t else sumFrom h (x + 1) (t + runFn2 ix h x)

-- でこぼこ：隣り合う列の高さの差の合計（x=1 から数える）
bumpFrom :: Array Int -> Int -> Int -> Int
bumpFrom h x t = if x >= A.length h then t else bumpFrom h (x + 1) (t + abs (runFn2 ix h x - runFn2 ix h (x - 1)))

-- いちばん高い列の高さ
maxFrom :: Array Int -> Int -> Int -> Int
maxFrom h x m = if x >= A.length h then m else maxFrom h (x + 1) (if runFn2 ix h x > m then runFn2 ix h x else m)

-- 1列だけ深い「井戸」：両隣より何段低いか。一番深い列とその深さ
wellFrom :: Int -> Array Int -> Int -> Int -> Int -> { well :: Int, wx :: Int }
wellFrom rows h x well wx =
  let
    cols = A.length h
  in
    -- 全部の列を見たら、いちばん深かった列を返す（井戸が無ければ、始めに渡された wx のまま）
    if x >= cols then { well, wx }
    else
      let
        -- 左右の隣の高さ（壁の外は、盤面の高さいっぱいの列とみなす）。d：低いほうの隣より何段低いか
        l = if x > 0 then runFn2 ix h (x - 1) else rows
        r = if x < cols - 1 then runFn2 ix h (x + 1) else rows
        d = (if l < r then l else r) - runFn2 ix h x
      in
        -- 同じ深さなら、先に見た左の列を残す
        if d > well then wellFrom rows h (x + 1) d x else wellFrom rows h (x + 1) well wx

-- | 1つの置き方：r＝回した回数、x＝左端の列、b＝置いて行を消したあとの盤面、cleared＝消した行数
type Place = { r :: Int, x :: Int, b :: Array Int, cleared :: Int }

-- | そのブロックを置けるすべての場所（向き×列）を試して、結果の盤面を返す
placements :: Env -> Array Int -> String -> Array Place
placements env b t =
  let
    top = topRow env b
    forms = fromMaybe [] (O.lookup t env.forms)
    turns = fromMaybe [] (O.lookup t env.turns)
    at0 = fromMaybe { x: 0, y: 0 } (O.lookup t env.spawns)
    -- 落とし始める段。山が出てくる位置の近く（上から maxPieceLen 段目まで）にあるときは、エンジンと同じく出てきた位置から
    -- 動かして届くかを調べる。それより低ければ必ず届き、山の上の段から落としても結果は同じ（ブロックの高さは maxPieceLen まで）
    start r x = if top <= maxPieceLen then reach env b turns at0 r x else Just (top - maxPieceLen)
  in
    -- 速さのため、置ける場所を1つの配列に順に足していく
    ST.run do
      out <- STA.new
      ST.foreach forms \form ->
        ST.for form.minX (form.maxX + 1) \x ->
          case start form.r x of
            Just y0
              | Just res <- runFn5 dropAt env b form x y0 -> void (STA.push { r: form.r, x, b: res.b, cleared: res.cleared } out)
            _ -> pure unit
      STA.unsafeFreeze out

-- | 同じ盤面になる置き方（I・S・Z・O を回した形など）は、始めの1つだけ残す。先読みの途中では置き方そのものは要らず、
-- | 同じ盤面を何度も評価するのは無駄で、ビームの幅も同じ盤面で埋まってしまうため
uniqBoards :: Array Place -> Array Place
uniqBoards = uniqImpl

-- | おじゃまの1段：1か所だけ空き（hole は空きの列）
garbageRow :: Env -> Int -> Int
garbageRow env hole = env.full .&. complement (1 `shl` hole)

-- | おじゃまを n 段せり上げる（上の n 段が消える）。はみ出す（上の段に何かある）なら Nothing
riseGarbage :: Env -> Array Int -> Int -> Int -> Maybe (Array Int)
riseGarbage env b n hole
  | n <= 0 = Just b
  | A.any (_ /= 0) (A.take n b) = Nothing
  | otherwise = Just (A.drop n b <> A.replicate n (garbageRow env hole))
