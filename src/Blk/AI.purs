-- | CPUの思考：置ける場所を全部試して、盤面の「良さ」が最も高い場所を選ぶ。
-- | 速く計算するため、盤面を「1行＝ビットの数」の並びに置き換えて調べる。
-- | 先読みはビームサーチ：各手で評価の高い候補を width 個だけ残して、depth 手先まで進める
-- | 重い先読みでも画面が止まらないように、ワーカー（js/aiworker.js → workerMain）でも動く。問い合わせの形は AIControl の postAsk / onAnswer と対になる
module Blk.AI
  ( AICfg
  , Request
  , Plan
  , Result
  , decide
  , Situation
  , configFor
  , workerMain
  ) where

import Blk.Data.Game (piecesTetro, piecesMix, piecesPento)
import Prelude

import Data.Array as A
import Data.Foldable (all, foldM, foldl)
import Data.Function.Uncurried (Fn7, mkFn7, runFn2, runFn7)
import Data.Int (floor, toNumber)
import Data.Map as M
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Nullable (Nullable, toMaybe, toNullable)
import Data.Ord (abs)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Random (random)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Blk.Data.AI (AIParams, goalWeights, risk, soon)
import Blk.Engine (attackTable, pentaLines, tetrisLines)
import Blk.Net as N
import Blk.Dom as D
import Blk.Bits (Env, Place, bumpFrom, colHeight, holesFrom, ix, maxFrom, mkEnv, placements, sumFrom, topFrom, uniqBoards, wellFrom)

-- | 考えるときの設定（AI の調整画面の値と、そのときの状況）
-- | pending: 受け取ったまま、まだせり上がっていないおじゃまの段数
-- | risk: 5マスが出るルールでは形がそろいにくいので小さくし、積む高さを抑える（0〜1）
type AICfg =
  -- 評価の式の重み：高さの合計・消した行数・穴・でこぼこ・4行消し・5行消し（net があるときは使わない）
  { wHeight :: Number
  , wLines :: Number
  , wHoles :: Number
  , wBump :: Number
  , wTetris :: Number
  , wPenta :: Number
  -- 点数に足すぶれの大きさ（ミスのしやすさ。0 なら、いつも最善の手）
  , noise :: Number
  -- 先読みの手数と、1手ごとに残す候補の数
  , depth :: Int
  , width :: Int
  -- いまの状況（上の説明）
  , pending :: Int
  , risk :: Number
  , net :: Nullable (Array Number) -- ニューラルネットの重み。あれば、盤面の評価にこちらを使う
  }

-- | 考えるときの状況。pieces：出てくるブロック、upcoming：今のブロック・見えている NEXT・HOLD（5行消しを狙うかを決める）、
-- | pending：待っているおじゃまの段数、net：ニューラルネットの重み
type Situation = { pieces :: String, upcoming :: Array String, pending :: Int, net :: Maybe (Array Number) }

-- | CPU の設定と状況から、考えるときの設定を作る
configFor :: AIParams -> Situation -> AICfg
configFor c now =
  { wHeight: c.wHeight, wLines: c.wLines, wHoles: c.wHoles, wBump: c.wBump, noise: c.noise
  -- 5マスだけのときは形がそろいにくく、4行消しを狙うと詰まりやすいので狙わない
  , wTetris: if now.pieces == piecesPento then 0.0 else c.wTetris
  -- 5行消しは、5マスの棒（I5）がもうすぐ来るときだけ狙う
  , wPenta: if now.pieces /= piecesTetro && A.elem "I5" now.upcoming then c.wPenta else 0.0
  , depth: floor c.depth, width: floor c.width, pending: now.pending
  -- 高く積むのを許す度合い（値は Blk.Data.AI の risk）
  , risk: if now.pieces == piecesMix then risk.mix else if now.pieces == piecesPento then risk.pento else risk.tetro
  , net: toNullable now.net
  }

-- | queue[0] が今のブロック、queue[1..] が次以降。alt は HOLD した場合の並び
type Request =
  { bits :: Array Int
  , queue :: Array String
  , alt :: Nullable (Array String)
  , hold :: String -- いまHOLDにあるブロック（空なら ""）。そのまま置くときの HOLD
  , altHold :: String -- HOLDしたあとの HOLD（hold と同じく、いちばん前の埋まった枠。枠が1つなら今のブロック）
  , cfg :: AICfg
  , cols :: Int
  , rows :: Int
  }

-- | feat・rew：ニューラルネットのとき、置いたあとの盤面の特徴とその手の加点（遊びながらの学習に使う）
type Plan = { r :: Int, x :: Int, s :: Number, feat :: Nullable (Array Number), rew :: Number }

-- | 考えた結果：手（plan）と、HOLD してから置くか
type Result = { plan :: Nullable Plan, hold :: Boolean }

-- | 盤面の良さ（手で決めた式。ニューラルネットを使わないときの評価）。
-- | 高さ・穴・でこぼこを減点し、消した行を加点する。4行消し・5行消しを狙う設定のときは、井戸（1列だけ空けた深い溝）を加点し、
-- | 積み上がりすぎ（安全な高さより上。4マスだけなら盤面の半分）を強く減点する。
-- | small：小さな消し（4行未満）の行数（減点に使う）
evaluate :: Fn7 Env AICfg (Array Int) Int Int Int Int Number
evaluate = mkFn7 \env c b lines tetrises pentas small ->
  let
    cols = env.cols
    rows = env.rows
    -- 盤面を数える。top：いちばん上の埋まっている行（それより上は見なくてよい）、h：列ごとの高さ、hx：x 列の高さ
    top = topFrom rows b 0
    h = map (\bit -> colHeight rows b bit top) env.colBits
    hx x = runFn2 ix h x
    holes = holesFrom rows env.full b top 0 0
    total = sumFrom h 0 0
    bump0 = bumpFrom h 1 0
    -- どの設定でも使う、基本の点数（でこぼこは、下で井戸のぶんを除いてから引く）
    base = -c.wHeight * toNumber total + c.wLines * toNumber lines - c.wHoles * toNumber holes
    -- まとめ消しを狙う強さ。k：4行・5行のうち強いほう（どちらも 0 なら、狙わない）
    k4 = c.wTetris
    k5 = c.wPenta
    k = if k4 > k5 then k4 else k5
  in
    if k == 0.0 then base - c.wBump * toNumber bump0
    else
      let
        -- 4行・5行消しねらい：1列だけ深い「井戸」を残すと加点、小さな消しは少し減点、4行・5行消しは大きく加点。
        -- 5行消しを狙うときは井戸を5段まで深くする
        w = wellFrom rows h 0 0 (-1)
        -- わざと空けた井戸は「でこぼこ」に数えない：井戸の列と、その両隣との高さの差を引く
        bump =
          if w.wx >= 0 then bump0 - ((if w.wx > 0 then abs (hx w.wx - hx (w.wx - 1)) else 0) + (if w.wx < cols - 1 then abs (hx (w.wx + 1) - hx w.wx) else 0))
          else bump0
        -- まとめ消しの加点・小さな消しの減点・井戸の深さの加点（狙う行数より深くしても、加点は増えない）
        s1 = base + k4 * toNumber tetrises + k5 * toNumber pentas - k * goalWeights.smallClear * toNumber small + k * goalWeights.well * toNumber (min w.well (if k5 > k4 then pentaLines else tetrisLines))
        -- 低く積むのは許し（高さの減点をゆるめる）、安全な高さ（下の safe。4マスだけなら盤面の半分）を超えたら強く減点して詰まりを防ぐ
        -- 受け取ったせり上がり（pending）があるときは、そのぶん安全な高さを下げる
        maxH = toNumber (maxFrom h 0 0)
        safe = max goalWeights.safeMin (toNumber rows * (goalWeights.safeBase + goalWeights.safeRisk * c.risk) - toNumber c.pending)
        -- s2：高さの減点の一部を返す。s3：安全な高さを超えた段数の2乗で減点する（少し超えるだけなら軽く、大きく超えると急に重い）
        s2 = s1 + c.wHeight * toNumber total * min goalWeights.lenientMax (k * goalWeights.lenient) * c.risk
        s3 = if maxH > safe then s2 - (maxH - safe) * (maxH - safe) * goalWeights.tooHigh else s2
      in
        s3 - c.wBump * toNumber bump

-- | ビームサーチの1つの候補（先読みの途中の盤面）。
-- |  root：最初の1手が何番目の置き方か（最後に、どの最初の1手を選ぶかに使う）、b：その盤面、
-- |  lines／tet／pen／small：ここまでに消した行数・4行消し・5行消し・小さな消し、rew：ここまでの加点の合計、s：この候補の点数
type Node = { root :: Int, b :: Array Int, lines :: Int, tet :: Int, pen :: Int, small :: Int, rew :: Number, s :: Number }

-- | 最初の置き方ごとに一番良い結果（ぶれはまだ足していない）
type Best = { roots :: Array Place, scores :: M.Map Int Number }

-- | いまのブロック（queue の先頭）の置き方ごとに点数を出す。
-- | やり方（ビームサーチ）：①最初の1手の全候補を評価 ②点数の高い width 個だけ残す ③それぞれに次のブロックを置く全候補を作って評価
-- | ④これを depth 手先まで繰り返す ⑤最後に、各「最初の1手」から出発した候補の最高点を、その1手の点数とする。
-- | 点数は、ニューラルネットなら「ここまでの加点 + 盤面の価値」、そうでなければ手で決めた式（evaluate）。
-- | hold：HOLD にあるブロック（ネットの入力に使う）
bestMove :: Env -> AICfg -> Array Int -> Array String -> String -> Maybe Best
bestMove env c bits queue hold =
  let
    -- 今のブロックの置き方の全部。ここでは同じ盤面もまとめない（答えに、置き方そのものが要るため）
    first = placements env bits (fromMaybe "" (A.head queue))
    net = toMaybe c.net
    -- ニューラルネットのときは「ここまでの加点 + 盤面の価値」、そうでなければ手で決めた評価
    score b lines tet pen small rew nextK = case net of
      Just w -> rew + N.value w (N.features env b c.pending nextK hold)
      Nothing -> runFn7 evaluate env c b lines tet pen small
    -- n 行消した手の加点（消した行数と、送れる段数。連続のぶんは数えない）
    reward cleared = N.moveReward cleared (fromMaybe 0 (A.index attackTable (min cleared pentaLines)))
    -- d 手先のブロックを置いたあとに、次に来るブロック（ネットの入力。分からなければ空の文字）
    nextOf d = fromMaybe "" (A.index queue (d + 1))
    -- 先読みは、見えている NEXT の数まで
    depth = min c.depth (A.length queue - 1)
    width = max 1 c.width
    -- ①最初の1手の全候補（root は、その置き方の番号）
    start = A.mapWithIndex
      ( \i p ->
          let
            tet = if p.cleared == tetrisLines then 1 else 0
            pen = if p.cleared >= pentaLines then 1 else 0
            small = if tet > 0 || pen > 0 then 0 else p.cleared
          in
            { root: i, b: p.b, lines: p.cleared, tet, pen, small, rew: reward p.cleared, s: score p.b p.cleared tet pen small (reward p.cleared) (nextOf 0) }
      )
      first
    -- 1段先に進める：今の候補から点数の高い width 個を残し、それぞれに queue の d 番目のブロックを置く全候補を作る
    grow beam d =
      let
        -- 点数の高い順に width 個。t：この段で置くブロック
        kept = A.take width (A.sortBy (\a b -> compare b.s a.s) beam)
        t = fromMaybe "" (A.index queue d)
        next = A.concatMap
          ( \n -> map
              ( \q ->
                  let
                    lines = n.lines + q.cleared
                    tet = n.tet + (if q.cleared == tetrisLines then 1 else 0)
                    -- 5行消しの加点と小さな消しの減点は近い先（soon 手まで）だけ数える。
                    -- 先読みが深いと何十手ぶんも積み重なり、消すのを避けて詰まるため
                    pen = n.pen + (if q.cleared >= pentaLines && d <= soon then 1 else 0)
                    small = n.small + (if d <= soon && q.cleared < tetrisLines then q.cleared else 0)
                    rew = n.rew + reward q.cleared
                  in
                    { root: n.root, b: q.b, lines, tet, pen, small, rew, s: score q.b lines tet pen small rew (nextOf d) }
              )
              (uniqBoards (placements env n.b t))
          )
          kept
      in
        -- 置ける場所がなければ（詰み）、そこまでの候補で決める
        if A.null next then beam else next
    -- ④ depth 手先まで進め、⑤最初の1手ごとに、いちばん良かった点数を集める
    final = if depth >= 1 then foldl grow start (A.range 1 depth) else start
    scores = foldl (\m n -> M.insertWith max n.root n.s m) M.empty (if depth >= 1 then final else start)
  in
    if A.null first then Nothing else Just { roots: first, scores }

-- | 点数にぶれ（noise。弱い CPU ほど大きい）を足して、いちばん高い置き方を1つ選ぶ。
-- | ネットのとき、選んだ置き方の盤面の特徴（feat）と加点（rew）も返す（遊びながらの学習で使う）。
-- | nextK・hold：そのあとの次のブロックと HOLD のブロック（ネットの入力）
choose :: Env -> AICfg -> String -> String -> Best -> Effect (Maybe Plan)
choose env c nextK hold r = do
  -- 置き方ごとの点数を順に見て、ぶれを足した点数がいちばん高いものを残す
  picked <- foldM
    -- i：置き方の番号、s：読んだ先の点数。noise の幅の乱数を足す（弱い CPU ほど大きく、選び間違える）
    (\best (Tuple i s) -> do
        u <- random
        let s' = s + (u - 0.5) * c.noise
        pure case best of
          -- 同じ点なら、先に見たほうを残す
          Just bst | bst.s >= s' -> best
          _ -> map (\p -> planOf p s') (A.index r.roots i)
    )
    Nothing
    (M.toUnfoldable r.scores :: Array (Tuple Int Number))
  pure picked
  where
  planOf p s =
    let
      -- この置き方で送れる段数（連続のぶんは数えない。相殺で減らせる、待っているおじゃまの段数にも使う）
      atk = fromMaybe 0 (A.index attackTable (min p.cleared pentaLines))
    in
      { r: p.r, x: p.x, s
      , feat: toNullable (toMaybe c.net <#> \_ -> N.features env p.b (max 0 (c.pending - atk)) nextK hold)
      , rew: N.moveReward p.cleared atk
      }

-- | 前に使った形の表。盤面の大きさは1ゲームの間変わらないので、考えるたびに作り直さず使い回す
lastEnv :: Ref.Ref (Maybe Env)
lastEnv = unsafePerformEffect (Ref.new Nothing)

-- | この大きさの盤面の形の表（前と同じ大きさなら、前の表）
envFor :: Int -> Int -> Effect Env
envFor cols rows = Ref.read lastEnv >>= case _ of
  Just env | env.cols == cols && env.rows == rows -> pure env
  _ -> do
    let env = mkEnv cols rows
    Ref.write (Just env) lastEnv
    pure env

-- | 1手ぶんの判断。まずそのまま置く場合を調べ、HOLD できるなら HOLD した場合（alt）も調べて、
-- | 置き場所（plan）と、HOLD したほうが良いか（HOLD したときの最善の点数のほうが高ければ hold = true）を返す。ワーカーでも画面側でも同じ関数を使う
decide :: Request -> Effect Result
decide req = do
  env <- envFor req.cols req.rows
  -- そのまま置く場合。nextOf：置いたあとに来るブロック
  plan <- maybe (pure Nothing) (choose env req.cfg nextOf req.hold) (bestMove env req.cfg req.bits req.queue req.hold)
  -- HOLD した場合：alt の先頭が置くブロックで、その次（1番目）が、置いたあとに来るブロック。altHold は HOLD したあとの枠
  other <- case toMaybe req.alt of
    Just alt -> maybe (pure Nothing) (choose env req.cfg (fromMaybe "" (A.index alt 1)) req.altHold) (bestMove env req.cfg req.bits alt req.altHold)
    Nothing -> pure Nothing
  -- HOLD は、点数がはっきり高いときだけ（同じ点なら、そのまま置く）。そのままでは置き場所が無いとき（plan が Nothing）も HOLD する
  pure case other of
    Just o | all (\p -> o.s > p.s) plan -> { plan: toNullable plan, hold: true }
    _ -> { plan: toNullable plan, hold: false }
  where
  nextOf = fromMaybe "" (A.index req.queue 1)

-- ===== ワーカーの入口 =====

-- | ワーカーの入口：問い合わせ（盤面）を受けて AI に考えさせ、答えを返す
workerMain :: Effect Unit
workerMain = D.onAsk \id req -> decide req >>= D.answer id
