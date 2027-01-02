-- | 成績：一人用モードの記録（モード・ルールごと）、対戦の勝敗（人数ごと）、通算、最近の結果、CPU だけのゲームの一覧。
-- | モードの表（modes）と残す件数は Blk.Data.Game にある。
-- | 記録はふつうの値（Data）で、記録するたびに新しい値を返す。端末への保存（「blk-stats」）は Blk.Menu の saveStats がする（自動共有でまとめたものは Blk.Transfer）。
-- | 保存の形は前の版（JavaScript）と同じにしてあるので、前の記録もそのまま読める
module Blk.Stats
  ( module Blk.Data.Game -- 一人用モードの表（Mode・modes）と recentMax
  , Rule
  , Solo
  , Vs
  , Total
  , Recent
  , Data
  , GameInfo
  , Entry
  , modeOf
  , modeLabel
  , ultraLimit
  , fmtTime
  , num
  , num1
  , percent
  , ruleName
  , empty
  , load
  , loadSaved
  , recordSolo
  , recordVs
  , recordCpu
  , recordStopped
  , merge
  , dropAt
  , soloResult
  , replays
  , summary
  , statRow
  , html
  ) where

import Blk.Data.Ui (timeDigits)
import Prelude

import Blk.Data.Game (Mode, endless, modes, recentMax, sprint, piecesMix)
import Blk.Data.Text as Tx
import Blk.Dom as D
import Blk.Dom (esc, fmtDate)
import Blk.Engine (maxPlayers, pieceSetName)
import Data.Array as A
import Data.Foldable (foldMap)
import Data.Int (floor, round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Nullable (Nullable, toMaybe, toNullable)
import Data.Number ((%))
import Data.Number.Format (fixed, toStringWith)
import Data.String as S
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Foreign.Object as O

-- | id の一人用モード（知らない id ならエンドレス）
modeOf :: String -> Mode
modeOf id = fromMaybe endless (A.find (\m -> m.id == id) modes)

-- | id のモードの名前（知らない id なら空）
modeName :: String -> String
modeName id = fromMaybe "" (_.name <$> A.find (\m -> m.id == id) modes)

-- | モードの表示名（目標があれば数を前に付ける：「40ライン」「2分間」）
modeLabel :: String -> Int -> String
modeLabel mode target = if mode == endless.id then modeName endless.id else show target <> modeName mode

-- ===== 表示の形 =====

-- | 1分(ms)
minuteMs :: Number
minuteMs = 60000.0

-- | 時間制限モードで、目標（分）の制限時間(ms)
ultraLimit :: Int -> Number
ultraLimit target = toNumber target * minuteMs

-- | 文字の頭に c を足して、n 文字にそろえる
padStart :: Int -> String -> String -> String
padStart n c s = if S.length s >= n then s else padStart n c (c <> s)

-- | 時間の表示 1:23.4（digits=2 なら 1:23.45）
fmtTime :: Number -> Int -> String
fmtTime ms0 digits =
  let
    ms = max 0.0 ms0
    m = floor (ms / minuteMs)
    s = (ms % minuteMs) / 1000.0
  in
    show m <> ":" <> padStart (digits + 3) "0" (toStringWith (fixed digits) s)

-- | 小数1けたの文字
num1 :: Number -> String
num1 x = show (toNumber (round (x * 10.0)) / 10.0)

-- | 割合（0〜1）を % の文字にする
percent :: Number -> String
percent x = show (round (x * 100.0)) <> "%"

-- | 3桁ごとに「,」（12,345）。負の数は、符号を文字として外してから区切る
-- | （negate して呼び直すと、Int の最小値は負のままなので終わらない。外から読み込んだ成績は、この値にもなる）
num :: Int -> String
num n = if n < 0 then "-" <> go (S.drop 1 (show n)) else go (show n)
  where
  go s = if S.length s <= 3 then s else go (S.take (S.length s - 3) s) <> "," <> S.drop (S.length s - 3) s

-- | num と同じ（小数は四捨五入する）
numN :: Number -> String
numN = num <<< round

-- | 長い時間(ms)の表示（1時間以上なら「○時間○分」、それより短ければ「○分」）
fmtLong :: Number -> String
fmtLong ms =
  let
    h = floor (ms / (60.0 * minuteMs))
    m = floor (ms / minuteMs) `mod` 60
  in
    if h > 0 then Tx.stats.hoursMinutes h m else Tx.stats.minutes m

-- ===== ルール =====

-- | 盤面の大きさ・出てくるブロック。pentoRatio は5マスの割合（%）
type Rule = { cols :: Int, rows :: Int, pieces :: String, pentoRatio :: Int }

-- | 記録はルールごとに分ける。大きさが違うと比べられないため
ruleKey :: Rule -> String
ruleKey r = show r.cols <> "x" <> show r.rows <> "|" <> r.pieces <> (if r.pieces == piecesMix then ":" <> show r.pentoRatio else "")

-- | 画面に出すルールの名前（盤面の大きさ・ブロックの種類。混ぜるときは5マスの割合も）
ruleName :: Rule -> String
ruleName r = Tx.stats.ruleName r.cols r.rows (pieceSetName r.pieces)
  <> (if r.pieces == piecesMix then Tx.stats.pentoShare r.pentoRatio else "")

-- ===== 記録の形 =====

-- | 一人用の記録（モード・目標・ルールごと）。best：エンドレス・時間制限は得点、ライン消しはタイム(ms)、plays：遊んだ数、
-- | done：ライン消しで消しきった数、at：best を出した時刻、lines：エンドレスの最多ライン、replay：best のゲームのリプレイの名前
type Solo = { best :: Nullable Number, plays :: Int, done :: Int, at :: Nullable Number, lines :: Nullable Int, replay :: Nullable String }

-- | 対戦の成績（人数ごと）。games：遊んだ数、win：1人で1位になった数（引き分けは入れない）、ranks：順位ごとの回数（添字＝順位-1）
type Vs = { games :: Int, win :: Int, ranks :: Array Int }

-- | 全体の合計：ゲーム数・プレイ時間・消したライン・置いたブロック・4行消し・5行消しの回数・最大の連続
type Total = { games :: Int, time :: Number, lines :: Int, placed :: Int, quads :: Int, pentas :: Int, maxCombo :: Int }

-- | 最近の記録の1行（t：時刻、text：表示する文、rule：そのときのルールの名前、replay：リプレイの名前）
type Recent = { t :: Number, text :: String, rule :: String, replay :: Nullable String }

-- | legacy：人数別に分ける前の対戦の勝敗、cpu：CPU だけのゲームの結果（自分のベスト・勝率・合計には入れない）
type Data = { solo :: O.Object Solo, vs :: O.Object Vs, total :: Total, recent :: Array Recent, legacy :: { win :: Int, games :: Int }, cpu :: Array Recent }

-- | 記録に使う、1ゲームの結果
type GameInfo = { score :: Int, lines :: Int, placed :: Int, quads :: Int, pentas :: Int, maxCombo :: Int }

-- | まだ何も遊んでいないときの合計
total0 :: Total
total0 = { games: 0, time: 0.0, lines: 0, placed: 0, quads: 0, pentas: 0, maxCombo: 0 }

-- | 空の成績（初めてのときと、「成績をすべて消す」で使う）
empty :: Data
empty = { solo: O.empty, vs: O.empty, total: total0, recent: [], legacy: { win: 0, games: 0 }, cpu: [] }

-- ===== 読み込み（足りない項目は初期値で補う） =====

-- | 前の版のベストを入れる記録の鍵。前の版は標準のルール（幅10×高さ20・4マスだけ）しか分けていなかった（昔の値なので、今の定数は使わない）
legacyKey :: String
legacyKey = "endless|10x20|tetro"

-- | 無ければ d にする
or :: forall a. a -> Nullable a -> a
or d x = fromMaybe d (toMaybe x)

-- | 今の形で保存してある成績を読む（前の版の記録は見ない。別のタブや Gist の内容を読むとき）
loadSaved :: Maybe D.Json -> Data
loadSaved j = load j { best: 0.0, win: 0, games: 0 }

-- | 保存してあったもの（無ければ Nothing）と、前の版の記録（一人用のベスト・対戦の勝敗）から作る
load :: Maybe D.Json -> { best :: Number, win :: Int, games :: Int } -> Data
load raw old = case raw >>= D.asObject of
  -- まだ保存が無い：前の版の記録だけを移す（無ければ空）
  Nothing -> empty
    { solo = if old.best > 0.0 then O.singleton legacyKey (solo0 { best = toNullable (Just old.best) }) else O.empty
    , legacy = { win: old.win, games: old.games }
    }
  -- 項目ごとに、読めたものだけ使う
  Just o ->
    let
      -- k の中身を、名前で引ける表として読む（形が違えば空の表）
      objectAt k = fromMaybe O.empty (O.lookup k o >>= D.asObject)
    in
      { solo: map fixSolo (named (objectAt "solo"))
      , vs: map fixVs (named (objectAt "vs"))
      , total: D.mergeTyped total0 (O.lookup "total" o)
      , recent: A.mapMaybe fixRecent (fromMaybe [] (O.lookup "recent" o >>= D.asArray))
      , legacy: D.mergeTyped { win: 0, games: 0 } (O.lookup "legacy" o)
      , cpu: A.mapMaybe fixRecent (fromMaybe [] (O.lookup "cpu" o >>= D.asArray))
      }
  where
  -- どの表にも初めからある名前（constructor など）は捨てる。残すと、もう一方に無いときの名前引きが別のものを返し、まとめで止まる
  named :: forall a. O.Object a -> O.Object a
  named = O.filterKeys \k -> not (O.member k (O.empty :: O.Object Int))
  -- 保存してあった値は型を確かめて読む。合わない項目は初期値にする（壊れた保存値で止まらないように）
  numAt j k = D.field j k >>= D.asNumber
  intAt j k = fromMaybe 0 (floor <$> numAt j k)
  -- 一人用の1件：ベスト・遊んだ回数・最後までできた回数・ベストの日時・最多の行数・リプレイの名前
  fixSolo j = { best: toNullable (numAt j "best"), plays: intAt j "plays", done: intAt j "done", at: toNullable (numAt j "at"), lines: toNullable (floor <$> numAt j "lines"), replay: replayAt j }
  -- 順位の回数は、人数の上限が増えても足りるように 0 で埋める
  fixVs j =
    let
      rs = A.mapMaybe (map floor <<< D.asNumber) (fromMaybe [] (D.field j "ranks" >>= D.asArray))
    in
      { games: intAt j "games", win: intAt j "win", ranks: rs <> A.replicate (maxPlayers - A.length rs) 0 }
  -- リプレイの名前は数字だけ（画面の HTML に入れるため）
  replayAt j = toNullable do
    name <- D.field j "replay" >>= D.asString
    if name /= "" && A.all (\c -> c >= '0' && c <= '9') (CU.toCharArray name) then Just name else Nothing
  -- 「最近の結果」の1行。文が無い行は捨てる
  fixRecent j = case D.field j "text" >>= D.asString of
    Just text -> Just { t: fromMaybe 0.0 (numAt j "t"), text, rule: fromMaybe "" (D.field j "rule" >>= D.asString), replay: replayAt j }
    Nothing -> Nothing

-- | まだ遊んでいない、一人用の記録
solo0 :: Solo
solo0 = { best: toNullable Nothing, plays: 0, done: 0, at: toNullable Nothing, lines: toNullable Nothing, replay: toNullable Nothing }

-- | まだ遊んでいない、対戦の記録
vs0 :: Vs
vs0 = { games: 0, win: 0, ranks: A.replicate maxPlayers 0 }

-- ===== 記録する =====

-- | 1ゲームぶん（結果 g と、プレイ時間 ms）を全体の合計に足す
addTotal :: GameInfo -> Number -> Total -> Total
addTotal g ms t = t
  { games = t.games + 1
  , time = t.time + toNumber (round ms)
  , lines = t.lines + g.lines
  , placed = t.placed + g.placed
  , quads = t.quads + g.quads
  , pentas = t.pentas + g.pentas
  , maxCombo = max t.maxCombo g.maxCombo
  }

-- | 一覧に足す1行（文・ルール・リプレイの名前。リプレイを残せなかったら Nothing）。保存する形は Recent で、ルールは文字にする
type Entry = { text :: String, rule :: Rule, replay :: Maybe String }

-- | 一覧（「最近の結果」か「CPUのゲーム」）の先頭に1件足す（recentMax 件まで）
addRecent :: Number -> Entry -> Array Recent -> Array Recent
addRecent now { text, rule, replay } xs = A.take recentMax (A.cons { t: now, text, rule: ruleName rule, replay: toNullable replay } xs)

-- | 一人用の記録の鍵（モード・目標・ルールの組。ルールが違うと別の記録にする）
soloKey :: String -> Int -> Rule -> String
soloKey mode target rule = mode <> (if mode == endless.id then "" else show target) <> "|" <> ruleKey rule

-- | そのモード・目標・ルールのベスト記録（なければ Nothing）
soloBest :: Data -> String -> Int -> Rule -> Maybe Solo
soloBest d mode target rule = O.lookup (soloKey mode target rule) d.solo

-- | 一人用の結果を記録する。ベストの決め方：ライン消し（sprint）は、消しきったときだけタイム（短いほど良い）、
-- | それ以外は得点（高いほど良い）。エンドレスは最多ラインも残す。全体の合計と「最近」にも追加する。
-- | done：目標を達成したか（40ラインを消しきった、時間まで続けた）。now：いまの時刻(ms)。
-- | 返す値：新しい成績・ベストを更新したか・そのモードの記録
recordSolo
  :: Number
  -> { mode :: String, target :: Int, rule :: Rule, game :: GameInfo, ms :: Number, done :: Boolean, replay :: Maybe String }
  -> Data
  -> { data :: Data, isNew :: Boolean, rec :: Solo }
recordSolo now { mode, target, rule, game, ms, done, replay } d =
  let
    key = soloKey mode target rule
    old = fromMaybe solo0 (O.lookup key d.solo)
    best = toMaybe old.best
    -- 比べる数。ライン消しはタイム(ms。短いほど良い。消しきったときだけ)、ほかは得点（高いほど良い。0 点は入れない）
    isNew
      | mode == sprint.id = done && maybe true (\b -> ms < b) best
      | otherwise = game.score > 0 && maybe true (\b -> toNumber game.score > b) best
    -- 遊んだ回数・消しきった回数・最多の行数（ベストでなくても直すもの）
    played = old
      { plays = old.plays + 1
      , done = if mode == sprint.id && done then old.done + 1 else old.done
      , lines = if mode == endless.id then toNullable (Just (max (or 0 old.lines) game.lines)) else old.lines
      }
    rec
      | isNew = played { best = toNullable (Just (toNumber (if mode == sprint.id then round ms else game.score))), at = toNullable (Just now), replay = toNullable replay }
      | otherwise = played
    -- 「最近の結果」に出す1行
    label = modeLabel mode target
    text = label <> Tx.common.space <> soloResult { mode, target, game, ms, done } <> (if isNew then Tx.stats.newRecord else "")
  in
    { data: d
        { solo = O.insert key rec d.solo
        , total = addTotal game ms d.total
        , recent = addRecent now { text, rule, replay } d.recent
        }
    , isNew
    , rec
    }

-- | 一人用の結果の文字（ライン消しはタイムか、届かなかった行数。ほかは得点）
soloResult :: { mode :: String, target :: Int, game :: GameInfo, ms :: Number, done :: Boolean } -> String
soloResult { mode, target, game, ms, done } =
  if mode == sprint.id then (if done then fmtTime ms timeDigits.result else Tx.stats.failed game.lines target)
  else Tx.common.points (num game.score)

-- | CPU だけのゲームの結果を、「CPUのゲーム」の一覧に足す
recordCpu :: Number -> Entry -> Data -> Data
recordCpu now row d = d { cpu = addRecent now row d.cpu }

-- | 中断したゲームを、一覧にだけ足す（human：人のゲームは「最近の結果」へ。ベスト・勝率・通算には入れない）
recordStopped :: Number -> { human :: Boolean, text :: String, rule :: Rule, replay :: Maybe String } -> Data -> Data
recordStopped now { human, text, rule, replay } d
  | human = d { recent = addRecent now { text, rule, replay } d.recent }
  | otherwise = recordCpu now { text, rule, replay } d

-- | 時刻 t に記録した行を、一覧から外す（中断で記録した行を、置き換えるとき）
dropAt :: Number -> Data -> Data
dropAt t d = d { recent = A.filter keep d.recent, cpu = A.filter keep d.cpu }
  where
  keep r = r.t /= t

-- | 対戦の結果を記録する（人数ごと）
recordVs :: Number -> { n :: Int, rank :: Int, tie :: Boolean, game :: GameInfo, ms :: Number, rule :: Rule, replay :: Maybe String } -> Data -> Data
recordVs now { n, rank, tie, game, ms, rule, replay } d =
  let
    key = show n
    v = fromMaybe vs0 (O.lookup key d.vs)
    v' = v
      { games = v.games + 1
      -- 引き分けの1位は、勝ちに数えない
      , win = v.win + (if rank == 1 && not tie then 1 else 0)
      -- なった順位の回数を1つ増やす
      , ranks = if rank >= 1 && rank <= maxPlayers then fromMaybe v.ranks (A.modifyAt (rank - 1) (_ + 1) v.ranks) else v.ranks
      }
    -- 「最近の結果」に出す文
    place = if tie then Tx.common.tie else if rank == 1 then Tx.stats.first else Tx.common.rank rank
    text = Tx.common.versus n <> Tx.common.space <> place <> Tx.common.dot <> Tx.common.lineCount (show game.lines)
  in
    d
      { vs = O.insert key v' d.vs
      , total = addTotal game ms d.total
      , recent = addRecent now { text, rule, replay } d.recent
      }

-- | 成績から使っているリプレイの名前（これ以外は消してよい）
replays :: Data -> Array String
replays d = A.mapMaybe (toMaybe <<< _.replay) (O.values d.solo) <> A.mapMaybe (toMaybe <<< _.replay) (d.recent <> d.cpu)

-- ===== 端末の間でまとめる =====

-- | 回数のまとめ方：base b0、この端末 x、相手 y から「y ＋（x − b0）」（0 より小さくはしない）。
-- | copied（復元などで写したものとみなすとき）は、多いほう
countN :: Boolean -> Number -> Number -> Number -> Number
countN copied b0 x y = if copied then max x y else max 0.0 (y + x - b0)

-- | countN の整数用
addCount :: Boolean -> Int -> Int -> Int -> Int
addCount copied b0 x y = round (countN copied (toNumber b0) (toNumber x) (toNumber y))

-- | 足せない値（ベストや最多）のまとめ方：片方が base のままならもう片方、両方変えていれば better が良いとするほう
pick :: forall v. Eq v => (v -> v -> Boolean) -> v -> v -> v -> v
pick better b0 x y
  | x == b0 = y
  | y == b0 = x
  | otherwise = if better x y then x else y

-- | 2つの表のどちらかにある名前（並べて、重なりは1つ）
keysOf :: forall v. O.Object v -> O.Object v -> Array String
keysOf x y = A.sort (A.nub (O.keys x <> O.keys y))

-- | 一人用の、モードとルール k の記録をまとめる。回数もベストも無くなったもの（消されたもの）は残さない
mergeSolo :: Boolean -> Data -> Data -> Data -> String -> Maybe (Tuple String Solo)
mergeSolo copied b l r k =
  let
    get d = fromMaybe solo0 (O.lookup k d.solo)
    x = get l
    y = get r
    z = get b
    -- ベスト・その日時・リプレイは、組で選ぶ
    top s = { best: toMaybe s.best, at: toMaybe s.at, replay: toMaybe s.replay }
    -- ライン消しはタイムなので、短いほうが良い
    beats p q = case p.best, q.best of
      Just v, Just w -> if S.take (S.length sprint.id) k == sprint.id then v < w else v > w
      v, _ -> isJust v
    won = pick beats (top z) (top x) (top y)
    out =
      { best: toNullable won.best, at: toNullable won.at, replay: toNullable won.replay
      , plays: addCount copied z.plays x.plays y.plays
      , done: addCount copied z.done x.done y.done
      , lines: toNullable (pick (>) (toMaybe z.lines) (toMaybe x.lines) (toMaybe y.lines))
      }
  in
    if out.plays == 0 && isNothing won.best then Nothing else Just (Tuple k out)

-- | 対戦の、人数とルール k の記録をまとめる。順位の回数は、順位ごとにまとめる。0回になったものは残さない
mergeVs :: Boolean -> Data -> Data -> Data -> String -> Maybe (Tuple String Vs)
mergeVs copied b l r k =
  let
    get d = fromMaybe vs0 (O.lookup k d.vs)
    x = get l
    y = get r
    z = get b
    games = addCount copied z.games x.games y.games
    ranks = A.mapWithIndex (\i n -> addCount copied (fromMaybe 0 (A.index z.ranks i)) (fromMaybe 0 (A.index x.ranks i)) n) y.ranks
  in
    if games == 0 then Nothing else Just (Tuple k { games, win: addCount copied z.win x.win y.win, ranks })

-- | 一覧（最近の結果・CPU だけのゲーム）をまとめる：同じ時刻は1つにして、新しい順に recentMax 件まで
mergeList :: Array Recent -> Array Recent -> Array Recent -> Array Recent
mergeList old x y =
  let
    has t = A.any (\row -> row.t == t)
    -- base にあった行は、両方に残っているときだけ残す
    kept = A.filter (\row -> not (has row.t old) || (has row.t x && has row.t y)) (A.nubByEq (\p q -> p.t == q.t) (x <> y))
  in
    A.take recentMax (A.sortWith (negate <<< _.t) kept)

-- | 2台の成績をまとめる。base：前に2台をそろえたときの成績（初めてか、この端末の成績を入れ替えたあとなら Nothing）、l：この端末、r：相手。
-- | 回数は「相手 ＋ この端末で base から増えた分」（「すべて消す」は減った分として伝わる）。ベストと最多の値は、片方だけが
-- | 変えていればそちら、両方が変えていれば良いほう。一覧は合わせて、片方で消えた行は消す。
-- | 初めてのときは足し合わせる。ただし同じ行があれば、復元などで写したものとみなして、回数は多いほうにする
merge :: Maybe Data -> Data -> Data -> Data
merge base l r =
  { solo: O.fromFoldable (A.mapMaybe (mergeSolo copied b l r) (keysOf l.solo r.solo))
  , vs: O.fromFoldable (A.mapMaybe (mergeVs copied b l r) (keysOf l.vs r.vs))
  , total:
      { games: addCount copied b.total.games l.total.games r.total.games
      , time: countN copied b.total.time l.total.time r.total.time
      , lines: addCount copied b.total.lines l.total.lines r.total.lines
      , placed: addCount copied b.total.placed l.total.placed r.total.placed
      , quads: addCount copied b.total.quads l.total.quads r.total.quads
      , pentas: addCount copied b.total.pentas l.total.pentas r.total.pentas
      , maxCombo: pick (>) b.total.maxCombo l.total.maxCombo r.total.maxCombo
      }
  , recent: mergeList b.recent l.recent r.recent
  , legacy: { win: addCount copied b.legacy.win l.legacy.win r.legacy.win, games: addCount copied b.legacy.games l.legacy.games r.legacy.games }
  , cpu: mergeList b.cpu l.cpu r.cpu
  }
  where
  b = fromMaybe empty base
  -- 写しとみなすか（初めてのときに、同じ時刻の行がある）
  copied = isNothing base && A.any (\t -> A.elem t (times r)) (times l)
  times d = map _.t (d.recent <> d.cpu)

-- ===== 表示 =====

-- | メニューの1行：いま選んでいるモード（または人数）の記録
summary :: Data -> { count :: Int, mode :: String, target :: Int, rule :: Rule } -> String
summary d { count, mode, target, rule }
  -- 対戦：その人数での勝敗
  | count > 1 = case O.lookup (show count) d.vs of
      Just v -> Tx.common.versus count <> " " <> Tx.stats.vsRecord v.win v.games
      Nothing -> Tx.common.versus count <> " " <> Tx.stats.noRecord
  -- 一人用：選んでいるモード・目標・ルールでのベスト（ライン消しは時間、ほかは得点）
  | otherwise =
      let
        label = modeLabel mode target
      in
        case toMaybe =<< (_.best <$> soloBest d mode target rule) of
          Nothing -> label <> " " <> Tx.stats.noRecord
          Just b -> label <> " " <> Tx.common.best <> " " <> (if mode == sprint.id then fmtTime b timeDigits.result else Tx.common.points (numN b))

-- | 数字の表の1行（結果の画面も使う）：目立たせるか、項目の名前、値、右端に置くもの（なければ ""）
statRow :: Boolean -> String -> String -> String -> String
statRow hot name v extra = "<div class=\"srow" <> (if hot then " hot" else "") <> "\"><span>" <> name <> "</span><b>" <> v <> "</b>" <> extra <> "</div>"

-- | 見出し
h3 :: String -> String
h3 text = "<h3>" <> text <> "</h3>"

-- | 数字の表のふつうの1行（左に名前・右に値）
line :: String -> String -> String
line a b = statRow false a b ""

-- | 値に小さく添える文字
small :: String -> String
small s = "<small>" <> s <> "</small>"

-- | ▶ のボタン（リプレイがある行だけ。canReplay でなければ押せない）
replayButton :: Boolean -> Nullable String -> String
replayButton canReplay name = case toMaybe name of
  Just n -> "<button type=\"button\" class=\"replayBtn\" data-replay=\"" <> n <> "\" aria-label=\"" <> Tx.stats.replayLabel <> "\""
    <> (if canReplay then "" else " disabled") <> ">" <> Tx.stats.replayMark <> "</button>"
  Nothing -> ""

-- | 一人用の、1モード・1目標（target。目標の無いモードは 0）の行：ベストと、遊んだ回数など
soloRow :: Data -> Rule -> Boolean -> String -> Int -> String
soloRow d rule canReplay mode target =
  statRow false (modeLabel mode target) v (maybe "" (\r -> replayButton canReplay r.replay) rec)
  where
  rec = soloBest d mode target rule
  v = case rec of
    -- ベストがある：値と、遊んだ回数などを小さく添える
    Just r | Just b <- toMaybe r.best ->
      ( if mode == sprint.id then fmtTime b timeDigits.result <> small (Tx.stats.clearsOf r.done r.plays)
        else Tx.common.points (numN b) <> small (Tx.stats.playsOf r.plays)
      ) <> case toMaybe r.lines of
        Just l | mode == endless.id && l /= 0 -> small (Tx.stats.mostLines (num l))
        _ -> ""
    -- 遊んだが、ベストはまだ無い（ライン消しを最後までできていないときなど）
    Just r | r.plays /= 0 -> Tx.common.dash <> small (Tx.stats.playsOf r.plays)
    _ -> Tx.common.dash

-- | 対戦の中身：n 人対戦の行と順位ごとの回数（遊んだことのある人数だけ）と、人数ごとに分けて記録する前の勝敗
vsHtml :: Data -> String
vsHtml d = if A.null parts then "<p class=\"hint\">" <> Tx.stats.noRecord <> "</p>" else S.joinWith "" parts
  where
  parts = A.mapMaybe vsRow (A.range 2 maxPlayers) <> legacyRow
  vsRow n = O.lookup (show n) d.vs <#> \v ->
    let
      -- rate：勝率(%)、ranks：「1位 3・2位 5」のような、順位ごとの回数
      rate = if v.games > 0 then round (toNumber v.win / toNumber v.games * 100.0) else 0
      ranks = S.joinWith Tx.common.dot (A.mapWithIndex (\k c -> Tx.common.rank (k + 1) <> " " <> show c) (A.take n v.ranks))
    in
      line (Tx.common.people n) (Tx.stats.vsRecord v.win v.games <> small (Tx.stats.winRate rate)) <> "<p class=\"hint sr\">" <> ranks <> "</p>"
  legacyRow = if d.legacy.games /= 0 then [ line Tx.stats.beforeByCount (Tx.stats.vsRecord d.legacy.win d.legacy.games) ] else []

-- | 通算の中身
totalHtml :: Total -> String
totalHtml t =
  line Tx.stats.playCount (Tx.common.times (num t.games))
    <> line Tx.stats.playTime (fmtLong t.time)
    <> line Tx.stats.clearedLines (num t.lines)
    <> line Tx.common.placed (num t.placed)
    <> line Tx.common.quads (Tx.common.times (num t.quads))
    <> line Tx.common.pentas (Tx.common.times (num t.pentas))
    <> line Tx.common.maxCombo (Tx.common.chain t.maxCombo)

-- | 「最近の結果」「CPUのゲーム」の一覧
recentList :: Boolean -> Array Recent -> String
recentList canReplay items
  | A.null items = "<p class=\"hint\">" <> Tx.stats.noRecord <> "</p>"
  | otherwise =
      "<ol class=\"recent\">" <> foldMap (\r -> "<li><span class=\"dt\">" <> fmtDate r.t <> "</span><span>" <> esc r.text <> small (esc r.rule) <> "</span>" <> replayButton canReplay r.replay <> "</li>") items <> "</ol>"

-- | 「成績」の中身（数字と決まった文字だけ。外から読み込んだ成績の文字は esc を通す）。
-- | canReplay：リプレイを見られるとき（対戦中でない）。▶ のボタンの data-replay を Blk.Main が読む
html :: Data -> Rule -> Boolean -> String
html d rule canReplay =
  "<p class=\"hint\" id=\"replayMsg\">" <> (if canReplay then Tx.stats.replayHint else Tx.stats.replayBusy) <> "</p>"
    -- 一人用（いまのルールでのベスト。モードと目標ごとに1行）
    <> h3 Tx.stats.solo <> "<p class=\"hint\">" <> Tx.stats.ofRule (ruleName rule) <> "</p>"
    <> foldMap (\m -> foldMap (soloRow d rule canReplay m.id) (if A.null m.targets then [ 0 ] else m.targets)) modes
    -- 対戦
    <> h3 Tx.stats.vs
    <> vsHtml d
    -- 通算
    <> h3 Tx.stats.total
    <> totalHtml d.total
    -- 最近の結果と、CPU だけのゲーム
    <> h3 Tx.stats.recent
    <> recentList canReplay d.recent
    <> h3 Tx.stats.cpu
    <> recentList canReplay d.cpu
