-- | 成績：一人用モードの記録（モード・ルールごと）、対戦の勝敗（人数ごと）、通算、最近の結果。
-- | 記録はふつうの値（Data）で、記録するたびに新しい値を返す。端末への保存は js/stats.js がする（「blk-stats」）。
-- | 保存の形は前の版（JavaScript）と同じにしてあるので、前の記録もそのまま読める
module Blk.Stats
  ( Mode
  , Rule
  , Solo
  , Vs
  , Total
  , Recent
  , Data
  , GameInfo
  , modes
  , modeOf
  , modeLabel
  , recentMax
  , minuteMs
  , ultraLimit
  , fmtTime
  , num
  , ruleKey
  , ruleName
  , empty
  , load
  , soloBest
  , recordSolo
  , recordVs
  , vsTotal
  , summary
  , html
  ) where

import Prelude

import Blk.Dom as D
import Blk.Dom (fmtDate)
import Blk.Engine (maxPlayers, pieceSetName)
import Data.Array as A
import Data.Foldable (foldMap, sum)
import Data.Int (floor, round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Nullable (Nullable, toMaybe, toNullable)
import Data.Number ((%))
import Data.Number.Format (fixed, toStringWith)
import Data.String as S
import Foreign.Object as O

-- | 一人用のモード。目標（行数・分）は targets から選ぶ（エンドレスは目標なし）
type Mode = { id :: String, name :: String, menu :: String, unit :: String, targets :: Array Int, def :: Int, hint :: String }

-- | エンドレス（目標なし）
endless :: Mode
endless = { id: "endless", name: "エンドレス", menu: "エンドレス", unit: "", targets: [], def: 0, hint: "詰まるまで続けて、得点を競います。" }

modes :: Array Mode
modes =
  [ endless
  , { id: "sprint", name: "ライン", menu: "ライン消し", unit: "ライン", targets: [ 20, 40, 100 ], def: 40, hint: "決めた行数を消すまでのタイムを競います。" }
  , { id: "ultra", name: "分間", menu: "時間制限", unit: "分", targets: [ 1, 2, 3, 5 ], def: 2, hint: "決めた時間のうちに、どれだけ得点できるかを競います。" }
  ]

-- | id の一人用モード（知らない id ならエンドレス）
modeOf :: String -> Mode
modeOf id = fromMaybe endless (A.find (\m -> m.id == id) modes)

modeName :: String -> String
modeName id = fromMaybe "" (_.name <$> A.find (\m -> m.id == id) modes)

modeLabel :: String -> Int -> String
modeLabel mode target = if mode == "endless" then modeName "endless" else show target <> modeName mode

-- | 最近の結果を何件残すか
recentMax :: Int
recentMax = 10

-- ===== 表示の形 =====

-- | 1分(ms)
minuteMs :: Number
minuteMs = 60000.0

-- | 時間制限モードで、目標（分）の制限時間(ms)
ultraLimit :: Int -> Number
ultraLimit target = toNumber target * minuteMs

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

-- | 3桁ごとに「,」（12,345）
num :: Int -> String
num n
  | n < 0 = "-" <> num (negate n)
  | otherwise = go (show n)
      where
      go s = if S.length s <= 3 then s else go (S.take (S.length s - 3) s) <> "," <> S.drop (S.length s - 3) s

numN :: Number -> String
numN = num <<< round

fmtLong :: Number -> String
fmtLong ms =
  let
    h = floor (ms / (60.0 * minuteMs))
    m = floor (ms / minuteMs) `mod` 60
  in
    if h > 0 then show h <> "時間" <> show m <> "分" else show m <> "分"


-- ===== ルール =====

-- | 盤面の大きさ・出てくるブロック。pentoRatio は5マスの割合（%）
type Rule = { cols :: Int, rows :: Int, pieces :: String, pentoRatio :: Int }

-- | 記録はルールごとに分ける。大きさが違うと比べられないため
ruleKey :: Rule -> String
ruleKey r = show r.cols <> "x" <> show r.rows <> "|" <> r.pieces <> (if r.pieces == "mix" then ":" <> show r.pentoRatio else "")

ruleName :: Rule -> String
ruleName r = "幅" <> show r.cols <> "×高さ" <> show r.rows <> "・" <> pieceSetName r.pieces
  <> (if r.pieces == "mix" then "（5マス" <> show r.pentoRatio <> "%）" else "")

-- ===== 記録の形 =====

-- | best：エンドレス・時間制限は得点、ライン消しはタイム(ms)。lines：エンドレスの最多ライン
type Solo = { best :: Nullable Number, plays :: Int, done :: Int, at :: Nullable Number, lines :: Nullable Int }

-- | 対戦の成績（人数ごと）。games：遊んだ数、win：1位になった数、ranks：順位ごとの回数（添字＝順位-1）
type Vs = { games :: Int, win :: Int, ranks :: Array Int }

-- | 全体の合計：ゲーム数・プレイ時間・消したライン・置いたブロック・4行消し・5行消しの回数・最大の連続
type Total = { games :: Int, time :: Number, lines :: Int, placed :: Int, quads :: Int, pentas :: Int, maxCombo :: Int }

-- | 最近の記録の1行（t：時刻、text：表示する文、rule：そのときのルールの名前）
type Recent = { t :: Number, text :: String, rule :: String }

-- | legacy：人数別に分ける前の対戦の勝敗
type Data = { solo :: O.Object Solo, vs :: O.Object Vs, total :: Total, recent :: Array Recent, legacy :: { win :: Int, games :: Int } }

-- | 記録に使う、1ゲームの結果
type GameInfo = { score :: Int, lines :: Int, placed :: Int, quads :: Int, pentas :: Int, maxCombo :: Int }

total0 :: Total
total0 = { games: 0, time: 0.0, lines: 0, placed: 0, quads: 0, pentas: 0, maxCombo: 0 }

empty :: Data
empty = { solo: O.empty, vs: O.empty, total: total0, recent: [], legacy: { win: 0, games: 0 } }

-- ===== 読み込み（足りない項目は初期値で補う） =====

-- | 前の版のベストを入れる記録の鍵。前の版は標準のルール（幅10×高さ20・4マスだけ）しか分けていなかった（昔の値なので、今の定数は使わない）
legacyKey :: String
legacyKey = "endless|10x20|tetro"

or :: forall a. a -> Nullable a -> a
or d x = fromMaybe d (toMaybe x)

-- | 保存してあったもの（無ければ Nothing）と、前の版の記録（一人用のベスト・対戦の勝敗）から作る
load :: Maybe D.Json -> { best :: Number, win :: Int, games :: Int } -> Data
load raw old = case raw >>= D.asObject of
  Nothing -> empty
    { solo = if old.best > 0.0 then O.singleton legacyKey (solo0 { best = toNullable (Just old.best) }) else O.empty
    , legacy = { win: old.win, games: old.games }
    }
  Just o ->
    let
      objectAt k = fromMaybe O.empty (O.lookup k o >>= D.asObject)
    in
      { solo: map fixSolo (objectAt "solo")
      , vs: map fixVs (objectAt "vs")
      , total: D.mergeTyped total0 (O.lookup "total" o)
      , recent: A.mapMaybe fixRecent (fromMaybe [] (O.lookup "recent" o >>= D.asArray))
      , legacy: D.mergeTyped { win: 0, games: 0 } (O.lookup "legacy" o)
      }
  where
  -- 保存してあった値は型を確かめて読む。合わない項目は初期値にする（壊れた保存値で止まらないように）
  numAt j k = D.field j k >>= D.asNumber
  intAt j k = fromMaybe 0 (floor <$> numAt j k)
  fixSolo j = { best: toNullable (numAt j "best"), plays: intAt j "plays", done: intAt j "done", at: toNullable (numAt j "at"), lines: toNullable (floor <$> numAt j "lines") }
  fixVs j =
    let
      rs = A.mapMaybe (map floor <<< D.asNumber) (fromMaybe [] (D.field j "ranks" >>= D.asArray))
    in
      { games: intAt j "games", win: intAt j "win", ranks: rs <> A.replicate (maxPlayers - A.length rs) 0 }
  fixRecent j = case D.field j "text" >>= D.asString of
    Just text -> Just { t: fromMaybe 0.0 (numAt j "t"), text, rule: fromMaybe "" (D.field j "rule" >>= D.asString) }
    Nothing -> Nothing

solo0 :: Solo
solo0 = { best: toNullable Nothing, plays: 0, done: 0, at: toNullable Nothing, lines: toNullable Nothing }

vs0 :: Vs
vs0 = { games: 0, win: 0, ranks: A.replicate maxPlayers 0 }

-- ===== 記録する =====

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

addRecent :: Number -> String -> String -> Array Recent -> Array Recent
addRecent now text rule xs = A.take recentMax (A.cons { t: now, text, rule } xs)

-- | 一人用の記録の鍵（モード・目標・ルールの組。ルールが違うと別の記録にする）
soloKey :: String -> Int -> Rule -> String
soloKey mode target rule = mode <> (if mode == "endless" then "" else show target) <> "|" <> ruleKey rule

-- | そのモード・目標・ルールのベスト記録（なければ Nothing）
soloBest :: Data -> String -> Int -> Rule -> Maybe Solo
soloBest d mode target rule = O.lookup (soloKey mode target rule) d.solo

-- | 一人用の結果を記録する。ベストの決め方：ライン消し（sprint）は、消しきったときだけタイム（短いほど良い）、
-- | それ以外は得点（高いほど良い）。エンドレスは最多ラインも残す。全体の合計と「最近」にも追加する。
-- | done：目標を達成したか（40ラインを消しきった、時間まで続けた）。now：いまの時刻(ms)
recordSolo
  :: Number
  -> { mode :: String, target :: Int, rule :: Rule, game :: GameInfo, ms :: Number, done :: Boolean }
  -> Data
  -> { data :: Data, isNew :: Boolean, rec :: Solo }
recordSolo now { mode, target, rule, game, ms, done } d =
  let
    key = soloKey mode target rule
    old = fromMaybe solo0 (O.lookup key d.solo)
    best = toMaybe old.best
    r1 = old { plays = old.plays + 1 }
    -- タイムは消しきったときだけ。短いほど良い
    sprintNew = done && maybe true (\b -> ms < b) best
    scoreNew = game.score > 0 && maybe true (\b -> toNumber game.score > b) best
    { rec: r2, isNew } =
      if mode == "sprint" then
        if done then
          let
            r = r1 { done = r1.done + 1 }
          in
            if sprintNew then { rec: r { best = toNullable (Just (toNumber (round ms))), at = toNullable (Just now) }, isNew: true } else { rec: r, isNew: false }
        else { rec: r1, isNew: false }
      else if scoreNew then { rec: r1 { best = toNullable (Just (toNumber game.score)), at = toNullable (Just now) }, isNew: true }
      else { rec: r1, isNew: false }
    rec =
      if mode == "endless" then r2 { lines = toNullable (Just (max (or 0 r2.lines) game.lines)) }
      else r2
    label = modeLabel mode target
    res =
      if mode == "sprint" then (if done then fmtTime ms 2 else show game.lines <> "/" <> show target <> "ライン（失敗）")
      else num game.score <> "点"
    text = label <> "　" <> res <> (if isNew then "　★新記録" else "")
  in
    { data: d
        { solo = O.insert key rec d.solo
        , total = addTotal game ms d.total
        , recent = addRecent now text (ruleName rule) d.recent
        }
    , isNew
    , rec
    }

-- | 対戦の結果を記録する（人数ごと）
recordVs :: Number -> { n :: Int, rank :: Int, tie :: Boolean, game :: GameInfo, ms :: Number, rule :: Rule } -> Data -> Data
recordVs now { n, rank, tie, game, ms, rule } d =
  let
    key = show n
    v = fromMaybe vs0 (O.lookup key d.vs)
    v' = v
      { games = v.games + 1
      , win = v.win + (if rank == 1 && not tie then 1 else 0)
      , ranks = if rank >= 1 && rank <= maxPlayers then fromMaybe v.ranks (A.modifyAt (rank - 1) (_ + 1) v.ranks) else v.ranks
      }
    place = if tie then "引き分け" else if rank == 1 then "優勝" else show rank <> "位"
    text = show n <> "人対戦　" <> place <> "・" <> show game.lines <> "ライン"
  in
    d
      { vs = O.insert key v' d.vs
      , total = addTotal game ms d.total
      , recent = addRecent now text (ruleName rule) d.recent
      }

vsTotal :: Data -> { win :: Int, games :: Int }
vsTotal d =
  let
    vs = O.values d.vs
  in
    { win: d.legacy.win + sum (map _.win vs), games: d.legacy.games + sum (map _.games vs) }

-- ===== 表示 =====

-- | メニューの1行：いま選んでいるモード（または人数）の記録
summary :: Data -> { count :: Int, mode :: String, target :: Int, rule :: Rule } -> String
summary d { count, mode, target, rule }
  | count > 1 = case O.lookup (show count) d.vs of
      Just v -> show count <> "人対戦 " <> show v.win <> "勝 / " <> show v.games <> "戦"
      Nothing -> show count <> "人対戦 まだ記録がありません"
  | otherwise =
      let
        label = modeLabel mode target
      in
        case toMaybe =<< (_.best <$> soloBest d mode target rule) of
          Nothing -> label <> " まだ記録がありません"
          Just b -> label <> " ベスト " <> (if mode == "sprint" then fmtTime b 2 else numN b <> "点")

-- | 「成績」の中身（数字と決まった文字だけ。入力された文字は入らない）
html :: Data -> Rule -> String
html d rule =
  "<h3>一人用</h3><p class=\"hint\">" <> ruleName rule <> " の記録</p>"
    <> foldMap soloRows modes
    <> "<h3>対戦</h3>"
    <> vsPart
    <> "<h3>通算（あなたが遊んだぶん）</h3>"
    <> row "遊んだ回数" (num t.games <> "回")
    <> row "遊んだ時間" (fmtLong t.time)
    <> row "消した行数" (num t.lines)
    <> row "置いたブロック" (num t.placed)
    <> row "4行消し" (num t.quads <> "回")
    <> row "5行消し" (num t.pentas <> "回")
    <> row "最大の連続" (show t.maxCombo <> "連続")
    <> "<h3>最近の結果</h3>"
    <> recentPart
  where
  t = d.total
  row a b = "<div class=\"srow\"><span>" <> a <> "</span><b>" <> b <> "</b></div>"
  small s = "<small>" <> s <> "</small>"
  soloRows m = foldMap (soloRow m.id) (if A.null m.targets then [ 0 ] else m.targets)
  soloRow mode target =
    let
      rec = soloBest d mode target rule
      v = case rec of
        Just r | Just b <- toMaybe r.best ->
          ( if mode == "sprint" then fmtTime b 2 <> small ("（" <> show r.done <> "/" <> show r.plays <> "回クリア）")
            else numN b <> "点" <> small ("（" <> show r.plays <> "回）")
          ) <> case toMaybe r.lines of
            Just l | mode == "endless" && l /= 0 -> small ("・最多 " <> num l <> "ライン")
            _ -> ""
        Just r | r.plays /= 0 -> "—" <> small ("（" <> show r.plays <> "回）")
        _ -> "—"
    in
      row (modeLabel mode target) v
  vsRows = A.mapMaybe vsRow (A.range 2 maxPlayers)
  vsRow n = O.lookup (show n) d.vs <#> \v ->
    let
      rate = if v.games > 0 then round (toNumber v.win / toNumber v.games * 100.0) else 0
      ranks = S.joinWith "・" (A.mapWithIndex (\k c -> show (k + 1) <> "位 " <> show c) (A.take n v.ranks))
    in
      row (show n <> "人") (show v.win <> "勝 / " <> show v.games <> "戦" <> small ("（勝率" <> show rate <> "%）")) <> "<p class=\"hint sr\">" <> ranks <> "</p>"
  legacyRow = if d.legacy.games /= 0 then [ row "人数別になる前" (show d.legacy.win <> "勝 / " <> show d.legacy.games <> "戦") ] else []
  vsPart =
    let
      parts = vsRows <> legacyRow
    in
      if A.null parts then "<p class=\"hint\">まだ記録がありません</p>" else S.joinWith "" parts
  recentPart =
    if A.null d.recent then "<p class=\"hint\">まだ記録がありません</p>"
    else "<ol class=\"recent\">" <> foldMap (\r -> "<li><span class=\"dt\">" <> fmtDate r.t <> "</span><span>" <> r.text <> small r.rule <> "</span></li>") d.recent <> "</ol>"

