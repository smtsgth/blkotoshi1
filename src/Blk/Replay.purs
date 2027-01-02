-- | リプレイ：成績に残すゲームの記録の形と、端末への保存。再生するのは Blk.Main。
-- | ゲーム（Blk.Engine）は、乱数の種と操作の順番で決まる。そこで盤面ごとに、種と、操作・受け取ったおじゃまを
-- | 「何回進めたあとか」を付けて並べておけば、そのまま再現できる。
-- | ルールを変えると再現できなくなるので、そのときは Blk.Data.Game の replayVersion を上げる
module Blk.Replay
  ( Op(..)
  , run
  , Rec
  , newRec
  , prefix
  , note
  , advanced
  , Entry
  , Board
  , Tape
  , Playback
  , playback
  , save
  , load
  , prune
  ) where

import Prelude

import Blk.Data.Game (defaultSize, maxHold, maxPlayers, replayVersion, piecesTetro)
import Blk.Dom as D
import Blk.Engine (Cfg, Game, Step)
import Blk.Engine as E
import Data.Array as A
import Data.Array.NonEmpty as NE
import Data.Foldable (for_)
import Data.Int (fromString, round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String as S
import Data.String.CodeUnits as CU
import Data.String.Regex (match)
import Data.String.Regex.Flags (global)
import Data.String.Regex.Unsafe (unsafeRegex)
import Effect (Effect)

-- | 保存の名前の頭（この後ろに、記録を作った時刻が付く）
prefix :: String
prefix = "replay-"

-- | 盤面への操作。Hold は枠の番号（E.anySlot なら指定なし）、
-- | Receive はおじゃまの段数と、送ってきた盤面の番号（自動せり上がりは Nothing）
data Op
  = Move Int
  | Rotate
  | RotateLeft
  | Soft
  | Hard
  | Hold Int
  | Receive Int (Maybe Int)

-- | 操作をする（できないときは Nothing）。遊んでいるときも再生も、これを通す
run :: Op -> Game -> Maybe Step
run op g = case op of
  -- 動かす・回す・HOLD：できないことがある（壁やほかのブロックに当たる、HOLD をもう使った）。盤面が変わるだけで、出来事は起きない
  Move dx -> still <$> E.move dx g
  Rotate -> still <$> E.rotate g
  RotateLeft -> still <$> E.rotateLeft g
  Hold slot -> still <$> E.hold slot g
  -- 下げる・一気に落とす：固定や行の消去が起きることがあるので、出来事も返す
  Soft -> Just (E.softDrop g)
  Hard -> Just (E.hardDrop g)
  -- おじゃまを受け取る（送った人の番号は、演出のためだけの記録）
  Receive n _ -> Just (still (E.receive n g))
  where
  still game = { game, events: [] }

-- ===== 記録の書き方 =====
-- 盤面ごとに1本の文字列：「前の操作から進めた回数（0 なら省く）」と「操作の文字」のくり返し

-- | HOLD の文字（添字は枠の番号＋1。最初は枠の指定なし）
holdCodes :: Array String
holdCodes = [ "c", "A", "B", "C", "D", "E" ]

-- | 操作を、記録に書く文字にする（おじゃまは「g段数,送った盤面;」、自動せり上がりは「g段数;」）
code :: Op -> String
code = case _ of
  Move dx -> if dx < 0 then "l" else "r"
  Rotate -> "u"
  RotateLeft -> "z"
  Soft -> "d"
  Hard -> "h"
  Hold slot -> fromMaybe "c" (A.index holdCodes (slot + 1))
  Receive n from -> "g" <> show n <> maybe "" (\i -> "," <> show i) from <> ";"

-- | code の逆（知らない文字なら Nothing）
opOf :: String -> Maybe Op
opOf = case _ of
  -- l・r：左右、u・z：右回り・左回り、d：1段下げる、h：一気に落とす
  "l" -> Just (Move (-1))
  "r" -> Just (Move 1)
  "u" -> Just Rotate
  "z" -> Just RotateLeft
  "d" -> Just Soft
  "h" -> Just Hard
  s
    -- HOLD：表の先頭は「枠を決めない」（-1）なので、1つずらす
    | Just i <- A.elemIndex s holdCodes -> Just (Hold (i - 1))
    -- おじゃま：「g段数;」か「g段数,送った人;」
    | S.take 1 s == "g" -> case S.split (S.Pattern ",") (S.replace (S.Pattern ";") (S.Replacement "") (S.drop 1 s)) of
        [ n ] -> fromString n <#> \k -> Receive k Nothing
        [ n, from ] -> Receive <$> fromString n <*> (Just <$> fromString from)
        _ -> Nothing
    | otherwise -> Nothing

-- | 遊んでいる間の、1つの盤面の記録。tick：盤面を進めた回数、last：最後の操作を記録したときの回数
type Rec = { seed :: Int, log :: String, tick :: Int, last :: Int }

-- | 始めたばかりの、空の記録
newRec :: Int -> Rec
newRec seed = { seed, log: "", tick: 0, last: 0 }

-- | 操作を1つ書き足す
note :: Op -> Rec -> Rec
note op r = r { log = r.log <> (if r.tick > r.last then show (r.tick - r.last) else "") <> code op, last = r.tick }

-- | 盤面を1回進めた
advanced :: Rec -> Rec
advanced r = r { tick = r.tick + 1 }

-- | 読み出した操作1つ。t：盤面を何回進めたあとにするか
type Entry = { t :: Int, op :: Op }

-- | 記録の文字列を、操作の並びに戻す（間の回数は足していって、始めからの回数にする）
parse :: String -> Array Entry
parse text = A.mapMaybe (\x -> x.op <#> { t: x.t, op: _ }) (A.scanl next { t: 0, op: Nothing } tokens)
  where
  tokens = maybe [] (A.catMaybes <<< NE.toArray) (match (unsafeRegex "[0-9]*(g[0-9]+(,[0-9]+)?;|[a-zA-Z])" global) text)
  next acc token =
    let
      digits = CU.takeWhile (\c -> c >= '0' && c <= '9') token
    in
      { t: acc.t + fromMaybe 0 (fromString digits), op: opOf (CU.drop (CU.length digits) token) }

-- ===== 1ゲームの記録 =====

-- | 盤面1つぶん。human：人の盤面か、label：CPU の強さの名前、end：盤面を進めた回数
type Board = { seed :: Int, human :: Boolean, label :: String, log :: String, end :: Int }

-- | 1ゲームぶん。v：記録の版、time：遊んだ時間(ms)
type Tape = { v :: Int, cfg :: Cfg, mode :: String, target :: Int, time :: Number, boards :: Array Board }

-- | 再生の状態。entries と next：盤面ごとの操作と、次にする位置。speed：速さ(倍)、tick：始めから進めた回数、
-- | rushed：「おじゃまタイム！」を出したか、ended：最後まで再生したか、tail：操作が終わってから経った時間(ms)
type Playback =
  { tape :: Tape, entries :: Array (Array Entry), next :: Array Int, speed :: Int, tick :: Int
  , rushed :: Boolean, ended :: Boolean, tail :: Number }

-- | 始めから再生するときの状態
playback :: Int -> Tape -> Playback
playback speed tape =
  { tape, entries: map (parse <<< _.log) tape.boards, next: map (const 0) tape.boards, speed, tick: 0, rushed: false, ended: false, tail: 0.0 }

-- ===== 端末への保存 =====

-- | 保存する。できなければ（容量が足りないなど）false
save :: String -> Tape -> Effect Boolean
save id tape = D.storeTry (prefix <> id) tape

-- | 読む（無い・壊れている・版が違うときは Nothing）
load :: String -> Effect (Maybe Tape)
load id = (_ >>= decode) <$> D.storeGet (prefix <> id)

-- | keep にない記録を消す（ベストが更新されたり、最近の結果から外れたりしたもの）
prune :: Array String -> Effect Unit
prune keep = do
  keys <- D.storeKeys prefix
  for_ keys \k -> unless (A.elem k (map (prefix <> _) keep)) (D.storeRemove k)

-- | 保存してあった値は、型を確かめて読む
decode :: D.Json -> Maybe Tape
decode j
  -- ルールの版が違う記録は、同じ動きにならないので読まない
  | (D.field j "v" >>= D.asNumber) /= Just (toNumber replayVersion) = Nothing
  | otherwise = do
      -- 盤面が1つも読めないか、多すぎる記録は使わない
      boards <- D.field j "boards" >>= D.asArray <#> A.mapMaybe board
      if A.null boards || A.length boards > maxPlayers then Nothing
      else Just
        -- cfg はルール、mode・target は一人用のモードと目標、time は遊んだ時間
        { v: replayVersion
        , cfg: fit (D.mergeTyped cfg0 (D.field j "cfg"))
        , mode: fromMaybe "" (D.field j "mode" >>= D.asString)
        , target: maybe 0 round (D.field j "target" >>= D.asNumber)
        , time: fromMaybe 0.0 (D.field j "time" >>= D.asNumber)
        , boards
        }
  where
  -- 記録に無かった項目に使う値
  cfg0 = { cols: defaultSize.cols, rows: defaultSize.rows, holdCount: 1, garbageDelay: 0.0, comboRate: 1.0, pieces: piecesTetro, pentoRatio: 0.0 }
  -- 壊れた記録でも盤面を作れるように、大きさと HOLD の数を整数にして範囲に収める（保存してあった値は小数のこともある）
  fit c =
    let
      whole = round <<< toNumber -- 型は Int でも、読んだ値は小数のことがある
      size = E.clampSize (whole c.cols) (whole c.rows)
    in
      c { cols = size.cols, rows = size.rows, holdCount = clamp 0 maxHold (whole c.holdCount) }
  -- 盤面1つぶん。種・操作・終わりのどれかが読めなければ、その盤面は使わない
  board b = do
    seed <- D.field b "seed" >>= D.asNumber
    log <- D.field b "log" >>= D.asString
    end <- D.field b "end" >>= D.asNumber
    pure
      { seed: round seed
      , human: fromMaybe false (D.field b "human" >>= D.asBool)
      , label: fromMaybe "" (D.field b "label" >>= D.asString)
      , log
      , end: round end
      }
