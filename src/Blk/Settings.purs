-- | メニューの設定（端末に「blk-」のキーで保存するもの）と、その読み込み。
-- | おじゃまのルールの表（garbageRules）、AI 設定の読み込み、一人用モードの目標もここ
module Blk.Settings where

import Prelude

import Blk.AIControl (AIParams, ParamKind(..))
import Blk.AIControl as AC
import Blk.Dom as D
import Blk.Engine as E
import Blk.Stats (Rule)
import Blk.Stats as S
import Data.Array as A
import Data.Foldable (all, for_, traverse_)
import Data.Int (floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Nullable (toMaybe)
import Data.Number as N
import Data.Number.Format (fixed, toStringWith)
import Data.String as Str
import Effect (Effect)

-- | メニューの設定（端末に「blk-」のキーで1つずつ保存する）
type Settings =
  { count :: Int, mode :: String, sprintLines :: Int, ultraMin :: Int
  , next :: Int, hold :: Int, pieces :: String, pentoRatio :: Int, pentoColor :: Boolean, skin5 :: String
  , garbageDelay :: Number, comboRate :: Number, rushStart :: Number, rushEvery :: Number, cols :: Int, rows :: Int, p1 :: String
  , theme :: String, bg :: String, skin :: String, attackFx :: String
  , miniFps :: Int -- 小さい盤面を描く速さ（miniFpsChoices のどれか）
  , help :: Boolean -- 操作説明を対戦画面に出すか
  }

-- | 設定の初期値（保存が無い項目・使えない値の項目は、この値にする）
defaults :: Settings
defaults =
  { count: 2, mode: "endless", sprintLines: modeDef "sprint", ultraMin: modeDef "ultra"
  , next: 1, hold: 1, pieces: "tetro", pentoRatio: 50, pentoColor: true, skin5: "retro"
  , garbageDelay: ruleDef "garbageDelay", comboRate: ruleDef "comboRate", rushStart: ruleDef "rushStart", rushEvery: ruleDef "rushEvery"
  , cols: E.defaultSize.cols, rows: E.defaultSize.rows, p1: "human"
  , theme: "soda", bg: "plain", skin: "gloss", attackFx: "orb", miniFps: 30, help: true
  }
  where
  ruleDef key = maybe 0.0 _.def (A.find (\r -> r.key == key) garbageRules)

-- | 選べる NEXT と HOLD の数の上限（どちらも 0 から）
maxNext :: Int
maxNext = 6

maxHold :: Int
maxHold = 5

-- | 選べる、小さい盤面を描く速さ（fps）
miniFpsChoices :: Array Int
miniFpsChoices = [ 30, 60 ]

-- | 自動せり上がりが始まってから、1回の段数が1段ずつ増えるまでの時間(ms)
rushRampMs :: Number
rushRampMs = 20000.0


-- | おじゃまのルールの調整。メニューのスライダーと −／＋ボタンはこの表から作る
-- | （key は保存のキー、id は画面の部品の名前の頭、fine は −／＋ボタン1回ぶん）
type GarbageRule =
  { key :: String, id :: String, label :: String, aria :: String
  , lo :: Number, hi :: Number, step :: Number, fine :: Number, fineName :: String
  , def :: Number -- 初期値（「初期値」ボタンで戻す値。保存データが無いときもこの値）
  , desc :: String -- 項目名や値を操作したときに出す吹き出しの説明
  , get :: Settings -> Number, set :: Number -> Settings -> Settings, fmt :: Number -> String
  }

-- | おじゃまの調整の表（画面のスライダーも、保存・読み込みもこの表から作る）
garbageRules :: Array GarbageRule
garbageRules =
  [ { key: "garbageDelay", id: "delay", label: "遅れ", aria: "おじゃまの遅れ"
    , lo: 0.0, hi: 5000.0, step: 10.0, fine: 10.0, fineName: "0.01秒", def: 0.0
    , desc: "受け取ったおじゃまが、せり上がれるようになるまでの時間。盤面左の帯は、濃い部分がすぐせり上がる段、薄い部分が待っている段です。"
    , get: _.garbageDelay, set: \v s -> s { garbageDelay = v }, fmt: \v -> fixed2 (v / 1000.0) <> "秒"
    }
  , { key: "comboRate", id: "combo", label: "連続の倍率", aria: "連続消去の倍率"
    , lo: 0.0, hi: 3.0, step: 0.01, fine: 0.01, fineName: "0.01", def: 0.5
    , desc: "連続して消したとき、消した行のぶんに加えて送る段数の倍率です。"
    , get: _.comboRate, set: \v s -> s { comboRate = v }, fmt: \v -> "×" <> fixed2 v
    }
  , { key: "rushStart", id: "rushStart", label: "自動せり上がり開始", aria: "自動せり上がりが始まるまでの時間"
    , lo: 0.0, hi: 300000.0, step: 1000.0, fine: 1000.0, fineName: "1秒", def: 90000.0
    , desc: "対戦が長引いたときの決着用。この時間が過ぎると、全員の下から自動でせり上がります。0にすると、せり上がりません。"
    , get: _.rushStart, set: \v s -> s { rushStart = v }, fmt: \v -> if v <= 0.0 then "なし" else show (floor (v / 1000.0 + 0.5)) <> "秒"
    }
  , { key: "rushEvery", id: "rushEvery", label: "自動せり上がり間隔", aria: "自動せり上がりの間隔"
    , lo: 1000.0, hi: 20000.0, step: 500.0, fine: 500.0, fineName: "0.5秒", def: 5000.0
    , desc: "自動せり上がりの間隔です。短いほど速く積み上がります（段数は" <> jsNum (rushRampMs / 1000.0) <> "秒ごとに1段増えます）。"
    , get: _.rushEvery, set: \v s -> s { rushEvery = v }, fmt: \v -> fixed2 (v / 1000.0) <> "秒"
    }
  ]


-- ===== 端末に保存 =====

-- | 保存してある数を読む（なければ既定値 d）
getN :: String -> Number -> Effect Number
getN k d = D.storeGet k <#> \v -> fromMaybe d (v >>= D.asNumber)

-- | 保存してある整数を読む（小数なら四捨五入。なければ既定値）
getI :: String -> Int -> Effect Int
getI k d = getN k (toNumber d) <#> \n -> floor (n + 0.5)

-- | 保存してある文字を読む（なければ既定値）
getS :: String -> String -> Effect String
getS k d = D.storeGet k <#> \v -> fromMaybe d (v >>= D.asString)

-- | 保存してある真偽を読む（なければ既定値）
getB :: String -> Boolean -> Effect Boolean
getB k d = D.storeGet k <#> \v -> fromMaybe d (v >>= D.asBool)

-- | AI 設定は4人分を持つ（P1 が AI のときは0番を使う）
loadAIs :: Effect (Array AIParams)
loadAIs = do
  saved <- D.storeGet "ais"
  let arr = fromMaybe [] (saved >>= D.asArray)
  pure $ map (one <<< A.index arr) (upTo 0 (E.maxPlayers - 1))
  where
  has raw k = isJust (D.field raw k)
  one Nothing = AC.makeConfig AC.defaultPreset
  one (Just raw) =
    let
      cfg0 = D.mergeTyped (AC.makeConfig AC.defaultPreset) (Just raw)
      -- 旧版の「先読みオン・オフ」を手数に置き換える
      cfg1 = case D.field raw "look" >>= D.asBool of
        Just look | not (has raw "depth") -> cfg0 { depth = if look then 1.0 else 0.0 }
        _ -> cfg0
      -- 後から増えた項目（4行・5行消しの加点）が無い古い設定は、元のプリセットに合わせた値を入れる（プリセット表示を保つため）
      added = A.filter (not <<< has raw) [ "wTetris", "wPenta" ]
      same p a b = case p.kind of
        Slider s -> s.get a == s.get b
        Toggle t -> t.get a == t.get b
      match = A.find (\pr -> all (\p -> A.elem p.key added || same p pr.cfg cfg1) AC.params) AC.presets
      fill c k = case k of
        "wTetris" -> c { wTetris = maybe 0.0 (_.cfg.wTetris) match }
        _ -> c { wPenta = maybe 0.0 (_.cfg.wPenta) match }
    in
      A.foldl fill cfg1 added

-- | 保存してあるメニューの設定を全部読む（なかった項目は初期値）
loadSettings :: Effect Settings
loadSettings = do
  count0 <- getI "count" defaults.count
  mode0 <- getS "mode" defaults.mode
  sprint0 <- getI "sprintLines" defaults.sprintLines
  ultra0 <- getI "ultraMin" defaults.ultraMin
  next0 <- getI "next" defaults.next
  hold0 <- getI "hold" defaults.hold
  pieces <- getS "pieces" defaults.pieces
  pentoRatio <- getI "pentoRatio" defaults.pentoRatio
  pentoColor <- getB "pentoColor" defaults.pentoColor
  skin5 <- getS "skin5" defaults.skin5
  garbageDelay <- getN "garbageDelay" defaults.garbageDelay
  comboRate <- getN "comboRate" defaults.comboRate
  rushStart <- getN "rushStart" defaults.rushStart
  rushEvery <- getN "rushEvery" defaults.rushEvery
  cols <- getI "cols" defaults.cols
  rows <- getI "rows" defaults.rows
  p1 <- getS "p1" defaults.p1
  theme <- getS "theme" defaults.theme
  bg <- getS "bg" defaults.bg
  skin <- getS "skin" defaults.skin
  attackFx <- getS "attackFx" defaults.attackFx
  miniFps0 <- getI "miniFps" defaults.miniFps
  help <- getB "help" defaults.help
  -- 古い保存データや、表に無い値になっていたら初期値に戻す
  let
    -- メニューで選べる範囲（人数 1〜E.maxPlayers、NEXT 0〜maxNext、HOLD 0〜maxHold）に収める（壊れた保存値で配列が作れなくなるのを避ける）
    count = clamp 1 E.maxPlayers count0
    next = clamp 0 maxNext next0
    hold = clamp 0 maxHold hold0
    mode = if A.any (\m -> m.id == mode0) S.modes then mode0 else defaults.mode
    sprintLines = if A.elem sprint0 (modeTargets "sprint") then sprint0 else modeDef "sprint"
    ultraMin = if A.elem ultra0 (modeTargets "ultra") then ultra0 else modeDef "ultra"
    miniFps = if A.elem miniFps0 miniFpsChoices then miniFps0 else defaults.miniFps
  pure { count, mode, sprintLines, ultraMin, next, hold, pieces, pentoRatio, pentoColor, skin5, garbageDelay, comboRate, rushStart, rushEvery, cols, rows, p1, theme, bg, skin, attackFx, miniFps, help }

-- | モードの目標の初期値
modeDef :: String -> Int
modeDef = _.def <<< S.modeOf

-- | モードの目標の選択肢
modeTargets :: String -> Array Int
modeTargets = _.targets <<< S.modeOf


-- | いま選んでいる一人用モードの目標（エンドレスは 0）
targetOf :: Settings -> String -> Int
targetOf s = case _ of
  "sprint" -> s.sprintLines
  "ultra" -> s.ultraMin
  _ -> 0

-- | ルール（記録を分ける単位）。5マスを使うときは、5マスの棒が入るよう幅を広げる
ruleNow :: Settings -> Rule
ruleNow s = { cols: if s.pieces == "tetro" then s.cols else max E.maxPieceLen s.cols, rows: s.rows, pieces: s.pieces, pentoRatio: s.pentoRatio }

-- ===== 小さな道具 =====

-- | id の要素を取る
el :: String -> Effect D.Element
el = D.byId

-- | 数を JavaScript と同じ書き方で（16.0 ではなく 16）
jsNum :: Number -> String
jsNum n = let s = show n in fromMaybe s (Str.stripSuffix (Str.Pattern ".0") s)

-- | 数を CSS の px にする
px :: Number -> String
px n = jsNum n <> "px"

-- | 小数2けたの文字
fixed2 :: Number -> String
fixed2 = toStringWith (fixed 2)

-- | a〜b の整数の並び（b が小さければ空）
upTo :: Int -> Int -> Array Int
upTo a b = if b < a then [] else A.range a b

-- | 真偽を属性の文字（"true"／"false"）にする
attrBool :: Boolean -> String
attrBool b = if b then "true" else "false"


-- | ボタンの data-○○ を読む（無ければ Nothing）
dataOf :: D.Element -> String -> Effect (Maybe String)
dataOf e k = D.getData e k <#> \v -> case toMaybe v of
  Just "" -> Nothing
  x -> x

-- | 文字を数にする（読めなければ 0）
numOf :: String -> Number
numOf s = fromMaybe 0.0 (N.fromString s)

-- | 文字を整数にする（小数点以下は切り下げ。読めなければ 0）
intOf :: String -> Int
intOf s = floor (numOf s)

-- | 要素自身から親へさかのぼって、セレクタに合う最初の要素を探す
closestN :: D.Element -> String -> Effect (Maybe D.Element)
closestN e sel = toMaybe <$> D.closest e sel

-- | id の要素が押されたら action をする
onClick :: String -> Effect Unit -> Effect Unit
onClick id action = el id >>= \e -> D.on e "click" \_ -> action

-- | id の要素の中で、data-<key> の付いたところ（ボタンなど）が押されたら、その値を渡して f をする
onPick :: String -> String -> (String -> Effect Unit) -> Effect Unit
onPick id key f = do
  box <- el id
  D.on box "click" \e -> do
    hit <- closestN (D.target e) ("[data-" <> key <> "]")
    for_ hit \b -> dataOf b key >>= traverse_ f
