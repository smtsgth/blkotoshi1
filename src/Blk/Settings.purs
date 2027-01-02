-- | メニューの設定（端末に「blk-」のキーで保存するもの）の読み込み。項目と初期値は Blk.Data.Ui。
-- | おじゃまの調整の表（garbageRules。値は Blk.Data.Game）、AI 設定の読み込み、一人用モードの目標、
-- | 画面まわりの小さな道具（数の書き方・ボタンの HTML の組み立て・data-○○ の読み取り・id の部品の文字や中身を変える・キーで選んでいる所の移動・押しっぱなしのくり返し）もここ
module Blk.Settings where

import Prelude

import Blk.AIControl (AIParams)
import Blk.AIControl as AC
import Blk.Data.Game (GarbageRuleRow, GarbageRuleSpec, comboRule, delayRule, maxHold, maxNext, rushEveryRule, rushStartRule, sprint, ultra, piecesTetro)
import Blk.Data.Text as Tx
import Blk.Data.Ui (Settings, defaults, miniFpsChoices)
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
import Data.String.Regex as Re
import Data.String.Regex.Flags (global)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Traversable (for)
import Effect (Effect)
import Effect.Ref as Ref

-- | おじゃまのルールの調整。メニューのスライダーと −／＋ボタンはこの表から作る
-- | （項目の値は Blk.Data.Game の GarbageRuleSpec。ここで、設定のどの項目を読み書きするかと、値の表し方を足す）
type GarbageRule = Record (GarbageRuleRow (get :: Settings -> Number, set :: Number -> Settings -> Settings, fmt :: Number -> String))

-- | おじゃまの調整の表（画面のスライダーと、保存のキーはこの表から。読み込みは loadSettings）
garbageRules :: Array GarbageRule
garbageRules =
  [ rule delayRule _.garbageDelay (\v s -> s { garbageDelay = v }) \v -> Tx.common.seconds (fixed2 (v / 1000.0))
  , rule comboRule _.comboRate (\v s -> s { comboRate = v }) \v -> Tx.menu.rate (fixed2 v)
  , rule rushStartRule _.rushStart (\v s -> s { rushStart = v }) \v -> if v <= 0.0 then Tx.common.none else Tx.common.seconds (show (floor (v / 1000.0 + 0.5)))
  , rule rushEveryRule _.rushEvery (\v s -> s { rushEvery = v }) \v -> Tx.common.seconds (fixed2 (v / 1000.0))
  ]

-- | 表の1行を作る：値（Blk.Data.Game の○○Rule）に、設定の読み方 get・書き方 set・値の表し方 fmt を足す
rule :: GarbageRuleSpec -> (Settings -> Number) -> (Number -> Settings -> Settings) -> (Number -> String) -> GarbageRule
rule r get set fmt =
  { key: r.key, id: r.id, label: r.label, aria: r.aria, lo: r.lo, hi: r.hi, step: r.step, fine: r.fine, fineName: r.fineName, def: r.def, desc: r.desc
  , get, set, fmt
  }

-- ===== 保存してある設定の読み込み =====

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

-- | 保存してある CPU の設定を、人数の上限（E.maxPlayers）ぶん読む（P1 から順。P1 を AI にしたときは0番を使う）。無い人は、初めのプリセット（AC.defaultPreset）
loadAIs :: Effect (Array AIParams)
loadAIs = do
  saved <- D.storeGet "ais"
  let arr = fromMaybe [] (saved >>= D.asArray)
  pure $ map (one <<< A.index arr) (upTo 0 (E.maxPlayers - 1))
  where
  -- has：保存に k があるか、one：1人ぶんの設定を作る
  has raw k = isJust (D.field raw k)
  one Nothing = AC.makeConfig AC.defaultPreset
  one (Just raw) =
    let
      cfg0 = D.mergeTyped (AC.makeConfig AC.defaultPreset) (Just raw)
      -- 旧版の「先読みオン・オフ」を手数に置き換える
      cfg1 = case D.field raw "look" >>= D.asBool of
        Just look | not (has raw "depth") -> cfg0 { depth = if look then 1.0 else 0.0 }
        _ -> cfg0
      -- 後から増えた項目（4行・5行消しの加点）が無い古い設定は、元のプリセットに合わせた値を入れる（プリセット表示を保つため。合うプリセットが無ければ 0）
      added = A.filter (not <<< has raw) [ "wTetris", "wPenta" ]
      match = A.find (\pr -> all (\p -> A.elem p.key added || AC.sameParam pr.cfg cfg1 p) AC.params) AC.presets
      -- k（足りない項目）を、合うプリセットの値で埋める
      fill c k = case k of
        "wTetris" -> c { wTetris = maybe 0.0 (_.cfg.wTetris) match }
        _ -> c { wPenta = maybe 0.0 (_.cfg.wPenta) match }
    in
      A.foldl fill cfg1 added

-- | 保存してあるメニューの設定を全部読む（なかった項目は初期値）
loadSettings :: Effect Settings
loadSettings = do
  -- 名前に 0 の付くものは、保存してあったままの値（下で範囲を確かめる）
  -- 遊び方：人数・モード・目標
  count0 <- getI "count" defaults.count
  mode0 <- getS "mode" defaults.mode
  sprint0 <- getI "sprintLines" defaults.sprintLines
  ultra0 <- getI "ultraMin" defaults.ultraMin
  -- ルール：NEXT・HOLD の数と、出てくるブロック
  next0 <- getI "next" defaults.next
  hold0 <- getI "hold" defaults.hold
  pieces <- getS "pieces" defaults.pieces
  pentoRatio <- getI "pentoRatio" defaults.pentoRatio
  pentoColor <- getB "pentoColor" defaults.pentoColor
  skin5 <- getS "skin5" defaults.skin5
  -- おじゃまの調整、盤面の大きさ、P1 が人か AI か（大きさは、使うときに clampSize で範囲に収める）
  garbageDelay <- getN "garbageDelay" defaults.garbageDelay
  comboRate <- getN "comboRate" defaults.comboRate
  rushStart <- getN "rushStart" defaults.rushStart
  rushEvery <- getN "rushEvery" defaults.rushEvery
  cols <- getI "cols" defaults.cols
  rows <- getI "rows" defaults.rows
  p1 <- getS "p1" defaults.p1
  -- 見た目と表示（表に無い名前は、使うときに初めのものになる）
  theme <- getS "theme" defaults.theme
  bg <- getS "bg" defaults.bg
  skin <- getS "skin" defaults.skin
  attackFx <- getS "attackFx" defaults.attackFx
  miniFps0 <- getI "miniFps" defaults.miniFps
  help <- getB "help" defaults.help
  -- 古い保存データなどで、表に無い値になっていたら初期値に戻す
  let
    -- メニューで選べる範囲（人数 1〜E.maxPlayers、NEXT 0〜maxNext、HOLD 0〜maxHold）に収める（壊れた保存値で配列が作れなくなるのを避ける）
    count = clamp 1 E.maxPlayers count0
    next = clamp 0 maxNext next0
    hold = clamp 0 maxHold hold0
    mode = if A.any (\m -> m.id == mode0) S.modes then mode0 else defaults.mode
    sprintLines = if A.elem sprint0 (modeTargets sprint.id) then sprint0 else modeDef sprint.id
    ultraMin = if A.elem ultra0 (modeTargets ultra.id) then ultra0 else modeDef ultra.id
    miniFps = if A.elem miniFps0 miniFpsChoices then miniFps0 else defaults.miniFps
  pure { count, mode, sprintLines, ultraMin, next, hold, pieces, pentoRatio, pentoColor, skin5, garbageDelay, comboRate, rushStart, rushEvery, cols, rows, p1, theme, bg, skin, attackFx, miniFps, help }

-- | モードの目標の初期値
modeDef :: String -> Int
modeDef = _.def <<< S.modeOf

-- | モードの目標の選択肢
modeTargets :: String -> Array Int
modeTargets = _.targets <<< S.modeOf

-- | 一人用のモード（id）の、いま選んでいる目標（ライン消しは行数、時間制限は分、エンドレスは 0）
targetOf :: Settings -> String -> Int
targetOf s mode
  | mode == sprint.id = s.sprintLines
  | mode == ultra.id = s.ultraMin
  | otherwise = 0

-- | ルール（記録を分ける単位）。5マスを使うときは、5マスの棒が入るよう幅を広げる
ruleNow :: Settings -> Rule
ruleNow s = { cols: if s.pieces == piecesTetro then s.cols else max E.maxPieceLen s.cols, rows: s.rows, pieces: s.pieces, pentoRatio: s.pentoRatio }

-- ===== 小さな道具 =====

-- | id の要素を取る
el :: String -> Effect D.Element
el = D.byId

-- | id の要素の文字を s にする
putText :: String -> String -> Effect Unit
putText id s = el id >>= flip D.setText s

-- | id の要素の中身を HTML で作り直す（打った文字を入れるときは、D.esc してから渡す）
putHtml :: String -> String -> Effect Unit
putHtml id s = el id >>= flip D.setHtml s

-- | id の要素を隠す（true）・出す（false）
setHide :: String -> Boolean -> Effect Unit
setHide id b = el id >>= flip D.setHidden b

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

-- ===== ボタンの HTML（メニューと学習の画面） =====

-- | <button type="button">。attrs は attr などで作った属性を並べたもの、inner は中身
-- | （どちらもそのまま HTML になる。打った文字を入れるときは、先に記号を直す：Blk.Dom の esc）
button :: String -> String -> String
button attrs inner = "<button type=\"button\"" <> attrs <> ">" <> inner <> "</button>"

-- | 属性1つ（前に空白を付けて、値を引用符で囲む）
attr :: String -> String -> String
attr name v = " " <> name <> "=\"" <> v <> "\""

-- | 選んでいるかを表す属性（aria-pressed）
pressed :: Boolean -> String
pressed on = attr "aria-pressed" (attrBool on)

-- | d のとき押せなくする属性（disabled）
disabledIf :: Boolean -> String
disabledIf d = if d then " disabled" else ""

-- | id のボタンの、選んでいるかを表す様子を変える
putPressed :: String -> Boolean -> Effect Unit
putPressed id on = el id >>= \b -> D.setAttr b "aria-pressed" (attrBool on)

-- | id の中の、いくつでも選べるボタン（data-kind）を結びつける。押すたびに選ぶ・外すを切り替えて、after をする
bindKindChips :: String -> Effect Unit -> Effect Unit
bindKindChips id after = D.queryAll ("#" <> id <> " button") >>= traverse_ \b -> D.on b "click" \_ -> do
  on <- D.matches b "[aria-pressed=true]"
  D.setAttr b "aria-pressed" (attrBool (not on))
  after

-- | id の中で選んであるボタンの data-kind の値
chosenKinds :: String -> Effect (Array String)
chosenKinds id = do
  chips <- D.queryAll ("#" <> id <> " [aria-pressed=true]")
  A.mapMaybe toMaybe <$> for chips \c -> D.getData c "kind"

-- | 選ぶボタン：data-<key> に値 v を持たせ、選んでいれば aria-pressed="true"
segBtn :: String -> String -> Boolean -> String -> String
segBtn key v on label = button (attr ("data-" <> key) v <> pressed on) label

-- | 同じく、丸い形（class="chip"）のもの
chipBtn :: String -> String -> Boolean -> String -> String
chipBtn key v on label = button (attr "class" "chip" <> attr ("data-" <> key) v <> pressed on) label

-- ===== 画面からの読み取りと、押したときの処理 =====

-- | 要素の data-○○ を読む（無いか、空なら Nothing）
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

-- | 押しっぱなしのくり返し1つ。start f：f を、少し待ってからくり返す（前のくり返しは止める。1つのボタンを指2本で押したとき、止められないくり返しが残らないように）、stop：止める。
-- | 窓を移ると、ボタンやキーを離しても知らせが来ないことがあるので、自分で止まる（そのための listener は外さないので、ボタンごとに起動時に1回だけ作る）
newRepeater :: { delay :: Int, every :: Int } -> Effect { start :: Effect Unit -> Effect Unit, stop :: Effect Unit }
newRepeater time = do
  -- t1：くり返しが始まるまでの待ち、t2：始まったあとのくり返し
  t1 <- Ref.new Nothing
  t2 <- Ref.new Nothing
  let
    -- どちらのタイマーも止める（もう終わったものを止めても、何も起きない）
    stop = do
      Ref.read t1 >>= for_ <@> D.clearTimeout_
      Ref.read t2 >>= for_ <@> D.clearInterval_
    -- delay だけ待ってから、every ごとに f をする（最初の1回は、呼ぶ側で行う）
    begun f = do
      stop
      t <- D.setTimeout_ time.delay do
        i <- D.setInterval_ time.every f
        Ref.write (Just i) t2
      Ref.write (Just t) t1
  D.onWindow "blur" stop
  pure { start: begun, stop }

-- | id の要素の中で、data-<key> の付いたところ（ボタンなど）が押されたら、その値を渡して f をする
onPick :: String -> String -> (String -> Effect Unit) -> Effect Unit
onPick id key f = do
  box <- el id
  D.on box "click" \e -> do
    hit <- closestN (D.target e) ("[data-" <> key <> "]")
    for_ hit \b -> dataOf b key >>= traverse_ \v -> keepFocus e key v (f v)

-- | CSS の選び方 q に合う最初の要素を、キーで選んでいる所にする（無ければ何もしない）
focusOn :: String -> Effect Unit
focusOn q = D.queryAll q >>= A.head >>> traverse_ D.focus

-- | data-<key> が v のボタンを押したときの処理 f をする。キーで押したときは、画面を作り直しても、同じボタンを選んだままにする
-- | （作り直すとボタンが入れ替わって、選んでいる所が先頭に戻る）。key は dataset の名前（themeId なら data-theme-id）
keepFocus :: D.Event -> String -> String -> Effect Unit -> Effect Unit
keepFocus e key v f = do
  f
  when (D.clickCount e == 0) (focusOn ("[data-" <> kebab key <> "=\"" <> v <> "\"]"))
  where
  kebab = Str.toLower <<< Re.replace (unsafeRegex "[A-Z]" global) "-$&"
