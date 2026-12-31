-- | 速さの計測表示。メニューの「計測表示」をオンにするか、ページのアドレスに ?perf を付けると、画面の隅に1秒ごとの数字を出す
-- | （この環境では動かせないブラウザ、たとえばスマホの Firefox で、遅い原因を持ち主に測ってもらうため）。
-- | ?dpr=1 などで、キャンバスの画素の倍率の上限も変えられる（倍率で速さが変わるかを試す）
module Blk.Perf
  ( init
  , frame
  , aiAnswer
  , flag
  , bitmapOn
  , setBitmap
  , shown
  , setShown
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (for_)
import Data.Int (round, toNumber)
import Data.Maybe (Maybe(..))
import Data.Number as N
import Data.String as Str
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Blk.Data.Text as Tx
import Blk.Data.Ui (lateMs, reportMs)
import Blk.Dom as D
import Blk.Stats as S

-- | 原因を切り分けるための切り替えの名前（アドレスの &名前）。
-- |  nodraw：盤面・HOLD/NEXT を描かない  notag：名前欄の数字を書き直さない  flat：盤面の角丸と影をやめる
-- |  bitmap：作り置きの絵を ImageBitmap にする
flagNames :: Array String
flagNames = [ "nodraw", "notag", "flat", "bitmap" ]

-- | 計測の集計：フレーム数・処理時間の合計と最大・描画時間・間隔の最大・遅れた回数・AI の回数と時間
type Acc =
  { frames :: Int, work :: Number, workMax :: Number, paint :: Number, gapMax :: Number, late :: Int, since :: Number
  , ai :: Int, aiSum :: Number, aiMax :: Number }

-- | 空の集計を作る
empty :: Number -> Acc
empty since = { frames: 0, work: 0.0, workMax: 0.0, paint: 0.0, gapMax: 0.0, late: 0, since, ai: 0, aiSum: 0.0, aiMax: 0.0 }

-- | 計測を出す要素（出すときに作る）
hud :: Ref.Ref (Maybe D.Element)
hud = unsafePerformEffect (Ref.new Nothing)

-- | いまの集計
acc :: Ref.Ref Acc
acc = unsafePerformEffect (Ref.new (empty 0.0))

-- | アドレスの ? のあとの部分（& で区切ったもの）
params :: Array String
params = unsafePerformEffect do
  q <- D.locationSearch
  pure (Str.split (Str.Pattern "&") (Str.drop 1 q))

-- | 原因を切り分けるための切り替え（?perf&nodraw など。名前は flagNames）
flag :: String -> Boolean
flag k = A.elem k params

-- | 作り置きの絵を ImageBitmap にするか。Firefox ではふだんから使う（キャンバスから写すより軽い）。
-- | アドレスに &bitmap を付けると、ほかのブラウザでも試せる
bitmapRef :: Ref.Ref Boolean
bitmapRef = unsafePerformEffect (Ref.new false)

-- | 作り置きの絵を ImageBitmap にするかを決める（Firefox のとき、起動で Blk.Main がオンにする）
setBitmap :: Boolean -> Effect Unit
setBitmap = flip Ref.write bitmapRef

-- | 作り置きの絵を ImageBitmap にするか（setBitmap でオンにしたか、アドレスに &bitmap があるとき）
bitmapOn :: Effect Boolean
bitmapOn = (\r -> r || flag "bitmap") <$> Ref.read bitmapRef

-- | 表示しているか（メニューの切り替え。アドレスに ?perf があれば、保存に関わらず出す）
shown :: Effect Boolean
shown = Ref.read shownRef

-- | 計測表示を出しているか
shownRef :: Ref.Ref Boolean
shownRef = unsafePerformEffect (Ref.new false)

-- | 計測表示を出す／消す（部品は最初に出すときに作る。中身が空の間は見えないので、
-- | 測る数字がない最初の画面には何も出ない）
setShown :: Boolean -> Effect Unit
setShown on = do
  Ref.write on shownRef
  cur <- Ref.read hud
  -- 表示の枠は、初めて出すときに作る。数え直しもそのときから
  case cur, on of
    Just e, _ -> D.setHidden e (not on) *> unless on (D.setText e "") -- 次に出すときに、古い数字を見せない
    Nothing, true -> do
      b <- D.body
      e <- D.appendDiv b "perfhud"
      Ref.write (Just e) hud
      D.perfNow >>= \t -> Ref.write (empty t) acc
    Nothing, false -> pure unit

-- | アドレスの ?perf・?dpr=数・&flat を読んで反映する（ほかの切り替えは、使うところが flag で見る）
init :: Effect Unit
init = do
  let
    parts = params
    value k = A.findMap (\p -> Str.stripPrefix (Str.Pattern (k <> "=")) p) parts
  for_ (value "dpr" >>= N.fromString) \r -> when (r > 0.0) (D.setMaxRatio r)
  when (flag "flat") (D.body >>= \b -> D.toggleClass b "flat" true)
  when (A.any (\p -> p == "perf" || Str.take 5 p == "perf=") parts) (setShown true)

-- | 1フレームぶん。gap：前のフレームからの間隔、work：このフレームの処理時間、paint：そのうち描画
frame :: Number -> Number -> Number -> Effect Unit
frame gap work paint = Ref.read shownRef >>= \vis -> when vis $ Ref.read hud >>= for_ <@> \e -> do
  -- 数を足していく（late：前のフレームから lateMs より長くあいた回数）
  Ref.modify_ (\a -> a
    { frames = a.frames + 1, work = a.work + work, workMax = max a.workMax work, paint = a.paint + paint
    , gapMax = max a.gapMax gap, late = a.late + (if gap > lateMs then 1 else 0) }) acc
  now <- D.perfNow
  a <- Ref.read acc
  -- reportMs ごとに、たまったぶんの平均と最大を表示し、数え直す
  when (now - a.since >= reportMs && a.frames > 0) do
    d <- D.devicePixelRatio
    r <- D.pixelRatio
    let
      -- n：フレームの数、sec：その間の秒数、ai：AI が1手考えた時間の平均と最大（考えていなければ -）
      n = toNumber a.frames
      sec = (now - a.since) / 1000.0
      ms = S.num1
      ai = if a.ai == 0 then "-" else Tx.perf.aiTime (ms (a.aiSum / toNumber a.ai)) (ms a.aiMax)
    D.setText e
      -- 3行：（切り分けのスイッチ）fps と遅れ、処理と描画の時間、AI の時間と画素の倍率
      ( (if A.null flags then "" else "[" <> Str.joinWith " " flags <> "] ") <> Tx.perf.frames (show (round (n / sec))) (show a.late) (ms a.gapMax) <> "\n"
          <> Tx.perf.work (ms (a.work / n)) (ms (a.paint / n)) (ms a.workMax) <> "\n"
          <> Tx.perf.ai ai (ms r) (ms d)
      )
    Ref.write (empty now) acc
  where
  flags = A.filter flag flagNames

-- | AI に問い合わせてから答えが来るまでの時間
aiAnswer :: Number -> Effect Unit
aiAnswer t = Ref.read hud >>= for_ <@> \_ ->
  Ref.modify_ (\a -> a { ai = a.ai + 1, aiSum = a.aiSum + t, aiMax = max a.aiMax t }) acc
