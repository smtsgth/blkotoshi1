-- | ブラウザを使うための薄い橋渡し（中身は Dom.js）：ページ（DOM）・イベント・タイマー・端末への保存、
-- | キャンバスに描く命令、ワーカー、画面の点灯・ファイル・クリップボード・通信・タブの間の鍵。何をするかは使う側が決め、ここはブラウザの呼び出しと、
-- | 保存してあった値の型の確かめ、文字の小さな直し（esc・fileStamp）だけ
module Blk.Dom where

import Prelude

import Foreign.Object (Object)
import Data.String (Pattern(..), Replacement(..), replaceAll)
import Blk.Data.Look (fontFamily)
import Data.Maybe (Maybe(..), isJust)
import Data.Nullable (Nullable, toMaybe)
import Data.Number (infinity, isFinite)
import Foreign (Foreign, isArray, isNull, typeOf, unsafeFromForeign)
import Foreign.Object as O
import Unsafe.Coerce (unsafeCoerce)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3, EffectFn4, EffectFn5, EffectFn6, EffectFn7, runEffectFn1, runEffectFn2, runEffectFn3, runEffectFn4, runEffectFn5, runEffectFn6, runEffectFn7)

-- ===== ページ・イベント・タイマー・保存 =====

-- | ページの部品
foreign import data Element :: Type
-- | 起きたこと（クリック・キーなど）
foreign import data Event :: Type
-- | タイマー（止めるときに使う）
foreign import data Timer :: Type
-- | 端末に保存してあった値（JSON）。読むときは asNumber などで型を確かめる
type Json = Foreign

-- | 画面上の四角（左・上・幅・高さ）
type Rect = { left :: Number, top :: Number, width :: Number, height :: Number }

-- | 要素を探す（byId：id、queryAll・queryIn：CSS の書き方で、closest：自分か外側、matches：当てはまるか、parent：すぐ外側）と、
-- | 中身の文字・HTML の読み書き
foreign import byId :: String -> Effect Element
foreign import body :: Effect Element
foreign import queryAll :: String -> Effect (Array Element)
foreign import queryIn :: Element -> String -> Effect (Nullable Element)
foreign import closest :: Element -> String -> Effect (Nullable Element)
foreign import matches :: Element -> String -> Effect Boolean
foreign import parent :: Element -> Effect Element
foreign import setText :: Element -> String -> Effect Unit
foreign import getText :: Element -> Effect String
foreign import setHtml :: Element -> String -> Effect Unit
foreign import appendHtml :: Element -> String -> Effect Unit
foreign import remove :: Element -> Effect Unit
-- | 子の div（class つき）を足して返す
foreign import appendDiv :: Element -> String -> Effect Element
-- | 隠す（hidden）・class を付け外しする・あるかを見る
foreign import setHidden :: Element -> Boolean -> Effect Unit
foreign import getHidden :: Element -> Effect Boolean
foreign import toggleClass :: Element -> String -> Boolean -> Effect Unit
foreign import hasClass :: Element -> String -> Effect Boolean
-- | data-○○ の値（名前は dataset の書き方）、属性、style、CSS の変数（setVar：その要素、rootVar：ページ全体）、ブラウザの枠の色
foreign import getData :: Element -> String -> Effect (Nullable String)
foreign import setData :: Element -> String -> String -> Effect Unit
foreign import setAttr :: Element -> String -> String -> Effect Unit
foreign import setStyle :: Element -> String -> String -> Effect Unit
foreign import setVar :: Element -> String -> String -> Effect Unit
foreign import rootVar :: String -> String -> Effect Unit
foreign import setThemeColor :: String -> Effect Unit
-- | 大きさと位置（px）：client〜：枠線の内側、offset〜：枠線を含む大きさと、親の中の位置、scroll〜：はみ出した中身の幅と、スクロールした量
foreign import clientWidth :: Element -> Effect Number
foreign import clientHeight :: Element -> Effect Number
foreign import offsetWidth :: Element -> Effect Number
foreign import offsetHeight :: Element -> Effect Number
foreign import offsetLeft :: Element -> Effect Number
foreign import offsetTop :: Element -> Effect Number
foreign import scrollWidth :: Element -> Effect Number
foreign import getScrollLeft :: Element -> Effect Number
foreign import setScrollLeft :: Element -> Number -> Effect Unit
foreign import setScrollTop :: Element -> Number -> Effect Unit
-- | 横の位置 left まで動かす（true なら、なめらかに）
foreign import scrollToLeft :: Element -> Number -> Boolean -> Effect Unit
-- | 画面の中の位置と大きさ
foreign import rect :: Element -> Effect Rect
-- | 入力の欄やボタン：値・チェック・押せなくする、折り畳み（details）が開いているか
foreign import getValue :: Element -> Effect String
foreign import setValue :: Element -> String -> Effect Unit
foreign import getChecked :: Element -> Effect Boolean
foreign import setDisabled :: Element -> Boolean -> Effect Unit
foreign import isOpen :: Element -> Effect Boolean
-- | 中身が前と同じなら書き換えない setHtml（書き換えたら true）と、覚えている前の中身を忘れさせるもの
foreign import setHtmlCached :: Element -> String -> Effect Boolean
foreign import clearCache :: Element -> Effect Unit
-- | 要素をキャンバスとして扱う（型を変えるだけ）
foreign import toCanvas :: Element -> Canvas

-- | イベント（起きたことの知らせ）を受け取る。文字は "click" などの種類。
-- | on：要素で、onPassive：要素で（既定の動きを止めない約束。スクロールが重くならない）、onDoc：ページ全体で、
-- | onDocCaptureUntil：ページ全体で、ほかより先に、true を返すまで（最初のタップで音を使えるようにするため）、onWindow：窓で
foreign import on :: Element -> String -> (Event -> Effect Unit) -> Effect Unit
foreign import onPassive :: Element -> String -> (Event -> Effect Unit) -> Effect Unit
foreign import onDoc :: String -> (Event -> Effect Unit) -> Effect Unit
foreign import onDocCaptureUntil :: String -> (Event -> Effect Boolean) -> Effect Unit
foreign import onWindow :: String -> Effect Unit -> Effect Unit
-- | 知らせの中身：触れた要素、画面の中の位置（左上から。px）、押したキーの文字
foreign import target :: Event -> Element
foreign import clientX :: Event -> Number
foreign import clientY :: Event -> Number
foreign import key :: Event -> String
-- | この指（マウス）の動きを、el の外に出ても el で受け取る（離すまで）
foreign import capturePointer :: Element -> Event -> Effect Unit
-- | 押したキーの、キーボードの上の場所（Shift などで key の文字が変わっても同じ）
foreign import code :: Event -> String
-- | click が何回目の連打か（指やマウスでなく、キーで押したときは 0）
foreign import clickCount :: Event -> Int
-- | 押しっぱなしで OS が送るくり返しか
foreign import keyRepeat :: Event -> Boolean
-- | 指（マウス）ごとの番号、種類（"mouse"・"touch"・"pen"）、押しているボタン（0 は押していない）
foreign import pointerId :: Event -> Int
foreign import pointerType :: Event -> String
foreign import buttons :: Event -> Int
-- | 指か、マウスの左ボタンで押したか（右クリックなどは false）
foreign import mainButton :: Event -> Boolean
-- | Ctrl・Alt・Command と一緒に押したか（ブラウザの操作なので、ゲームでは使わない）
foreign import withModifier :: Event -> Boolean
-- | 値を書き換えたことを、"input" を聞いているところに知らせる
foreign import fireInput :: Element -> Effect Unit
-- | ブラウザの既定の動きを止める・ほかの受け手に渡さない・ページが裏に回っているか
foreign import preventDefault :: Event -> Effect Unit
foreign import stopImmediate :: Event -> Effect Unit
foreign import docHidden :: Effect Boolean

-- | タイマー（時間は ms）：setTimeout_：あとで1回、setInterval_：くり返し（clear〜 で止める）、raf：次に画面を描くとき（時刻を渡す）、
-- | perfNow：経過を測るための時計（ms。端末の時刻合わせに左右されない）、dateNow：日時（1970年からの ms）
foreign import setTimeout_ :: Int -> Effect Unit -> Effect Timer
foreign import clearTimeout_ :: Timer -> Effect Unit
foreign import setInterval_ :: Int -> Effect Unit -> Effect Timer
foreign import clearInterval_ :: Timer -> Effect Unit
foreign import raf :: (Number -> Effect Unit) -> Effect Unit
foreign import perfNow :: Effect Number
foreign import dateNow :: Effect Number

-- | 端末が「動きを減らす」設定か
foreign import reducedMotion :: Effect Boolean
-- | 振動（1つなら長さ、複数なら「振動・休み・振動…」）
foreign import vibrate :: Array Int -> Effect Unit
-- | 画面の大きさ：viewportHeight：見えている高さ、onViewportResize：それが変わったとき（文字を打つキーボードが出たときなど）、
-- | watchVisible：ページのうち、実際に見えている部分の上端と高さを知らせる（最初の数は、知らせる細かさ）、onResizeObs：要素の大きさが変わったとき（見張り始めにも1回来る）
foreign import viewportHeight :: Effect Number
foreign import onViewportResize :: Effect Unit -> Effect Unit
foreign import watchVisible :: Int -> (Number -> Number -> Effect Unit) -> Effect Unit
foreign import onResizeObs :: Element -> Effect Unit -> Effect Unit
-- | 画面の画素の倍率が変わるたびに呼ぶ（拡大率の違う別の画面へ、ウィンドウを動かしたときなど）
foreign import onPixelRatio :: Effect Unit -> Effect Unit
-- | true なら、その要素の中を、押すこともキーで選ぶこともできなくする（中にあったフォーカスは外れる）。false で戻す
foreign import setInert :: Element -> Boolean -> Effect Unit
-- | キーで押せる所（フォーカス）をその要素に移す（画面は動かさない）
foreign import focus :: Element -> Effect Unit
-- | 文字（フォント）の読み込みが終わったら呼ぶ
foreign import fontsReady :: Effect Unit -> Effect Unit

-- | 同じもの（同じ参照）か
foreign import same :: forall a. a -> a -> Boolean

-- | ブラウザの名前などの文字（Firefox かを見る）と、アドレスの ? から後ろ（?perf など）
foreign import userAgent :: Effect String
foreign import locationSearch :: Effect String

-- | 保存してあった値を読む（無い・壊れている・保存が使えないときは null）。下の storeGet から使う
foreign import storeGetImpl :: String -> Effect (Nullable Json)
-- | 保存する（できなくても知らせない。知りたいときは storeTry）
foreign import storeSet :: forall a. String -> a -> Effect Unit
-- | 保存して、できたかを返す（容量が足りないなどで、できなければ false）
foreign import storeTry :: forall a. String -> a -> Effect Boolean
foreign import storeRemove :: String -> Effect Unit
-- | 保存してある名前のうち、prefix で始まるもの（名前の頭の「blk-」は除いて扱う）
foreign import storeKeys :: String -> Effect (Array String)
-- | 要素が見える所まで動かす
foreign import scrollIntoView :: Element -> Effect Unit

-- | 無いかもしれない要素
foreign import byIdN :: String -> Effect (Nullable Element)

-- ===== 保存してあった値を読む：型が合うものだけ使う =====

-- | 保存してあった値（無い・読めないときは Nothing）
storeGet :: String -> Effect (Maybe Json)
storeGet k = toMaybe <$> storeGetImpl k

-- | JSON の値が（有限の）数なら取り出す
asNumber :: Json -> Maybe Number
asNumber v
  | typeOf v == "number", isFinite (unsafeFromForeign v) = Just (unsafeFromForeign v)
  | otherwise = Nothing

-- | JSON の値が文字なら取り出す
asString :: Json -> Maybe String
asString v = if typeOf v == "string" then Just (unsafeFromForeign v) else Nothing

-- | JSON の値が真偽なら取り出す
asBool :: Json -> Maybe Boolean
asBool v = if typeOf v == "boolean" then Just (unsafeFromForeign v) else Nothing

-- | JSON の値が配列なら取り出す
asArray :: Json -> Maybe (Array Json)
asArray v = if isArray v then Just (unsafeFromForeign v) else Nothing

-- | 記録（オブジェクト）として見る。null は除く
asObject :: Json -> Maybe (O.Object Json)
asObject v = if typeOf v == "object" && not (isNull v) then Just (unsafeFromForeign v) else Nothing

-- | 記録の項目
field :: Json -> String -> Maybe Json
field v k = asObject v >>= O.lookup k

-- | 初期値の記録に、保存してあった値のうち同じ型の項目だけを重ねる（後から増えた項目は初期値のまま）
mergeTyped :: forall r. Record r -> Maybe Json -> Record r
mergeTyped def saved = case saved >>= asObject of
  Nothing -> def
  Just o -> unsafeCoerce (O.mapWithKey (pick o) (unsafeCoerce def :: O.Object Json))
  where
  pick o k d = case O.lookup k o of
    Just v | sameType v d -> v
    _ -> d
  sameType v d = typeOf v == typeOf d && (typeOf v /= "number" || isJust (asNumber v))

-- | 日時の表示（12/05 09:03 の形。端末の時刻で）
foreign import fmtDate :: Number -> String

-- ===== キャンバスに描く命令 =====

-- | 描く道具（Ctx。2D コンテキスト）、キャンバス、絵、グラデーション
foreign import data Ctx :: Type
foreign import data Canvas :: Type
foreign import data Image :: Type
foreign import data Gradient :: Type

-- | キャンバスの画素の倍率の上限（画面の倍率がこれより高くても、ここまでにする）
maxRatio :: Ref.Ref Number
maxRatio = unsafePerformEffect (Ref.new infinity)

-- | 上限を決める（起動のとき、絵を描く前に呼ぶ）
setMaxRatio :: Number -> Effect Unit
setMaxRatio r = Ref.write r maxRatio

-- | キャンバスの画素の倍率（画面の倍率と上限の小さいほう）
pixelRatio :: Effect Number
pixelRatio = min <$> devicePixelRatio <*> Ref.read maxRatio

-- Canvas 2D の命令そのまま（〜Impl）。引数をまとめて渡す形（EffectFnN）なのは、毎フレーム何度も呼ぶので、1つずつ渡すより速いため。
-- 使うのは、下の「PureScript から使う形」のほう
-- 塗り・線の設定（色・濃淡・太さ・角のつなぎ方・濃さ）
foreign import fillStyleImpl :: EffectFn2 Ctx String Unit
foreign import fillGradientImpl :: EffectFn2 Ctx Gradient Unit
foreign import strokeStyleImpl :: EffectFn2 Ctx String Unit
foreign import lineWidthImpl :: EffectFn2 Ctx Number Unit
foreign import lineJoinImpl :: EffectFn2 Ctx String Unit
foreign import alphaImpl :: EffectFn2 Ctx Number Unit
foreign import getAlphaImpl :: EffectFn1 Ctx Number
-- 四角：塗る・ふち・消す（左・上・幅・高さ）
foreign import fillRectImpl :: EffectFn5 Ctx Number Number Number Number Unit
foreign import strokeRectImpl :: EffectFn5 Ctx Number Number Number Number Unit
foreign import clearRectImpl :: EffectFn5 Ctx Number Number Number Number Unit
-- 道をつくって、塗る・線を引く（直線・曲線・丸・楕円・角の丸い四角）
foreign import beginPathImpl :: EffectFn1 Ctx Unit
foreign import moveToImpl :: EffectFn3 Ctx Number Number Unit
foreign import lineToImpl :: EffectFn3 Ctx Number Number Unit
foreign import quadImpl :: EffectFn5 Ctx Number Number Number Number Unit
foreign import arcImpl :: EffectFn4 Ctx Number Number Number Unit
foreign import ellipseImpl :: EffectFn6 Ctx Number Number Number Number Number Unit
foreign import roundRectImpl :: EffectFn6 Ctx Number Number Number Number Number Unit
foreign import fillImpl :: EffectFn1 Ctx Unit
foreign import strokeImpl :: EffectFn1 Ctx Unit
-- 設定と座標の覚え書き・戻し、座標の移動・拡大・回転
foreign import saveImpl :: EffectFn1 Ctx Unit
foreign import restoreImpl :: EffectFn1 Ctx Unit
foreign import translateImpl :: EffectFn3 Ctx Number Number Unit
foreign import scaleImpl :: EffectFn3 Ctx Number Number Unit
foreign import rotateImpl :: EffectFn2 Ctx Number Unit
-- 絵を写す（左・上・幅・高さ）、濃淡を作る（丸い・まっすぐ・途中の色）
foreign import drawImageImpl :: EffectFn6 Ctx Image Number Number Number Number Unit
foreign import radialImpl :: EffectFn7 Ctx Number Number Number Number Number Number Gradient
foreign import linearImpl :: EffectFn5 Ctx Number Number Number Number Gradient
foreign import addStopImpl :: EffectFn3 Gradient Number String Unit
-- 文字：字体、幅を測る、塗る・ふち、横と縦のそろえ方
foreign import fontImpl :: EffectFn2 Ctx String Unit
foreign import measureImpl :: EffectFn2 Ctx String Number
foreign import fillTextImpl :: EffectFn4 Ctx String Number Number Unit
foreign import strokeTextImpl :: EffectFn4 Ctx String Number Number Unit
foreign import textAlignImpl :: EffectFn2 Ctx String Unit
foreign import textBaselineImpl :: EffectFn2 Ctx String Unit
-- 画面の画素の倍率と、キャンバスの用意（大きさ合わせ・1マスの絵の作り置き用）
foreign import devicePixelRatio :: Effect Number
foreign import sizeCanvasImpl :: EffectFn5 Canvas Number Number Boolean Number Ctx
foreign import spriteImpl :: EffectFn2 Number Number { img :: Image, ctx :: Ctx }

-- ===== PureScript から使う形 =====

-- | 塗る色にする
fillStyle :: Ctx -> String -> Effect Unit
fillStyle = runEffectFn2 fillStyleImpl

-- | グラデーションで塗る色にする
fillGradient :: Ctx -> Gradient -> Effect Unit
fillGradient = runEffectFn2 fillGradientImpl

-- | 線の色にする
strokeStyle :: Ctx -> String -> Effect Unit
strokeStyle = runEffectFn2 strokeStyleImpl

-- | 線の太さにする
lineWidth :: Ctx -> Number -> Effect Unit
lineWidth = runEffectFn2 lineWidthImpl

-- | 線の角の形（round など）にする
lineJoin :: Ctx -> String -> Effect Unit
lineJoin = runEffectFn2 lineJoinImpl

-- | 透明度（0〜1）にする
alpha :: Ctx -> Number -> Effect Unit
alpha = runEffectFn2 alphaImpl

-- | いまの透明度を読む
getAlpha :: Ctx -> Effect Number
getAlpha = runEffectFn1 getAlphaImpl

-- | 四角を塗る（x y 幅 高さ）
fillRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
fillRect = runEffectFn5 fillRectImpl

-- | 四角の枠線を描く
strokeRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
strokeRect = runEffectFn5 strokeRectImpl

-- | 四角の範囲を消す
clearRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
clearRect = runEffectFn5 clearRectImpl

-- | 新しい経路を始める
beginPath :: Ctx -> Effect Unit
beginPath = runEffectFn1 beginPathImpl

-- | 経路のペンを移す
moveTo :: Ctx -> Number -> Number -> Effect Unit
moveTo = runEffectFn3 moveToImpl

-- | 経路を直線でのばす
lineTo :: Ctx -> Number -> Number -> Effect Unit
lineTo = runEffectFn3 lineToImpl

-- | 経路を2次曲線でのばす
quadTo :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
quadTo = runEffectFn5 quadImpl

-- | 円の経路を作る（中心・半径）
circle :: Ctx -> Number -> Number -> Number -> Effect Unit
circle = runEffectFn4 arcImpl

-- | だ円の経路を作る（中心・半径2つ・傾き）
ellipse :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
ellipse = runEffectFn6 ellipseImpl

-- | 角丸の四角の経路を作る（roundRect のないブラウザでは角の丸みなし）
roundRect :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
roundRect = runEffectFn6 roundRectImpl

-- | 経路を塗る
fill :: Ctx -> Effect Unit
fill = runEffectFn1 fillImpl

-- | 経路の線を描く
stroke :: Ctx -> Effect Unit
stroke = runEffectFn1 strokeImpl

-- | 描き方の設定を保存する
save :: Ctx -> Effect Unit
save = runEffectFn1 saveImpl

-- | 保存した描き方の設定に戻す
restore :: Ctx -> Effect Unit
restore = runEffectFn1 restoreImpl

-- | 原点を動かす
translate :: Ctx -> Number -> Number -> Effect Unit
translate = runEffectFn3 translateImpl

-- | 拡大・縮小する
scale :: Ctx -> Number -> Number -> Effect Unit
scale = runEffectFn3 scaleImpl

-- | 回転する（ラジアン）
rotate :: Ctx -> Number -> Effect Unit
rotate = runEffectFn2 rotateImpl

-- | 絵（作り置き）を (x, y) に、幅・高さを指定して写す
drawImage :: Ctx -> Image -> Number -> Number -> Number -> Number -> Effect Unit
drawImage = runEffectFn6 drawImageImpl

-- | 円形のグラデーションを作る
radialGradient :: Ctx -> Number -> Number -> Number -> Number -> Number -> Number -> Effect Gradient
radialGradient = runEffectFn7 radialImpl

-- | 直線のグラデーションを作る
linearGradient :: Ctx -> Number -> Number -> Number -> Number -> Effect Gradient
linearGradient = runEffectFn5 linearImpl

-- | グラデーションの色の位置を足す（0〜1）
addStop :: Gradient -> Number -> String -> Effect Unit
addStop = runEffectFn3 addStopImpl

-- | 文字の書体・大きさにする（速さより字の形の正確さを優先する指定も、同時に入れる）
font :: Ctx -> String -> Effect Unit
font = runEffectFn2 fontImpl

-- | 文字の幅を測る
measure :: Ctx -> String -> Effect Number
measure = runEffectFn2 measureImpl

-- | 文字を塗って描く
fillText :: Ctx -> String -> Number -> Number -> Effect Unit
fillText = runEffectFn4 fillTextImpl

-- | 文字の縁取りを描く
strokeText :: Ctx -> String -> Number -> Number -> Effect Unit
strokeText = runEffectFn4 strokeTextImpl

-- | 文字の左右の基準にする
textAlign :: Ctx -> String -> Effect Unit
textAlign = runEffectFn2 textAlignImpl

-- | 文字の上下の基準にする
textBaseline :: Ctx -> String -> Effect Unit
textBaseline = runEffectFn2 textBaselineImpl

-- | キャンバスを画素の倍率に合わせた大きさにして、描く道具を返す
sizeCanvas :: Canvas -> Number -> Number -> Effect Ctx
sizeCanvas cv w h = pixelRatio >>= runEffectFn5 sizeCanvasImpl cv w h false

-- | 盤面用：毎回全体を塗るので不透明にする（そのキャンバスで最初に呼んだときだけ効く）
sizeOpaque :: Canvas -> Number -> Number -> Effect Ctx
sizeOpaque cv w h = pixelRatio >>= runEffectFn5 sizeCanvasImpl cv w h true

-- | ブロック1マスの絵を作り置きする、画面に出さない正方形のキャンバス（s：表示の大きさ、d：画素の倍率）
sprite :: Number -> Number -> Effect { img :: Image, ctx :: Ctx }
sprite = runEffectFn2 spriteImpl

-- | 太い丸文字（字体は Blk.Data.Look の fontFamily）の指定
roundedFont :: Number -> String
roundedFont px = "800 " <> show px <> "px " <> fontFamily

-- 盤面の作り置き用のキャンバスと、それを写す（下の layer・paste）
foreign import layerImpl :: EffectFn3 Number Number Number { img :: Image, ctx :: Ctx }
foreign import pasteImpl :: EffectFn2 Ctx Image Unit

-- | 画面に出さないキャンバス（表示の大きさ w×h。画素の並びは sizeCanvas と同じ）
layer :: Number -> Number -> Effect { img :: Image, ctx :: Ctx }
layer w h = pixelRatio >>= runEffectFn3 layerImpl w h

-- | 作り置きを今の位置にそのまま写す
paste :: Ctx -> Image -> Effect Unit
paste = runEffectFn2 pasteImpl

-- 下の toBitmap から使う
foreign import toBitmapImpl :: EffectFn2 Image (Image -> Effect Unit) Unit

-- | 絵を ImageBitmap にして、できたら渡す（Firefox ではキャンバスから写すより軽いことがある）
toBitmap :: Image -> (Image -> Effect Unit) -> Effect Unit
toBitmap = runEffectFn2 toBitmapImpl

-- ===== ワーカー =====

-- | 裏で動くワーカー
foreign import data Worker :: Type

-- | AI・学習のワーカーを作る（使えない環境では null）
foreign import newWorker :: String -> Effect (Nullable Worker)

-- | AI のワーカーと、学習のワーカー（ファイルは build.mjs が dist/ に作る）
newAiWorker :: Effect (Nullable Worker)
newAiWorker = newWorker "aiworker.js"

-- | 学習のワーカーを作る
newTrainWorker :: Effect (Nullable Worker)
newTrainWorker = newWorker "trainworker.js"

-- | ワーカーを止める
foreign import terminate :: Worker -> Effect Unit

-- | AI のワーカーへの問い合わせ（番号と中身）と、返事の受け取り（失敗したら onErr）
foreign import postAsk :: forall req. Worker -> Int -> req -> Effect Unit
foreign import onAnswer :: forall res. Worker -> (Int -> res -> Effect Unit) -> Effect Unit -> Effect Unit

-- | 学習のワーカーへの命令と、知らせの受け取り（ワーカーを読み込めなかったり、中でエラーが起きたりしたら onErr）
foreign import postMsg :: forall a. Worker -> a -> Effect Unit
foreign import onMsg :: forall a. Worker -> (a -> Effect Unit) -> Effect Unit -> Effect Unit

-- | AI のワーカーの中：問い合わせを受け取り、答えを返す
foreign import onAsk :: forall req. (Int -> req -> Effect Unit) -> Effect Unit
foreign import answer :: forall res. Int -> res -> Effect Unit

-- | 学習のワーカーの中：命令を受け取り、知らせを送る。later は少しあとにもう一度呼ぶ
foreign import onCommand :: forall a. (a -> Effect Unit) -> Effect Unit
foreign import postToPage :: forall a. a -> Effect Unit
foreign import later :: Effect Unit -> Effect Unit

-- ===== 画面の点灯・ファイル・クリップボード =====

-- | ファイルの中身などのバイトの並び
foreign import data Bytes :: Type

-- | 画面を消さない（使えない環境では何もしない）
foreign import setWake :: Boolean -> Effect Unit
-- | 使える処理の数（分からなければ 0）
foreign import cores :: Effect Int
-- | 値を JSON の文字にする・JSON の文字を読む（読めなければ null）
foreign import stringify :: forall a. a -> String
foreign import parseJson :: String -> Nullable Json
-- | 同じ中身かを比べるための文字（名前の順をそろえた JSON）
foreign import canon :: forall a. a -> String
-- | 同じ名前の鍵を、この端末のタブの間（同じタブの中も）で1つだけ持つ。取れたら k を呼ぶ（k は終わったら、渡された「返す」を呼ぶ）。
-- | 持たれているとき、2つめの値が true なら返るまで待ち、false なら何もしない。鍵の仕組みが無いブラウザでは、そのまま呼ぶ
foreign import withLock :: String -> Boolean -> (Effect Unit -> Effect Unit) -> Effect Unit
-- | UTF-8 のバイト列を文字にする
foreign import decodeText :: Bytes -> String
-- | 通信して、返事の番号（つながらなければ 0）と文字を受け取る。body が空なら送らない
foreign import request
  :: { method :: String, url :: String, headers :: Object String, body :: String, ms :: Int }
  -> (Int -> String -> Effect Unit)
  -> Effect Unit
-- | ページを読み込み直す
foreign import reload :: Effect Unit

-- | 書き出すファイル名に付ける日時（fmtDate の「月/日 時:分」を詰めたもの。例 1224-1530）
fileStamp :: Number -> String
fileStamp t = rep "/" "" (rep ":" "" (rep " " "-" (fmtDate t)))

-- | HTML に入れる文字（保存した重みの名前や成績の文など）の記号を、タグと見なされない形にする
esc :: String -> String
esc = rep "&" "&amp;" >>> rep "<" "&lt;" >>> rep ">" "&gt;" >>> rep "\"" "&quot;"

-- | 文字 a をすべて b に置き換える
rep :: String -> String -> String -> String
rep a b = replaceAll (Pattern a) (Replacement b)

-- | ファイル名と中身を渡して、ダウンロードさせる（最初の数は、後片付けまでの待ち時間 ms）
foreign import downloadText :: Int -> String -> String -> Effect Unit
-- | downloadText の、バイト列（safetensors）を書き出すもの
foreign import downloadBytes :: Int -> String -> Bytes -> Effect Unit
-- | クリップボードにコピーして、できたかを渡す（分かるのは、少しあとになることがある）
foreign import copyText :: String -> (Boolean -> Effect Unit) -> Effect Unit
-- | ファイルを選んで、名前と中身を渡す（accept：選べるものの一覧。HTML の accept と同じ書き方）
foreign import pickBytes :: String -> (String -> Bytes -> Effect Unit) -> Effect Unit
