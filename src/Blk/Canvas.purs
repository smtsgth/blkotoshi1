-- | キャンバスに描く命令（ブラウザの描画機能の薄い包み）
module Blk.Canvas where

import Prelude

import Effect (Effect)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3, EffectFn4, EffectFn5, EffectFn6, EffectFn7, runEffectFn1, runEffectFn2, runEffectFn3, runEffectFn4, runEffectFn5, runEffectFn6, runEffectFn7)

foreign import data Ctx :: Type
foreign import data Canvas :: Type
foreign import data Image :: Type
foreign import data Gradient :: Type

-- | キャンバスの画素の倍率の上限（画面の倍率がこれより高くても、ここまでにする）
maxRatio :: Ref.Ref Number
maxRatio = unsafePerformEffect (Ref.new 100.0)

-- | 上限を決める（起動のとき、絵を描く前に呼ぶ）
setMaxRatio :: Number -> Effect Unit
setMaxRatio r = Ref.write r maxRatio

-- | キャンバスの画素の倍率（画面の倍率と上限の小さいほう）
pixelRatio :: Effect Number
pixelRatio = min <$> devicePixelRatio <*> Ref.read maxRatio

foreign import fillStyleImpl :: EffectFn2 Ctx String Unit
foreign import fillGradientImpl :: EffectFn2 Ctx Gradient Unit
foreign import strokeStyleImpl :: EffectFn2 Ctx String Unit
foreign import lineWidthImpl :: EffectFn2 Ctx Number Unit
foreign import lineJoinImpl :: EffectFn2 Ctx String Unit
foreign import alphaImpl :: EffectFn2 Ctx Number Unit
foreign import getAlphaImpl :: EffectFn1 Ctx Number
foreign import fillRectImpl :: EffectFn5 Ctx Number Number Number Number Unit
foreign import strokeRectImpl :: EffectFn5 Ctx Number Number Number Number Unit
foreign import clearRectImpl :: EffectFn5 Ctx Number Number Number Number Unit
foreign import beginPathImpl :: EffectFn1 Ctx Unit
foreign import moveToImpl :: EffectFn3 Ctx Number Number Unit
foreign import lineToImpl :: EffectFn3 Ctx Number Number Unit
foreign import quadImpl :: EffectFn5 Ctx Number Number Number Number Unit
foreign import arcImpl :: EffectFn4 Ctx Number Number Number Unit
foreign import ellipseImpl :: EffectFn6 Ctx Number Number Number Number Number Unit
foreign import roundRectImpl :: EffectFn6 Ctx Number Number Number Number Number Unit
foreign import fillImpl :: EffectFn1 Ctx Unit
foreign import strokeImpl :: EffectFn1 Ctx Unit
foreign import saveImpl :: EffectFn1 Ctx Unit
foreign import restoreImpl :: EffectFn1 Ctx Unit
foreign import translateImpl :: EffectFn3 Ctx Number Number Unit
foreign import scaleImpl :: EffectFn3 Ctx Number Number Unit
foreign import rotateImpl :: EffectFn2 Ctx Number Unit
foreign import drawImageImpl :: EffectFn6 Ctx Image Number Number Number Number Unit
foreign import radialImpl :: EffectFn7 Ctx Number Number Number Number Number Number Gradient
foreign import linearImpl :: EffectFn5 Ctx Number Number Number Number Gradient
foreign import addStopImpl :: EffectFn3 Gradient Number String Unit
foreign import fontImpl :: EffectFn2 Ctx String Unit
foreign import measureImpl :: EffectFn2 Ctx String Number
foreign import fillTextImpl :: EffectFn4 Ctx String Number Number Unit
foreign import strokeTextImpl :: EffectFn4 Ctx String Number Number Unit
foreign import textAlignImpl :: EffectFn2 Ctx String Unit
foreign import textBaselineImpl :: EffectFn2 Ctx String Unit
foreign import devicePixelRatio :: Effect Number
foreign import sizeCanvasImpl :: EffectFn5 Canvas Number Number Boolean Number Ctx
foreign import spriteImpl :: EffectFn2 Number Number { img :: Image, ctx :: Ctx }

-- ===== PureScript から使う形 =====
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

-- | 文字の書体・大きさにする（文字を滑らかに描く設定も同時に入れる）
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

-- | 太い丸文字（M PLUS Rounded 1c）の指定
roundedFont :: Number -> String
roundedFont px = "800 " <> show px <> "px \"M PLUS Rounded 1c\", system-ui, sans-serif"

foreign import lineCapImpl :: EffectFn2 Ctx String Unit

-- | 線の端の形にする
lineCap :: Ctx -> String -> Effect Unit
lineCap = runEffectFn2 lineCapImpl


foreign import layerImpl :: EffectFn3 Number Number Number { img :: Image, ctx :: Ctx }
foreign import pasteImpl :: EffectFn2 Ctx Image Unit

-- | 画面に出さないキャンバス（表示の大きさ w×h。画素の並びは sizeCanvas と同じ）
layer :: Number -> Number -> Effect { img :: Image, ctx :: Ctx }
layer w h = pixelRatio >>= runEffectFn3 layerImpl w h

-- | 作り置きを今の位置にそのまま写す
paste :: Ctx -> Image -> Effect Unit
paste = runEffectFn2 pasteImpl

foreign import toBitmapImpl :: EffectFn2 Image (Image -> Effect Unit) Unit

-- | 絵を ImageBitmap にして、できたら渡す（Firefox ではキャンバスから写すより軽いことがある）
toBitmap :: Image -> (Image -> Effect Unit) -> Effect Unit
toBitmap = runEffectFn2 toBitmapImpl
