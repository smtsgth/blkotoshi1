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
foreign import setShownImpl :: EffectFn2 Canvas Boolean Unit
foreign import spriteImpl :: EffectFn2 Number Number { img :: Image, ctx :: Ctx }

-- ===== PureScript から使う形 =====
fillStyle :: Ctx -> String -> Effect Unit
fillStyle = runEffectFn2 fillStyleImpl

fillGradient :: Ctx -> Gradient -> Effect Unit
fillGradient = runEffectFn2 fillGradientImpl

strokeStyle :: Ctx -> String -> Effect Unit
strokeStyle = runEffectFn2 strokeStyleImpl

lineWidth :: Ctx -> Number -> Effect Unit
lineWidth = runEffectFn2 lineWidthImpl

lineJoin :: Ctx -> String -> Effect Unit
lineJoin = runEffectFn2 lineJoinImpl

alpha :: Ctx -> Number -> Effect Unit
alpha = runEffectFn2 alphaImpl

getAlpha :: Ctx -> Effect Number
getAlpha = runEffectFn1 getAlphaImpl

fillRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
fillRect = runEffectFn5 fillRectImpl

strokeRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
strokeRect = runEffectFn5 strokeRectImpl

clearRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
clearRect = runEffectFn5 clearRectImpl

beginPath :: Ctx -> Effect Unit
beginPath = runEffectFn1 beginPathImpl

moveTo :: Ctx -> Number -> Number -> Effect Unit
moveTo = runEffectFn3 moveToImpl

lineTo :: Ctx -> Number -> Number -> Effect Unit
lineTo = runEffectFn3 lineToImpl

quadTo :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
quadTo = runEffectFn5 quadImpl

circle :: Ctx -> Number -> Number -> Number -> Effect Unit
circle = runEffectFn4 arcImpl

ellipse :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
ellipse = runEffectFn6 ellipseImpl

roundRect :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
roundRect = runEffectFn6 roundRectImpl

fill :: Ctx -> Effect Unit
fill = runEffectFn1 fillImpl

stroke :: Ctx -> Effect Unit
stroke = runEffectFn1 strokeImpl

save :: Ctx -> Effect Unit
save = runEffectFn1 saveImpl

restore :: Ctx -> Effect Unit
restore = runEffectFn1 restoreImpl

translate :: Ctx -> Number -> Number -> Effect Unit
translate = runEffectFn3 translateImpl

scale :: Ctx -> Number -> Number -> Effect Unit
scale = runEffectFn3 scaleImpl

rotate :: Ctx -> Number -> Effect Unit
rotate = runEffectFn2 rotateImpl

drawImage :: Ctx -> Image -> Number -> Number -> Number -> Number -> Effect Unit
drawImage = runEffectFn6 drawImageImpl

radialGradient :: Ctx -> Number -> Number -> Number -> Number -> Number -> Number -> Effect Gradient
radialGradient = runEffectFn7 radialImpl

linearGradient :: Ctx -> Number -> Number -> Number -> Number -> Effect Gradient
linearGradient = runEffectFn5 linearImpl

addStop :: Gradient -> Number -> String -> Effect Unit
addStop = runEffectFn3 addStopImpl

font :: Ctx -> String -> Effect Unit
font = runEffectFn2 fontImpl

measure :: Ctx -> String -> Effect Number
measure = runEffectFn2 measureImpl

fillText :: Ctx -> String -> Number -> Number -> Effect Unit
fillText = runEffectFn4 fillTextImpl

strokeText :: Ctx -> String -> Number -> Number -> Effect Unit
strokeText = runEffectFn4 strokeTextImpl

textAlign :: Ctx -> String -> Effect Unit
textAlign = runEffectFn2 textAlignImpl

textBaseline :: Ctx -> String -> Effect Unit
textBaseline = runEffectFn2 textBaselineImpl

sizeCanvas :: Canvas -> Number -> Number -> Effect Ctx
sizeCanvas cv w h = pixelRatio >>= runEffectFn5 sizeCanvasImpl cv w h false

-- | 盤面用：毎回全体を塗るので不透明にする（そのキャンバスで最初に呼んだときだけ効く）
sizeOpaque :: Canvas -> Number -> Number -> Effect Ctx
sizeOpaque cv w h = pixelRatio >>= runEffectFn5 sizeCanvasImpl cv w h true

-- | 見せる・隠す
setShown :: Canvas -> Boolean -> Effect Unit
setShown = runEffectFn2 setShownImpl

sprite :: Number -> Number -> Effect { img :: Image, ctx :: Ctx }
sprite = runEffectFn2 spriteImpl

-- | 太い丸文字（M PLUS Rounded 1c）の指定
roundedFont :: Number -> String
roundedFont px = "800 " <> show px <> "px \"M PLUS Rounded 1c\", system-ui, sans-serif"

foreign import lineCapImpl :: EffectFn2 Ctx String Unit
foreign import fitWindowImpl :: EffectFn2 Canvas Number { ctx :: Ctx, w :: Number, h :: Number }

lineCap :: Ctx -> String -> Effect Unit
lineCap = runEffectFn2 lineCapImpl

-- | 画面全体に重ねるキャンバスを、窓の大きさに合わせる
fitWindow :: Canvas -> Effect { ctx :: Ctx, w :: Number, h :: Number }
fitWindow cv = pixelRatio >>= runEffectFn2 fitWindowImpl cv

foreign import layerImpl :: EffectFn3 Number Number Number { img :: Image, ctx :: Ctx }
foreign import pasteImpl :: EffectFn2 Ctx Image Unit

-- | 画面に出さないキャンバス（表示の大きさ w×h。画素の並びは sizeCanvas と同じ）
layer :: Number -> Number -> Effect { img :: Image, ctx :: Ctx }
layer w h = pixelRatio >>= runEffectFn3 layerImpl w h

-- | 作り置きを今の位置にそのまま写す
paste :: Ctx -> Image -> Effect Unit
paste = runEffectFn2 pasteImpl
