-- | Web Audio を PureScript から使うための薄い橋渡し。音の組み立ては Blk.Sound
module Blk.Audio where

import Prelude

import Data.Nullable (Nullable)
import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3, EffectFn4, runEffectFn1, runEffectFn2, runEffectFn3, runEffectFn4)

foreign import data Ctx :: Type
foreign import data Node :: Type
foreign import data Param :: Type
foreign import data Buffer :: Type
foreign import data Timer :: Type

foreign import newContextImpl :: Effect (Nullable Ctx)
foreign import stateImpl :: EffectFn1 Ctx String
foreign import nowImpl :: EffectFn1 Ctx Number
foreign import resumeImpl :: EffectFn1 Ctx Unit
foreign import suspendImpl :: EffectFn1 Ctx Unit
foreign import sampleRate :: Ctx -> Number
foreign import destination :: Ctx -> Node
foreign import compressorImpl :: EffectFn1 Ctx Node
foreign import gainImpl :: EffectFn1 Ctx Node
foreign import oscImpl :: EffectFn2 Ctx String Node
foreign import filterImpl :: EffectFn4 Ctx String Number Number Node
foreign import sourceImpl :: EffectFn2 Ctx Buffer Node
foreign import convolverImpl :: EffectFn2 Ctx Buffer Node
foreign import connectImpl :: EffectFn2 Node Node Unit
foreign import gainParam :: Node -> Param
foreign import freqParam :: Node -> Param
foreign import detuneParam :: Node -> Param
foreign import setValueImpl :: EffectFn2 Param Number Unit
foreign import setAtImpl :: EffectFn3 Param Number Number Unit
foreign import linearToImpl :: EffectFn3 Param Number Number Unit
foreign import expToImpl :: EffectFn3 Param Number Number Unit
foreign import targetAtImpl :: EffectFn4 Param Number Number Number Unit
foreign import startStopImpl :: EffectFn3 Node Number Number Unit
foreign import impulseImpl :: EffectFn2 Ctx Number Buffer
foreign import noiseImpl :: EffectFn1 Ctx Buffer
foreign import setIntervalImpl :: EffectFn2 Int (Effect Unit) Timer
foreign import clearIntervalImpl :: EffectFn1 Timer Unit
-- | 32ビットの掛け算（Math.imul）
foreign import imul :: Int -> Int -> Int

newContext :: Effect (Nullable Ctx)
newContext = newContextImpl

state :: Ctx -> Effect String
state = runEffectFn1 stateImpl

now :: Ctx -> Effect Number
now = runEffectFn1 nowImpl

resume :: Ctx -> Effect Unit
resume = runEffectFn1 resumeImpl

suspend :: Ctx -> Effect Unit
suspend = runEffectFn1 suspendImpl

compressor :: Ctx -> Effect Node
compressor = runEffectFn1 compressorImpl

gain :: Ctx -> Effect Node
gain = runEffectFn1 gainImpl

osc :: Ctx -> String -> Effect Node
osc = runEffectFn2 oscImpl

filter :: Ctx -> String -> Number -> Number -> Effect Node
filter = runEffectFn4 filterImpl

source :: Ctx -> Buffer -> Effect Node
source = runEffectFn2 sourceImpl

convolver :: Ctx -> Buffer -> Effect Node
convolver = runEffectFn2 convolverImpl

connect :: Node -> Node -> Effect Unit
connect = runEffectFn2 connectImpl

setValue :: Param -> Number -> Effect Unit
setValue = runEffectFn2 setValueImpl

setAt :: Param -> Number -> Number -> Effect Unit
setAt = runEffectFn3 setAtImpl

linearTo :: Param -> Number -> Number -> Effect Unit
linearTo = runEffectFn3 linearToImpl

expTo :: Param -> Number -> Number -> Effect Unit
expTo = runEffectFn3 expToImpl

targetAt :: Param -> Number -> Number -> Number -> Effect Unit
targetAt = runEffectFn4 targetAtImpl

startStop :: Node -> Number -> Number -> Effect Unit
startStop = runEffectFn3 startStopImpl

impulse :: Ctx -> Number -> Effect Buffer
impulse = runEffectFn2 impulseImpl

noise :: Ctx -> Effect Buffer
noise = runEffectFn1 noiseImpl

setInterval :: Int -> Effect Unit -> Effect Timer
setInterval = runEffectFn2 setIntervalImpl

clearInterval :: Timer -> Effect Unit
clearInterval = runEffectFn1 clearIntervalImpl
