-- | JavaScript の画面側から使うための窓口。
-- | Maybe や Event を、JavaScript で扱いやすい形（null と、kind つきの記録）に直して渡す
module Blk.EngineJs
  ( JsEvent
  , JsStep
  , newGameJs
  , moveJs
  , rotateJs
  , holdJs
  , softDropJs
  , hardDropJs
  , updateJs
  , receiveJs
  , speedJs
  , pendingJs
  , pendingReadyJs
  , ghostYJs
  , holdPreviewJs
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Nullable (Nullable, null, toNullable)
import Blk.Engine (Cfg, Event(..), Game, LockInfo, Step)
import Blk.Engine as E

type JsEvent = { kind :: String, n :: Int, info :: Nullable LockInfo }

type JsStep = { game :: Game, events :: Array JsEvent }

toJs :: Event -> JsEvent
toJs = case _ of
  Locked info -> { kind: "lock", n: info.cleared, info: toNullable (Just info) }
  Attack n -> { kind: "attack", n, info: null }
  Cleared n -> { kind: "clear", n, info: null }
  Garbage n -> { kind: "garbage", n, info: null }
  LevelUp n -> { kind: "level", n, info: null }

stepJs :: Step -> JsStep
stepJs s = { game: s.game, events: map toJs s.events }

newGameJs :: Cfg -> Int -> Game
newGameJs = E.newGame

moveJs :: Int -> Game -> Nullable Game
moveJs dx g = toNullable (E.move dx g)

rotateJs :: Game -> Nullable Game
rotateJs g = toNullable (E.rotate g)

holdJs :: Int -> Game -> Nullable Game
holdJs slot g = toNullable (E.hold slot g)

softDropJs :: Game -> JsStep
softDropJs = stepJs <<< E.softDrop

hardDropJs :: Game -> JsStep
hardDropJs = stepJs <<< E.hardDrop

updateJs :: Number -> Game -> JsStep
updateJs dt = stepJs <<< E.update dt

receiveJs :: Int -> Game -> Game
receiveJs = E.receive

speedJs :: Game -> Number
speedJs = E.speed

pendingJs :: Game -> Int
pendingJs = E.pending

pendingReadyJs :: Game -> Int
pendingReadyJs = E.pendingReady

ghostYJs :: Game -> Int
ghostYJs = E.ghostY

holdPreviewJs :: Game -> { kind :: String, rest :: Array String }
holdPreviewJs = E.holdPreview
