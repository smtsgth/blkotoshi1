-- | 入力だけを扱う：ボタン・盤面のタッチ・キーボードを「操作名」に変えて act に渡す
module Blk.Input
  ( Controls
  , repeats
  , keys
  , bindControls
  ) where

import Prelude

import Blk.Dom as D
import Data.Array as A
import Data.Foldable (for_, lookup)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (toMaybe)
import Data.Number (abs)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref as Ref

-- | ボタンの押しっぱなし：最初の待ち時間と、くり返しの間隔(ms)
holdRepeat :: { delay :: Int, every :: Int }
holdRepeat = { delay: 170, every: 55 }

-- | 盤面のスワイプ：1回動かすのに要る距離は1マス（最低 minStep px）。下へは、その down 倍、上へ（HOLD）は up 倍。
-- | flickMs 以内に下へ flickPx より大きくはらうと、一気に落とす
swipe :: { minStep :: Number, down :: Number, up :: Number, flickMs :: Number, flickPx :: Number }
swipe = { minStep: 18.0, down: 1.2, up: 1.5, flickMs: 220.0, flickPx: 40.0 }

-- | 一時停止のキー
pauseKeys :: Array String
pauseKeys = [ "p", "Escape" ]

-- | 押しっぱなしで続けて動く操作（回転・落下・HOLD は押しっぱなしでは続かない）
repeats :: Array String
repeats = [ "left", "right", "down" ]

-- | キーボード（パソコンで確かめるとき用）
keys :: Array (Tuple String String)
keys =
  [ Tuple "ArrowLeft" "left", Tuple "ArrowRight" "right", Tuple "ArrowDown" "down", Tuple "ArrowUp" "rotate"
  , Tuple "x" "rotate", Tuple "z" "rotateLeft", Tuple " " "drop", Tuple "c" "hold", Tuple "Shift" "hold"
  ]

-- | active：キーをゲームに使ってよいか（メニューが開いている間は使わない）
type Controls =
  { buttons :: Array D.Element
  , surface :: D.Element
  , cellSize :: Effect Number
  , act :: String -> Effect Unit
  , pause :: Effect Unit
  , active :: Effect Boolean
  }

-- | 入力を結びつける。操作は文字（left・right・down・rotate（右回り）・rotateLeft（左回り）・drop・hold）にして、c.act に渡す。
-- | ①ボタン：押した瞬間に1回、続けて押していれば holdRepeat のとおりにくり返す
-- | ②盤面のタッチ：動かさずに離せば回転（盤面の左半分は左回り、右半分は右回り）、横に1マス以上ずらすたびに移動、下にずらすと1段下げ、
-- |   さっと下へはらうと一気に落下、上へずらすと HOLD（1回のタッチで1回）。距離と時間は swipe のとおり
-- | ③キーボード：keys の表のとおり。pauseKeys は一時停止
bindControls :: Controls -> Effect Unit
bindControls c = do
  -- ボタン：押しっぱなしで連続入力
  for_ c.buttons \b -> do
    a <- fromMaybe "" <<< toMaybe <$> D.getData b "act"
    t1 <- Ref.new Nothing
    t2 <- Ref.new Nothing
    let
      stop = do
        Ref.read t1 >>= for_ <@> D.clearTimeout_
        Ref.read t2 >>= for_ <@> D.clearInterval_
        D.toggleClass b "hold" false
    D.on b "pointerdown" \e -> do
      D.preventDefault e
      D.toggleClass b "hold" true
      c.act a
      when (A.elem a repeats) do
        t <- D.setTimeout_ holdRepeat.delay do
          i <- D.setInterval_ holdRepeat.every (c.act a)
          Ref.write (Just i) t2
        Ref.write (Just t) t1
    for_ [ "pointerup", "pointerleave", "pointercancel" ] \ev -> D.on b ev \_ -> stop
    D.on b "contextmenu" D.preventDefault

  -- 盤面：タップで回転（左半分は左回り・右半分は右回り）、左右スワイプで移動、下スワイプで落下、素早く下へはらうと一気に落下、上スワイプでHOLD
  st <- Ref.new { sx: Nothing, sy: 0.0, moved: false, held: false, t0: 0.0 }
  D.on c.surface "pointerdown" \e -> do
    now <- D.dateNow
    Ref.write { sx: Just (D.clientX e), sy: D.clientY e, moved: false, held: false, t0: now } st
  D.on c.surface "pointermove" \e -> do
    s <- Ref.read st
    for_ s.sx \sx -> do
      cell <- c.cellSize
      let
        dx = D.clientX e - sx
        dy = D.clientY e - s.sy
        step = max cell swipe.minStep
      if abs dx >= step then do
        c.act (if dx > 0.0 then "right" else "left")
        Ref.modify_ (_ { sx = Just (D.clientX e), moved = true }) st
      else if dy >= step * swipe.down && abs dy > abs dx then do
        c.act "down"
        Ref.modify_ (_ { sy = D.clientY e, moved = true }) st
      else when (dy <= -step * swipe.up && abs dy > abs dx && not s.held) do
        c.act "hold"
        Ref.modify_ (_ { held = true, moved = true }) st
  D.on c.surface "pointerup" \e -> do
    s <- Ref.read st
    for_ s.sx \sx -> do
      now <- D.dateNow
      let fast = now - s.t0 < swipe.flickMs
      if not s.moved then do
        r <- D.rect c.surface
        c.act (if sx < r.left + r.width / 2.0 then "rotateLeft" else "rotate")
      else when (fast && D.clientY e - s.sy > swipe.flickPx) (c.act "drop")
      Ref.modify_ (_ { sx = Nothing }) st
  D.on c.surface "pointercancel" \_ -> Ref.modify_ (_ { sx = Nothing }) st

  -- キーボード
  D.onDoc "keydown" \e -> do
    let k = D.key e
    ok <- c.active
    case lookup k keys of
      Just a | ok -> D.preventDefault e *> c.act a
      _ -> when (A.elem k pauseKeys) c.pause
