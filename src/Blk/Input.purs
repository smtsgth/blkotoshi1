-- | 入力だけを扱う：ボタン・盤面のタッチ・キーボードを「操作名」に変えて act に渡す。
-- | くり返しの間隔・スワイプの距離・キーの表は Blk.Data.Ui にある
module Blk.Input
  ( Controls
  , bindControls
  ) where

import Prelude

import Blk.Data.Ui (holdRepeat, keys, pauseKeys, repeats, swipe)
import Blk.Dom as D
import Data.Array as A
import Data.Foldable (for_, lookup)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (toMaybe)
import Data.Number (abs)
import Effect (Effect)
import Effect.Ref as Ref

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
-- |   すぐ離して、最後に1段下げた所からさらに下へ離れていれば一気に落下、上へずらすと HOLD（1回のタッチで1回）。距離と時間は swipe のとおり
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
