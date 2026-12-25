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
import Data.Int (floor, toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (toMaybe)
import Data.Number (abs)
import Effect (Effect)
import Effect.Ref as Ref

-- | piece：今落ちているブロックの番号（はらう途中で固定されて、次のブロックに変わったかを見分ける）
-- | active：キーをゲームに使ってよいか（メニューが開いている間は使わない）
type Controls =
  { buttons :: Array D.Element
  , surface :: D.Element
  , cellSize :: Effect Number
  , piece :: Effect Int
  , act :: String -> Effect Unit
  , pause :: Effect Unit
  , active :: Effect Boolean
  }

-- | 入力を結びつける。操作は文字（left・right・down・rotate（右回り）・rotateLeft（左回り）・drop・hold）にして、c.act に渡す。
-- | ①ボタン：押した瞬間に1回。repeats の操作は、押し続けていれば holdRepeat のとおりにくり返す
-- | ②盤面のタッチ：最後に触れた指（マウス）だけを追う。
-- |   動かさずに離せば回転（盤面の左半分は左回り、右半分は右回り）。指が1マス進むごとに移動、下へは1マスの swipe.down 倍で1段下げ、
-- |   下へ素早くはらうと一気に落下、上へずらすと HOLD（1回のタッチで1回）。距離と時間は swipe のとおり。
-- |   はらう途中でも1段下げは出るので、そこで固定されたら、次のブロックは下げも落としもしない
-- | ③キーボード：keys の表のとおり。押しっぱなしのくり返しは repeats の操作だけ。pauseKeys は一時停止（文字を打つ欄では効かない）
bindControls :: Controls -> Effect Unit
bindControls c = bindButtons c *> bindSurface c *> bindKeyboard c

-- | ボタン：押しっぱなしで連続入力
bindButtons :: Controls -> Effect Unit
bindButtons c = do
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
      stop -- 前の指のくり返しを止めてから始める（指2本で押すと、止められないくり返しが残った）
      D.toggleClass b "hold" true
      c.act a
      when (A.elem a repeats) do
        t <- D.setTimeout_ holdRepeat.delay do
          i <- D.setInterval_ holdRepeat.every (c.act a)
          Ref.write (Just i) t2
        Ref.write (Just t) t1
    for_ [ "pointerup", "pointerleave", "pointercancel" ] \ev -> D.on b ev \_ -> stop
    D.on b "contextmenu" D.preventDefault

-- | 盤面：タップで回転（左半分は左回り・右半分は右回り）、左右スワイプで移動、下スワイプで落下、素早く下へはらうと一気に落下、上スワイプでHOLD
bindSurface :: Controls -> Effect Unit
bindSurface c = do
  -- id：追っている指。sx・sy：次の1歩を測り始める所。x0・y0・t0・piece：触れた所・時刻と、そのとき落ちていたブロック
  st <- Ref.new { id: 0, sx: Nothing, sy: 0.0, x0: 0.0, y0: 0.0, t0: 0.0, piece: 0, moved: false, held: false }
  let
    -- 追っている指のときだけ f をする（置いたままの指のわずかな動きで、ブロックが横に動いていた）
    tracked e f = do
      s <- Ref.read st
      when (D.pointerId e == s.id) (for_ s.sx (f s))
    release = Ref.modify_ (_ { sx = Nothing }) st
  D.on c.surface "pointerdown" \e -> do
    now <- D.dateNow
    piece <- c.piece
    let x = D.clientX e
    let y = D.clientY e
    Ref.write { id: D.pointerId e, sx: Just x, sy: y, x0: x, y0: y, t0: now, piece, moved: false, held: false } st
  D.on c.surface "pointermove" \e -> tracked e \s sx ->
    -- マウスを盤面の外で離すと pointerup が来ないので、押していないのに動いたら、そこで終わりにする
    if D.pointerType e == "mouse" && D.buttons e == 0 then release
    else do
      cell <- c.cellSize
      let
        x = D.clientX e
        y = D.clientY e
        dx = x - sx
        dy = y - s.sy
        step = max cell swipe.minStep
        down = step * swipe.down
      -- 1歩動いたら、もう一方の向きはそこから測り直す（指の向きがぶれても、横の移動中に HOLD や下げ、
      -- 下げている間に横の移動にならないように）。余りは次の1歩に残す（速くなぞっても、指の分だけ動くように）
      if dy >= down && dy > abs dx then do
        let n = floor (dy / down)
        for_ (A.range 1 n) \_ -> do
          -- 触れてすぐ（はらっている途中かもしれない）は、固定されて次のブロックになっていたら下げない
          now <- D.dateNow
          piece <- c.piece
          when (now - s.t0 >= swipe.flickMs || piece == s.piece) (c.act "down")
        Ref.modify_ (_ { sx = Just x, sy = s.sy + toNumber n * down, moved = true }) st
      else if dy <= -step * swipe.up && abs dy > abs dx && not s.held then do
        c.act "hold"
        Ref.modify_ (_ { sx = Just x, held = true, moved = true }) st
      else when (abs dx >= step) do
        let n = floor (abs dx / step)
        for_ (A.range 1 n) \_ -> c.act (if dx > 0.0 then "right" else "left")
        Ref.modify_ (_ { sx = Just (sx + (if dx > 0.0 then step else -step) * toNumber n), sy = y, moved = true }) st
  D.on c.surface "pointerup" \e -> tracked e \s _ -> do
    now <- D.dateNow
    let
      dx = D.clientX e - s.x0
      dy = D.clientY e - s.y0
      -- はらい：すぐ離し、触れた所から下へ（横より縦に大きく）離れている。
      -- 1段下げた所（sy）から測ると、下げながらはらったぶんが引かれて、ほとんど当たらない
      flick = now - s.t0 < swipe.flickMs && dy > swipe.flickPx && dy > abs dx
    if flick then do
      piece <- c.piece
      when (piece == s.piece) (c.act "drop")
    else when (not s.moved) do
      r <- D.rect c.surface
      c.act (if s.x0 < r.left + r.width / 2.0 then "rotateLeft" else "rotate")
    release
  D.on c.surface "pointercancel" \e -> tracked e \_ _ -> release

-- | キーボード
bindKeyboard :: Controls -> Effect Unit
bindKeyboard c = do
  D.onDoc "keydown" \e -> do
    let k = D.key e
    ok <- c.active
    case lookup k keys of
      -- 押しっぱなしのくり返しは、続けて動く操作だけに使う（Space を押し続けると、何個も落ちていた）
      Just a | ok -> D.preventDefault e *> unless (D.keyRepeat e && not (A.elem a repeats)) (c.act a)
      _ -> do
        -- 名前などを打っている欄では、p で再開しない
        typing <- D.matches (D.target e) "input[type=text], textarea"
        when (A.elem k pauseKeys && not typing && not (D.keyRepeat e)) c.pause
