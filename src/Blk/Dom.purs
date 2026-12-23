-- | ページ（DOM）・イベント・タイマー・端末への保存を PureScript から使うための薄い橋渡し（中身は Dom.js）
module Blk.Dom where

import Prelude

import Blk.Canvas (Canvas)
import Data.Maybe (Maybe(..), isJust)
import Data.Nullable (Nullable, toMaybe, toNullable)
import Data.Number (isFinite)
import Foreign (Foreign, isArray, isNull, typeOf, unsafeFromForeign)
import Foreign.Object as O
import Unsafe.Coerce (unsafeCoerce)
import Effect (Effect)

foreign import data Element :: Type
foreign import data Event :: Type
foreign import data Timer :: Type
-- | 端末に保存してあった値（JSON）。読むときは asNumber などで型を確かめる
type Json = Foreign

-- | 画面上の四角（左・上・幅・高さ）
type Rect = { left :: Number, top :: Number, width :: Number, height :: Number }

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
foreign import setHidden :: Element -> Boolean -> Effect Unit
foreign import getHidden :: Element -> Effect Boolean
foreign import toggleClass :: Element -> String -> Boolean -> Effect Unit
foreign import hasClass :: Element -> String -> Effect Boolean
foreign import getData :: Element -> String -> Effect (Nullable String)
foreign import setData :: Element -> String -> String -> Effect Unit
foreign import setStyle :: Element -> String -> String -> Effect Unit
foreign import setVar :: Element -> String -> String -> Effect Unit
foreign import rootVar :: String -> String -> Effect Unit
foreign import setThemeColor :: String -> Effect Unit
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
foreign import scrollToLeft :: Element -> Number -> Boolean -> Effect Unit
foreign import rect :: Element -> Effect Rect
foreign import getValue :: Element -> Effect String
foreign import setValue :: Element -> String -> Effect Unit
foreign import getChecked :: Element -> Effect Boolean
foreign import setDisabled :: Element -> Boolean -> Effect Unit
foreign import isOpen :: Element -> Effect Boolean
foreign import reflow :: Element -> Effect Unit
foreign import setHtmlCached :: Element -> String -> Effect Boolean
foreign import clearCache :: Element -> Effect Unit
foreign import toCanvas :: Element -> Canvas

foreign import on :: Element -> String -> (Event -> Effect Unit) -> Effect Unit
foreign import onPassive :: Element -> String -> (Event -> Effect Unit) -> Effect Unit
foreign import onDoc :: String -> (Event -> Effect Unit) -> Effect Unit
foreign import onDocCaptureUntil :: String -> (Event -> Effect Boolean) -> Effect Unit
foreign import onWindow :: String -> Effect Unit -> Effect Unit
foreign import target :: Event -> Element
foreign import clientX :: Event -> Number
foreign import clientY :: Event -> Number
foreign import key :: Event -> String
foreign import preventDefault :: Event -> Effect Unit
foreign import stopImmediate :: Event -> Effect Unit
foreign import docHidden :: Effect Boolean

foreign import setTimeout_ :: Int -> Effect Unit -> Effect Timer
foreign import clearTimeout_ :: Timer -> Effect Unit
foreign import setInterval_ :: Int -> Effect Unit -> Effect Timer
foreign import clearInterval_ :: Timer -> Effect Unit
foreign import raf :: (Number -> Effect Unit) -> Effect Unit
foreign import perfNow :: Effect Number
foreign import dateNow :: Effect Number

foreign import reducedMotion :: Effect Boolean
-- | 振動（1つなら長さ、複数なら「振動・休み・振動…」）
foreign import vibrate :: Array Int -> Effect Unit
foreign import viewportHeight :: Effect Number
foreign import onViewportResize :: Effect Unit -> Effect Unit
foreign import watchVisible :: (Number -> Number -> Effect Unit) -> Effect Unit
foreign import onResizeObs :: Element -> Effect Unit -> Effect Unit
foreign import fontsReady :: Effect Unit -> Effect Unit

-- | 同じもの（同じ参照）か
foreign import same :: forall a. a -> a -> Boolean

foreign import userAgent :: Effect String
foreign import locationSearch :: Effect String

foreign import storeGetImpl :: String -> Effect (Nullable Json)
foreign import storeSet :: forall a. String -> a -> Effect Unit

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

-- | 保存してあった値をそのまま渡す（受け取る側が、足りない項目を補う前提）
fromJson :: forall a. Maybe Json -> Nullable a
fromJson = unsafeCoerce <<< toNullable
