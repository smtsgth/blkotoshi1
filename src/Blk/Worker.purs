-- | AI の思考を画面とは別の処理（ワーカー）で行う。重い先読みをしても画面が止まらず、
-- | AI どうしで順番待ちもしない。問い合わせの形は AIControl の postAsk / onAnswer と対になる
module Blk.Worker (main) where

import Prelude

import Blk.AI as AI
import Effect (Effect)

foreign import onAsk :: (Int -> AI.Request -> Effect Unit) -> Effect Unit
foreign import answer :: Int -> AI.Result -> Effect Unit

main :: Effect Unit
main = onAsk \id req -> AI.decide req >>= answer id
