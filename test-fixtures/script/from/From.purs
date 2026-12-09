module Script.From where

import Prelude
import Data.Map as Map -- #from: ordered-collections
import Data.Maybe (maybe)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = log $ maybe "none" identity $ Map.lookup 1 $ Map.singleton 1 "one"
