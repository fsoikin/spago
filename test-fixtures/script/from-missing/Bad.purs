module Script.Bad where

import Prelude
import Data.Map as Map -- #from: ordered-collectionz
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = log "unreachable"
