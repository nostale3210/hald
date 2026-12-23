module Hald.Source.Native
  ( withPreparedRoot,
    updateSource,
    buildSource,
  )
where

import Hald.Config qualified as Config
import Hald.Source.Types (PreparedRoot)
import Hald.Util qualified as Util

withPreparedRoot :: Config.Config -> Int -> (PreparedRoot -> IO a) -> IO a
withPreparedRoot _ _ _ = Util.fatal "not implemented"

updateSource :: Config.Config -> IO Bool
updateSource _ = Util.fatal "not implemented"

buildSource :: Config.Config -> IO ()
buildSource _ = Util.fatal "not implemented"
