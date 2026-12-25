module Hald.Source.Native
  ( withPreparedRoot,
    prepareSource,
    updateSource,
    buildSource,
  )
where

import Control.Monad (unless)
import Hald.Config qualified as Config
import Hald.Native.Payload qualified as Payload
import Hald.Native.Sync qualified as NativeSync
import Hald.Source.Types (PreparedRoot (..))
import Hald.Util qualified as Util
import System.Directory (doesDirectoryExist)

withPreparedRoot :: Config.Config -> Int -> (PreparedRoot -> IO a) -> IO a
withPreparedRoot conf _ action = do
  let root = Config.nativeRootPath conf
  rootExists <- doesDirectoryExist root
  unless rootExists $
    Util.fatal
      ("Native root does not exist: " <> root <> "; run nt init first")
  NativeSync.syncMachineInputs conf
  action
    PreparedRoot
      { preparedRootPath = root,
        preparedLayerDirs = [root]
      }

prepareSource :: Config.Config -> Bool -> IO ()
prepareSource = Payload.ensurePayload

updateSource :: Config.Config -> IO Bool
updateSource _ = return True

buildSource :: Config.Config -> IO ()
buildSource _ =
  Util.fatal "Building an image is only supported for the OCI image source"
