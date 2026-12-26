module Hald.Source.Native
  ( withPreparedRoot,
    prepareSource,
    updateSource,
    buildSource,
    runUpdateHook,
  )
where

import Control.Monad (unless, when)
import Hald.Config qualified as Config
import Hald.Native.Chroot qualified as Chroot
import Hald.Native.Payload qualified as Payload
import Hald.Native.Sync qualified as NativeSync
import Hald.Source.Types (PreparedRoot (..))
import Hald.Util qualified as Util
import System.Directory (doesDirectoryExist)
import System.Exit (ExitCode (..))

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

runUpdateHook :: Config.Config -> Bool -> IO ()
runUpdateHook conf shouldUpdate =
  when shouldUpdate $
    case Config.updateHook conf of
      Nothing -> return ()
      Just hook -> do
        exitCode <- Chroot.runNative conf ["/bin/sh", "-c", hook]
        case exitCode of
          ExitSuccess -> NativeSync.syncMachineInputs conf
          ExitFailure code ->
            Util.fatal
              ( "Update hook failed with exit code "
                  <> show code
                  <> ": "
                  <> hook
              )
