module Hald.Native
  ( runNative,
    initNative,
    resetNative,
  )
where

import Control.Monad (unless)
import Hald.Config qualified as Config
import Hald.Native.Chroot qualified as Chroot
import Hald.Native.Init qualified as Init
import Hald.Native.Sync qualified as Sync
import Hald.Util qualified as Util
import System.Directory (doesDirectoryExist)
import System.Exit (ExitCode)

runNative :: Config.Config -> [String] -> IO ExitCode
runNative conf commandArgs = do
  let rootPath = Config.nativeRootPath conf
  rootExists <- doesDirectoryExist rootPath
  unless rootExists $
    Util.fatal ("Native root does not exist: " <> rootPath)
  Sync.syncMachineInputs conf
  Chroot.runNative conf commandArgs

initNative :: Config.Config -> Maybe FilePath -> Bool -> IO ()
initNative = Init.initNative

resetNative :: Config.Config -> IO ()
resetNative = Init.resetNative
