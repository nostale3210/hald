module Hald.Native (runNative) where

import Hald.Config qualified as Config
import Hald.Native.Chroot qualified as Chroot
import System.Exit (ExitCode)

runNative :: Config.Config -> [String] -> IO ExitCode
runNative = Chroot.runNative
