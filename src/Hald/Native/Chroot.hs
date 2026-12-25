module Hald.Native.Chroot (runNative) where

import Control.Monad (unless)
import Hald.Config qualified as Config
import Hald.Util qualified as Util
import System.Directory (findExecutable)
import System.Exit (ExitCode)
import System.Process (rawSystem)

mountScript :: String
mountScript =
  unlines
    [ "root=\"$1\"",
      "shift",
      "set -e",
      "mount --bind \"$root\" \"$root\"",
      "mkdir -p \"$root/proc\" \"$root/sys\" \"$root/dev\" \"$root/run\" \"$root/tmp\"",
      "mount -t proc proc \"$root/proc\"",
      "mount -t sysfs /sys \"$root/sys\"",
      "mount --rbind /dev \"$root/dev\"",
      "mount -t tmpfs -o mode=1777 tmpfs \"$root/tmp\"",
      "mount -t tmpfs -o mode=755 tmpfs \"$root/run\"",
      "mkdir -p \"$root/etc\"",
      "if [ -e /etc/resolv.conf ]; then",
      "  rm -f \"$root/etc/resolv.conf\"",
      "  cp -L /etc/resolv.conf \"$root/etc/resolv.conf\"",
      "fi",
      "if [ -e /etc/hosts ]; then",
      "  rm -f \"$root/etc/hosts\"",
      "  cp -L /etc/hosts \"$root/etc/hosts\"",
      "fi",
      "exec chroot \"$root\" \"$@\""
    ]

runNative :: Config.Config -> [String] -> IO ExitCode
runNative conf commandArgs = do
  let rootPath = Config.nativeRootPath conf

  unless (not (null commandArgs)) $
    Util.fatal "No command given"

  requireTool "unshare"
  requireTool "chroot"
  requireTool "mount"
  requireTool "mkdir"
  requireTool "cp"
  requireTool "rm"

  rawSystem
    "unshare"
    ( [ "--mount",
        "--propagation",
        "private",
        "--fork",
        "--pid",
        "--",
        "/bin/sh",
        "-c",
        mountScript,
        "hald-native-run",
        rootPath
      ]
        <> commandArgs
    )

requireTool :: String -> IO ()
requireTool name =
  findExecutable name >>= \result ->
    case result of
      Nothing -> Util.fatal ("Required tool not found: " <> name)
      Just _ -> return ()
