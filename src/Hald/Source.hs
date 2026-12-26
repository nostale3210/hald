module Hald.Source
  ( PreparedRoot,
    preparedRootPath,
    preparedLayerDirs,
    withPreparedRoot,
    prepareSource,
    updateSource,
    buildSource,
    runUpdateHook,
  )
where

import Hald.Config qualified as Config
import Hald.Source.Container qualified as Container
import Hald.Source.Native qualified as Native
import Hald.Source.Types
  ( PreparedRoot,
    SourceKind (..),
    preparedLayerDirs,
    preparedRootPath,
  )

withPreparedRoot ::
  Config.Config ->
  Int ->
  (PreparedRoot -> IO a) ->
  IO a
withPreparedRoot conf depId action =
  case Config.rootSource conf of
    OciImage -> Container.withPreparedRoot conf depId action
    Native -> Native.withPreparedRoot conf depId action

prepareSource :: Config.Config -> Bool -> IO ()
prepareSource conf shouldUpdate =
  case Config.rootSource conf of
    OciImage -> return ()
    Native -> Native.prepareSource conf shouldUpdate

updateSource :: Config.Config -> IO Bool
updateSource conf =
  case Config.rootSource conf of
    OciImage -> Container.updateSource conf
    Native -> Native.updateSource conf

buildSource :: Config.Config -> IO ()
buildSource conf =
  case Config.rootSource conf of
    OciImage -> Container.buildSource conf
    Native -> Native.buildSource conf

runUpdateHook :: Config.Config -> Bool -> IO ()
runUpdateHook conf shouldUpdate =
  case Config.rootSource conf of
    OciImage -> return ()
    Native -> Native.runUpdateHook conf shouldUpdate
