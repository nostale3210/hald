module Hald.Source
  ( PreparedRoot,
    preparedRootPath,
    preparedLayerDirs,
    withPreparedRoot,
    updateSource,
    buildSource,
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
