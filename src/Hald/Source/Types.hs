module Hald.Source.Types where

data PreparedRoot = PreparedRoot
  { preparedRootPath :: FilePath,
    preparedLayerDirs :: [FilePath]
  }
