module Hald.Source.Types where

data SourceKind
  = OciImage
  | Native
  deriving (Show, Eq)

data PreparedRoot = PreparedRoot
  { preparedRootPath :: FilePath,
    preparedLayerDirs :: [FilePath]
  }
