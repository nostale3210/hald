module Hald.Config where

import Control.Exception (IOException, catch)
import Control.Monad (foldM)
import Data.Char (isSpace)
import Data.Set qualified as Set
import Hald.Source.Types (SourceKind (..))
import Hald.Util qualified as Util
import Text.Read (readMaybe)

data PackageManager
  = Apk
  | Pacman
  | Rpm
  | Xbps
  | Unknown
  deriving (Show, Eq)

data Config
  = Config
  { haldPath :: FilePath,
    bootPath :: FilePath,
    ukiPath :: FilePath,
    configPath :: FilePath,
    containerImage :: String,
    containerTag :: String,
    containerUri :: String,
    localTag :: String,
    keepDeps :: Int,
    rootDir :: FilePath,
    interactive :: Bool,
    packageManager :: PackageManager,
    packageDB :: Maybe FilePath,
    maxThreads :: Int,
    rootSource :: SourceKind,
    nativePaths :: [FilePath],
    haldImage :: String,
    updateHook :: Maybe String
  }

defaultConfig :: Config
defaultConfig =
  Config
    { haldPath = "/.hald",
      bootPath = "/boot",
      ukiPath = bootPath defaultConfig <> "/EFI/Linux",
      configPath = "/etc/hald",
      containerImage = "ghcr.io/nostale3210/timesinkc-main-hald",
      containerTag = "latest",
      containerUri = "",
      localTag = "localhost/hald-custom",
      keepDeps = 4,
      rootDir = "",
      interactive = False,
      packageManager = Unknown,
      packageDB = Nothing,
      maxThreads = 9999,
      rootSource = OciImage,
      nativePaths = [],
      haldImage = "docker.io/nostale3210/hald-utils:latest",
      updateHook = Nothing
    }

usrLocalStatePath :: Config -> FilePath
usrLocalStatePath conf = rootDir conf <> "/var/lib/hald/usr-local"

nativeDir :: Config -> FilePath
nativeDir conf = haldPath conf <> "/nt"

nativeRootPath :: Config -> FilePath
nativeRootPath conf = nativeDir conf <> "/root"

nativeSyncPath :: Config -> FilePath
nativeSyncPath conf = nativeDir conf <> "/nt.sync"

getUserConfig :: Config -> IO String
getUserConfig conf = do
  configExists <- Util.pathExists $ configPath conf <> "/hald.conf"
  if configExists
    then
      catch
        (readFile (configPath conf <> "/hald.conf"))
        ( \e ->
            let err = show (e :: IOException)
             in putStrLn ("Couldn't read config file; " <> err)
                  >> return ""
        )
    else return ""

applyUserConfig :: Config -> String -> Either String Config
applyUserConfig conf content =
  foldM applyLine conf (zip [1 :: Int ..] (lines content))
  where
    applyLine current (lineNo, line) =
      let stripped = trim line
       in case stripped of
            [] -> Right current
            ('#' : _) -> Right current
            _ ->
              case parseConfigLine line of
                Left err -> Left (loc lineNo <> err)
                Right (key, value) ->
                  case setConfigValue current key value of
                    Left err -> Left (loc lineNo <> err)
                    Right updated -> Right updated
    loc lineNo = "hald.conf:" <> show lineNo <> ": "

applyConfigPairs :: Config -> [(String, String)] -> Either String Config
applyConfigPairs = foldM (\conf (key, value) -> setConfigValue conf key value)

parseConfigLine :: String -> Either String (String, String)
parseConfigLine line =
  case break (== '=') line of
    (_, []) -> Left "missing '='"
    (lhsRaw, _ : rhsRaw) ->
      let key = trim lhsRaw
          value = trim rhsRaw
       in if null key
            then Left "empty configuration key"
            else
              if any isSpace key
                then Left ("configuration key contains whitespace: " <> show key)
                else Right (key, value)

trim :: String -> String
trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

setConfigValue :: Config -> String -> String -> Either String Config
setConfigValue conf key raw =
  case key of
    "nativePaths" ->
      Right
        conf
          { nativePaths =
              Set.toList
                (Set.fromList (nativePaths conf <> words raw))
          }
    "haldPath" -> Right conf {haldPath = raw}
    "bootPath" -> Right conf {bootPath = raw}
    "ukiPath" -> Right conf {ukiPath = raw}
    "configPath" -> Right conf {configPath = raw}
    "containerImage" ->
      Right
        conf
          { containerImage = raw,
            containerUri = raw <> ":" <> containerTag conf
          }
    "containerTag" ->
      Right
        conf
          { containerTag = raw,
            containerUri = containerImage conf <> ":" <> raw
          }
    "containerUri" -> Right conf {containerUri = raw}
    "localTag" -> Right conf {localTag = raw}
    "keepDeps" -> parseInt key raw (\value -> conf {keepDeps = value})
    "rootDir" -> Right conf {rootDir = raw}
    "interactive" ->
      case readMaybe raw of
        Just value -> Right conf {interactive = value}
        Nothing -> Left ("invalid boolean for " <> key <> ": " <> show raw)
    "packageManager" ->
      case parsePackageManager raw of
        Just value -> Right conf {packageManager = value}
        Nothing ->
          Left
            ( "invalid packageManager (expected apk, pacman, rpm, or xbps): "
                <> show raw
            )
    "packageDB" -> Right conf {packageDB = Just raw}
    "maxThreads" -> parseInt key raw (\value -> conf {maxThreads = value})
    "rootSource" ->
      case parseRootSource raw of
        Just value -> Right conf {rootSource = value}
        Nothing ->
          Left
            ( "invalid rootSource (expected oci or native): "
                <> show raw
            )
    "haldImage" -> Right conf {haldImage = raw}
    "updateHook" ->
      Right
        conf
          { updateHook =
              if null raw then Nothing else Just raw
          }
    _ -> Left ("unknown configuration key: " <> key)

parseInt :: String -> String -> (Int -> Config) -> Either String Config
parseInt key raw update =
  case readMaybe raw of
    Just value -> Right (update value)
    Nothing -> Left ("invalid integer for " <> key <> ": " <> show raw)

parsePackageManager :: String -> Maybe PackageManager
parsePackageManager raw =
  case raw of
    "apk" -> Just Apk
    "pacman" -> Just Pacman
    "rpm" -> Just Rpm
    "xbps" -> Just Xbps
    _ -> Nothing

parseRootSource :: String -> Maybe SourceKind
parseRootSource raw =
  case raw of
    "oci" -> Just OciImage
    "native" -> Just Native
    _ -> Nothing
