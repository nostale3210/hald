module Hald.Config where

import Control.Exception (IOException, catch)
import Data.Maybe (fromMaybe)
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
    haldImage :: String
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
      haldImage = "docker.io/nostale3210/hald-utils:latest"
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

applyUserConfig :: Config -> String -> Config
applyUserConfig conf userConf =
  let confLines = lines userConf
      confKeys = map words confLines
   in applyConfigKeys conf confKeys

applyConfigKeys :: Config -> [[String]] -> Config
applyConfigKeys = foldl' applyConfigKey

applyConfigKey :: Config -> [String] -> Config
applyConfigKey conf [] = conf
applyConfigKey conf (key : values)
  | key == "nativePaths" =
      conf
        { nativePaths =
            Set.toList
              ( Set.fromList
                  (nativePaths conf <> filter (/= "=") values)
              )
        }
  | otherwise = updateSingleKey conf key (last (key : values))

updateSingleKey :: Config -> String -> String -> Config
updateSingleKey conf key val =
  case key of
    "haldPath" -> conf {haldPath = val}
    "bootPath" -> conf {bootPath = val}
    "ukiPath" -> conf {ukiPath = val}
    "configPath" -> conf {configPath = val}
    "containerImage" ->
      applyConfigKey
        (conf {containerImage = val})
        [ "containerUri",
          val
            <> ":"
            <> containerTag conf
        ]
    "containerTag" ->
      applyConfigKey
        (conf {containerTag = val})
        [ "containerUri",
          containerImage conf
            <> ":"
            <> val
        ]
    "containerUri" -> conf {containerUri = val}
    "localTag" -> conf {localTag = val}
    "keepDeps" -> conf {keepDeps = fromMaybe (keepDeps conf) (readMaybe val)}
    "rootDir" -> conf {rootDir = val}
    "interactive" -> conf {interactive = fromMaybe (interactive conf) (readMaybe val)}
    "packageManager" -> conf {packageManager = selectPm val}
    "packageDB" -> conf {packageDB = Just val}
    "maxThreads" -> conf {maxThreads = fromMaybe (maxThreads conf) (readMaybe val)}
    "rootSource" -> conf {rootSource = selectRootSource val}
    "haldImage" -> conf {haldImage = val}
    _ -> conf

selectRootSource :: String -> SourceKind
selectRootSource source =
  case source of
    "native" -> Native
    _ -> OciImage

selectPm :: String -> PackageManager
selectPm strMgr =
  case strMgr of
    "apk" -> Apk
    "pacman" -> Pacman
    "rpm" -> Rpm
    "xbps" -> Xbps
    _ -> Unknown
