module Hald.Create.Deployment
  ( createSkeleton,
    writeLockfile,
    getPackageDB,
  )
where

import Data.Maybe (fromMaybe)
import Hald.Config qualified as Config
import Hald.Deployment qualified as Dep
import Hald.Util qualified as Util
import System.FilePath (takeDirectory, (</>))

createSkeleton :: Int -> Config.Config -> Bool -> Dep.Backend -> IO ()
createSkeleton depId conf uki backend =
  Util.ensureDirExists (Dep.rootDirFor conf depId)
    >> writeFile (Dep.rootDirFor conf depId <> "/backend") (show backend)
    >> Util.createSymlink "usr/lib" (Dep.rootDirFor conf depId <> "/lib")
    >> if uki
      then Util.ensureDirExists (Config.ukiPath conf)
      else Util.ensureDirExists (Config.bootPath conf </> show depId)

writeLockfile :: Config.Config -> Dep.Deployment -> IO ()
writeLockfile conf dep = do
  let depId = Dep.identifier dep
  Util.ioOrDie "Writing lockfile" $ writeFile (Dep.lockfileFor conf depId) ""

getPackageDB :: FilePath -> Config.Config -> Dep.Deployment -> IO ()
getPackageDB sourceRoot conf dep =
  Util.ioOrDie "Fetching package database" $
    Util.ensureDirExists
      ( Dep.rootDirFor conf (Dep.identifier dep)
          <> "/"
          <> takeDirectory (fromMaybe "" (Config.packageDB conf))
      )
      >> Util.runProcess_
        "rsync"
        [ "-a",
          sourceRoot <> fromMaybe "" (Config.packageDB conf),
          fromMaybe "" (Dep.rootDir dep) <> "/" <> takeDirectory (fromMaybe "" (Config.packageDB conf)) <> "/"
        ]
