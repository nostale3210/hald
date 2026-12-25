module Hald.Create.Sync
  ( syncSystemConfig,
    syncDeploymentUsr,
    syncDeploymentEtc,
    normalizeDepEtcTimestamps,
  )
where

import Control.Monad (forM_, unless, when)
import Data.List (nubBy)
import Hald.Cas qualified as Cas
import Hald.Config qualified as Config
import Hald.Deployment qualified as Dep
import Hald.Lock qualified as Lock
import Hald.Util (TreeAction (..), WalkStrategy (..))
import Hald.Util qualified as Util
import System.Directory (copyFile, doesDirectoryExist, removeFile)
import System.FilePath (makeRelative, (</>))
import System.Posix (modificationTime, setFileTimesHiRes, setSymbolicLinkTimesHiRes)
import UnliftIO.Async (pooledForConcurrently_)

syncSystemConfig :: Bool -> Config.Config -> Dep.Deployment -> FilePath -> IO ()
syncSystemConfig dropState conf dep sourceRoot = do
  let depPath = Dep.rootDirFor conf (Dep.identifier dep)
      sysFiles = ["passwd", "shadow", "group", "gshadow"]
  if dropState
    then syncMinimumState depPath
    else syncState depPath
  Util.ioOrDie "Syncing system config" $
    forM_ sysFiles $ \name ->
      copyFile
        (sourceRoot </> "etc" </> name)
        (depPath <> "/.tmp." <> name)
  forM_ sysFiles $ \name -> do
    mergeFiles ("/etc/" <> name) (depPath <> "/.tmp." <> name) (depPath <> "/etc/" <> name)
    removeTmpFile (depPath <> "/.tmp." <> name)

removeTmpFile :: FilePath -> IO ()
removeTmpFile file =
  Util.pathExists file >>= \fileExists ->
    when fileExists $
      Util.catchInfoPrint
        False
        "Couldn't remove temporary files"
        (removeFile file)

mergeFileContents :: String -> String -> String
mergeFileContents a b =
  unlines . nubBy (\x y -> Util.takeUntil x ':' == Util.takeUntil y ':') . lines $
    a <> b

mergeFiles :: FilePath -> FilePath -> FilePath -> IO ()
mergeFiles inputA inputB outputFile = do
  contentA <- Util.ioOrDie "Reading merge file A" $ readFile inputA
  contentB <- Util.ioOrDie "Reading merge file B" $ readFile inputB
  Util.ioOrDie "Writing merged file"
    $ writeFile outputFile
    $ mergeFileContents contentA contentB

syncMinimumState :: FilePath -> IO ()
syncMinimumState =
  syncSingleFile
    ( words
        ( "/etc/fstab /etc/crypttab /etc/locale.conf /etc/localtime "
            <> "/etc/adjtime /etc/sudoers.d /etc/group /etc/gshadow /etc/subgid /etc/subuid "
            <> "/etc/NetworkManager/system-connections /etc/vconsole.conf /etc/pki "
            <> "/etc/firewalld /etc/environment /etc/hostname "
            <> "/etc/X11/xorg.conf.d/00-keyboard.conf /etc/sudoers /etc/hald /etc/machine-id "
        )
    )

syncState :: FilePath -> IO ()
syncState depPath = do
  let depEtc = depPath <> "/etc"
  Util.ensureDirExists depEtc
  destExists <- doesDirectoryExist depPath
  when destExists $ do
    let mapPath p = depPath <> p
        action =
          TreeAction
            { dirAction = \_ _ -> return (),
              symAction = \p s ->
                when (modificationTime s /= 0) $
                  Util.mirrorEntry mapPath p s,
              fileAction = \p s ->
                when (modificationTime s /= 0) $
                  Util.mirrorEntry mapPath p s
            }
    Util.walkTree ParallelMax action "/etc"
  syncMinimumState depPath

syncSingleFile :: [FilePath] -> FilePath -> IO ()
syncSingleFile files destination
  | null files = return ()
  | otherwise = do
      destExists <- doesDirectoryExist destination
      when destExists $ pooledForConcurrently_ files $ \p ->
        Util.catchInfoPrint
          False
          ( "Some required files couldn't be synchronized: "
              <> p
              <> "\n"
              <> "Manual intervention might be necessary"
          )
          (syncSingle p destination)

syncSingle :: FilePath -> FilePath -> IO ()
syncSingle path target = Util.mirrorTree Sequential path (\fp -> target <> fp)

syncDeploymentUsr ::
  FilePath ->
  Config.Config ->
  Dep.Deployment ->
  Maybe Int ->
  [FilePath] ->
  Bool ->
  IO ()
syncDeploymentUsr sourceRoot conf dep linkSource layerDiffs relabel = do
  case Dep.backend dep of
    Dep.Hardlink -> syncDeploymentUsrHardlink sourceRoot conf dep linkSource
    Dep.Cas -> syncDeploymentUsrCas sourceRoot conf dep layerDiffs relabel
  Util.ensureDirExists
    (Dep.rootDirFor conf (Dep.identifier dep) </> "usr/local")

syncDeploymentUsrHardlink :: FilePath -> Config.Config -> Dep.Deployment -> Maybe Int -> IO ()
syncDeploymentUsrHardlink sourceRoot conf dep linkSource = do
  let depPath = Dep.rootDirFor conf (Dep.identifier dep)
      depUsr = depPath <> "/usr"
  Util.ensureDirExists depUsr
  let rsyncArgs = ["-aHlx", sourceRoot <> "/usr/", depUsr <> "/"]
      rsyncCmd = case linkSource of
        Just src -> rsyncArgs <> ["--link-dest=../../" <> show src <> "/usr"]
        Nothing -> rsyncArgs
  Util.ioOrDie "Syncing deployment /usr" $ Util.runProcess_ "rsync" rsyncCmd
  Util.ioOrDie "Writing deployment marker" $
    writeFile (depPath <> "/usr/.hald_dep") (show (Dep.identifier dep))

syncDeploymentUsrCas ::
  FilePath ->
  Config.Config ->
  Dep.Deployment ->
  [FilePath] ->
  Bool ->
  IO ()
syncDeploymentUsrCas sourceRoot conf dep layerDiffs relabel = do
  let depPath = Dep.rootDirFor conf (Dep.identifier dep)
      casDir = Config.haldPath conf <> "/objects"
      depUsr = depPath <> "/usr"
      assetMapPath = depPath <> "/assetmap"
      emptyFile = depPath <> "/empty"
  Util.ensureDirExists casDir
  Util.ensureDirExists depUsr
  Util.ioOrDie "Creating canonical empty file" $ writeFile emptyFile ""
  Cas.ingestTree sourceRoot "usr" casDir assetMapPath layerDiffs
  if relabel
    then Cas.deployTreeFromFileKeepMutable casDir depUsr emptyFile assetMapPath
    else Cas.deployTreeFromFile casDir depUsr emptyFile assetMapPath
  unless relabel $ Lock.setImmutable emptyFile
  Util.ioOrDie "Writing deployment marker" $ do
    let depMarker = depPath <> "/usr/.hald_dep"
    writeFile depMarker (show (Dep.identifier dep))
    unless relabel $ Lock.setImmutable depMarker

syncDeploymentEtc :: FilePath -> Config.Config -> Dep.Deployment -> IO ()
syncDeploymentEtc sourceRoot conf dep = do
  let depPath = Dep.rootDirFor conf (Dep.identifier dep)
      depEtc = depPath <> "/etc"
      sourceEtc = sourceRoot <> "/etc"
  Util.ensureDirExists depEtc
  Util.ioOrDie "Syncing deployment /etc" $ copyTree sourceEtc depEtc

copyTree :: FilePath -> FilePath -> IO ()
copyTree src dst = Util.mirrorTree ParallelMax src (\fp -> dst </> makeRelative src fp)

normalizeDepEtcTimestamps :: Config.Config -> Dep.Deployment -> IO ()
normalizeDepEtcTimestamps conf dep =
  Util.walkTree Sequential action (Dep.rootDirFor conf (Dep.identifier dep) <> "/etc")
  where
    action =
      TreeAction
        { dirAction = \p _ -> setFileTimesHiRes p 0 0,
          symAction = \p _ -> setSymbolicLinkTimesHiRes p 0 0,
          fileAction = \p _ -> setFileTimesHiRes p 0 0
        }
