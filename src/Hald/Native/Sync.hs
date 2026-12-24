module Hald.Native.Sync
  ( nativeMachineInputs,
    syncMachineInputs,
  )
where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (IOException, onException, try)
import Control.Monad (forM_, unless)
import Data.List (sortOn)
import Data.Set qualified as Set
import Hald.Config qualified as Config
import Hald.Util (TreeAction (..), WalkStrategy (..))
import Hald.Util qualified as Util
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removeDirectory, removeFile, renameFile)
import System.FilePath (makeRelative, takeDirectory, (</>))
import System.IO (hClose, hPutStr, openTempFile)
import System.Posix.Files (FileStatus, isDirectory, isSymbolicLink)

nativeMachineInputs :: [FilePath]
nativeMachineInputs =
  [ "/etc/fstab",
    "/etc/crypttab",
    "/etc/vconsole.conf",
    "/etc/machine-id"
  ]

syncMachineInputs :: Config.Config -> IO ()
syncMachineInputs conf = do
  let nativeRoot = Config.nativeRootPath conf
  rootExists <- doesDirectoryExist nativeRoot
  unless rootExists $
    ioError (userError ("Native root does not exist: " <> nativeRoot))

  let declared = Set.toList (Set.fromList (nativeMachineInputs <> Config.nativePaths conf))
  forM_ declared $ \logical ->
    unless (logicalPathValid logical) $
      ioError (userError ("Invalid native input path: " <> logical))

  let syncPath = Config.nativeSyncPath conf
  oldEntries <- readManifest syncPath
  entriesVar <- newTVarIO []
  forM_ declared $ \logical -> syncLogicalPath conf entriesVar logical
  newEntries <- Set.fromList <$> readTVarIO entriesVar
  removeStale conf oldEntries newEntries
  writeManifestAtomic syncPath newEntries

syncLogicalPath :: Config.Config -> TVar [FilePath] -> FilePath -> IO ()
syncLogicalPath conf entriesVar logical = do
  let sourceRoot = hostPath conf logical
  mStat <- Util.tryStat sourceRoot
  case mStat of
    Nothing -> return ()
    Just _ -> do
      let logicalFor path =
            let rel = makeRelative sourceRoot path
             in if rel == "."
                  then logical
                  else logical </> rel
          destinationFor path = Config.nativeRootPath conf <> logicalFor path
          recordPath path = atomically $ modifyTVar' entriesVar (logicalFor path :)
          doEntry path status = do
            prepareDestination (destinationFor path) status
            Util.mirrorEntry destinationFor path status
            recordPath path
          action = TreeAction doEntry doEntry doEntry
      Util.walkTree ParallelMax action sourceRoot

hostPath :: Config.Config -> FilePath -> FilePath
hostPath conf logical =
  let root = Config.rootDir conf
   in if null root || root == "/"
        then logical
        else root <> logical

logicalPathValid :: FilePath -> Bool
logicalPathValid path =
  case path of
    '/' : _ ->
      path /= "/"
        && not (any (== "..") (Util.splitOnChar '/' path))
    _ -> False

prepareDestination :: FilePath -> FileStatus -> IO ()
prepareDestination destination sourceStatus = do
  mDest <- Util.tryStat destination
  case mDest of
    Nothing -> return ()
    Just destStatus
      | isDirectory sourceStatus && not (isDirectory destStatus) ->
          conflict
      | not (isDirectory sourceStatus) && isDirectory destStatus ->
          conflict
      | isSymbolicLink destStatus && not (isSymbolicLink sourceStatus) ->
          removeFile destination
      | otherwise -> return ()
  where
    conflict =
      ioError . userError $
        "Refusing to replace non-directory/directory mismatch at " <> destination

readManifest :: FilePath -> IO (Set.Set FilePath)
readManifest path = do
  exists <- doesFileExist path
  if not exists
    then return Set.empty
    else do
      content <- readFile path
      return $ Set.fromList $ filter logicalPathValid $ lines content

writeManifestAtomic :: FilePath -> Set.Set FilePath -> IO ()
writeManifestAtomic path entries = do
  let directory = takeDirectory path
  createDirectoryIfMissing True directory
  (tmpPath, handle) <- openTempFile directory ".nt.sync.tmp"
  let cleanup = do
        _ <- try @IOException $ hClose handle
        _ <- try @IOException $ removeFile tmpPath
        return ()
      writeManifest = do
        hPutStr handle (unlines (Set.toList entries))
        hClose handle
        renameFile tmpPath path
  writeManifest `onException` cleanup

removeStale :: Config.Config -> Set.Set FilePath -> Set.Set FilePath -> IO ()
removeStale conf oldEntries newEntries =
  forM_ stale $ \logical -> do
    let destination = Config.nativeRootPath conf <> logical
    mStat <- Util.tryStat destination
    case mStat of
      Nothing -> return ()
      Just status -> do
        result <-
          try @IOException $
            if isDirectory status
              then removeDirectory destination
              else removeFile destination
        case result of
          Left err ->
            Util.printInfo
              ("Failed to remove stale native input " <> destination <> ": " <> show err)
              (Config.interactive conf)
          Right () -> return ()
  where
    stale =
      sortOn (negate . length) $
        Set.toList (Set.difference oldEntries newEntries)
