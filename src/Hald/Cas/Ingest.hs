module Hald.Cas.Ingest
  ( ingestTree,
    deployTreeFromFile,
    deployTreeFromFileKeepMutable,
  )
where

import Control.Exception (IOException, bracket, mask, try)
import Control.Monad (unless, when)
import Data.ByteString.Char8 qualified as B8
import Data.HashMap.Strict qualified as HashMap
import Hald.Cas.AssetMap (TreeEntry (..))
import Hald.Cas.AssetMap qualified as AssetMap
import Hald.Cas.Hash qualified as Hash
import Hald.Lock qualified as Lock
import Hald.Util (TreeAction (..), WalkStrategy (ParallelMax))
import Hald.Util qualified as Util
import System.Directory (copyFileWithMetadata, createDirectoryIfMissing, doesFileExist, doesPathExist, removeFile)
import System.FilePath (makeRelative, takeDirectory, (</>))
import System.IO (hClose, openTempFile)
import System.IO.Error (isAlreadyExistsError)
import System.Posix.Files (createLink, createSymbolicLink, fileSize, readSymbolicLink)
import UnliftIO.Async (pooledMapConcurrently_)

ingestTree :: FilePath -> FilePath -> FilePath -> FilePath -> [FilePath] -> IO ()
ingestTree containerRoot subDir casDir outputPath layerDiffs = do
  let root = containerRoot </> subDir
  AssetMap.withAssetMapWriter outputPath $ \writeEntry -> do
    let action =
          TreeAction
            { dirAction = \path _ ->
                unless (path == root) $
                  writeEntry
                    (makeRelative root path)
                    TreeDir,
              symAction = \path _ -> do
                target <- readSymbolicLink path
                writeEntry
                  (makeRelative root path)
                  (TreeSymlink (B8.pack target)),
              fileAction = \path st -> do
                let rel = makeRelative root path
                if fileSize st == 0
                  then writeEntry rel TreeEmpty
                  else do
                    casRel <- doHash path rel subDir layerDiffs casDir
                    writeEntry rel (TreeFile (B8.pack casRel))
            }
    Util.walkTree ParallelMax action root

doHash :: FilePath -> FilePath -> FilePath -> [FilePath] -> FilePath -> IO FilePath
doHash srcPath relPath subDir layerDiffs casDir = do
  hashStr <- Hash.hashFile srcPath
  let prefix = take 2 hashStr
      destDir = casDir </> prefix
      destPath = destDir </> hashStr
  createDirectoryIfMissing True destDir
  Lock.setMutable destDir
  destExists <- doesFileExist destPath
  unless destExists $
    mask $ \restore -> do
      published <-
        bracket
          ( do
              (tmpPath, tmpHandle) <- openTempFile destDir ".hald_tmp"
              hClose tmpHandle
              return tmpPath
          )
          (\tmpPath -> Util.ioOrPass $ removeFile tmpPath)
          ( \tmpPath -> do
              let layerPath = subDir </> relPath
              mBacking <- findInLayers layerDiffs layerPath
              case mBacking of
                Just backing -> do
                  ok <- Lock.ficlone backing tmpPath
                  if ok
                    then Lock.copyMetadata srcPath tmpPath
                    else Util.ioOrPass $ copyFileWithMetadata srcPath tmpPath
                Nothing -> Util.ioOrPass $ copyFileWithMetadata srcPath tmpPath
              linkResult <- restore (try @IOException $ createLink tmpPath destPath)
              case linkResult of
                Right () -> return True
                Left err
                  | isAlreadyExistsError err -> return False
                  | otherwise -> ioError err
          )
      when published $ do
        Lock.enableFsVerity destPath
        Lock.setImmutable destPath
  return (prefix </> hashStr)

findInLayers :: [FilePath] -> FilePath -> IO (Maybe FilePath)
findInLayers [] _ = return Nothing
findInLayers (dir : dirs) relPath = do
  let candidate = dir </> relPath
  exists <- doesFileExist candidate
  if exists then return (Just candidate) else findInLayers dirs relPath

deployTreeFromFile :: FilePath -> FilePath -> FilePath -> FilePath -> IO ()
deployTreeFromFile = deployTreeFromFileWith True

deployTreeFromFileKeepMutable :: FilePath -> FilePath -> FilePath -> FilePath -> IO ()
deployTreeFromFileKeepMutable = deployTreeFromFileWith False

deployTreeFromFileWith :: Bool -> FilePath -> FilePath -> FilePath -> FilePath -> IO ()
deployTreeFromFileWith restoreImmutable casDir targetRoot emptyFile assetMapPath = do
  mAssetMap <- AssetMap.loadAssetMap assetMapPath
  case mAssetMap of
    Nothing -> Util.fatal ("Invalid entry in assetmap " <> assetMapPath)
    Just assetMap -> do
      let entries = [(B8.unpack p, e) | (p, e) <- HashMap.toList assetMap]
      pooledMapConcurrently_ (setFlagIfFile Lock.setMutable casDir) entries
      createDirectoryIfMissing True targetRoot
      pooledMapConcurrently_ (deployEntry casDir targetRoot emptyFile) entries
      when restoreImmutable $
        pooledMapConcurrently_ (setFlagIfFile Lock.setImmutable casDir) entries

setFlagIfFile :: (FilePath -> IO ()) -> FilePath -> (FilePath, TreeEntry) -> IO ()
setFlagIfFile flag casDir entry = case entry of
  (_, TreeFile p) -> flag $ casDir </> B8.unpack p
  _ -> return ()

ensureAbsentThen :: (FilePath -> IO Bool) -> FilePath -> IO () -> IO ()
ensureAbsentThen exists targetPath action = do
  present <- exists targetPath
  unless present $ do
    createDirectoryIfMissing True (takeDirectory targetPath)
    action

deployEntry :: FilePath -> FilePath -> FilePath -> (FilePath, TreeEntry) -> IO ()
deployEntry casDir targetRoot emptyFile (relPath, entry) = case entry of
  TreeDir -> createDirectoryIfMissing True (targetRoot </> relPath)
  TreeSymlink target ->
    let targetPath = targetRoot </> relPath
     in ensureAbsentThen doesPathExist targetPath $
          createSymbolicLink (B8.unpack target) targetPath
  TreeFile casRelPath ->
    let targetPath = targetRoot </> relPath
     in ensureAbsentThen doesFileExist targetPath $
          createLink (casDir </> B8.unpack casRelPath) targetPath
  TreeEmpty ->
    let targetPath = targetRoot </> relPath
     in ensureAbsentThen doesFileExist targetPath $
          createLink emptyFile targetPath
