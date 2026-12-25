module Hald.Cas.Gc
  ( collectGarbage,
    restoreStoreFlags,
    restoreStoreFlagsFor,
    enableFsVerityOnCas,
  )
where

import Control.Exception (IOException, bracket_, catch)
import Control.Monad (filterM, when)
import Data.ByteString.Char8 qualified as B8
import Data.HashSet qualified as HashSet
import Hald.Cas.AssetMap qualified as AssetMap
import Hald.Config qualified as Config
import Hald.Deployment qualified as Dep
import Hald.Lock qualified as Lock
import Hald.Space qualified as Space
import Hald.Util (TreeAction (..), WalkStrategy (ParallelMax))
import Hald.Util qualified as Util
import System.Directory (doesDirectoryExist, listDirectory, removeDirectory, removeFile)
import System.FilePath (makeRelative, takeDirectory, (</>))
import System.Posix.Files (isRegularFile)
import UnliftIO.Async (pooledForConcurrently, pooledForConcurrently_, pooledMapConcurrently_)

forEachCasObject ::
  Config.Config ->
  (FilePath -> IO ()) ->
  (FilePath -> IO ()) ->
  IO ()
forEachCasObject conf perPrefix perObject = do
  let casDir = Config.haldPath conf </> "objects"
      action =
        TreeAction
          { dirAction = \p _ -> when (p /= casDir) $ perPrefix p,
            symAction = \p _ -> perObject p,
            fileAction = \p _ -> perObject p
          }
  dirExists <- doesDirectoryExist casDir
  when dirExists $
    Util.walkTree ParallelMax action casDir

restoreStoreFlags :: Config.Config -> IO ()
restoreStoreFlags conf =
  forEachCasObject
    conf
    Lock.setImmutable
    Lock.setImmutable

restoreStoreFlagsFor :: Config.Config -> Dep.Deployment -> IO ()
restoreStoreFlagsFor conf dep =
  case Dep.rootDir dep of
    Nothing -> return ()
    Just root -> do
      let assetMapPath = root </> "assetmap"
      hasAssetMap <- Util.pathExists assetMapPath
      if not hasAssetMap
        then return ()
        else do
          mAssetMap <- AssetMap.loadAssetMap assetMapPath
          case mAssetMap of
            Nothing -> return ()
            Just assetMap -> do
              let casDir = Config.haldPath conf </> "objects"
                  objects = [B8.unpack o | o <- HashSet.toList (AssetMap.referencedObjects assetMap)]
                  prefixes = HashSet.toList $ HashSet.fromList $ map takeDirectory objects
              pooledMapConcurrently_ (\o -> Lock.setImmutable (casDir </> o)) objects
              pooledMapConcurrently_ (\p -> Lock.setImmutable (casDir </> p)) prefixes

enableFsVerityOnCas :: Config.Config -> IO ()
enableFsVerityOnCas conf = do
  let casDir = Config.haldPath conf </> "objects"
  Util.walkTree ParallelMax action casDir
  where
    action =
      TreeAction
        { dirAction = \_ _ -> pure (),
          symAction = \_ _ -> pure (),
          fileAction = \obj s ->
            when (isRegularFile s) $
              bracket_ (Lock.setMutable obj) (Lock.setImmutable obj) (Lock.enableFsVerity obj)
        }

collectGarbage :: Config.Config -> [Int] -> IO ()
collectGarbage conf keptDepIds = do
  refSets <- pooledForConcurrently keptDepIds $ \depId ->
    (,) depId <$> depReferences conf depId
  let referenced = HashSet.unions [refs | (_, Just refs) <- refSets]
      brokenDepIds = [depId | (depId, Nothing) <- refSets]
  pooledForConcurrently_ brokenDepIds $ \depId -> do
    dep <- Dep.getDeployment depId conf
    Space.rmDep dep conf
  survivors <- filterM (stillPresent conf) brokenDepIds
  if null survivors
    then deleteUnreferencedObjects conf referenced
    else
      Util.printInfo
        ("Removing broken CAS deployments failed for:" <> show survivors <> " (GC skipped)")
        (Config.interactive conf)

depReferences :: Config.Config -> Int -> IO (Maybe (HashSet.HashSet B8.ByteString))
depReferences conf depId = do
  dep <- Dep.getDeployment depId conf
  case Dep.backend dep of
    Dep.Hardlink -> return (Just HashSet.empty)
    Dep.Cas -> maybe (return Nothing) referencesFromRoot (Dep.rootDir dep)
  where
    referencesFromRoot root = do
      hasAssetMap <- Util.pathExists (root </> "assetmap")
      if not hasAssetMap
        then return Nothing
        else do
          mAssetMap <- AssetMap.loadAssetMap (root </> "assetmap")
          return (AssetMap.referencedObjects <$> mAssetMap)

stillPresent :: Config.Config -> Int -> IO Bool
stillPresent conf depId =
  maybe False (const True) . Dep.rootDir <$> Dep.getDeployment depId conf

deleteUnreferencedObjects :: Config.Config -> HashSet.HashSet B8.ByteString -> IO ()
deleteUnreferencedObjects conf referenced = do
  let casDir = Config.haldPath conf </> "objects"
  forEachCasObject
    conf
    Lock.setMutable
    ( \casObj -> do
        let relPath = makeRelative casDir casObj
        when (not (HashSet.member (B8.pack relPath) referenced)) $ do
          Lock.setMutable casObj
          catch
            (removeFile casObj)
            (\e -> Util.printInfo (show (e :: IOException)) (Config.interactive conf))
    )
  removeEmptyDirectories casDir

removeEmptyDirectories :: FilePath -> IO ()
removeEmptyDirectories = Util.walkTree ParallelMax action
  where
    action =
      TreeAction
        { dirAction = \d _ -> do
            contents <- listDirectory d
            when (null contents)
              $ Util.ioOrPass
              $ removeDirectory d,
          symAction = \_ _ -> return (),
          fileAction = \_ _ -> return ()
        }
