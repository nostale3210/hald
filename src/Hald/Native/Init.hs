module Hald.Native.Init
  ( initNative,
    resetNative,
  )
where

import Control.Monad (forM_, unless, when)
import Hald.Config qualified as Config
import Hald.Lock qualified as Lock
import Hald.Native.Payload qualified as Payload
import Hald.Source qualified as Source
import Hald.Util (WalkStrategy (..))
import Hald.Util qualified as Util
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, removePathForcibly)
import System.FilePath (makeRelative, (</>))

initNative :: Config.Config -> Maybe FilePath -> Bool -> IO ()
initNative conf mImage noPayload = do
  let nativeRoot = Config.nativeRootPath conf
  rootExists <- doesDirectoryExist nativeRoot
  pathExists <- Util.pathExists nativeRoot
  when (pathExists && not rootExists) $
    ioError (userError ("Native root path exists but is not a directory: " <> nativeRoot))
  when rootExists $ do
    entries <- Util.listDirSafe nativeRoot
    unless (null entries) $
      ioError (userError ("Native root is not empty: " <> nativeRoot <> "; run nt reset first"))
  Util.ioOrDie "Initializing native root" $
    createDirectoryIfMissing True nativeRoot
  case mImage of
    Nothing -> return ()
    Just image -> do
      let imageConf =
            either error id $
              Config.applyConfigPairs
                conf
                [ ("rootSource", "oci"),
                  ("containerUri", image)
                ]
      Source.withPreparedRoot imageConf 0 $ \preparedRoot -> do
        let containerRoot = Source.preparedRootPath preparedRoot
            mapPath path =
              let rel = makeRelative containerRoot path
               in if rel == "."
                    then nativeRoot
                    else nativeRoot </> rel
        Util.mirrorTree ParallelMax containerRoot mapPath
  unless noPayload $ do
    Util.printInfo
      "Installing hald payload..."
      (Config.interactive conf)
    Payload.ensurePayload conf False
  Util.printInfo
    ("Native root initialized at " <> nativeRoot)
    (Config.interactive conf)

resetNative :: Config.Config -> IO ()
resetNative conf = do
  let nativeRoot = Config.nativeRootPath conf
      nativeDir = Config.nativeDir conf
  forM_ ["proc", "sys", "dev", "run", "tmp"] $ \relative ->
    Lock.umountDirForcibly Lock.Fl (nativeRoot </> relative)
  nativeExists <- Util.pathExists nativeDir
  when nativeExists
    $ Util.ioOrDie "Removing native state"
    $ removePathForcibly nativeDir
