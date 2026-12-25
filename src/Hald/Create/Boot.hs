module Hald.Create.Boot
  ( createBootEntry,
    placeBootFiles,
    installUki,
    setDefaultBootEntry,
  )
where

import Control.Monad (filterM)
import Data.List (sortOn, stripPrefix)
import Data.Maybe (listToMaybe, mapMaybe)
import Hald.Config qualified as Config
import Hald.Deployment qualified as Dep
import Hald.Source.Types (SourceKind (..))
import Hald.Util qualified as Util
import System.Directory (copyFile, doesFileExist, findExecutable)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.Posix (modificationTime)
import System.Posix.Files (getFileStatus)
import UnliftIO.Async (concurrently)

createBootEntry :: Int -> Config.Config -> IO ()
createBootEntry depId conf = do
  Util.ensureDirExists $ Config.bootPath conf <> "/loader/entries"
  bootTemplateExists <- Util.pathExists (Config.configPath conf <> "/boot.conf")
  if bootTemplateExists
    then do
      templateContent <-
        Util.ioOrDie "Reading boot entry template"
          $ readFile
          $ Config.configPath conf <> "/boot.conf"
      Util.ioOrDie "Creating boot entry" $
        writeFile
          (Config.bootPath conf <> "/loader/entries/" <> show depId <> ".conf")
          (generateBootEntry depId templateContent)
    else Util.fatal $ "No boot entry template found, make sure it exists at " <> Config.configPath conf <> "/boot.conf"

generateBootEntry :: Int -> String -> String
generateBootEntry depId = Util.replaceString "INSERT_DEPLOYMENT" (show depId)

fetchKernelInitrd :: Config.Config -> Dep.Deployment -> IO (FilePath, FilePath)
fetchKernelInitrd conf deployment =
  case Config.rootSource conf of
    OciImage -> fetchModuleKernelInitrd conf deployment
    Native -> do
      let modulesDir =
            Dep.rootDirFor conf (Dep.identifier deployment) <> "/usr/lib/modules"
          bootDir = Config.nativeRootPath conf </> "boot"
      found <- findNativeBootArtifacts modulesDir bootDir
      maybe (fetchModuleKernelInitrd conf deployment) return found

fetchModuleKernelInitrd ::
  Config.Config ->
  Dep.Deployment ->
  IO (FilePath, FilePath)
fetchModuleKernelInitrd conf deployment = do
  let modulesDir =
        Dep.rootDirFor conf (Dep.identifier deployment) <> "/usr/lib/modules"
  (mKernel, mInitrd) <-
    concurrently
      (findModulePath modulesDir "vmlinuz")
      (findModulePath modulesDir "initramfs.img")
  kernel <- requireModuleComponent deployment "vmlinuz" mKernel
  initrd <- requireModuleComponent deployment "initramfs.img" mInitrd
  return (kernel, initrd)

findModulePath :: FilePath -> FilePath -> IO (Maybe FilePath)
findModulePath modulesDir target = do
  fast <- shallowModulePath modulesDir target
  case fast of
    Just p -> return (Just p)
    Nothing -> listToMaybe <$> Util.recursiveFileSearch modulesDir target

shallowModulePath :: FilePath -> FilePath -> IO (Maybe FilePath)
shallowModulePath modulesDir target = do
  entries <- Util.listDirSafe modulesDir
  hits <- filterM (\e -> doesFileExist (modulesDir </> e </> target)) entries
  return $ fmap (\e -> modulesDir </> e </> target) (listToMaybe hits)

requireModuleComponent ::
  Dep.Deployment ->
  FilePath ->
  Maybe FilePath ->
  IO FilePath
requireModuleComponent deployment target mPath =
  case mPath of
    Just path -> return path
    Nothing ->
      Util.fatal
        ("No " <> target <> " found in deployment " <> show (Dep.identifier deployment))

findNativeBootArtifacts ::
  FilePath ->
  FilePath ->
  IO (Maybe (FilePath, FilePath))
findNativeBootArtifacts modulesDir bootDir = do
  moduleDirs <- Util.listDirSafe modulesDir
  bootNames <- Util.listDirSafe bootDir
  moduleKernels <- fmap concat $ mapM moduleKernel moduleDirs
  bootKernels <- fmap concat $ mapM bootKernel bootNames
  blsPairs <- findBLSArtifacts bootDir
  standardCandidates <-
    mapM completeCandidate (moduleKernels <> bootKernels)
  blsCandidates <-
    mapM
      (\(_, kernel, initrd) -> candidateWithInitrd kernel initrd)
      blsPairs
  let ordered =
        reverse $
          sortOn
            (\(time, kernel, _) -> (time, kernel))
            (mapMaybe id (standardCandidates <> blsCandidates))
  return $ case ordered of
    ((_, kernel, initrd) : _) -> Just (kernel, initrd)
    [] -> Nothing
  where
    moduleKernel version = do
      let kernel = modulesDir </> version </> "vmlinuz"
      exists <- doesFileExist kernel
      return $ if exists then [(version, kernel)] else []

    bootKernel name =
      case stripPrefix "vmlinuz-" name of
        Nothing -> return []
        Just version -> do
          let kernel = bootDir </> name
          exists <- doesFileExist kernel
          return $ if exists then [(version, kernel)] else []

    completeCandidate (version, kernel) = do
      mInitrd <-
        firstExisting
          [ bootDir </> ("initramfs-" <> version <> ".img"),
            bootDir </> ("initrd-" <> version <> ".img"),
            bootDir </> ("initrd.img-" <> version),
            modulesDir </> version </> "initramfs.img"
          ]
      case mInitrd of
        Nothing -> return Nothing
        Just initrd -> candidateWithInitrd kernel initrd

    candidateWithInitrd kernel initrd = do
      mStatus <- Util.safeCall $ getFileStatus kernel
      return $
        fmap
          (\st -> (modificationTime st, kernel, initrd))
          mStatus

findBLSArtifacts :: FilePath -> IO [(FilePath, FilePath, FilePath)]
findBLSArtifacts bootDir = do
  linuxPaths <- Util.recursiveFileSearch bootDir "linux"
  fmap concat $ mapM pairFor linuxPaths
  where
    pairFor linuxPath = do
      let initrdPath = takeDirectory linuxPath </> "initrd"
      initrdExists <- doesFileExist initrdPath
      return $
        if initrdExists
          then
            [ ( takeFileName (takeDirectory linuxPath),
                linuxPath,
                initrdPath
              )
            ]
          else []

firstExisting :: [FilePath] -> IO (Maybe FilePath)
firstExisting paths = do
  existing <- filterM doesFileExist paths
  return $ listToMaybe existing

placeBootFiles :: Config.Config -> Dep.Deployment -> IO ()
placeBootFiles conf deployment = do
  (kernel, initrd) <- fetchKernelInitrd conf deployment
  let bootComps = Dep.bootComponents deployment
  case Dep.bootDir bootComps of
    Just x -> do
      copyFile kernel (x <> "/vmlinuz")
      copyFile initrd (x <> "/initramfs.img")
    Nothing -> Util.fatal $ "No boot directory supplied for deployment " <> show (Dep.identifier deployment)

installUki :: Config.Config -> Dep.Deployment -> Maybe String -> IO ()
installUki conf deployment mDigest = do
  (kernel, initrd) <- fetchKernelInitrd conf deployment
  templCmdline <-
    Util.ioOrDie "Reading UKI cmdline"
      $ readFile
      $ Config.configPath conf <> "/cmdline"
  let base =
        Util.removeString "\n" $
          Util.replaceString
            "INSERT_DEPLOYMENT"
            (show $ Dep.identifier deployment)
            templCmdline
      cmdline = case mDigest of
        Nothing -> base
        Just h -> base <> " hald.digest=" <> h
  Util.printInfo ("UKI cmdline: " <> cmdline) (Config.interactive conf)
  let bootComps = Dep.bootComponents deployment
  case Dep.ukiPath bootComps of
    Just x ->
      Util.ioOrDie "Building UKI" $
        Util.runProcess_
          "ukify"
          [ "build",
            "--linux=" <> kernel,
            "--initrd=" <> initrd,
            "--cmdline=" <> cmdline,
            "--output=" <> x
          ]
    Nothing -> Util.fatal $ "No UKI path supplied for deployment " <> show (Dep.identifier deployment)

setDefaultBootEntry :: Int -> IO ()
setDefaultBootEntry dep =
  findExecutable "bootctl"
    >>= maybe
      (return ())
      ( \_ ->
          Util.catchInfoPrint
            False
            "Failed setting default boot entry"
            ( Util.runProcess_
                "bootctl"
                ["set-default", "*" <> show dep <> "*"]
            )
      )
