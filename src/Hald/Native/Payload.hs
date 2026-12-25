module Hald.Native.Payload
  ( payloadInstalled,
    installPayloadFrom,
    ensurePayload,
  )
where

import Control.Monad (forM_, unless, when)
import Hald.Config qualified as Config
import Hald.Source.Container qualified as Container
import Hald.Util (TreeAction (..), WalkStrategy (..))
import Hald.Util qualified as Util
import System.Directory (copyFileWithMetadata, createDirectoryIfMissing, doesDirectoryExist, doesFileExist)
import System.FilePath (makeRelative, (</>))
import System.Posix.Files (fileMode, setFileMode)

data PayloadFile = PayloadFile
  { payloadSource :: FilePath,
    payloadDestination :: FilePath,
    payloadExecutable :: Bool
  }

fixedPayloadFiles :: [PayloadFile]
fixedPayloadFiles =
  [ PayloadFile "app/hald" "usr/bin/hald" True,
    PayloadFile "app/move-mount" "usr/bin/move-mount" True,
    PayloadFile "app/boot/hald-boot.sh" "usr/libexec/hald-boot.sh" True,
    PayloadFile
      "app/boot/initramfs-tools/hook"
      "usr/share/initramfs-tools/hooks/hald"
      True,
    PayloadFile
      "app/boot/initramfs-tools/init-bottom-script"
      "usr/share/initramfs-tools/scripts/init-bottom/hald"
      True,
    PayloadFile
      "app/boot/dracut.conf.d/90-hald.conf"
      "etc/dracut.conf.d/90-hald.conf"
      False
  ]

systemdServiceFile :: PayloadFile
systemdServiceFile =
  PayloadFile
    "app/boot/hald-boot.service"
    "usr/lib/systemd/system/hald-boot.service"
    False

payloadInstalled :: Config.Config -> IO Bool
payloadInstalled conf = do
  let nativeRoot = Config.nativeRootPath conf
  useSystemd <- detectSystemd nativeRoot
  let files = fixedPayloadFiles <> [systemdServiceFile | useSystemd]
      dracutMarker = nativeRoot </> "usr/lib/dracut/modules.d/90hald/module-setup.sh"
  fileChecks <-
    mapM
      (doesFileExist . (nativeRoot </>) . payloadDestination)
      files
  dracutExists <- doesFileExist dracutMarker
  return $ and (dracutExists : fileChecks)

installPayloadFrom :: Config.Config -> FilePath -> IO ()
installPayloadFrom conf mountRoot = do
  let nativeRoot = Config.nativeRootPath conf
  useSystemd <- detectSystemd nativeRoot
  let files = fixedPayloadFiles <> [systemdServiceFile | useSystemd]
  forM_ files (installPayloadFile mountRoot nativeRoot)
  installDracutModule mountRoot nativeRoot useSystemd

ensurePayload :: Config.Config -> Bool -> IO ()
ensurePayload conf shouldUpdate = do
  installed <- payloadInstalled conf
  if shouldUpdate
    then do
      changed <-
        Container.pullImageUri
          (Config.interactive conf)
          (Config.haldImage conf)
      when (changed || not installed) installFromImage
    else unless installed installFromImage
  where
    installFromImage =
      Container.withMountedImage
        "hald-payload"
        (Config.haldImage conf)
        (installPayloadFrom conf)

detectSystemd :: FilePath -> IO Bool
detectSystemd nativeRoot = do
  usrSystemd <- doesFileExist (nativeRoot </> "usr/lib/systemd/systemd")
  if usrSystemd
    then return True
    else doesFileExist (nativeRoot </> "lib/systemd/systemd")

installPayloadFile :: FilePath -> FilePath -> PayloadFile -> IO ()
installPayloadFile mountRoot nativeRoot file = do
  let source = mountRoot </> payloadSource file
      destination = nativeRoot </> payloadDestination file
  exists <- doesFileExist source
  unless exists $
    Util.fatal ("Missing payload file in hald image: " <> source)
  Util.ioOrDie ("Installing payload file " <> payloadDestination file) $
    if payloadExecutable file
      then
        Util.withAtomicFile destination $ \tmpPath -> do
          copyFileWithMetadata source tmpPath
          setFileMode tmpPath 0o755
      else Util.installFile source destination

installDracutModule :: FilePath -> FilePath -> Bool -> IO ()
installDracutModule mountRoot nativeRoot useSystemd = do
  let variant = if useSystemd then "90hald" else "90hald-systemdless"
      sourceRoot = mountRoot </> "app/boot" </> variant
      destinationRoot = nativeRoot </> "usr/lib/dracut/modules.d/90hald"
      mapPath path =
        let rel = makeRelative sourceRoot path
         in if rel == "."
              then destinationRoot
              else destinationRoot </> rel
  exists <- doesDirectoryExist sourceRoot
  unless exists $
    Util.fatal ("Missing payload dracut module in hald image: " <> sourceRoot)
  let action =
        TreeAction
          { dirAction = \path status -> do
              let destination = mapPath path
              Util.ioOrDie "Creating dracut module directory" $
                createDirectoryIfMissing True destination
              setFileMode destination (fileMode status),
            symAction = \path status ->
              Util.mirrorSymEntry mapPath path status,
            fileAction = \path _ ->
              Util.ioOrDie ("Installing dracut module file " <> mapPath path) $
                Util.installFile path (mapPath path)
          }
  Util.walkTree ParallelMax action sourceRoot
