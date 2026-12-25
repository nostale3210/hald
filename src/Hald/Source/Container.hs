module Hald.Source.Container
  ( withPreparedRoot,
    withMountedImage,
    pullImageUri,
    updateSource,
    buildSource,
  )
where

import Control.Exception (bracket, bracketOnError)
import Hald.Config qualified as Config
import Hald.Source.Types (PreparedRoot (..))
import Hald.Util qualified as Util
import System.Process (callProcess, readProcess)

withMountedImage :: String -> String -> (FilePath -> IO a) -> IO a
withMountedImage containerName uri action =
  bracket
    (mountContainer containerName uri)
    ( \_ -> do
        umountContainer containerName
        rmContainer containerName
    )
    action

withPreparedRoot :: Config.Config -> Int -> (PreparedRoot -> IO a) -> IO a
withPreparedRoot conf _ action =
  withMountedImage "hald-root" (Config.containerUri conf) $ \mountPath -> do
    layerDirs <- getLayerInfo "hald-root"
    action
      PreparedRoot
        { preparedRootPath = mountPath,
          preparedLayerDirs = layerDirs
        }

createContainer :: String -> String -> IO ()
createContainer podName podUri =
  Util.ioOrDie
    "Creating container"
    (Util.runProcess_ "podman" ["create", "--replace", "--name", podName, podUri])

mountContainer :: String -> String -> IO FilePath
mountContainer podName podUri =
  bracketOnError
    (createContainer podName podUri)
    (\_ -> rmContainer podName)
    ( \_ ->
        Util.ioOrDie
          "Mounting container"
          (Util.quietReadProcess "podman" ["mount", podName] "")
    )

updateSource :: Config.Config -> IO Bool
updateSource conf = pullImageUri (Config.interactive conf) (Config.containerUri conf)

buildSource :: Config.Config -> IO ()
buildSource = buildImage

umountContainer :: String -> IO ()
umountContainer podName =
  Util.catchInfoPrint
    False
    ("Unmounting container " <> podName <> " unsuccessful")
    (Util.runProcess_ "podman" ["unmount", podName])

rmContainer :: String -> IO ()
rmContainer podName =
  Util.catchInfoPrint
    False
    ("Removing container " <> podName <> " unsuccessful")
    (Util.runProcess_ "podman" ["rm", "-f", podName])

buildImage :: Config.Config -> IO ()
buildImage conf =
  Util.ioOrDie "Building container image" $ do
    Util.printInfo "Building custom container image..." (Config.interactive conf)
    callProcess
      "podman"
      [ "build",
        "--isolation=chroot",
        "--build-arg=SOURCE_IMAGE=" <> Config.containerUri conf,
        "-t",
        Config.localTag conf,
        Config.configPath conf
      ]
    Util.printInfo "Container build completed." (Config.interactive conf)

pullImageUri :: Bool -> String -> IO Bool
pullImageUri interactive uri = do
  curDigest <-
    Util.ioOrDefault "" $
      readProcess "podman" ["inspect", "--format", "'{{.Digest}}'", uri] []
  upstrDigest <-
    Util.ioOrDefault "" $
      readProcess "skopeo" ["inspect", "--format", "'{{.Digest}}'", "docker://" <> uri] []
  if curDigest == upstrDigest
    then Util.printInfo "Latest image already pulled" interactive >> return False
    else do
      Util.printInfo ("Pulling image " <> uri <> "...") interactive
      Util.ioOrDie "Pulling image" $ callProcess "podman" ["pull", uri]
      Util.printInfo "Image pull completed." interactive
      return True

getLayerInfo :: String -> IO [FilePath]
getLayerInfo name = do
  lower <-
    Util.ioOrDie
      "Getting container layer directories"
      ( Util.quietReadProcess
          "podman"
          ["inspect", "--format", "{{index .GraphDriver.Data \"LowerDir\"}}", name]
          ""
      )
  return $ filter (not . null) $ Util.splitOnChar ':' lower
