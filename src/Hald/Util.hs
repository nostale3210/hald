module Hald.Util where

import Control.Concurrent (forkIO, getNumCapabilities, threadDelay)
import Control.Concurrent qualified as Conc
import Control.Concurrent.STM qualified as Stm
import Control.Exception (IOException, bracket, catch, handle, try)
import Control.Monad (forM_, forever, unless, void, when)
import Data.ByteString.Char8 qualified as C
import Data.Either (fromRight)
import Data.List (isInfixOf, sort)
import Data.Maybe (isJust)
import System.Directory (copyFileWithMetadata, createDirectoryIfMissing, doesDirectoryExist, doesPathExist, findExecutable, getSymbolicLinkTarget, listDirectory, removeFile, renameFile)
import System.Directory.OsPath qualified as DirOs
import System.Environment (getArgs, getExecutablePath)
import System.Exit (ExitCode (..))
import System.FileLock (SharedExclusive (Exclusive), lockFile, tryLockFile)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (hClose, hIsTerminalDevice, hPutStrLn, openTempFile, stderr, stdout)
import System.IO.Error (isDoesNotExistError)
import System.OsPath (OsPath, decodeFS, encodeFS)
import System.OsPath qualified as OsPath
import System.Posix (executeFile, getRealUserID, raiseSignal, sigINT, sigTERM)
import System.Posix.Files (FileStatus, createSymbolicLink, fileMode, getSymbolicLinkStatus, isDirectory, isSymbolicLink, setFileMode)
import System.Process (readProcess, readProcessWithExitCode)
import UnliftIO.Async (forConcurrently_)

data MessageContainer
  = MessageContainer {interactive :: Bool, channel :: Stm.TChan String}

data WalkStrategy = Sequential | ParallelN Int | ParallelMax

data TreeAction = TreeAction
  { dirAction :: FilePath -> FileStatus -> IO (),
    symAction :: FilePath -> FileStatus -> IO (),
    fileAction :: FilePath -> FileStatus -> IO ()
  }

removeString :: String -> String -> String
removeString mtch = replaceString mtch ""

replaceString :: String -> String -> String -> String
replaceString mtch rplc str =
  case str of
    [] -> []
    [x] ->
      if [x] == mtch
        then rplc
        else [x]
    x : xs ->
      if take ln str == mtch
        then replaceString mtch rplc (rplc <> drop ln str)
        else x : replaceString mtch rplc xs
  where
    ln = length mtch

takeUntil :: String -> Char -> String
takeUntil input stopChar =
  case input of
    [x] -> if x == stopChar then "" else [x]
    x : xs ->
      if x == stopChar
        then ""
        else [x] <> takeUntil xs stopChar
    _ -> input

splitOnChar :: Char -> String -> [String]
splitOnChar c s = case break (== c) s of
  (w, []) -> [w]
  (w, _ : r) -> w : splitOnChar c r

newIdentifier :: [Int] -> Int
newIdentifier idents =
  case idents of
    [] -> 0
    _ -> succ $ maximum idents

startsWithDigit :: String -> Bool
startsWithDigit (d : _) = d `elem` ['0' .. '9']
startsWithDigit _ = False

startsWithDotDigit :: String -> Bool
startsWithDotDigit ('.' : d : _) = d `elem` ['0' .. '9']
startsWithDotDigit _ = False

pathExists :: FilePath -> IO Bool
pathExists path = ioOrDefault False $ doesPathExist path

ensureDirExists :: FilePath -> IO ()
ensureDirExists dir =
  doesDirectoryExist dir >>= \dirExistence ->
    unless dirExistence $
      catchInfoPrint
        False
        ("Couldn't create missing directory " <> dir)
        (createDirectoryIfMissing True dir)

createSymlink :: FilePath -> FilePath -> IO ()
createSymlink target link = do
  catch (removeFile link) (\e -> if isDoesNotExistError e then return () else ioError e)
  catch (createSymbolicLink target link) ioError

quietReadProcess :: FilePath -> [String] -> String -> IO String
quietReadProcess cmd args input = do
  (ec, out, _) <- readProcessWithExitCode cmd args input
  case ec of
    ExitSuccess -> return $ case reverse out of
      ('\n' : rest) -> reverse rest
      _ -> out
    ExitFailure n -> ioError (userError (cmd <> " failed with exit code " <> show n))

runProcess_ :: FilePath -> [String] -> IO ()
runProcess_ cmd args = void $ quietReadProcess cmd args ""

recursiveFileSearch :: FilePath -> FilePath -> IO [FilePath]
recursiveFileSearch rootDir fileName = do
  ref <- Stm.newTVarIO []
  let match path =
        when (takeFileName path == fileName)
          $ Stm.atomically
          $ Stm.modifyTVar' ref (path :)
      action =
        TreeAction
          { dirAction = \_ _ -> return (),
            symAction = \p _ -> match p,
            fileAction = \p _ -> match p
          }
  walkTree ParallelMax action rootDir
  sort <$> Stm.readTVarIO ref

relabelSeLinuxPath :: FilePath -> FilePath -> FilePath -> IO ()
relabelSeLinuxPath rootPath contexts bp = do
  ioOrDie "Relabeling boot directory" $
    runProcess_ "restorecon" ["-RF", bp]
  ioOrDie "Relabeling root directory" $ do
    createSymlink "usr/lib" (rootPath <> "/lib")
    createSymlink "usr/lib64" (rootPath <> "/lib64")
    threads <- getNumCapabilities
    ioOrPass $
      runProcess_
        "chroot"
        [rootPath, "/usr/bin/setfiles", "-F", "-T", show threads, contexts, "/"]

getUserId :: IO Int
getUserId = fromIntegral <$> getRealUserID

rootCheck :: IO Bool
rootCheck = (== 0) <$> getUserId

acquireLock :: FilePath -> IO Bool
acquireLock fp = do
  ensureDirExists $ takeDirectory fp
  lockRes <- tryLockFile fp Exclusive
  case lockRes of
    Just _ -> return True
    Nothing -> do
      C.putStrLn $ C.pack "Waiting to acquire lock..."
      _ <- lockFile fp Exclusive
      return True

signKernel :: FilePath -> Int -> FilePath -> IO Bool
signKernel bp dep target =
  let kernelPath = bp </> show dep <> target
   in pathExists kernelPath >>= \kernelExists ->
        if kernelExists
          then
            ioOrDefault False $
              runProcess_ "sbctl" ["sign", kernelPath] >> return True
          else
            fatalWith ("Kernel for deployment " <> show dep <> " doesn't seem to exist.") False

genericRootfulPreproc :: FilePath -> Bool -> Bool -> IO MessageContainer
genericRootfulPreproc lockPath interactive inhibit = do
  isRoot <- rootCheck
  unless isRoot $ error "This action needs elevated privileges!"

  systemdAvailable <- checkSystemdInhibit
  when (systemdAvailable && inhibit) execWithSystemdInhibit

  isLocked <- acquireLock lockPath
  unless isLocked $ error "Couldn't acquire lock!"

  msgChannel <- Stm.atomically Stm.newTChan
  let msgCont = MessageContainer {interactive = interactive, channel = msgChannel}
  _ <- forkIO (printChannelMsg (channel msgCont) $ C.pack "|/-\\")
  return msgCont

checkInteractive :: IO Bool
checkInteractive = hIsTerminalDevice stdout

checkSystemdInhibit :: IO Bool
checkSystemdInhibit = isJust <$> findExecutable "systemd-inhibit"

hasMountBeneath :: IO Bool
hasMountBeneath = ioOrDefault False $ do
  (ec, out, _) <- readProcessWithExitCode "mount" ["--help"] ""
  return $ ec == ExitSuccess && "--beneath" `isInfixOf` out

execWithSystemdInhibit :: IO ()
execWithSystemdInhibit =
  getArgs >>= \cmdArgs ->
    getExecutablePath >>= \execPath ->
      catch
        ( executeFile
            "systemd-inhibit"
            True
            ( "--what=idle:sleep:shutdown"
                : "--who=hald-rootful-ops"
                : "--why=Managing deployments"
                : "--"
                : execPath
                : "--skip-systemd-inhibit"
                : cmdArgs
            )
            Nothing
        )
        ( \e ->
            let _ = show (e :: IOException)
             in raiseSignal sigINT
        )

setSystemThreads :: Int -> IO ()
setSystemThreads maxThreads = do
  nproc <- ioOrDefault "1" $ readProcess "nproc" [] ""
  let threads = read nproc :: Int
  Conc.setNumCapabilities $ min threads maxThreads

printProgress :: MessageContainer -> String -> IO ()
printProgress msgCont status =
  if interactive msgCont
    then Stm.atomically $ Stm.writeTChan (channel msgCont) status
    else C.putStrLn . C.pack $ "[Progress] " <> status

printInfo :: String -> Bool -> IO ()
printInfo status interactive =
  if interactive
    then C.putStrLn . C.pack $ "\r\ESC[K[Info] " <> status
    else C.putStrLn . C.pack $ "[Info] " <> status

catchInfoPrint :: Bool -> String -> IO () -> IO ()
catchInfoPrint interactive msg action =
  catch action (\e -> printInfo (msg <> "; " <> show (e :: IOException)) interactive)

printChannelMsg :: Stm.TChan String -> C.ByteString -> IO ()
printChannelMsg channel bar = do
  status <- Stm.atomically $ Stm.readTChan channel
  C.putStr $! C.pack "\r\ESC[K[" <> C.pack [C.head bar] <> C.pack "] " <> C.pack status
  Conc.threadDelay 100000
  channelEmpty <- Stm.atomically $ Stm.isEmptyTChan channel
  when channelEmpty (Stm.atomically $ Stm.unGetTChan channel status)
  printChannelMsg channel (C.append (C.tail bar) (C.pack [C.head bar]))

fatal :: String -> IO a
fatal msg = hPutStrLn stderr msg >> raiseSignal sigTERM >> forever (threadDelay maxBound)

fatalWith :: String -> a -> IO a
fatalWith msg _ = fatal msg

ioOrDie :: String -> IO a -> IO a
ioOrDie desc = handle handler
  where
    handler (e :: IOException) = fatal $ desc <> ": " <> show e

ioOrPass :: IO a -> IO ()
ioOrPass = void . try @IOException

safeCall :: IO a -> IO (Maybe a)
safeCall = fmap (either (const Nothing) Just) . try @IOException

ioOrDefault :: a -> IO a -> IO a
ioOrDefault def action = fromRight def <$> try @IOException action

listDirSafe :: FilePath -> IO [FilePath]
listDirSafe dir = ioOrDefault [] $ listDirectory dir

listDirSafeOs :: OsPath -> IO [OsPath]
listDirSafeOs dir = ioOrDefault [] $ DirOs.listDirectory dir

tryStat :: FilePath -> IO (Maybe FileStatus)
tryStat = safeCall . getSymbolicLinkStatus

walkTree :: WalkStrategy -> TreeAction -> FilePath -> IO ()
walkTree Sequential action root = walkSequential action root
walkTree (ParallelN n) action root = walkParallel n action root
walkTree ParallelMax action root =
  getNumCapabilities >>= \n -> walkParallel n action root

walkSequential :: TreeAction -> FilePath -> IO ()
walkSequential action root = walk root
  where
    walk path = do
      mStat <- tryStat path
      case mStat of
        Nothing -> return ()
        Just s
          | isDirectory s -> do
              dirAction action path s
              entries <- listDirSafe path
              forM_ entries $ \entry -> do
                let !child = path </> entry
                walk child
          | isSymbolicLink s -> symAction action path s
          | otherwise -> fileAction action path s

walkParallel :: Int -> TreeAction -> FilePath -> IO ()
walkParallel n action root = do
  queue <- Stm.newTQueueIO
  pending <- Stm.newTVarIO (0 :: Int)
  done <- Stm.newTVarIO False
  rootOs <- encodeFS root

  let chunkSize = 256 :: Int

      queueRoot = Stm.atomically $ do
        Stm.writeTQueue queue rootOs
        Stm.modifyTVar' pending (+ 1)

      finishOne = Stm.atomically $ do
        p <- Stm.readTVar pending
        let !p' = p - 1
        Stm.writeTVar pending p'
        when (p' == 0) $ Stm.writeTVar done True

      queueChildren opath names = queueChunk 0 [] names
        where
          flushChunk [] = return ()
          flushChunk chunk =
            Stm.atomically $ do
              mapM_ (Stm.writeTQueue queue) (reverse chunk)
              Stm.modifyTVar' pending (+ length chunk)

          queueChunk _ acc [] = flushChunk acc
          queueChunk !k !acc (name : rest)
            | k >= chunkSize = do
                flushChunk acc
                let !child = opath OsPath.</> name
                queueChunk 1 [child] rest
            | otherwise = do
                let !child = opath OsPath.</> name
                queueChunk (k + 1) (child : acc) rest

      process opath = do
        path <- decodeFS opath
        mStat <- tryStat path
        case mStat of
          Nothing -> finishOne
          Just s
            | isDirectory s -> do
                dirAction action path s
                names <- listDirSafeOs opath
                queueChildren opath names
                finishOne
            | isSymbolicLink s -> symAction action path s >> finishOne
            | otherwise -> fileAction action path s >> finishOne

      takeTask =
        Stm.orElse
          (Just <$> Stm.readTQueue queue)
          ( do
              finished <- Stm.readTVar done
              unless finished Stm.retry
              return Nothing
          )

      worker = do
        mPath <- Stm.atomically takeTask
        case mPath of
          Nothing -> return ()
          Just opath -> process opath >> worker

  queueRoot
  forConcurrently_ [1 .. max 1 n] (const worker)

mirrorTree :: WalkStrategy -> FilePath -> (FilePath -> FilePath) -> IO ()
mirrorTree strategy src mapPath =
  walkTree strategy action src
  where
    action =
      TreeAction
        { dirAction = \p s -> mirrorDirEntry mapPath p s,
          symAction = \p s -> mirrorSymEntry mapPath p s,
          fileAction = \p s -> mirrorFileEntry mapPath p s
        }

mirrorEntry :: (FilePath -> FilePath) -> FilePath -> FileStatus -> IO ()
mirrorEntry mapPath path status
  | isDirectory status = mirrorDirEntry mapPath path status
  | isSymbolicLink status = mirrorSymEntry mapPath path status
  | otherwise = mirrorFileEntry mapPath path status

mirrorDirEntry :: (FilePath -> FilePath) -> FilePath -> FileStatus -> IO ()
mirrorDirEntry mapPath p s = do
  let d = mapPath p
  ensureDirExists d
  setFileMode d (fileMode s)

mirrorSymEntry :: (FilePath -> FilePath) -> FilePath -> FileStatus -> IO ()
mirrorSymEntry mapPath p _ = do
  let d = mapPath p
  symTarget <- getSymbolicLinkTarget p
  ensureDirExists (takeDirectory d)
  createSymlink symTarget d

mirrorFileEntry :: (FilePath -> FilePath) -> FilePath -> FileStatus -> IO ()
mirrorFileEntry mapPath p _ = do
  let d = mapPath p
  ensureDirExists (takeDirectory d)
  copyFileWithMetadata p d

withAtomicFile :: FilePath -> (FilePath -> IO ()) -> IO ()
withAtomicFile destination action = do
  let directory = takeDirectory destination
  createDirectoryIfMissing True directory
  bracket
    (openTempFile directory ".hald.tmp")
    ( \(tmpPath, tmpHandle) -> do
        _ <- try @IOException $ hClose tmpHandle
        _ <- try @IOException $ removeFile tmpPath
        return ()
    )
    ( \(tmpPath, tmpHandle) -> do
        hClose tmpHandle
        action tmpPath
        renameFile tmpPath destination
    )

installFile :: FilePath -> FilePath -> IO ()
installFile source destination =
  withAtomicFile destination $ \tmpPath ->
    copyFileWithMetadata source tmpPath
