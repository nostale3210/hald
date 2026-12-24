module Hald.Cas.AssetMap
  ( TreeEntry (..),
    AssetMap,
    loadAssetMap,
    referencedObjects,
    withAssetMapWriter,
  )
where

import Control.Concurrent.MVar (newMVar, withMVar)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as B8
import Data.HashMap.Strict qualified as HashMap
import Data.HashSet qualified as HashSet
import System.IO (Handle, IOMode (WriteMode), withFile)

data TreeEntry
  = TreeDir
  | TreeSymlink !B8.ByteString
  | TreeFile !B8.ByteString
  | TreeEmpty

type AssetMap = HashMap.HashMap B8.ByteString TreeEntry

loadAssetMap :: FilePath -> IO (Maybe AssetMap)
loadAssetMap path = do
  content <- BS.readFile path
  return $ HashMap.fromList <$> traverse parseEntry (B8.lines content)

parseEntry :: B8.ByteString -> Maybe (B8.ByteString, TreeEntry)
parseEntry line = case B8.split '\t' line of
  [tag, p] | tag == B8.singleton 'D' -> Just (p, TreeDir)
  [tag, p] | tag == B8.singleton 'E' -> Just (p, TreeEmpty)
  [tag, p, t] | tag == B8.singleton 'S' -> Just (p, TreeSymlink t)
  [tag, p, o] | tag == B8.singleton 'F' -> Just (p, TreeFile o)
  _ -> Nothing

referencedObjects :: AssetMap -> HashSet.HashSet B8.ByteString
referencedObjects = HashMap.foldl' addReference HashSet.empty
  where
    addReference refs entry = case entry of
      TreeFile casObject -> HashSet.insert casObject refs
      _ -> refs

withAssetMapWriter :: FilePath -> ((FilePath -> TreeEntry -> IO ()) -> IO a) -> IO a
withAssetMapWriter path body =
  withFile path WriteMode $ \handle -> do
    lock <- newMVar ()
    body $ \rel entry ->
      let !key = B8.pack rel
       in withMVar lock $ \_ ->
            writeAssetRecord handle key entry

writeAssetRecord :: Handle -> B8.ByteString -> TreeEntry -> IO ()
writeAssetRecord handle path entry = case entry of
  TreeDir -> B8.hPutStrLn handle $ B8.pack "D\t" <> path
  TreeEmpty -> B8.hPutStrLn handle $ B8.pack "E\t" <> path
  TreeSymlink target -> B8.hPutStrLn handle $ B8.pack "S\t" <> path <> B8.pack "\t" <> target
  TreeFile casPath -> B8.hPutStrLn handle $ B8.pack "F\t" <> path <> B8.pack "\t" <> casPath
