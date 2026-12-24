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
import System.IO (BufferMode (BlockBuffering), IOMode (WriteMode), hSetBuffering, withFile)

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
    hSetBuffering handle (BlockBuffering Nothing)
    lock <- newMVar ()
    body $ \rel entry ->
      let !line = formatAssetRecord (B8.pack rel) entry
       in withMVar lock $ \_ ->
            BS.hPut handle line

formatAssetRecord :: BS.ByteString -> TreeEntry -> BS.ByteString
formatAssetRecord path entry = case entry of
  TreeDir -> BS.concat [dirPrefix, path, newline]
  TreeEmpty -> BS.concat [emptyPrefix, path, newline]
  TreeSymlink target -> BS.concat [symPrefix, path, tab, target, newline]
  TreeFile casPath -> BS.concat [filePrefix, path, tab, casPath, newline]
  where
    dirPrefix = B8.pack "D\t"
    emptyPrefix = B8.pack "E\t"
    symPrefix = B8.pack "S\t"
    filePrefix = B8.pack "F\t"
    tab = B8.pack "\t"
    newline = B8.pack "\n"
