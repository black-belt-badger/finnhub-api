{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (forM_, unless, when)
import Data.Aeson (FromJSON, Value, eitherDecodeStrict', encode, withObject, (.:))
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isControl, isDigit)
import Data.List (isPrefixOf, isSuffixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Distribution.ModuleName (ModuleName)
import Distribution.PackageDescription
  ( CondTree (condTreeData), Library (exposedModules), condLibrary, condSubLibraries )
import Distribution.Simple.PackageDescription (readGenericPackageDescription)
import Distribution.Pretty (prettyShow)
import Distribution.Verbosity (silent)
import Network.URI (URI (..), parseURIReference, relativeTo, unEscapeString)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import System.Environment (getArgs)
import System.FilePath.Posix ((</>), takeDirectory, takeExtension)
import Text.HTML.TagSoup (Tag (..), parseTags, renderTags)

type Files = Map.Map FilePath BS.ByteString
type Html = [Tag T.Text]

main :: IO ()
main = do
  args <- getArgs
  case args of
    [version, cabalFile, coreDir, transportDir, output] -> assemble version cabalFile coreDir transportDir output
    _ -> fail "Usage: AssembleHaddock VERSION CABAL_FILE CORE_DOCS TRANSPORT_DOCS OUTPUT"

assemble :: String -> FilePath -> FilePath -> FilePath -> FilePath -> IO ()
assemble version cabalFile coreDir transportDir output = do
  description <- readGenericPackageDescription silent cabalFile
  coreModules <- maybe (fail "Expected the core library") (pure . modules) (condLibrary description)
  case map (modules . snd) (condSubLibraries description) of
    [transportModules] -> do
      core <- readFiles coreDir
      transport <- readFiles (transportDir </> "transport")
      mapM_ (require core) coreModules
      mapM_ (require transport) transportModules
      checkMetadata core
      checkMetadata transport

      coreIndex <- readJson core "doc-index.json" :: IO [Value]
      transportIndex <- readJson transport "doc-index.json" :: IO [Value]
      searchIndex <- either fail pure (traverse quickJumpLink (coreIndex ++ transportIndex))
      transportSearch <- either fail pure (traverse quickJumpLink transportIndex)
      let rootTransportPages = Map.fromList
            [(path, replaceTransportIndex bytes) | path <- transportModules, Just bytes <- [Map.lookup path transport]]
          rootTransportSources = Map.filterWithKey (\path _ -> "src/" `isPrefixOf` path) transport
          transportFiles = Map.mapKeys ("transport/" ++)
            (Map.insert "index.html" (landing ("finnhub-api " ++ version ++ " transport")
              ([("Package documentation", "../index.html"), ("Transport symbol index", "doc-index.html")]
              ++ moduleLinks transportModules)) (portableTransport transport))
      rootFiles <- combine core rootTransportPages >>= flip combine rootTransportSources
      allFiles <- combine rootFiles transportFiles
      let files = Map.insert "doc-index.json" (BL.toStrict (encode (coreIndex ++ transportIndex))) $
            Map.insert "index.html" (landing ("finnhub-api " ++ version)
              ([("Core symbol index", "doc-index.html"), ("Transport modules", "transport/index.html"), ("Changelog", "CHANGELOG.md")]
              ++ moduleLinks (coreModules ++ transportModules))) allFiles
          prefix = "/package/finnhub-api-" ++ version ++ "/docs/"
          anchors = Map.map htmlAnchors (htmlFiles files)
          repaired = Map.mapWithKey (repairPage prefix files anchors) files
          localAnchors = Map.map htmlAnchors (htmlFiles repaired)
          pageLinks = [(path, link) | (path, tags) <- Map.toList (htmlFiles repaired), link <- htmlLinks tags]
          quickLinks = map ((,) "doc-index.json") searchIndex
            ++ map ((,) "transport/doc-index.json") transportSearch
          checked = [(source, link, target) | (source, link) <- pageLinks,
                       Just target <- [resolve prefix source link]]
      forM_ checked (checkLink repaired localAnchors False)
      forM_ quickLinks $ \(source, link) ->
        case resolve prefix source link of
          Nothing -> fail ("Nonlocal Quick Jump target: " ++ link)
          Just target -> checkLink repaired localAnchors True (source, link, target)
      checkStreamFrame prefix repaired localAnchors
      let buildRoot = encodeUtf8 (T.pack (takeDirectory (takeDirectory coreDir)) <> "/")
      forM_ (Map.toList repaired) $ \(path, bytes) -> do
        unless (all (\char -> not (isControl char) && char `notElem` ("\\:*?\"<>|" :: String)) path) $
          fail ("Nonportable bundle path: " ++ path)
        when (any (`BS.isInfixOf` bytes) ["file:///", buildRoot]) $
          fail ("Local build path in " ++ path)
        let destination = output </> path
        createDirectoryIfMissing True (takeDirectory destination)
        BS.writeFile destination bytes
      putStrLn ("Verified " ++ show (length coreModules + length transportModules) ++ " public module pages and "
        ++ show (length checked + length quickLinks) ++ " local link and Quick Jump targets")
    _ -> fail "Expected one transport library"
  where
    modules = map modulePage . exposedModules . condTreeData
    modulePage :: ModuleName -> FilePath
    modulePage name = map (\char -> if char == '.' then '-' else char) (prettyShow name) ++ ".html"

readFiles :: FilePath -> IO Files
readFiles root = Map.fromList <$> walk ""
  where
    walk dir = do
      entries <- listDirectory (root </> dir)
      concat <$> traverse (readEntry . (dir </>)) entries
    readEntry path = do
      directory <- doesDirectoryExist (root </> path)
      if directory then walk path else do
        bytes <- BS.readFile (root </> path)
        pure [(path, bytes)]

require :: Files -> FilePath -> IO ()
require files path =
  unless (maybe False (not . BS.null) (Map.lookup path files)) (fail ("Missing public module " ++ path))

combine :: Files -> Files -> IO Files
combine left right = do
  forM_ (Map.toList (Map.intersectionWith (==) left right)) $ \(path, same) ->
    unless same (fail ("Components disagree on " ++ path))
  pure (Map.union left right)

portableTransport :: Files -> Files
portableTransport = Map.mapKeys rename
  where
    rename "finnhub-api:transport.txt" = "finnhub-api-transport.txt"
    rename path = path

readJson :: FromJSON a => Files -> FilePath -> IO a
readJson files path = do
  bytes <- maybe (fail ("Missing " ++ path)) pure (Map.lookup path files)
  either (fail . ((path ++ ": ") ++)) pure (eitherDecodeStrict' bytes)

checkMetadata :: Files -> IO ()
checkMetadata files = do
  metadata <- readJson files "meta.json"
  (version, quickJump) <- either fail pure $ parseEither (withObject "Haddock metadata" $ \fields ->
    (,) <$> fields .: "haddock_version" <*> fields .: "quickjump_version") metadata
  unless (not (T.null version) && quickJump == (1 :: Int)) (fail "Unsupported Haddock metadata")

quickJumpLink :: Value -> Either String String
quickJumpLink = parseEither (withObject "Quick Jump entry" (.: "link"))

landing :: String -> [(String, FilePath)] -> BS.ByteString
landing title links = encodeUtf8 $ "<!doctype html>" <> renderTags
  ([TagOpen "html" [("lang", "en")], TagOpen "head" [], TagOpen "meta" [("charset", "utf-8")],
    TagOpen "title" [], TagText (T.pack title), TagClose "title",
    TagOpen "link" [("rel", "stylesheet"), ("href", "linuwial.css")], TagClose "head",
    TagOpen "body" [], TagOpen "main" [], TagOpen "h1" [], TagText (T.pack title), TagClose "h1",
    TagOpen "ul" []] ++ concatMap entry links ++ map TagClose ["ul", "main", "body", "html"])
  where
    entry (label, path) =
      [TagOpen "li" [], TagOpen "a" [("href", T.pack path)], TagText (T.pack label), TagClose "a", TagClose "li"]

moduleLinks :: [FilePath] -> [(String, FilePath)]
moduleLinks = map (\path -> (map (\char -> if char == '-' then '.' else char) (take (length path - 5) path), path))

htmlFiles :: Files -> Map.Map FilePath Html
htmlFiles = Map.map (parseTags . decodeUtf8) . Map.filterWithKey (\path _ -> takeExtension path == ".html")

htmlAnchors :: Html -> Set.Set String
htmlAnchors tags = Set.fromList [T.unpack value | TagOpen _ attrs <- tags, (key, value) <- attrs, key `elem` ["id", "name"]]

htmlLinks :: Html -> [String]
htmlLinks tags = [T.unpack value | TagOpen _ attrs <- tags, (key, value) <- attrs, key `elem` ["href", "src"]]

replaceTransportIndex :: BS.ByteString -> BS.ByteString
replaceTransportIndex = encodeUtf8 . T.replace "href=\"doc-index.html\"" "href=\"transport/doc-index.html\"" . decodeUtf8

resolve :: String -> FilePath -> String -> Maybe (FilePath, String)
resolve prefix source link = do
  reference <- parseURIReference link
  let path = uriPath reference
  if not (null (uriScheme reference)) || uriAuthority reference /= Nothing
    then Nothing
    else do
      base <- parseURIReference ("https://bundle.invalid/" ++ source)
      target <- if prefix `isPrefixOf` path then pure (drop (length prefix) path)
        else if "/" `isPrefixOf` path then Nothing
        else pure (drop 1 (uriPath (reference `relativeTo` base)))
      pure (unEscapeString target, unEscapeString (drop 1 (uriFragment reference)))

repairPage :: String -> Files -> Map.Map FilePath (Set.Set String) -> FilePath -> BS.ByteString -> BS.ByteString
repairPage prefix files anchors source bytes
  | takeExtension source /= ".html" = bytes
  | edited == original = bytes
  | otherwise = encodeUtf8 (renderTags edited)
  where
    original = parseTags (decodeUtf8 bytes)
    edited = edit original
    edit (TagOpen "a" attrs : rest)
      | Just href <- lookup "href" attrs
      , Just (target, fragment) <- resolve prefix source (T.unpack href)
      = if target == source && generatedAnchor fragment && not (hasAnchor anchors source fragment)
          then case break (== TagClose "a") rest of
            (label, _ : more) -> label ++ edit more
            _ -> TagOpen "a" attrs : edit rest
          else TagOpen "a" (map (redirect target (T.unpack href)) attrs) : edit rest
    edit (tag : rest) = tag : edit rest
    edit [] = []
    -- Haddock emits self links to inherited methods and source locals without IDs.
    generatedAnchor fragment = "v:" `isPrefixOf` fragment
      || ("local-" `isPrefixOf` fragment && all isDigit (drop 6 fragment))
    redirect target href attr@(key, _)
      | key == "href", Map.notMember target files,
        any (`isPrefixOf` href) ["Finnhub-Internal-", "Finnhub-Account-"],
        ".html" `isSuffixOf` href,
        let path = "src/" ++ map (\char -> if char == '-' then '.' else char) href,
        Just (sourceTarget, _) <- resolve prefix source path,
        Map.member sourceTarget files = (key, T.pack path)
      | otherwise = attr

hasAnchor :: Map.Map FilePath (Set.Set String) -> FilePath -> String -> Bool
hasAnchor anchors path anchor = maybe False (Set.member anchor) (Map.lookup path anchors)

checkLink :: Files -> Map.Map FilePath (Set.Set String) -> Bool -> (FilePath, String, (FilePath, String)) -> IO ()
checkLink files anchors requireHtml (source, link, (target, fragment)) =
  unless (Map.member target files && (not requireHtml || Map.member target anchors)
    && (null fragment || not (Map.member target anchors) || hasAnchor anchors target fragment)) $
      fail (source ++ ": broken documentation link " ++ link)

checkStreamFrame :: String -> Files -> Map.Map FilePath (Set.Set String) -> IO ()
checkStreamFrame prefix files anchors = do
  let path = "Finnhub-Stream.html"
  bytes <- maybe (fail ("Missing " ++ path)) pure (Map.lookup path files)
  let (_, context) = T.breakOn "Inspect a successful" (decodeUtf8 bytes)
  case dropWhile (not . linkTag) (parseTags (fst (T.breakOn "</p>" context))) of
    TagOpen "a" attrs : TagText "StreamFrame" : _
      | Just href <- lookup "href" attrs
      , resolve prefix path (T.unpack href) == Just (path, "t:StreamFrame")
      , hasAnchor anchors path "t:StreamFrame" -> pure ()
    _ -> fail "StreamFrame reference does not point to its type anchor"
  where
    linkTag (TagOpen "a" _) = True
    linkTag _ = False
