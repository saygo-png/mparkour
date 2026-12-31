{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultilineStrings #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | Turns the built site into one HTML file that runs from file:// (CI attaches
-- it to PRs). The module script is bundled with esbuild and inlined; fetched
-- files are embedded as base64 behind a @fetch@ wrapper.
--
-- Usage: @nix run .#single-file -- SITE_DIR OUT.html@
module Main (main) where

import Data.Aeson (encode, object, (.=))
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as Base64
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Numeric (showFFloat)
import Relude
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (makeRelative, takeExtension, (</>))
import System.Process (cwd, proc, readCreateProcess)

main :: IO ()
main = do
  (site, out) <-
    getArgs >>= \case
      [site, out] -> pure (site, out)
      _ -> die "usage: single-file SITE_DIR OUT.html"
  html <- decodeUtf8 <$> readFileBS (site </> "index.html")
  (before, entry, after) <- maybe (die "index.html has no module script") pure (moduleScript html)
  -- esbuild resolves stdin imports from its working directory: the site.
  bundle <-
    toText
      <$> readCreateProcess
        (proc "esbuild" ["--bundle", "--format=esm", "--minify", "--log-level=warning", "--alias:three=./vendor/three/three.module.js"]){cwd = Just site}
        (toString entry)
  files <- embedded site
  let page =
        mconcat
          [ Map.foldrWithKey inlineFont (unlines (filter (not . ("preload" `T.isInfixOf`)) (lines before))) files
          , "<script>"
          , inline (shim files)
          , "</script>\n    <script type=\"module\">"
          , inline bundle
          , "</script>"
          , after
          ]
      bytes = encodeUtf8 page
  writeFileBS out bytes
  putStrLn (out <> ": " <> showFFloat (Just 1) (fromIntegral (BS.length bytes) / 1e6 :: Double) " MB, embeds " <> intercalate ", " (Map.keys files))

-- | Puts a font in the style that names it: CSS doesn't load through @fetch@.
inlineFont :: FilePath -> File -> Text -> Text
inlineFont path f
  | f.mime == "font/woff2" = T.replace (toText path) ("data:font/woff2;base64," <> decodeUtf8 (Base64.encode f.bytes))
  | otherwise = id

-- | The text before the module script, the script, and the text after it.
moduleScript :: Text -> Maybe (Text, Text, Text)
moduleScript html = do
  let (before, rest) = T.breakOn open html
  inside <- T.stripPrefix open rest
  let (entry, rest') = T.breakOn close inside
  after <- T.stripPrefix close rest'
  pure (before, entry, after)
  where
    open = "<script type=\"module\">"
    close = "</script>"

data File = File {mime :: Text, bytes :: ByteString}

-- | Every file the page fetches at run time, by site-relative path.
embedded :: FilePath -> IO (Map FilePath File)
embedded site = Map.fromList <$> walk site
  where
    walk dir = do
      paths <- map (dir </>) <$> listDirectory dir
      dirs <- filterM doesDirectoryExist paths
      here <- forM [(path, t) | path <- paths, path `notElem` dirs, Just t <- [Map.lookup (takeExtension path) types]] $ \(path, t) ->
        (makeRelative site path,) . File t <$> readFileBS path
      (here <>) <$> foldMapM walk dirs
    types = Map.fromList [(".wasm", "application/wasm"), (".wav", "audio/wav"), (".mp3", "audio/mpeg"), (".ogg", "audio/ogg"), (".glb", "model/gltf-binary"), (".json", "application/json"), (".map", "text/plain"), (".woff2", "font/woff2")]

shim :: Map FilePath File -> Text
shim files =
  "const files = "
    <> decodeUtf8 (encode (fmap file files))
    <> ";\n"
    <> """
       const realFetch = globalThis.fetch;
       // The game fetches by path, three.js by Request: both are looked up
       // by their URL relative to the page.
       const page = new URL(".", document.baseURI).href;
       globalThis.fetch = async (input, init) => {
         const url = new URL(input instanceof Request ? input.url : input, document.baseURI).href;
         const file = url.startsWith(page) && files[url.slice(page.length)];
         if (!file) return realFetch(input, init);
         const bytes = Uint8Array.from(atob(file.data), (c) => c.charCodeAt(0));
         return new Response(bytes, { headers: { "Content-Type": file.type } });
       };
       """
  where
    file f = object ["type" .= f.mime, "data" .= decodeUtf8 @Text (Base64.encode f.bytes)]

-- | Inline JS: "</script" in it would end its script element early.
inline :: Text -> Text
inline = T.replace "</script" "<\\/script"
