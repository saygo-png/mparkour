{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultilineStrings #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Turns the site web/build-site.sh put together into one HTML file that runs
-- straight from disk (file://), with no server: CI attaches it to pull requests
-- so they can be played by downloading and opening it.
--
-- The page's module script and the JS it imports are bundled with esbuild and
-- inlined. The files the game fetches (its wasm, the sounds, the maps) are embedded as
-- base64, and a @fetch@ wrapper answers for them.
--
-- Usage: @nix run .#single-file -- SITE_DIR OUT.html@ (nix/single-file.nix
-- builds it, with esbuild on its PATH).
module Main (main) where

import Control.Monad (filterM, forM)
import Data.Aeson (encode, object, (.=))
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as Base64
import Data.ByteString.Lazy qualified as BL
import Data.List (intercalate)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.IO qualified as T
import System.Directory (doesDirectoryExist, listDirectory)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (makeRelative, takeExtension, (</>))
import System.Process (cwd, proc, readCreateProcess)
import Text.Printf (printf)

main :: IO ()
main = do
  (site, out) <-
    getArgs >>= \case
      [site, out] -> pure (site, out)
      _ -> die "usage: single-file SITE_DIR OUT.html"
  html <- T.readFile (site </> "index.html")
  (before, entry, after) <- maybe (die "index.html has no module script") pure (moduleScript html)
  -- esbuild resolves the imports of a script on stdin from its working
  -- directory: the site.
  bundle <-
    T.pack
      <$> readCreateProcess
        (proc "esbuild" ["--bundle", "--format=esm", "--minify", "--log-level=warning", "--alias:three=./vendor/three/three.module.js"]){cwd = Just site}
        (T.unpack entry)
  files <- embedded site
  let page =
        T.concat
          [ before
          , "<script>"
          , inline (shim files)
          , "</script>\n    <script type=\"module\">"
          , inline bundle
          , "</script>"
          , after
          ]
      bytes = T.encodeUtf8 page
  BS.writeFile out bytes
  printf
    "%s: %.1f MB, embeds %s\n"
    out
    (fromIntegral (BS.length bytes) / 1e6 :: Double)
    (intercalate ", " (Map.keys files))

-- | The page around its module script, and the script: the text before
-- @<script type="module">@, what is inside it, and the text after its
-- @</script>@.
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

-- | A file the page fetches: its MIME type and its bytes.
data File = File {mime :: Text, bytes :: BS.ByteString}

-- | Every file the page fetches at run time, by the path it fetches it at
-- (relative to the site).
embedded :: FilePath -> IO (Map.Map FilePath File)
embedded site = Map.fromList <$> walk site
  where
    walk dir = do
      paths <- map (dir </>) <$> listDirectory dir
      dirs <- filterM doesDirectoryExist paths
      here <- forM [(path, t) | path <- paths, path `notElem` dirs, Just t <- [lookup (takeExtension path) types]] $ \(path, t) ->
        (makeRelative site path,) . File t <$> BS.readFile path
      (here <>) . concat <$> mapM walk dirs
    types = [(".wasm", "application/wasm"), (".wav", "audio/wav"), (".mp3", "audio/mpeg"), (".ogg", "audio/ogg"), (".glb", "model/gltf-binary"), (".json", "application/json"), (".map", "text/plain")]

-- | Runs before the game: answers its fetches of the embedded files.
shim :: Map.Map FilePath File -> Text
shim files =
  "const files = "
    <> T.decodeUtf8 (BL.toStrict (encode (fmap file files)))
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
    file f = object ["type" .= f.mime, "data" .= T.decodeUtf8 (Base64.encode f.bytes)]

-- | Inline JS: "</script" in it would end its script element early.
inline :: Text -> Text
inline = T.replace "</script" "<\\/script"
