-- | Colorschemes: the colours of everything on the screen.
module Mparkour.Scheme where

import Data.Bits (shiftR, (.&.))
import Data.Text qualified as T
import Mparkour.Prelude
import Numeric (showHex)

type Scheme = [(Role, Colour)]

-- | @0xRRGGBB@.
type Colour = Int

-- | What a colour is for. The names are gruvbox's, and @--bg@ and so on in web/index.html.
data Role = Wall | Bg | Bg1 | Bg2 | Bg3 | Gray | Fg4 | Fg | Stars | Red | Orange | Yellow | Green | Aqua | Blue | Purple | Slick | SlickTop | Wood
  deriving stock (Show, Read, Eq, Ord, Bounded, Ix)

-- | Every role, and what the settings call it.
roles :: [(Role, Text)]
roles =
  zip every $
    ["Walls", "Background", "Grid, buttons", "Bars, frames", "Borders", "Inactive", "Faint text, rain", "Text", "Stars"]
      <> ["Kill zones", "GA charge", "Crystal, beam", "Next checkpoint", "Checkpoint after next", "Refresh orb", "Required orb", "Slippery sides", "Slippery tops", "Wand"]

-- | The schemes that come with the game, by name, with their colours in the order of the roles.
builtIn :: [(Text, Scheme)]
builtIn =
  map
    (second (zip every . mapMaybe fromHex . words))
    [ (defaultScheme, "232a2e 2d353b 343f44 3d484d 4f585e 859289 9da9a0 d3c6aa 9da9a0 e67e80 e69875 dbbc7f a7c080 83c092 7fbbb3 d699b6 3a515d 7fbbb3 e69875")
    , ("Gruvbox dark", "1d2021 282828 3c3836 504945 665c54 928374 a89984 ebdbb2 a89984 fb4934 fe8019 fabd2f b8bb26 8ec07c 83a598 d3869b 458588 83a598 fe8019")
    , ("Gruvbox light", "bdae93 fbf1c7 ebdbb2 d5c4a1 bdae93 928374 7c6f64 3c3836 7c6f64 9d0006 af3a03 b57614 79740e 427b58 076678 8f3f71 458588 83a598 fe8019")
    , ("Monokai", "1e1f1c 272822 383830 49483e 75715e 75715e a59f85 f8f8f2 a59f85 f92672 fd971f e6db74 a6e22e a1efe4 66d9ef ae81ff 336d78 66d9ef cc6633")
    ]

defaultScheme :: Text
defaultScheme = "Everforest"

-- | Players' older schemes have no colour for walls, stars and slippery tops.
colourOf :: Scheme -> Role -> Colour
colourOf scheme role = fromMaybe missing (lookup role scheme)
  where
    missing = case role of
      Wall -> blend 0.25 (colourOf scheme Bg) 0
      Stars -> colourOf scheme Fg4
      SlickTop -> colourOf scheme Blue
      _always -> 0

-- | A colour this far (0 to 1) from the first to the second. Below 0, it goes away from the second.
blend :: Double -> Colour -> Colour -> Colour
blend t a b = (byte mixed.x * 256 + byte mixed.y) * 256 + byte mixed.z
  where
    mixed = (1 - t) *^ channels a + t *^ channels b
    byte x = max 0 (min 255 (round x))

-- | Red, green and blue, from 0 to 255.
channels :: Colour -> Vec
channels c = V3 (channel 16) (channel 8) (channel 0)
  where
    channel s = fromIntegral (c `shiftR` s .&. 255)

-- | A colour from @rrggbb@.
fromHex :: Text -> Maybe Colour
fromHex digits = readText ("0x" <> digits)

-- | @#rrggbb@.
toHex :: Colour -> Text
toHex colour = "#" <> T.justifyRight 6 '0' (toText (showHex colour ""))
