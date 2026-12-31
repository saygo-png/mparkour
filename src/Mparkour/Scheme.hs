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
data Role = Wall | Bg | Bg1 | Bg2 | Bg3 | Gray | Fg4 | Fg | Red | Orange | Yellow | Green | Aqua | Blue | Purple | Slick | SlickTop | Wood
  deriving stock (Show, Read, Eq, Ord, Bounded, Ix)

-- | Every role, and what the settings call it.
roles :: [(Role, Text)]
roles =
  zip every $
    ["Walls", "Background", "Grid, buttons", "Grid, wide", "Borders", "Inactive", "Faint text", "Text, stars"]
      <> ["Kill zones", "GA charge", "Crystal, beam", "Next checkpoint", "Checkpoint after next", "Refresh orb", "Required orb", "Slippery sides", "Slippery tops", "Wand"]

-- | The schemes that come with the game, by name.
builtIn :: [(Text, Scheme)]
builtIn =
  [ scheme
      defaultScheme
      [0x232a2e, 0x2d353b, 0x343f44, 0x3d484d, 0x4f585e, 0x859289, 0x9da9a0, 0xd3c6aa]
      [0xe67e80, 0xe69875, 0xdbbc7f, 0xa7c080, 0x83c092, 0x7fbbb3, 0xd699b6, 0x3a515d, 0x7fbbb3, 0xe69875]
  , scheme
      "Gruvbox dark"
      [0x1d2021, 0x282828, 0x3c3836, 0x504945, 0x665c54, 0x928374, 0xa89984, 0xebdbb2]
      [0xfb4934, 0xfe8019, 0xfabd2f, 0xb8bb26, 0x8ec07c, 0x83a598, 0xd3869b, 0x458588, 0x83a598, 0xfe8019]
  , scheme
      "Gruvbox light"
      [0xbdae93, 0xfbf1c7, 0xebdbb2, 0xd5c4a1, 0xbdae93, 0x928374, 0x7c6f64, 0x3c3836]
      [0x9d0006, 0xaf3a03, 0xb57614, 0x79740e, 0x427b58, 0x076678, 0x8f3f71, 0x458588, 0x83a598, 0xfe8019]
  , scheme
      "Monokai"
      [0x1e1f1c, 0x272822, 0x383830, 0x49483e, 0x75715e, 0x75715e, 0xa59f85, 0xf8f8f2]
      [0xf92672, 0xfd971f, 0xe6db74, 0xa6e22e, 0xa1efe4, 0x66d9ef, 0xae81ff, 0x336d78, 0x66d9ef, 0xcc6633]
  ]
  where
    -- What is behind and around the game, and what is in it.
    scheme name around inside = (name, zip every (around <> inside))

defaultScheme :: Text
defaultScheme = "Everforest"

-- | Players' older schemes have no colour for walls and slippery tops.
colourOf :: Scheme -> Role -> Colour
colourOf scheme role = fromMaybe missing (lookup role scheme)
  where
    missing = case role of
      Wall -> blend 0.25 (colourOf scheme Bg) 0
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

-- | @#rrggbb@.
toHex :: Colour -> Text
toHex colour = "#" <> T.justifyRight 6 '0' (toText (showHex colour ""))
