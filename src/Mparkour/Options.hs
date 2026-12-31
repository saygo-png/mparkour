-- | What the player can set.
module Mparkour.Options where

import Mparkour.Bindings (Bindings, defaultBindings)
import Mparkour.Prelude
import Mparkour.Recipe (Recipe, defaultRecipe)
import Mparkour.Scheme (Scheme, builtIn, defaultScheme)

data Options = Options
  { sensitivity :: Double
  , fov :: Double
  -- ^ In degrees, as in Overwatch: how wide a 16:9 window sees.
  , volume :: Double
  -- ^ From 0 to 100.
  , showFrames :: Bool
  , rain :: Bool
  , showBest :: Bool
  -- ^ The best run on the map, as a ghost.
  , showWays :: Bool
  -- ^ The ways to the next checkpoint.
  , toggleGa :: Bool
  -- ^ A GA press starts it and the next one cancels it, instead of holding.
  , bindings :: Bindings
  , playerName :: Text
  -- ^ For the others in a room, at most 'maxNameLength' long.
  , recipe :: Recipe
  -- ^ For procedural maps.
  , scheme :: Text
  -- ^ By name, from the ones that come with the game and the player's own.
  , ownSchemes :: [(Text, Scheme)]
  }
  deriving stock (Eq)

maxNameLength :: Int
maxNameLength = 16

-- | What everything is until the player sets it, and after a reset, on a phone or not.
defaultOptions :: Bool -> Options
defaultOptions phone =
  Options
    { sensitivity = 2.2
    , fov = 103
    , volume = 50
    , showFrames = False
    , rain = True
    , showBest = True
    , showWays = False
    , toggleGa = phone
    , bindings = defaultBindings
    , playerName = "Player"
    , recipe = defaultRecipe
    , scheme = defaultScheme
    , ownSchemes = []
    }

-- | The colorscheme in use.
schemeOf :: Options -> Scheme
schemeOf o = fromMaybe (concat (lookup defaultScheme builtIn)) (lookup o.scheme (builtIn ++ o.ownSchemes))
