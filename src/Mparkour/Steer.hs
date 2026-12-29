{-# LANGUAGE ForeignFunctionInterface #-}

-- | The search for easy ways through a section, for a player who also steers in the air. It leaves none
-- out: cbits/steer.c follows all that they could do at once. The physics comes from the sim, as tables.
module Mparkour.Steer (lift, Room (..), Launches (room), launchesFor, easily, superjumpWorks) where

import Control.Monad ((>=>))
import Data.Containers.ListUtils (nubOrd)
import Data.List (transpose)
import Data.Maybe (maybeToList)
import Data.Set qualified as Set
import Foreign
import Foreign.C.Types
import Mparkour.Clearance (Block (..))
import Mparkour.Config
import Mparkour.Geometry (Poly (..))
import Mparkour.Infinite (cuboid)
import Mparkour.Level
import Mparkour.Math
import Mparkour.Reach (Obstacle (..), margin, obstacle)
import Mparkour.Sim
import Mparkour.Ways
import System.IO.Unsafe (unsafePerformIO)

type Floats = Ptr Float

foreign import ccall unsafe "steer_maps"
  steerMaps :: Floats -> Floats -> Floats -> Floats -> IO (Ptr Maps)

foreign import ccall unsafe "&steer_free"
  steerFree :: FinalizerPtr Maps

foreign import ccall unsafe "steer_search"
  steerSearch :: Ptr Maps -> Floats -> Floats -> CInt -> CInt -> CInt -> CInt -> IO CInt

-- | The bitmaps of a section in cbits/steer.c.
data Maps

-- | How much room there is for the player: in how many ticks in a row they can launch, and how far
-- off the aim can be to each side.
data Room = Room {window :: Int, aim :: Double}

-- | The launches that have to be looked at to miss none with that much room, by the tick.
data Launches = Launches {room :: Room, count :: Int, speeds :: ForeignPtr Float}

launchesFor :: Room -> Launches
launchesFor room = Launches{room, count = length dirs, speeds = floats (concat [[norm (horizontal v), v.y, if v.y < 0 then fallenFor (-v.y) else 0] | after <- [1 .. charged], v <- map (launchVelocity (chargeOf (tickDt * fromIntegral after))) dirs])}
  where
    dirs = map (dirOf 0) [-steepestPitch, room.aim - steepestPitch .. steepestPitch] ++ [up]

-- | How far below a top the peak of a flight can be that still gets onto it: its edge lifts a body that
-- is round, and more so one that runs into it on its way up.
lift :: Double
lift = 0.01 * fromIntegral (length (takeWhile caught [0.01, 0.02 .. playerRadius]))
  where
    caught below = or [any (.grounded) (take (ticksIn 0.64) (iterate (tickPlayer level []) (near below rising speed away))) | rising <- [0, 0.5 .. 2], speed <- [1, 2 .. runSpeed + 1], away <- [0, 0.02 .. 0.2]]
    near below rising speed away = (newPlayer level){pos = V3 0 (-(below + rising * rising / (2 * gravity))) (playerRadius + away), vel = V3 0 rising (-speed), held = Set.singleton Forward}
    level = emptyLevel{solids = maybeToList (Solid Ground <$> cuboid 0 (V3 0 (-10) (-10)) (V3 10 10 10))}
{-# NOINLINE lift #-}

-- | The last tick that the tables have. TICKS in cbits/steer.c is one more.
known :: Int
known = 1023

-- | A player who falls from a peak and is faster than running by 1 m/s, by the tick, maybe with jump held.
falling :: [Action] -> [PlayerState]
falling held = take (known + 1) (iterate (tickPlayer emptyLevel []) (newPlayer emptyLevel){vel = V3 0 0 (-(runSpeed + 1)), held = Set.fromList held})

-- | How far down each of those is. The sim moves the player by the speed at the end of a tick.
depths :: [PlayerState] -> [Double]
depths = map (\p -> -(p.pos.y - p.vel.y * tickDt / 2))

-- | How long a fall takes until some speed.
fallenFor :: Double -> Double
fallenFor = timeOf (map (negate . (.vel.y)) (falling []))

-- | When a rising table gets to a value, in seconds.
timeOf :: [Double] -> Double -> Double
timeOf table x = case dropWhile (\(_, _, b) -> b < x) (zip3 [0 ..] table (drop 1 table)) of
  (i, a, b) : _ -> tickDt * (i + max 0 (x - a) / (b - a))
  [] -> tickDt * fromIntegral known

tables :: ForeignPtr Float
tables = floats (concat [depths dropped, map (negate . (.vel.y)) dropped, depths (falling [Jump]), zipWith drained [0 ..] dropped, map (\n -> timeOf (depths dropped) ((n / 64) ^ (2 :: Int))) [0 .. fromIntegral known]])
  where
    dropped = falling []
    drained i p = -(p.pos.z + runSpeed * tickDt * i)
{-# NOINLINE tables #-}

floats :: [Double] -> ForeignPtr Float
floats xs = unsafePerformIO $ do
  p <- mallocForeignPtrArray (max 1 (length xs))
  withForeignPtr p (`pokeArray` map realToFrac xs)
  pure p

-- | A section with a start of GA: the player after each tick of it, as numbers.
data Begun = Begun {ticks :: Int, pulls :: ForeignPtr Float}

begun :: Level -> Vec -> [Double] -> Start -> Begun
begun level crystal bends s = Begun{ticks = length states, pulls = floats (concat (zipWith3 pull states (bends ++ repeat 0) [0 ..]))}
  where
    states = gaFrom level (standingAt level 0) crystal s
    arrival = length (takeWhile (maybe False ((<= 0) . (.gaCoast)) . (.ga)) states)
    -- With how far from there one can be who was running as the GA started, or steers after its end.
    pull p bend k = [p.pos.x, p.pos.y, p.pos.z, p.vel.x, p.vel.y, p.vel.z, bend + airAccel * (tickDt * fromIntegral (max 0 (k - arrival))) ^ (2 :: Int) / 2]

-- | How far a GA bends at each tick at most when the player is running as it starts.
bendsOf :: Level -> Vec -> [Double]
bendsOf level crystal = map (foldl' max 0) (transpose [zipWith (\p q -> norm (horizontal (p.pos - q.pos))) (from (runSpeed *^ dirOf (pi / 4 * k) 0)) (from 0) | k <- [0 .. 7]])
  where
    from vel = gaFrom level (standingAt level 0){vel} crystal (Start 0 0)

mapsOf :: Level -> [Obstacle] -> Vec -> Launches -> ForeignPtr Maps
mapsOf level solids crystal l = unsafePerformIO $ withForeignPtr tables $ \t -> withForeignPtr (floats world) $ \w -> withForeignPtr (floats blocks) $ \b -> withForeignPtr (floats heights) $ steerMaps t w b >=> newForeignPtr steerFree
  where
    world =
      [gravity, tickDt, jumpVelocity - gravity * tickDt / 2, runSpeed, airAccel, boostTime, playerRadius]
        <> [playerRadius * sqrt (1 - walkableNormalY * walkableNormalY) + 0.01, lift]
        <> [sinking, tickDt * fromIntegral known - glided known / sinking, fallenFor glideFallSpeed]
        <> [max (slingMax * (1 + steepBonus)) level.gaCurve.gcSpeed + runSpeed]
        <> [fromIntegral l.room.window, fromIntegral l.count, fromIntegral charged]
        <> concat [[goal.y + 0.01, goal.x, goal.z, c.cpRadius] | c <- drop 1 level.checkpoints, let goal = c.cpCentre]
        <> map fromIntegral [length solids + length kills, length heights]
        <> [near.x, near.z, max (far.x - near.x) (far.z - near.z)]
    glided n = sum (take 1 (drop n (depths (falling [Jump]))))
    half = known `div` 2
    sinking = (glided known - glided half) / (tickDt * fromIntegral (known - half))
    places = crystal : map (.cpCentre) level.checkpoints
    near = foldl' vmin crystal places - V3 8 0 8
    far = foldl' vmax crystal places + V3 8 0 8
    heights = nubOrd [y | o <- solids, let y = o.block.top, y < highest, all ((> 0.1) . abs . subtract y . (.poly.polyMax.y)) level.killZones]
    -- Nobody gets onto what is higher, also with a bhop at the peak, or bhops where the floor kills.
    highest = foldl' max 0 (map (.y) places) + standHeight + ((slingMax * (1 + steepBonus)) ^ (2 :: Int) + jumpVelocity * jumpVelocity) / (2 * gravity)
    blocks = concat [[o.block.top, o.block.bottom + margin, fromIntegral (length o.faces)] <> concat [[out.x, out.z, offset - margin] | (out, offset) <- o.faces] | o <- solids <> kills]
    -- Nobody gets lifted onto what kills.
    kills = [o{block = o.block{top = o.block.top + lift}} | k <- level.killZones, let o = obstacle k.poly]

-- | Every step of the search for launches with that much room, from a level with only this section. Says whether
-- there could be one. An easier way is mostly much like the section's own, so it begins with those.
easily :: Way -> Launches -> Level -> [Obstacle] -> Vec -> [Bool]
easily way l level solids crystal =
  [ unsafePerformIO (searching l maps b (\m s p n -> steerSearch m s p n kind (fromIntegral after) (-1)))
  | kind <- own : filter (/= own) [1, 2, 0]
  , (b, after) <- concat (take 1 looks) <> concat (transpose (drop 1 looks))
  ]
  where
    looks = [[(b, after) | after <- reverse (takeWhile (<= b.ticks) [l.room.window, 2 * l.room.window ..])] | s <- starts, let b = begun level crystal bends s]
    maps = mapsOf level solids crystal l
    bends = bendsOf level crystal
    -- Neighbours are much alike, so they aren't looked at in a row.
    apart = max 3 l.room.window
    downs = takeWhile (< settled) [apart, 2 * apart ..] <> [settled]
    own = case way.move of
      Sling _ -> 0
      Superjump _ -> 1
      Cancel -> 2
    starts = nubOrd ([way.start, plain, crouchGa, reverseCrouchGa] <> [Start d u | d <- downs, u <- 0 : takeWhile (< settled - 1) [apart, 2 * apart ..]])

-- | Whether a player who steers could get through with a superjump after so many ticks of a GA.
superjumpWorks :: Launches -> Level -> [Obstacle] -> Vec -> Start -> Int -> Bool
superjumpWorks l level solids crystal s after = unsafePerformIO (searching l (mapsOf level solids crystal l) (begun level crystal (bendsOf level crystal) s) (\m v p n -> steerSearch m v p n 1 (fromIntegral after) 0))

searching :: Launches -> ForeignPtr Maps -> Begun -> (Ptr Maps -> Floats -> Floats -> CInt -> IO CInt) -> IO Bool
searching l maps b f = withForeignPtr maps $ \m -> withForeignPtr l.speeds $ \s -> withForeignPtr b.pulls $ \p -> (/= 0) <$> f m s p (fromIntegral b.ticks)
