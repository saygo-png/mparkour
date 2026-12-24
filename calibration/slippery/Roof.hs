import Mparkour.Sim
import Mparkour.Level
import Mparkour.Config
import Mparkour.Math
import Mparkour.Geometry
import Data.Maybe
import qualified Data.Set as Set
import System.Environment
import Text.Printf
main = do
  [f] <- getArgs
  ls <- map words . lines <$> readFile f
  let solids = [Solid Slippery (fromJust (brushPoly (Plane (normalize (V3 a b c)) d : [Plane (V3 1 0 0) 60, Plane (V3 (-1) 0 0) 60, Plane (V3 0 0 1) 60, Plane (V3 0 0 (-1)) 60, Plane (V3 0 1 0) 60, Plane (V3 0 (-1) 0) 60]))) | "plane" : ns <- ls, let [a, b, c, d] = map read ns]
      level = Level{levelName = "", description = "", difficulty = Nothing, solids = solids, crystals = [], orbs = [], checkpoints = [Checkpoint{cpCentre = V3 0 (-50) 0, cpRadius = 1000, cpGa = Unlimited, cpHint = ""}], killZones = [], gaCurve = defaultGaCurve}
      trials = go (dropWhile ((/= "trial") . head) ls)
      go [] = []
      go ((_ : i : w : _) : r) = let (ss, r') = span ((== "s") . head) r in (i, read w :: Double, [(read n :: Int, V3 a b c, V3 d e g) | _ : n : vs <- ss, let [a, b, c, d, e, g] = map read vs]) : go r'
      sim (i, w, (n0, p0, v0) : rest) =
        let start = (newPlayer level){pos = p0, vel = v0, grounded = False, bhopStored = False}
            wish = if w > 900 then [] else [lookEv w]
            lookEv a = Event 0 (a * pi / 180) 0 (Press Forward)
            states = scanl (\p k -> tickPlayer level (if k == 0 then wish else []) p) start [0 :: Int ..]
         in [(n, norm (q - p.pos), norm (u - p.vel), q, p.pos) | (n, q, u) <- rest, let p = states !! (n - n0)]
  mapM_ (\t@(i, w, _) -> let r = sim t in do
          printf "trial %s: worst %.3f m, end %.3f m, worst v %.3f |" i (maximum [d | (_, d, _, _, _) <- r]) ((\(_, d, _, _, _) -> d) (last r)) (maximum [d | (_, _, d, _, _) <- r])
          putStrLn (concat [printf " %d:%.3f" n d | (n, d, _, _, _) <- r])) trials
