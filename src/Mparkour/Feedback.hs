-- | What went wrong when the player tried a way and didn't get there.
module Mparkour.Feedback (Try, noTry, watch, mistake, capital) where

import Data.Set qualified as Set
import Data.Text qualified as T
import Mparkour.Level
import Mparkour.Prelude
import Mparkour.Sim
import Mparkour.Ways

-- | The player's latest GA and what they did after it.
data Try = Try
  { crouch :: Crouching
  -- ^ Until now.
  , pulled :: Maybe (Int, PlayerState, Crouching)
  -- ^ The first tick of the GA, the player before it, and the crouch until then.
  , launched :: Maybe Launched
  , landed :: Maybe Int
  -- ^ The tick in which they stood on the ground again.
  }

-- | When the player last pressed crouch and let go of it.
data Crouching = Crouching {pressed :: Maybe Double, released :: Maybe Double}

-- | How they left GA.
data Launched = Launched
  { tick :: Int
  , place :: Vec
  , event :: Maybe Event
  -- ^ None if GA ended by itself.
  , later :: [Event]
  -- ^ The keys since then, newest first. Those that were held count as pressed at the launch.
  }

noTry :: Try
noTry = Try{crouch = Crouching Nothing Nothing, pulled = Nothing, launched = Nothing, landed = Nothing}

-- | A try after another tick, from the tick's number, its events, and the player before and after it.
watch :: Int -> [Event] -> PlayerState -> PlayerState -> Try -> Try
watch tick now before after t0
  | isJust after.ga && (isNothing t.pulled || isJust t.landed || isNothing before.ga) = noTry{crouch, pulled = Just (tick, before, crouch)}
  | isNothing t.pulled || isJust t.landed = t
  | otherwise = t{launched, landed = tick <$ guard (after.grounded && isNothing after.ga)}
  where
    t = t0{crouch}
    crouch = foldl' noted t0.crouch now
    noted c e = case e.evKind of
      Press Crouch -> c{pressed = Just e.evTime}
      Release Crouch -> c{released = Just e.evTime}
      _other -> c
    launched = case t.launched of
      Just l -> Just l{later = reverse now <> l.later}
      Nothing -> left <$ guard (isJust before.ga && isNothing after.ga)
    left = Launched{tick, place = before.pos, event, later = reverse (sooner <> rest) <> [Event at after.yaw after.pitch (Press a) | a <- toList before.held]}
    (sooner, others) = break (leaves . (.evKind)) now
    (event, rest) = maybe (Nothing, others) (first Just) (uncons others)
    at = maybe (fromIntegral tick * tickMs) (.evTime) event

-- | Whether a key ends GA.
leaves :: EventKind -> Bool
leaves = (`elem` [Press Jump, Press Crouch, Release GA, LetGoGa])

-- | A GA and what comes after it.
data Flight = Flight
  { from :: PlayerState
  , begin :: Start
  , launchAt :: Int
  , turned :: Double
  -- ^ How far left of the way's heading, as seen from the launch to the checkpoint.
  , tilt :: Double
  , keys :: [(Int, EventKind)]
  -- ^ By their ticks after the launch, which is the first of them.
  }

-- | What was the most off when the player tried a way from a checkpoint and failed in some tick. Each
-- difference is played alone, with everything else as in the way. The worst one is that which ends the
-- furthest from where the way does, first of those that miss the checkpoint. If the way works with all of
-- them together, the steering was off.
mistake :: Level -> Int -> Way -> Int -> Try -> Maybe Text
mistake whole n w now t = do
  (gaTick, player, crouch) <- t.pulled
  goal <- level.checkpoints !? (n + 1)
  let
    bearing at = yawTo (goal.cpCentre - at)
    launchOf f = let pulls = take f.launchAt (gaFrom level f.from f.begin) in (length pulls == f.launchAt, lastOr f.from pulls)
    -- If GA ends before the launch, there is none.
    fly f = let (inTime, q) = launchOf f in q : playedKeys level (bearing q.pos + f.turned) f.tilt (if inTime then f.keys else drop (launchKey + 1) f.keys) q
    launchKey = length (takeWhile (not . leaves . snd) (keysOf w))
    straight = Flight{from = middle, begin = w.start, launchAt = w.after, turned = 0, tilt = pitchOf w.move, keys = keysOf w}
    aimed = straight{turned = w.heading - bearing (snd (launchOf straight)).pos}
    flown' = let states = fly aimed in fromMaybe states (arrives states)
    -- The last glide ends in the checkpoint at the latest. From the end of the boost on, GA isn't needed.
    way = aimed{keys = map (first (min (length flown'))) aimed.keys <> [(ticksIn boostTime, Release GA) | isNothing w.bhop, w.move /= Cancel]}
    -- Whether it misses the checkpoint, and how far from the end of the way it ends.
    missed f = (isNothing there, norm (endOf (fromMaybe states there) - endOf flown'))
      where
        states = take (2 * length flown' + ticksIn 1) (fly f)
        there = arrives states
    endOf = maybe 0 (.pos) . viaNonEmpty last
    beginning = if leaps w.start then [("GA from the wrong place", \f -> f{from = player, begin = plain})] else place <> crouching
      where
        place = [("GA from " <> decimals 1 away <> " m off the middle", \f -> f{from = there}) | let away = norm (player.pos - middle.pos), away > 0.05]
        there = middle{pos = player.pos, vel = player.vel, grounded = player.grounded}
        crouching = [(said, \f -> f{begin = begun}) | let begun = startOf gaTick player crouch, Just said <- [crouchOff gaTick crouch w.start begun]]
    -- From the launch key on.
    differences l event = launching <> looking <> concat [keyOff l i key | (i, key) <- zip [0 ..] way.keys, i /= launchKey]
      where
        launching = [(said, \f -> f{launchAt = l.tick - gaTick}) | Just said <- [timing (techOf w) (gaTick + w.after) event.evTime]]
        looking = case w.move of
          Superjump _ -> sideways (fromMaybe event (find ((== Press Forward) . (.evKind)) (reverse l.later)))
          Cancel -> []
          _sling -> [(degrees up' "high" "low", \f -> f{tilt = event.evPitch}) | let { up' = event.evPitch - pitchOf w.move }, off up'] <> sideways event
        sideways e = [(degrees left "far left" "far right", \f -> f{turned = way.turned + left}) | let left = wrapped (e.evYaw - bearing l.place - way.turned), off left]
        off angle = abs angle > 0.002
    degrees :: Double -> Text -> Text -> Text
    degrees angle more less = "aimed " <> decimals 1 (abs angle * 180 / pi) <> "° too " <> (if angle > 0 then more else less)
    keyOff l i (k, kind) = case sortOn (distance k) [e | e <- l.later, e.evKind == kind, all (\(k', kind') -> kind' /= kind || distance k e <= distance k' e) way.keys] of
      e : _ -> [(said, moved (floor (e.evTime / tickMs) - l.tick)) | Just said <- [timing name (l.tick + k) e.evTime]]
      [] -> case kind of
        _ | over <= l.tick + k -> []
        -- A toggled GA is let go for the player.
        Release GA | any ((== LetGoGa) . (.evKind)) l.later -> []
        Press _ -> [("no " <> name, moved maxBound)]
        _release -> [(said, moved maxBound) | Just said <- [timing name (l.tick + k) (fromIntegral over * tickMs)]]
      where
        distance at e = abs (fromIntegral (l.tick + at) * tickMs - e.evTime)
        moved to f = f{keys = [if j == i then (to, kind) else key | (j, key) <- zip [0 :: Int ..] f.keys]}
        name = case kind of
          Press Forward -> "forward"
          Press Back -> "back"
          Press _ -> if Just k == (snd <$> w.bhop) then "bhop" else "glide"
          Release Jump -> if k <= 1 then "jump release" else "glide end"
          Release Back -> "back release"
          _letGo -> "GA release"
    -- The worst of some differences.
    worst found = listToMaybe (sortWith (Down . fst) [(m, said) | (said, change) <- found, let m = missed (change way), snd m > 0.01])
    launch =
      t.launched >>= \l -> case l.event of
        Just event -> Just (l, event)
        -- The key came after the end of GA.
        Nothing -> do
          event <- find (\e -> Just e.evKind == (snd <$> way.keys !? launchKey) && e.evTime > fromIntegral l.tick * tickMs) (reverse l.later)
          Just (l{tick = floor (event.evTime / tickMs), later = filter (/= event) l.later}, event)
  capital <$> case launch of
    Nothing
      | Just ((True, _), said) <- worst beginning -> Just said
      | otherwise -> "no " <> techOf w <$ guard (over > gaTick + w.after)
    Just (l, event)
      | Just other <- otherTech event.evKind -> Just (other <> " instead of " <> techOf w)
      | Just (_, said) <- worst found, fst (missed (foldl' (\f (_, change) -> change f) way found)) -> Just said
      | otherwise -> Just "steering in the air"
      where
        found = beginning <> differences l event
  where
    over = fromMaybe now t.landed
    level = nearby whole n
    middle = standingAt whole n
    otherTech kind = case (kind, w.move) of
      (Press Jump, Sling _) -> Nothing
      (Press Jump, TapSling _) -> Nothing
      (Press Jump, BackSling _) -> Nothing
      (Press Crouch, Superjump _) -> Nothing
      (Press Jump, _) -> Just "sling"
      (Press _, _) -> Just "SJ"
      (_, Cancel) -> Nothing
      _letGo -> Just "cancel"

-- | How the player started a GA, from its first tick.
startOf :: Int -> PlayerState -> Crouching -> Start
startOf gaTick player c
  | isJust c.pressed && c.pressed > c.released = Start (since c.pressed) 0
  | isNothing c.pressed && isNothing c.released && Set.member Crouch player.held = Start settled 0
  | since c.released < settled = Start (max 1 (since c.pressed - since c.released)) (since c.released)
  | otherwise = plain
  where
    -- With the tick of the key and that of the GA.
    since = maybe settled (\at -> min settled (gaTick - floor (at / tickMs) + 1))

-- | What was off about the crouch before a GA, from how it should have been and how it was.
crouchOff :: Int -> Crouching -> Start -> Start -> Maybe Text
crouchOff gaTick c wanted was = case (wanted, was) of
  (Start down up', Start down' up'')
    | wanted == was -> Nothing
    | down == 0 -> Just "crouched before GA"
    | down' == 0 -> Just "no crouch before GA"
    | up' == 0 && up'' > 0 -> Just "stood up before GA"
    | up' > 0 && up'' == 0 -> Just "still crouched at GA"
    | up' /= up'' -> timing "standing up" (gaTick - up' + 1) =<< c.released
    | otherwise -> timing "crouch" (gaTick - begins wanted) =<< c.pressed
  _leapt -> Nothing

-- | How far a key was from the tick that it should have been in.
timing :: Text -> Int -> Double -> Maybe Text
timing name tick at
  | at < from = Just (name <> " " <> show (ceiling (from - at) :: Int) <> " ms early")
  | at >= to = Just (name <> " " <> show (max 1 (ceiling (at - to)) :: Int) <> " ms late")
  | otherwise = Nothing
  where
    from = fromIntegral tick * tickMs
    to = from + tickMs

capital :: Text -> Text
capital text = T.toUpper (T.take 1 text) <> T.drop 1 text
