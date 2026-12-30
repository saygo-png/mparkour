-- | Rooms: sends the run here to the others in the room, and hears of theirs. The connection is made
-- in web/index.html, with trystero.
module Net (Sent, join, tell) where

import Control.Monad ((>=>))
import Data.Foldable (toList)
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Miso.DSL (asyncCallback, asyncCallback1, asyncCallback2)
import Miso.JSON (decode, encode)
import Model
import Mparkour.Ghosts
import Storage (Options (..), maxNameLength)
import Web

-- | What everyone in the room has been sent of the run here. Nothing if someone hasn't been sent anything.
type Sent = IORef (Maybe Progress)

-- | How far a run is: the player's name, the number of the run, and how many ticks it has.
data Progress = Progress {name :: String, number :: Int, ticks :: Int}

-- | The player's name, the 'Start' of the run if it is new to the others, and its new ticks as 'tickToText' writes them.
type Message = (String, Maybe String, [String])

-- | Joins the room of a link's secret.
join :: Sent -> ((Model -> Model) -> IO ()) -> MisoString -> IO ()
join sent change secret = do
  -- Whoever joins needs all of the run, so everyone gets it again.
  onJoin <- asyncCallback (writeIORef sent Nothing)
  onHeard <- asyncCallback2 $ \peer text -> do
    from <- fromJSValUnchecked peer
    message <- decode <$> fromJSValUnchecked text
    forM_ (message :: Maybe Message) $ \(name, start, ticks) ->
      others (Map.alter (hear (take maxNameLength name) (readMaybe =<< start) (Seq.fromList (map tickFromText ticks))) from)
  onLeave <- asyncCallback1 (fromJSValUnchecked >=> others . Map.delete)
  onTrouble <- asyncCallback1 (fromJSValUnchecked >=> \text -> change (\m -> m{problem = Just text}))
  mapM_ keepForever [onJoin, onHeard, onLeave, onTrouble]
  jsg "window" >>= \w -> call_ w "joinRoom" (secret, onJoin, onHeard, onLeave, onTrouble)
  where
    others f = change (inRoom (\r -> r{others = f r.others}))

-- | Tells the others what is new of the run here, about ten times a second.
tell :: Sent -> Model -> IO ()
tell sent m = when (isJust m.room) $ do
  before <- readIORef sent
  let !now = Progress{name = m.options.playerName, number = run.start.number, ticks = length run.inputs}
      message = case before of
        Just b | (b.name, b.number) == (now.name, now.number) -> do
          guard (now.ticks - b.ticks >= ticksPerMessage)
          Just (Nothing, Seq.drop b.ticks run.inputs)
        _newToThem -> Just (Just (show run.start), run.inputs)
  forM_ message $ \(start, ticks) -> do
    writeIORef sent (Just now)
    jsg "window" >>= \w -> call_ w "tellRoom" [encode ((now.name, start, map tickToText (toList ticks)) :: Message)]
  where
    run = m.mine
    ticksPerMessage = 6
