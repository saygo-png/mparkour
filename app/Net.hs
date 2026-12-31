-- | Rooms: sends the run here to the others in the room, and hears of theirs. The connection is made
-- in web/index.html, with trystero.
module Net (Sent, enter, tell) where

import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Data.Text qualified as T
import Miso.DSL (asyncCallback, asyncCallback1, asyncCallback2)
import Miso.JSON (decode, encode)
import Mparkour.Ghosts
import Mparkour.Model
import Mparkour.Options
import Web

-- | What everyone in the room has been sent of the run here. Nothing if someone hasn't been sent anything.
type Sent = IORef (Maybe Progress)

-- | How far a run is: the player's name, the number of the run, how many ticks it has, and how many it had when the
-- player's state was last sent.
data Progress = Progress {name :: Text, number :: Int, ticks :: Int, stateAt :: Int}

-- | The player's name, sometimes the run's 'Start', the tries that worked for its course and the player's state, and
-- the new ticks as 'tickToText' writes them.
type Message = (Text, Maybe Text, [Text])

-- | Often enough that whoever starts the same course soon sees where the others are.
ticksPerState :: Int
ticksPerState = 600

-- | Joins the room of a link's secret.
enter :: Sent -> ((Model -> Model) -> IO ()) -> MisoString -> IO ()
enter sent change secret = do
  -- Whoever joins needs the player's state.
  onJoin <- asyncCallback (modifyIORef' sent (fmap (\p -> p{stateAt = -ticksPerState})))
  onHeard <- asyncCallback2 $ \peer text -> do
    who <- fromJSValUnchecked peer
    message <- decode <$> fromJSValUnchecked text
    forM_ (message :: Maybe Message) $ \(name, latest, ticks) ->
      others (Map.alter (hear (T.take maxNameLength name) (readText =<< latest) (Seq.fromList (map tickFromText ticks))) who)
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
  let known = find ((== number) . (.number)) before
      new = maybe id (Seq.drop . (.ticks)) known run.inputs
      needsState = maybe True (\b -> b.name /= name || ticks - b.stateAt >= ticksPerState) known
  when (needsState || length new >= ticksPerMessage) $ do
    writeIORef sent $! Just $! Progress{name, number, ticks, stateAt = if needsState then ticks else maybe 0 (.stateAt) known}
    jsg "window" >>= \w -> call_ w "tellRoom" [encode ((name, show (run.start, m.course.tries, m.me.now) <$ guard needsState, map tickToText (toList new)) :: Message)]
  where
    run = m.run.mine
    name = m.options.playerName
    number = run.start.number
    ticks = length run.inputs
    ticksPerMessage = 6
