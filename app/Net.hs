-- | Rooms: sends the run here to the others in the room, and hears of theirs. The connection is made
-- in web/index.html, with trystero. Also how a run is saved.
module Net (Sent, notYet, join, tell, toSave, fromSaved) where

import Control.Monad ((>=>))
import Data.Foldable (toList)
import Data.List (elemIndex, scanl')
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Miso.DSL (asyncCallback, asyncCallback1, asyncCallback2)
import Miso.JSON (decode, encode)
import Model
import Mparkour.Ghosts
import Mparkour.Sim (Event (..), EventKind (..))
import Storage (Options (..))
import Web

-- | The name and the number of the run that the others know, and how many of its ticks.
type Sent = IORef (Maybe (String, Int), Int)

notYet :: (Maybe (String, Int), Int)
notYet = (Nothing, 0)

-- | A name, the start of a run if it is a new one, and for each tick the kinds of the inputs with
-- their yaws and pitches.
type Message = (String, Maybe String, [[(Int, Double, Double)]])

-- | An input's kind is sent as its place in here.
kinds :: [EventKind]
kinds = [Look, Respawn, LetGoGa, Skip (-1), Skip 1] <> ([Press, Release] <*> every)

-- | Joins the room of a link's secret.
join :: Sent -> ((Model -> Model) -> IO ()) -> MisoString -> IO ()
join sent change secret = do
  -- They don't know anything yet, so everyone gets all of the run again.
  onJoin <- asyncCallback (writeIORef sent notYet)
  onHeard <- asyncCallback2 $ \peer text -> do
    from <- fromJSValUnchecked peer
    message <- decode <$> fromJSValUnchecked text
    forM_ (message :: Maybe Message) $ \(name, start, ticks) ->
      others (Map.alter (hear (take 16 name) (readMaybe =<< start) (Seq.fromList (map inputsOf ticks))) from)
  onLeave <- asyncCallback1 (fromJSValUnchecked >=> others . Map.delete)
  onTrouble <- asyncCallback1 (fromJSValUnchecked >=> \text -> change (\m -> m{problem = Just text}))
  mapM_ keepForever [onJoin, onHeard, onLeave, onTrouble]
  jsg "window" >>= \w -> call_ w "joinRoom" (secret, onJoin, onHeard, onLeave, onTrouble)
  where
    others f = change (inRoom (\r -> r{others = f r.others}))

inputsOf :: [(Int, Double, Double)] -> [Event]
inputsOf = mapMaybe (\(kind, evYaw, evPitch) -> Event 0 evYaw evPitch <$> kinds !? kind)

short :: [Event] -> [(Int, Double, Double)]
short inputs = [(kind, e.evYaw, e.evPitch) | e <- inputs, Just kind <- [elemIndex e.evKind kinds]]

-- | A run to save: its start, and a line for each tick. Each step of the work adds a line, and the last one has all.
toSave :: Log -> [MisoString]
toSave run = scanl' (\text inputs -> text <> "\n" <> ms (show (short inputs))) (ms (show run.start)) (toList run.inputs)

-- | A saved run. Its ticks are only read when they are played, as all of them take long.
fromSaved :: MisoString -> Maybe Log
fromSaved text = do
  (start, ticks) <- uncons (lines (fromMisoString text))
  (`Log` Seq.fromList (map (maybe [] inputsOf . readMaybe) ticks)) <$> readMaybe start

-- | Tells the others what is new of the run here, about ten times a second.
tell :: Sent -> Model -> IO ()
tell sent m = when (isJust m.room) $ do
  (known, ticks) <- readIORef sent
  let !name = m.options.playerName
      mine = m.mine
      !number = mine.start.number
      new = known /= Just (name, number)
      part = if new then mine.inputs else Seq.drop ticks mine.inputs
      message = (name, if new then Just (show mine.start) else Nothing, map short (toList part)) :: Message
  when (new || length part > 5) $ do
    writeIORef sent $! (Just (name, number),) $! length mine.inputs
    jsg "window" >>= \w -> call_ w "tellRoom" [encode message]
