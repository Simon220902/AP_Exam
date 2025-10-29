module BlockAutomaton.Server
  ( Automaton,
    startAutomaton,
    stepAutomaton,
    observeAutomaton,
  )
where

import BlockAutomaton.Rules
import Control.Concurrent
import Control.Monad (forM, forever, replicateM, when)
import GenServer
import Control.Exception (MaskingState)
import BlockAutomaton.Rules (margolusShift)

-- TODO
type AutomatonState state = [[Cell state]]

data AutomatonMsg obs
  = StepMsg (ReplyChan ()) -- Join
  | ObserveMsg (ReplyChan [[obs]])

data Automaton obs = Automaton (Server (AutomatonMsg obs))

data CellWriteChannels state =
  CellWriteChannels
    {
      up :: Chan (InterCellMsg state),
      down :: Chan (InterCellMsg state),
      left :: Chan (InterCellMsg state),
      right :: Chan (InterCellMsg state)
    }

data CellState state obs =
  CellState
    {
      state :: state,
      pos :: MargolusPos,
      observe :: state -> obs,
      interaction :: (state, state) -> (state, state),
      read_chan :: Chan (InterCellMsg state),
      write_chans :: CellWriteChannels state -- UP, DOWN, LEFT, RIGHT
    }

data InterCellMsg state = RequestUpdate state (Chan state)

data FromAutomatonMsg obs
  = StepCell (Chan ()) -- Basically a reply chan
  | ObserveCell (ReplyChan obs)

data Cell obs = Cell (Server (FromAutomatonMsg obs)) 

loop :: Monad m => a -> (a -> m a) -> m ()
loop x f = do
  x' <- f x
  loop x' f

startAutomaton :: Rules state obs -> Int -> Int -> IO (Automaton obs)
startAutomaton rules height width = do
  read_chans <- replicateM height (replicateM width newChan)
  let positions = map (\i -> map (\j -> (i, j)) [0 .. width - 1]) [0 .. height - 1]
      write_chans = map (map (\(i,j) -> CellWriteChannels {up = gridIndexWrap (i-1,j) read_chans, down = gridIndexWrap (i+1,j) read_chans, left = gridIndexWrap (i,j-1) read_chans, right = gridIndexWrap (i,j+1) read_chans})) positions
      cells_state = map (map (\ (i,j) ->
                                    CellState
                                      {
                                        state = rulesInitial rules (i,j),
                                        pos = margolusInitial (i,j),
                                        observe = rulesObserve rules,
                                        interaction = rulesInteract rules,
                                        read_chan = gridIndexWrap (i,j) read_chans,
                                        write_chans = gridIndexWrap (i,j) write_chans
                                      })) positions
  cells <- forM cells_state (\rows -> forM rows (\cell_state ->  Cell <$> spawn (loop cell_state . cellHandleMessage)))
  Automaton <$> spawn (loop cells . automatonHandleMessage)
  where
    gridIndexWrap :: (Int, Int) -> [[a]] -> a
    gridIndexWrap (i, j) g =
      let (i,j) = (if i < 0 then height + i else i, if j < 0 then width + j else j)
          row = g !! (i `mod` height)
        in row !! (j `mod` width)

stepAutomaton :: Automaton obs -> IO ()
stepAutomaton (Automaton serv) = requestReply serv StepMsg

observeAutomaton :: Automaton obs -> IO [[obs]]
observeAutomaton (Automaton serv) = requestReply serv ObserveMsg

requestReply' :: Chan a -> (Chan b -> a) -> IO b
requestReply' serv con = do
  reply_chan <- newChan
  send serv $ con reply_chan
  receive reply_chan

cellHandleMessage :: Chan (FromAutomatonMsg obs) -> CellState state obs -> IO (CellState state obs)
cellHandleMessage input cell_state = do
  msg <- receive input
  case msg of
    StepCell join_reply_chan -> do
      case pos cell_state of
        UL -> do
          -- send join_reply_chan ()
          -- pure cell_state
          print "UL Send request to right"
          chan <- newChan
          send (right (write_chans cell_state)) (RequestUpdate (state cell_state) chan)
          --state' <- requestReply' (right (write_chans cell_state)) (RequestUpdate (state cell_state))
          print "UL Got new state from right"
          send join_reply_chan ()
          pure cell_state -- {state = state', pos = margolusShift (pos cell_state)}
        UR -> do
          -- send join_reply_chan ()
          -- pure cell_state
          print "UR Get request from left"
          left_msg <- receive (read_chan cell_state)
          print "UR Got request from left"
          -- case left_msg of
          --   RequestUpdate left_state state_reply_chan -> do
          --     let (state', left_state') = interaction cell_state (state cell_state, left_state)
          --     print "UR Send updated state to left"
          --     send state_reply_chan left_state'
          --     print "UR done seding updated state to left"
          send join_reply_chan ()
          pure cell_state -- {state = state', pos = margolusShift (pos cell_state)}

        LL -> do
          send join_reply_chan ()
          pure cell_state
        LR -> do
          send join_reply_chan ()
          pure cell_state
    ObserveCell obs_reply_chan -> do
      reply obs_reply_chan $ observe cell_state (state cell_state)
      pure cell_state


automatonHandleMessage :: Chan (AutomatonMsg obs) -> AutomatonState obs -> IO (AutomatonState obs) -- Probably doesn't matter with the AutomatonState?
automatonHandleMessage input cells = do
  msg <- receive input
  case msg of
    StepMsg join_reply_chan -> do
      reply_chans <- forM cells (`forM` (const newChan))
      forM (map (uncurry zip) (zip cells reply_chans)) (`forM` (\(Cell cell_server, reply_chan) -> sendTo cell_server (StepCell reply_chan)))
      forM reply_chans (`forM` receive)
      print "I am done sending messages"
      reply join_reply_chan ()
      pure cells
    ObserveMsg obs_grid_reply_chan -> do
      obs_grid <- forM cells (\row -> forM row (\(Cell cell_server) -> requestReply cell_server ObserveCell))
      reply obs_grid_reply_chan obs_grid
      pure cells