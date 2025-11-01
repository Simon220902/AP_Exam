module BlockAutomaton.Server
  ( Automaton,
    startAutomaton,
    stepAutomaton,
    observeAutomaton,
  )
where

import BlockAutomaton.Rules
import Control.Concurrent
import Control.Monad (forM, forever, replicateM, when, forM_)
import GenServer
import Control.Exception (MaskingState)
import BlockAutomaton.Rules (margolusShift, Rules (rulesObserve, rulesInteract, rulesInitial))
import Control.Concurrent (newChan)

type AutomatonState obs = [[Cell obs]]

data AutomatonMsg obs
  = StepMsg
  | ObserveMsg (ReplyChan [[obs]])

data Automaton obs = Automaton (Server (AutomatonMsg obs))

startAutomaton :: Rules state obs -> Int -> Int -> IO (Automaton obs)
startAutomaton rules height width = do
  read_channels <-
    forM positions (`forM` (\ _ -> do
      up' <- newChan
      down' <- newChan
      left' <- newChan
      right' <- newChan
      pure $ NeighborChannels {up = up', down = down', left = left', right = right'}))
  let write_channels = map (map (\(i,j) ->
                NeighborChannels {
                    up = down (indexWrap (i-1,j) read_channels),
                    down = up (indexWrap (i+1,j) read_channels),
                    left = right (indexWrap (i,j-1) read_channels),
                    right = left (indexWrap (i,j+1) read_channels)
                  })) positions
  cells' <- cells (zipWith zip read_channels write_channels)
  Automaton <$> spawn (\chan -> forever (automatonHandleMsg chan cells'))
  where
    positions = map (\i -> map (\j -> (i, j)) [0 .. width - 1]) [0 .. height - 1]
    margolus_pos = map (map margolusInitial) positions
    states = map (map (rulesInitial rules)) positions
    cell_states = map (map (\(mpos, state) -> CellState {state = state, pos=mpos})) (zipWith zip margolus_pos states)
    cells read_write_channels =
      forM (zipWith zip read_write_channels cell_states) (`forM` (\((read,write),cell_state) -> Cell <$> spawn (\chan -> loop cell_state (handleMsgCell chan read write rules))))
    indexWrap :: (Int, Int) -> [[a]] -> a
    indexWrap (i,j) c =
      let i' = if i < 0 then length c + i else i `mod` length c
          row = c !! i'
          j' = if j < 0 then length row + j else j `mod` length row
      in row !! j'


stepAutomaton :: Automaton obs -> IO ()
stepAutomaton (Automaton serv) = sendTo serv StepMsg

observeAutomaton :: Automaton obs -> IO [[obs]]
observeAutomaton (Automaton serv) = requestReply serv ObserveMsg

automatonHandleMsg ::  Chan (AutomatonMsg obs) -> AutomatonState obs -> IO ()
automatonHandleMsg input automaton_state = do
  msg <- receive input
  case msg of
    StepMsg -> do
      forM_ automaton_state (`forM_` (\(Cell serv) -> sendTo serv StepCell))
    ObserveMsg obs_reply_chan -> do
      reply_chans <- forM automaton_state (`forM` const newChan)
      forM_ (zipWith zip reply_chans automaton_state) (`forM_` (\ (reply_chan, Cell serv) -> sendTo serv (ObserveCell reply_chan)))
      replies <- forM reply_chans (`forM` receive)
      reply obs_reply_chan replies

data Cell obs = Cell (Server (FromAutomatonMsg obs))

data CellState state =
  CellState
    {
      pos :: MargolusPos,
      state :: state
    }

data FromAutomatonMsg obs
  = StepCell
  | ObserveCell (Chan obs)

data InterCellMsg state
  = UpdateMyState state
  | YourNewState state

data NeighborChannels state =
  NeighborChannels
    {
      up :: Chan (InterCellMsg state),
      down :: Chan (InterCellMsg state),
      left :: Chan (InterCellMsg state),
      right :: Chan (InterCellMsg state)
    }

handleMsgCell ::
  Chan (FromAutomatonMsg obs) ->
  NeighborChannels state ->
  NeighborChannels state ->
  Rules state obs ->
  CellState state ->
    IO (CellState state)
handleMsgCell automaton_input read_neighbours write_neighbours rules cell_state = do
  automaton_msg <- receive automaton_input
  case automaton_msg of
    StepCell -> do
      case pos cell_state of
        UL -> rUS right (state cell_state) >>= rUS down >>= updateCellState
        UR -> hUS left (state cell_state) >>= rUS down >>= updateCellState
        LL -> rUS right (state cell_state) >>= hUS up >>= updateCellState
        LR -> hUS left (state cell_state) >>= hUS up >>= updateCellState
    ObserveCell obs_chan -> do
      send obs_chan $ rulesObserve rules (state cell_state)
      pure cell_state
  where
    rUS neighbour state = requestUpdateState neighbour read_neighbours write_neighbours state
    hUS neighbour state = handleUpdateState neighbour read_neighbours write_neighbours state (rulesInteract rules)
    updateCellState state' = pure $ cell_state {state = state', pos = margolusShift (pos cell_state)}

requestUpdateState ::
  (NeighborChannels state -> Chan (InterCellMsg state)) ->
  NeighborChannels state ->
  NeighborChannels state ->
  state ->
  IO state
requestUpdateState neighbor read_neighbours write_neighbours state = do
  send (neighbor write_neighbours) (UpdateMyState state)
  msg <- receive (neighbor read_neighbours)
  case msg of
    UpdateMyState _ -> error "Expected YourNewState message, but got UpdateMyState message."
    YourNewState state' -> pure state'

handleUpdateState ::
  (NeighborChannels state -> Chan (InterCellMsg state)) ->
  NeighborChannels state ->
  NeighborChannels state ->
  state ->
  ((state, state) -> (state, state)) ->
  IO state
handleUpdateState neighbor read_neighbours write_neighbours state interaction = do
  msg <- receive (neighbor read_neighbours)
  case msg of
    UpdateMyState neighbor_state -> do
      let (state', neighbor_state') = interaction (state, neighbor_state)
      send (neighbor write_neighbours) (YourNewState neighbor_state')
      pure state'
    YourNewState _ -> error "Expected UpdateMyState message, but got YourNewState message."

loop :: Monad m => a -> (a -> m a) -> m b
loop x f = do
  x' <- f x
  loop x' f