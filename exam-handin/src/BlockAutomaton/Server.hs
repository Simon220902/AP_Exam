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
  readChannels <-
    forM positions (`forM` (\ _ -> do
      up' <- newChan
      down' <- newChan
      left' <- newChan
      right' <- newChan
      pure $ NeighborChannels {up = up', down = down', left = left', right = right'}))
  let writeChannels = map (map (\(i,j) ->
                NeighborChannels {
                    up = down (indexWrap (i-1,j) readChannels),
                    down = up (indexWrap (i+1,j) readChannels),
                    left = right (indexWrap (i,j-1) readChannels),
                    right = left (indexWrap (i,j+1) readChannels)
                  })) positions
  cells' <- cells (zipWith zip readChannels writeChannels)
  Automaton <$> spawn (\chan -> forever (automatonHandleMsg chan cells'))
  where
    positions = map (\i -> map (\j -> (i, j)) [0 .. width - 1]) [0 .. height - 1]
    margolusPos = map (map margolusInitial) positions
    states = map (map (rulesInitial rules)) positions
    cellStates = map (map (\(mpos, state) -> CellState {state = state, pos=mpos})) (zipWith zip margolusPos states)
    cells readWriteChannels =
      forM (zipWith zip readWriteChannels cellStates) (`forM` (\((read,write), cellState) -> Cell <$> spawn (\chan -> loop cellState (handleMsgCell chan read write rules))))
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
automatonHandleMsg input automatonState = do
  msg <- receive input
  case msg of
    StepMsg -> do
      forM_ automatonState (`forM_` (\(Cell serv) -> sendTo serv StepCell))
    ObserveMsg obsReplyChan -> do
      replyChans <- forM automatonState (`forM` const newChan)
      forM_ (zipWith zip replyChans automatonState) (`forM_` (\ (replyChan, Cell serv) -> sendTo serv (ObserveCell replyChan)))
      replies <- forM replyChans (`forM` receive)
      reply obsReplyChan replies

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
handleMsgCell automatonInput readNeighbours writeNeighbours rules cellState = do
  automatonMsg <- receive automatonInput
  case automatonMsg of
    StepCell -> do
      case pos cellState of
        UL -> rUS right (state cellState) >>= rUS down >>= updateCellState
        UR -> hUS left (state cellState) >>= rUS down >>= updateCellState
        LL -> rUS right (state cellState) >>= hUS up >>= updateCellState
        LR -> hUS left (state cellState) >>= hUS up >>= updateCellState
    ObserveCell obsChan -> do
      send obsChan $ rulesObserve rules (state cellState)
      pure cellState
  where
    rUS neighbour state = requestUpdateState neighbour readNeighbours writeNeighbours state
    hUS neighbour state = handleUpdateState neighbour readNeighbours writeNeighbours state (rulesInteract rules)
    updateCellState state' = pure $ cellState {state = state', pos = margolusShift (pos cellState)}

requestUpdateState ::
  (NeighborChannels state -> Chan (InterCellMsg state)) ->
  NeighborChannels state ->
  NeighborChannels state ->
  state ->
  IO state
requestUpdateState neighbor readNeighbours writeNeighbours state = do
  send (neighbor writeNeighbours) (UpdateMyState state)
  msg <- receive (neighbor readNeighbours)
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
handleUpdateState neighbor readNeighbours writeNeighbours state interaction = do
  msg <- receive (neighbor readNeighbours)
  case msg of
    UpdateMyState neighborState -> do
      let (state', neighborState') = interaction (state, neighborState)
      send (neighbor writeNeighbours) (YourNewState neighborState')
      pure state'
    YourNewState _ -> error "Expected UpdateMyState message, but got YourNewState message."

loop :: Monad m => a -> (a -> m a) -> m b
loop x f = do
  x' <- f x
  loop x' f