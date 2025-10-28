module BlockAutomaton.Server
  ( Automaton,
    startAutomaton,
    stepAutomaton,
    observeAutomaton,
  )
where

import BlockAutomaton.Rules
import Control.Concurrent
import Control.Monad (forM_, forM, forever, replicateM, when, void)
import GenServer
import GenServer (ReplyChan)
import Prelude hiding (interact)

-- TODO
data AutomatonMsg obs
  = ObserveMsg (ReplyChan [[obs]]) -- Part of "external" API, used by observeAutomaton
  | StepMsg -- Part of "external" API, used by stepAutomaton

data Automaton obs = Automaton (Server (AutomatonMsg obs))

data AutomatonState obs =
  AutomatonState {
    cells :: [[CellServer obs]]
  }

data CellMsg obs
  = StepCell -- Sent from Automaton
  | ObserveCell (ReplyChan obs) -- Sent from Automaton

data InterCellMsg state
  = RequestInternalState (Chan state) -- Sent from one cell to another (during interaction)
  | UpdateInternalState state -- Sent from one cell to another (during interaction)

data CellServer obs = CellServer (Server (CellMsg obs))

data CellState state obs =
  CellState
    {
      interact :: (state, state) -> (state, state),
      observe :: state -> obs,
      pos :: MargolusPos,
      state :: state,
      write_neighbours  :: CellChannels state,
      read_neighbours   :: CellChannels state
    }

data CellChannels state =
  CellChannels
    {
      up :: Chan (InterCellMsg state),
      down :: Chan (InterCellMsg state),
      left :: Chan (InterCellMsg state),
      right :: Chan (InterCellMsg state)
    }


startAutomaton :: Rules state obs -> Int -> Int -> IO (Automaton obs)
startAutomaton rules height width = 
  do
    cells' <- cells
    Automaton <$> spawn (forever . void . automatonHandleMsg (AutomatonState {cells = cells'}))

  where
    positions = map (\i -> map (\j -> (i, j)) [0 .. width - 1]) [0 .. height - 1]
    margolusPositions = map (map margolusInitial) positions

    createReadChannels :: IO (CellChannels state)
    createReadChannels = do
      u <- newChan
      d <- newChan
      l <- newChan
      r <- newChan
      pure $ CellChannels {up = u, down = d, left = l, right = r}
    
    cellsReadChannels :: IO [[CellChannels state]]
    cellsReadChannels = replicateM height (replicateM width createReadChannels)
    
    cellsWriteChannels :: IO [[CellChannels state]]
    cellsWriteChannels = do
      readChannels <- cellsReadChannels
      pure $ map (map (\ (i,j) ->
                    CellChannels {
                      up = down (gridIndexWrap (i-1, j) readChannels),
                      down = up (gridIndexWrap (i+1, j) readChannels),
                      left = right (gridIndexWrap (i, j-1) readChannels),
                      right = left (gridIndexWrap (i, j+1) readChannels)
                    })
                  ) positions

    gridIndexWrap :: (Int, Int) -> [[a]] -> a
    gridIndexWrap (i, j) g =
      let (i,j) = (if i < 0 then height + i else i, if j < 0 then width + j else j)
          row = g !! (i `mod` length g)
      in row !! (j `mod` length row)
    
    -- cellsCellState :: IO [[CellState state obs]]
    cellsCellState = do
      readChannels <- cellsReadChannels
      writeChannels <- cellsWriteChannels
      let readAndWrite = map (uncurry zip) (zip readChannels writeChannels) -- [[(CellChannels state, CellChannels state)]]
          margolusAndState = map (uncurry zip) (zip margolusPositions (map (map (rulesInitial rules)) positions)) -- [(MargolusPos, state)]
          readAndWriteANDmargolusAndState = map (uncurry zip) (zip readAndWrite margolusAndState) -- [[((CellChannels state, CellChannels state),(MargolusPos, state))]]
      pure $ map (map (\ ((read, write),(margolus, state)) ->  CellState { interact = rulesInteract rules, observe = rulesObserve rules, pos = margolus, state = state, write_neighbours = write, read_neighbours = read })) readAndWriteANDmargolusAndState
    
    -- cells :: IO [[CellServer state obs]]
    cells = do
      cellsState <- cellsCellState
      forM cellsState (\row -> forM row (\cellState -> CellServer <$> spawn (void . forever . cellHandleMessage cellState)))

stepAutomaton :: Automaton obs -> IO ()
stepAutomaton (Automaton serv) = sendTo serv StepMsg

observeAutomaton :: Automaton obs -> IO [[obs]]
observeAutomaton (Automaton serv) = requestReply serv ObserveMsg

automatonHandleMsg :: AutomatonState obs -> Chan (AutomatonMsg obs) -> IO (AutomatonState obs)
automatonHandleMsg atmtn_state input = do
  automaton_msg <- receive input
  case automaton_msg of
    ObserveMsg obs_grid_reply_chan -> do
      obs_grid <- forM (cells atmtn_state) (\ row -> forM row (\ (CellServer cell_server) -> requestReply cell_server ObserveCell))
      reply obs_grid_reply_chan obs_grid
      pure atmtn_state
    StepMsg -> do
      forM_ (cells atmtn_state) (\row -> forM row (\(CellServer cell_server) -> sendTo cell_server StepCell))
      pure atmtn_state --{cells = map (\row -> map (\(CellServer cell_server) -> sendTo cell_server StepCell) row ) (cells atmtn_state)}


-- Non-server requestreply
requestReply' :: Chan a -> (Chan b -> a) -> IO b
requestReply' chan con = do
  reply_chan <-  newChan
  send chan $ con reply_chan
  receive reply_chan

-- So what is it I want?
-- How do we actually create all the cells and give them each other as
-- Since they need to have one another we can probably not use spawn as is, but instead must give it simply an IO () action
cellHandleMessage :: CellState state obs -> Chan (CellMsg obs) -> IO (CellState state obs)
cellHandleMessage cell_state input = do
  cell_msg <- receive input
  case cell_msg of
    StepCell -> -- Depending on whether cell is UL UR, LL or LR should initiate different sequence
      case pos cell_state of -- THIS IS VERY DEADLOCK PRONE? (We expect the communications of the supervisor... to )
        UL -> do
          -- First interact with one to the right
          right_state <- requestReply' (right (write_neighbours cell_state)) RequestInternalState

          let (state', right_state') = interact cell_state (state cell_state, right_state)
          send (right (write_neighbours cell_state)) (UpdateInternalState right_state')
          -- Then interact with one below
          down_state <- requestReply' (down (write_neighbours cell_state)) RequestInternalState
          let (state'', down_state') = interact cell_state (state', down_state)
          send (down (write_neighbours cell_state)) (UpdateInternalState down_state')
          pure $ cell_state {state = state'', pos = (margolusShift (pos cell_state))}
        UR -> do
          -- First read from left
          left_msg <- receive (left (read_neighbours cell_state))
          case left_msg of
            RequestInternalState state_reply_chan -> do
              send state_reply_chan $ state cell_state
              left_msg' <- receive (left (read_neighbours cell_state))
              case left_msg' of
                UpdateInternalState state' -> do
                  -- Then interact with one below
                  down_state <- requestReply' (down (write_neighbours cell_state)) RequestInternalState
                  let (state'', down_state') = interact cell_state (state', down_state)
                  send (down (write_neighbours cell_state)) (UpdateInternalState down_state')
                  pure $ cell_state {state = state'', pos = margolusShift (pos cell_state)}
                _ -> error $ "UR-cell expects second message to be: from left and be a UpdateInternalState"
            _ -> error $ "UR-cell expects first message to be: from left and be a RequestInternalState"
        LL -> do
          -- First interact with one to the right
          right_state <- requestReply' (right (write_neighbours cell_state)) RequestInternalState
          let (state', right_state') = interact cell_state (state cell_state, right_state)
          send (right (write_neighbours cell_state)) (UpdateInternalState right_state')
          -- Then read from above
          up_msg <- receive (up (read_neighbours cell_state))
          case up_msg of
            RequestInternalState state_reply_chan -> do
              send state_reply_chan state'
              up_msg' <- receive (up (read_neighbours cell_state))
              case up_msg' of
                UpdateInternalState state'' -> do
                  pure $ cell_state {state = state'', pos = margolusShift (pos cell_state)}
                _ -> error $ "LL-cell expects second message to be: from up and be a UpdateInternalState"
            _ -> error $ "LL-cell expects first message to be: from up and be a RequestInternalState"
        LR -> do
          -- First read from left
          left_msg <- receive (left (read_neighbours cell_state))
          case left_msg of
            RequestInternalState state_reply_chan -> do
              send state_reply_chan $ state cell_state
              left_msg' <- receive (left (read_neighbours cell_state))
              case left_msg' of
                UpdateInternalState state' -> do
                  -- Then read from above
                  up_msg <- receive (up (read_neighbours cell_state))
                  case up_msg of
                    RequestInternalState state_reply_chan -> do
                      send state_reply_chan state'
                      up_msg' <- receive (up (read_neighbours cell_state))
                      case up_msg' of
                        UpdateInternalState state'' -> do
                          pure $ cell_state {state = state'', pos = margolusShift (pos cell_state)}
                        _ -> error $ "LR-cell expects fourth message to be: from up and be a UpdateInternalState"
                    _ -> error $ "LR-cell expects third message to be: from up and be a RequestInternalState"
                _ -> error $ "LR-cell expects second message to be: from left and be a UpdateInternalState"
            _ -> error $ "LR-cell expects first message to be: from left and be a RequestInternalState"
    ObserveCell obs_reply_chan -> do
      reply obs_reply_chan $ observe cell_state $ state cell_state
      pure $ cell_state