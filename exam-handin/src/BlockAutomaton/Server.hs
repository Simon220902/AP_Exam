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


-- SOLUTION FOR THE MEANTIME
import BlockAutomaton.Simulation


-- TODO
data AutomatonState state obs =
  AutomatonState
    {
      grid :: Grid (MargolusPos, state),
      rules :: Rules state obs
      --(Grid, initialGrid, stepGrid, observeGrid, gridIndex)
    }

data AutomatonMsg obs
  = StepMsg (ReplyChan ())
  | ObserveMsg (ReplyChan [[obs]])

data Automaton obs = Automaton (Server (AutomatonMsg obs))


loop :: Monad m => a -> (a -> m a) -> m b
loop x f = do
  x' <- f x
  loop x' f

startAutomaton :: Rules state obs -> Int -> Int -> IO (Automaton obs)
startAutomaton rules height width =
  Automaton <$> spawn (\chan -> loop (AutomatonState {grid = initialGrid rules height width, rules = rules}) (automatonHandleMsg chan))


stepAutomaton :: Automaton obs -> IO ()
stepAutomaton (Automaton serv) = requestReply serv StepMsg

observeAutomaton :: Automaton obs -> IO [[obs]]
observeAutomaton (Automaton serv) = requestReply serv ObserveMsg

automatonHandleMsg ::  Chan (AutomatonMsg obs) -> AutomatonState state obs -> IO (AutomatonState state obs)
automatonHandleMsg input state = do
  msg <- receive input
  case msg of
    StepMsg join_reply_chan -> do
      let new_grid = stepGrid (rules state) (grid state)
      reply join_reply_chan ()
      pure state {grid = new_grid}
    ObserveMsg obs_reply_chan -> do
      reply obs_reply_chan $ observeGrid (rules state) (grid state) 
      pure state