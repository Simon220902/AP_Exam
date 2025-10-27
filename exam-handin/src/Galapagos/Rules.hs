module Galapagos.Rules
  ( galapagos,
    Colour (..),
    Name,
    Strategy,
    Strategies,
    Config (..),
    Params (..),
    defaultParams,

    -- * For testing
    HP,
    Rounds,
    Finch (..),
    CellState (..),
    initial,
    reproduce,
    groom,
    age,
    kill,
    meet,
  )
where

import APL.AST (Exp)
import APL.Eval
import APL.Monad (EvalM, EvalOp (..), FinchID, Free (..))
import BlockAutomaton.Rules
import System.Random (StdGen, mkStdGen, uniform, uniformR)
import Prelude hiding (interact)

type HP = Int

type Rounds = Int

type Strategy = EvalM ()

type Name = String

-- | The colour represented as the red, green, and blue channels.
data Colour = RGB Int Int Int deriving (Show, Eq)

type Strategies = [(Name, Colour, Exp)]

-- Parameters for the world simulation.
data Params = Params
  { -- The starting hit points of a new finch.
    startHP :: HP,
    -- The inverse of the reproduction chance, i.e., to reproduce you must roll
    -- a 1 on a dice with this many sides.
    invReproductionChance :: Int,
    -- The maximum health points a finch can accumulate.
    maxHP :: HP,
    -- The lifespan of a new finch.
    lifespan :: Rounds,
    -- The inverse of the chance for a cell to be initially populated, i.e., a cell is populated if it rolls a 1 on a dice with this many sides.
    invDensity :: Int,
    -- The three payoff parameters:
    --   a. the payoff of both finches grooming.
    --   b. the payoff of both finches ignoring.
    --   c. the payoff of being groomed but ignoring.
    --   d. the payoff of being ignored but grooming.
    payoffs :: (Int, Int, Int, Int)
  }
  deriving (Eq, Show)

defaultParams :: Params
defaultParams =
  Params
    { startHP = 14,
      invReproductionChance = 6,
      maxHP = 40,
      lifespan = 23,
      invDensity = 4,
      payoffs = (1, -2, 3, -4)
    }

-- Helper function for computing the payoff based on groom/ignore decisions
-- (represneted as True/False respectively).
payoff :: Params -> Bool -> Bool -> (Int, Int)
payoff (Params {payoffs = (a, b, c, d)}) = f
  where
    f True True = (a, a)
    f False False = (b, b)
    f True False = (d, c)
    f False True = (c, d)

data Finch = Finch
  { finchID :: Int,
    finchHP :: HP,
    finchRoundsLeft :: Rounds,
    -- The colour is used for visualisation, but has no semantic significance.
    finchColour :: Colour,
    -- The current strategy.
    finchStrategy :: Strategy,
    -- The expression that is evaluated to produce the strategy.
    finchStrategyExp :: Exp
  }
newFinch :: Params -> Int -> Colour -> Exp -> Finch
newFinch params fid colour exp =
  Finch
    { finchID = fid,
      finchHP = startHP params,
      finchRoundsLeft = lifespan params,
      -- The colour is used for visualisation, but has no semantic significance.
      finchColour = colour,
      -- The current strategy.
      finchStrategy = do {_ <- eval envEmpty exp ; pure ()},
      -- The expression that is evaluated to produce the strategy.
      finchStrategyExp = exp
    }


-- A cell contains a random number generator and may also contain a finch.
data CellState = CellState
  { cellFinch :: Maybe Finch,
    cellRNG :: StdGen
  }

-- The first 'Int' is the 's' parameter for seeding the RNG.
initial :: Int -> Config -> (Int, Int) -> CellState
initial s conf (i, j) = -- fugly
  let r = mkStdGen (s + i * 10000 + j)
      (mf, r') =
        let (roll, r') = uniformR (1, invDensity params) r in
          if 1 == roll then
            let (_, c, e) = strategies !! ((i+j) `mod` length strategies)
                (fid, r'') = uniformR (1, maxBound) r' -- FID \in {1, ..., maxBound :: Int}
            in (Just (newFinch params fid c e), r'')
          else (Nothing, r')
  in CellState
      { cellFinch = mf,
        cellRNG = r'
      }
  where
    params = cfgParams conf
    strategies = cfgStrategies conf

reproduce :: Params -> (CellState, CellState) -> (CellState, CellState)
reproduce params (cell1, cell2) =
  case cellFinch cell1 of
    Just f1 ->
      case cellFinch cell2 of
        Just _f2 -> (cell1, cell2)
        Nothing ->
          let (roll, r') = uniformR (1, invReproductionChance params) (cellRNG cell2)
          in
            if 1 == roll then
              let (fid, r'') = uniformR (1, maxBound) r'
              in (cell1, cell2 {cellRNG = r'', cellFinch = Just $ newFinch params fid (finchColour f1) (finchStrategyExp f1)})
            else (cell1, cell2 {cellRNG = r'})
    Nothing ->
      case cellFinch cell2 of
        Just f2 ->
          let (roll, r') = uniformR (1, invReproductionChance params) (cellRNG cell1)
          in
            if 1 == roll then
              let (fid, r'') = uniformR (1, maxBound) r'
              in (cell1 {cellRNG = r'', cellFinch = Just $ newFinch params fid (finchColour f2) (finchStrategyExp f2)}, cell2)
            else (cell1 {cellRNG = r'}, cell2)
        Nothing -> (cell1, cell2)


meet :: Params -> (Finch, Finch) -> (Maybe Finch, Maybe Finch)
meet params (a, b) = -- THIS IS HORRIBLE :O
  case finchStrategy a of
    Free (MeetOp af) ->
      case finchStrategy b of
        Free (MeetOp bf) ->
          case af $ finchID b of
            Free (IgnoreOp ai) ->
              case bf $ finchID a of
                Free (IgnoreOp bi) ->
                  let af' = ai False
                      bf' = bi False
                      (aHPDelta, bHPDelta) = payoff params False False
                  in
                    (Just (a {finchHP = finchHP a + aHPDelta, finchStrategy = af'}),
                     Just (b {finchHP = finchHP b + bHPDelta, finchStrategy = bf'}))
                Free (GroomOp bg) ->
                  let af' = ai True
                      bf' = bg False
                      (aHPDelta, bHPDelta) = payoff params False True
                  in
                    (Just (a {finchHP = finchHP a + aHPDelta, finchStrategy = af'}),
                     Just (b {finchHP = finchHP b + bHPDelta, finchStrategy = bf'}))
                _ -> (Nothing, Just b)
            Free (GroomOp ag) ->
              case bf $ finchID a of
                Free (IgnoreOp bi) ->
                  let af' = ag False
                      bf' = bi True
                      (aHPDelta, bHPDelta) = payoff params True False
                  in
                    (Just (a {finchHP = maxHP' (finchHP a + aHPDelta), finchStrategy = af'}),
                     Just (b {finchHP = maxHP' (finchHP b + bHPDelta), finchStrategy = bf'}))
                Free (GroomOp bg) ->
                  let af' = ag True
                      bf' = bg True
                      (aHPDelta, bHPDelta) = payoff params True True
                  in
                    (Just (a {finchHP = maxHP' (finchHP a + aHPDelta), finchStrategy = af'}),
                     Just (b {finchHP = maxHP' (finchHP b + bHPDelta), finchStrategy = bf'}))
                _ -> (Nothing, Just b)
            _ -> (Nothing, Just b)
        _ -> (Just a, Nothing)
    _ -> (Nothing, Just b) -- I think I need to return nothing nothing if they both misbehave.
  where maxHP' = max (maxHP params)

groom :: Params -> (CellState, CellState) -> (CellState, CellState)
groom params (cell1, cell2) =
  case cellFinch cell1 of
    Just f1 ->
      case cellFinch cell2 of
        Just f2 ->
          let (mf1, mf2) = meet params (f1, f2)
          in (cell1 {cellFinch = mf1}, cell2 {cellFinch = mf2})
        Nothing -> (cell1, cell2)      
    Nothing -> (cell1, cell2)


age :: CellState -> CellState
age cell =
  case cellFinch cell of
    Just f -> cell {cellFinch = Just (f {finchRoundsLeft = finchRoundsLeft f - 1})}
    Nothing -> cell

kill :: CellState -> CellState
kill cell =
  case cellFinch cell of
    Just f ->
      if finchRoundsLeft f <= 0 || finchHP f <= 0 then cell {cellFinch = Nothing}
      else cell
    Nothing -> cell

both :: (a -> b) -> (a, a) -> (b, b)
both f (x, y) = (f x, f y)

interact :: Params -> (CellState, CellState) -> (CellState, CellState)
interact params =
  both kill
    . both age
    . groom params
    . reproduce params

observe :: CellState -> Colour
observe cell = case cellFinch cell of
  Nothing -> black
  Just finch -> finchColour finch
  where
    black = RGB 0 0 0

data Config = Config
  { cfgHeight :: Int,
    cfgWidth :: Int,
    cfgParams :: Params,
    cfgStrategies :: [(Name, Colour, Exp)]
  }
  deriving (Eq, Show)

galapagos :: Int -> Config -> Rules CellState Colour
galapagos seed cfg =
  Rules
    { rulesInitial = initial seed cfg,
      rulesInteract = interact $ cfgParams cfg,
      rulesObserve = observe
    }
