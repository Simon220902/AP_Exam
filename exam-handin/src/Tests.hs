-- | Omnibus test suite grouped by which task each test applies to.
module Tests (tests) where

import APL.AST
import APL.Eval
import APL.Monad
import APL.Parser
import BlockAutomaton.Rules
import BlockAutomaton.Server
import qualified BlockAutomaton.Simulation as Simulation
import Control.Monad
import Galapagos.Parser
import qualified Galapagos.Rules as Galapagos
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)
import APL.AST (Exp(Without, CstInt))
import Data.List

parserTest :: String -> Exp -> TestTree
parserTest s e =
  testCase s $
    case parseAPL "input" s of
      Left err -> assertFailure err
      Right e' -> e' @?= e

parserTestFail :: String -> TestTree
parserTestFail s =
  testCase s $
    case parseAPL "input" s of
      Left _ -> pure ()
      Right e ->
        assertFailure $
          "Expected parse error but received this AST:\n" ++ show e

galapagosParserTest :: String -> Galapagos.Config -> TestTree
galapagosParserTest s e =
  testCase s $
    case parseGalapagos "input" s of
      Left err -> assertFailure err
      Right e' -> e' @?= e

galapagosParserTestFail :: String -> TestTree
galapagosParserTestFail s =
  testCase s $
    case parseGalapagos "input" s of
      Left _ -> pure ()
      Right e ->
        assertFailure $
          "Expected parse error but received this AST:\n" ++ show e

-- Definitions of finches corresponding to the strategies in the assignment
-- text. These may be useful for testing, but you do not have to use them.
invalid, cheater, samaritan, flipflop :: Galapagos.Finch
invalid =
  Galapagos.Finch
    { Galapagos.finchID = 0,
      Galapagos.finchHP = 10,
      Galapagos.finchRoundsLeft = 3,
      Galapagos.finchColour = Galapagos.RGB 0xff 0xff 0xff,
      Galapagos.finchStrategy =
        void $ eval mempty $ Galapagos.finchStrategyExp invalid,
      Galapagos.finchStrategyExp =
        CstBool False
    }
cheater =
  Galapagos.Finch
    { Galapagos.finchID = 0,
      Galapagos.finchHP = 10,
      Galapagos.finchRoundsLeft = 3,
      Galapagos.finchColour = Galapagos.RGB 0x00 0x00 0xff,
      Galapagos.finchStrategy =
        void $ eval mempty $ Galapagos.finchStrategyExp cheater,
      Galapagos.finchStrategyExp =
        ForLoop
          ("x", CstInt 0)
          ("i", CstInt 100)
          (Let "unused" Meet Ignore)
    }
samaritan =
  Galapagos.Finch
    { Galapagos.finchID = 0,
      Galapagos.finchHP = 20,
      Galapagos.finchRoundsLeft = 4,
      Galapagos.finchColour = Galapagos.RGB 0xff 0x00 0x00,
      Galapagos.finchStrategy =
        void $ eval mempty $ Galapagos.finchStrategyExp samaritan,
      Galapagos.finchStrategyExp =
        ForLoop
          ("x", CstInt 0)
          ("i", CstInt 100)
          (Let "unused" Meet Groom)
    }
flipflop =
  Galapagos.Finch
    { Galapagos.finchID = 0,
      Galapagos.finchHP = 20,
      Galapagos.finchRoundsLeft = 4,
      Galapagos.finchColour = Galapagos.RGB 0x00 0xff 0x00,
      Galapagos.finchStrategy =
        void $ eval mempty $ Galapagos.finchStrategyExp flipflop,
      Galapagos.finchStrategyExp =
        ForLoop
          ("x", CstInt 0)
          ("i", CstInt 100)
          (Let "unused" Meet (If (Eql (Mul (Div (Var "i") (CstInt 2)) (CstInt 2)) (Var "i")) Ignore Groom))
    }

defaultConfig :: Galapagos.Config
defaultConfig =
  Galapagos.Config
    { Galapagos.cfgHeight = 10,
      Galapagos.cfgWidth = 10,
      Galapagos.cfgParams = Galapagos.defaultParams,
      Galapagos.cfgStrategies =
        [ ( "samaritan",
            Galapagos.finchColour samaritan,
            Galapagos.finchStrategyExp samaritan
          ),
          ( "cheater",
            Galapagos.finchColour cheater,
            Galapagos.finchStrategyExp cheater
          ),
          ( "flipflop",
            Galapagos.finchColour flipflop,
            Galapagos.finchStrategyExp flipflop
          )
        ]
    }

-- This function runs a block automaton rule set for some number of iterations
-- using both the simulator and the server, then checks if they produce the same
-- result.
testEquivalence :: (Eq obs, Show obs) => Rules state obs -> Int -> IO ()
testEquivalence rules steps = do
  let h = 8
      w = 8
      simulated =
        Simulation.observeGrid rules $
          (!! steps) $
            iterate (Simulation.stepGrid rules) $
              Simulation.initialGrid rules h w
  s <- startAutomaton rules h w
  replicateM_ steps $ stepAutomaton s
  real <- observeAutomaton s
  real @?= simulated

-- This function runs a block automaton rule set for some number of iterations
-- using both the simulator and the server, then checks if they produce the same
-- result.
testEquivalence' :: (Eq obs, Show obs) => Int -> Int -> Rules state obs -> Int -> IO ()
testEquivalence' h w rules steps = do
  let simulated =
        Simulation.observeGrid rules $
          (!! steps) $
            iterate (Simulation.stepGrid rules) $
              Simulation.initialGrid rules h w
  s <- startAutomaton rules h w
  replicateM_ steps $ stepAutomaton s
  real <- observeAutomaton s
  real @?= simulated


-- This interpreter of the EvalM monad ignores "meet", "ignore" and "groom" actions
runEvalPure :: EvalM a -> Either Error a
runEvalPure (Pure x) = Right x
runEvalPure (Free (ErrorOp err)) = Left err
runEvalPure (Free (MeetOp _)) = Left "Pure interpreter can not handle meet"
runEvalPure (Free (GroomOp _)) = Left "Pure interpreter can not handle groom"
runEvalPure (Free (IgnoreOp  _)) = Left "Pure interpreter can not handle ignore"

pureAPLTest :: String -> Exp -> Val -> TestTree
pureAPLTest tn e v =
  testCase tn $
  case runEvalPure $ eval envEmpty e of
    Left err -> assertFailure err
    Right v' -> v' @?= v

pureAPLTestFail :: String -> Exp -> TestTree
pureAPLTestFail tn e =
  testCase tn $
    case runEvalPure $ eval envEmpty e of
      Left _ -> pure ()
      Right v ->
        assertFailure $
          "Expected runtime error but got result:\n" ++ show v

taskAtests :: TestTree
taskAtests =
  testGroup
    "Task A"
    [ -- Handmade tests
      -- - Set 
        pureAPLTest "empty" (Set []) (ValSet [])
      , pureAPLTest "a few values" (Set [CstInt 1, Add (CstInt 1) (CstInt 1), CstInt 3,  Mul (CstInt 2) (Add (CstInt 1) (CstInt 1))]) (ValSet [ValInt 1, ValInt 2, ValInt 3, ValInt 4])
      , pureAPLTest "a few values reversed" (Set (reverse [CstInt 1, Add (CstInt 1) (CstInt 1), CstInt 3,  Mul (CstInt 2) (Add (CstInt 1) (CstInt 1))])) (ValSet [ValInt 1, ValInt 2, ValInt 3, ValInt 4])
      , pureAPLTest "multiple of the same value" (Set [CstInt 1, Add (CstInt 1) (CstInt 1), CstInt 3, Mul (CstInt 2) (Add (CstInt 1) (CstInt 1)), CstInt 4, CstInt 3, CstInt 2, CstInt 1]) (ValSet [ValInt 1, ValInt 2, ValInt 3, ValInt 4])
      , pureAPLTest "set of sets" (Set [Set [CstInt 1, CstInt 2], Set [CstInt 3, CstInt 4, CstInt 5]]) (ValSet [ValSet [ValInt 1, ValInt 2], ValSet [ValInt 3, ValInt 4, ValInt 5]])
      , pureAPLTest "mix of types" (Set [Set [CstInt 1, CstInt 2], CstBool True, Eql (Add (CstInt 1) (CstInt 1)) (CstInt 3), CstInt 3, Lambda "x" (If (Var "x") (CstBool False) (CstBool True))]) (ValSet $ sort [ValBool True, ValBool False, ValSet [ValInt 1, ValInt 2], ValInt 3, ValFun envEmpty "x" (If (Var "x") (CstBool False) (CstBool True))])
      -- - Union
      , pureAPLTest "union1" (Union (Set [CstInt 1, CstInt 2]) (Set [CstInt 3, CstInt 2])) (ValSet [ValInt 1, ValInt 2, ValInt 3])
      , pureAPLTest "union2" (Union (Set []) (Set [CstInt 1, CstInt 2])) (ValSet [ValInt 1, ValInt 2])
      , pureAPLTest "union3" (Union (Set [CstInt 1, CstInt 2]) (Set [])) (ValSet [ValInt 1, ValInt 2])
      , pureAPLTest "union4" (Union (Set []) (Set [])) (ValSet [])
      , pureAPLTest "union5" (Union (Set [CstInt 1, CstInt 2]) (Set [CstInt 1, CstInt 2])) (ValSet [ValInt 1, ValInt 2])
      , pureAPLTest "union6" (Union (Set [CstInt 1, CstInt 2]) (Set [CstInt 2, CstInt 1])) (ValSet [ValInt 1, ValInt 2])
      -- - Without
      , pureAPLTest "without1" (Without (Set [CstInt 1, CstInt 2, CstInt 3]) (Set [CstInt 2])) (ValSet [ValInt 1, ValInt 3])
      , pureAPLTest "without2" (Without (Set [CstInt 1, CstInt 2, CstInt 3]) (Set [CstInt 4])) (ValSet [ValInt 1, ValInt 2, ValInt 3])
      , pureAPLTest "without3" (Without (Set []) (Set [CstInt 1])) (ValSet [])
      , pureAPLTest "without4" (Without (Set [CstInt 1, CstInt 2]) (Set [])) (ValSet [ValInt 1, ValInt 2])
      , pureAPLTest "without5" (Without (Set [CstInt 1, CstInt 2]) (Set [CstInt 1, CstInt 2])) (ValSet [])
      , pureAPLTest "without6" (Without (Set [CstInt 1, CstInt 2, CstInt 3]) (Set [CstInt 3, CstInt 4, CstInt 5])) (ValSet [ValInt 1, ValInt 2])
      -- - Elem
      , pureAPLTest "elem1" (Elem (CstInt 1) (Set [CstInt 1, CstInt 2, CstInt 3])) (ValBool True)
      , pureAPLTest "elem2" (Elem (CstInt 2) (Set [CstInt 1, CstInt 2, CstInt 3])) (ValBool True)
      , pureAPLTest "elem3" (Elem (CstInt 3) (Set [CstInt 1, CstInt 2, CstInt 3])) (ValBool True)
      , pureAPLTest "elem4" (Elem (CstInt 4) (Set [CstInt 1, CstInt 2, CstInt 3])) (ValBool False)
      , pureAPLTest "elem5" (Elem (CstInt 1) (Set [])) (ValBool False)
      , pureAPLTest "elem6" (Elem (Set [CstInt 2, CstInt 1]) (Set [Set [CstInt 1, CstInt 2]])) (ValBool True)
      , pureAPLTest "elem7" (Elem (Lambda "x" (Var "x")) (Set [Lambda "x" (Var "x")])) (ValBool True)
      , pureAPLTest "elem8" (Elem (Lambda "x" (Var "x")) (Set [Let "y" (CstInt 1) (Lambda "x" (Var "x"))])) (ValBool False) -- These were mostly to indirectly test Ord for Val and Exp...
      , pureAPLTest "elem9" (Elem (Let "y" (CstInt 1) (Let "z" (CstInt 2) (Lambda "x" (Var "x")))) (Set [Let "z" (CstInt 2) (Let "y" (CstInt 1) (Lambda "x" (Var "x")))])) (ValBool False)
      -- Failing tests
      , pureAPLTestFail "union fail 1" (Union (CstInt 1) (Set []))
      , pureAPLTestFail "union fail 2" (Union (Set []) (CstInt 1))
      , pureAPLTestFail "union fail 3" (Union (CstInt 1) (CstInt 1))
      , pureAPLTestFail "without fail 1" (Without (CstInt 1) (Set []))
      , pureAPLTestFail "without fail 2" (Without (Set []) (CstInt 1))
      , pureAPLTestFail "without fail 3" (Without (CstInt 1) (CstInt 1))
      , pureAPLTestFail "elem fail 1" (Elem (CstInt 1) (CstInt 1))
      -- Property based tests ??? Also a bit bøvlet?
      -- - The model could simply be Data.Set
    ]

taskBtests :: TestTree
taskBtests =
  testGroup
    "Task B"
    [
      parserTest "(1)" (CstInt 1),
      parserTest "{}" (Set []),
      parserTest "{   }" (Set []),
      parserTest "{1}" (Set [CstInt 1]),
      parserTest "{1, 2}" (Set [CstInt 1, CstInt 2]),
      parserTest "{1, \\x->x*x, true, {2,3,4}}" (Set [CstInt 1, Lambda "x" (Mul (Var "x") (Var "x")), CstBool True, Set [CstInt 2, CstInt 3, CstInt 4]]),
      parserTest "{1} union {2,3} without {3,4} union {5, 6} without {6,7}" (Union (Set [CstInt 1]) $ Without (Set [CstInt 2, CstInt 3]) $ Union (Set [CstInt 3, CstInt 4]) $ Without (Set [CstInt 5, CstInt 6]) (Set [CstInt 6, CstInt 7]))
      -- Maybe do some property based tests? Maybe the print->parser property?
    ]

taskCtests :: TestTree
taskCtests =
  testGroup
    "Task C"
    [ testCase "SmallSmoothen(0)" $ testEquivalence' 2 2 smoothen 0,
      testCase "SmallSmoothen(1)" $ testEquivalence' 2 2 smoothen 1,
      testCase "SmallSmoothen(2)" $ testEquivalence' 2 2 smoothen 2--,
      -- testCase "Smoothen(0)" $ testEquivalence smoothen 0,
      -- testCase "Smoothen(1)" $ testEquivalence smoothen 1,
      -- testCase "Smoothen(2)" $ testEquivalence smoothen 2
    ]

taskDtests :: TestTree
taskDtests =
  testGroup
    "Task D"
    []

taskEtests :: TestTree
taskEtests =
  testGroup
    "Task E"
    [
      
    ]

taskFtests :: TestTree
taskFtests =
  testGroup
    "Task F"
    []

tests :: TestTree
tests =
  testGroup
    "All tests"
    [ taskAtests,
      taskBtests,
      taskCtests,
      taskDtests,
      taskEtests,
      taskFtests
    ]
