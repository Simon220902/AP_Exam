-- | Omnibus test suite grouped by which task each test applies to.
module Tests (tests, parsesConfigCorrectly) where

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
import Data.List
import Numeric (showHex)
import System.Random (mkStdGen)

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

-- START OF Property based testing for E
-- Prints Configuration, but ignores params and prints params list instead.
data Param
  = StartHP Int
  | InvReproductionChance Int
  | MaxHP Int
  | Lifespan Int
  | InvDensity Int
  | Payoffs (Int, Int, Int, Int)

instance Arbitrary Param where
  arbitrary =
    oneof
      [
        StartHP <$> arbitrary,
        InvReproductionChance <$> arbitrary,
        MaxHP <$> arbitrary,
        Lifespan <$> arbitrary,
        InvDensity <$> arbitrary,
        Payoffs <$> arbitrary
      ]

updateParams :: Galapagos.Params -> Param -> Galapagos.Params
updateParams params param =
  case param of
    StartHP i -> params {Galapagos.startHP = i}
    InvReproductionChance i -> params {Galapagos.invReproductionChance = i}
    MaxHP i -> params {Galapagos.maxHP = i}
    Lifespan i -> params {Galapagos.lifespan = i}
    InvDensity i -> params {Galapagos.invDensity = i}
    Payoffs t -> params {Galapagos.payoffs = t}

instance Show Param where
  show (StartHP i) = "startHP = " ++ (show i)
  show (InvReproductionChance i) = "invReproductionChance = " ++ (show i)
  show (MaxHP i) = "maxHP = " ++ (show i)
  show (Lifespan i) = "lifespan = " ++ (show i)
  show (InvDensity i) = "invDensity = " ++ (show i)
  show (Payoffs t) = "payoffs = " ++ (show t)


ppConf :: Bool -> Int -> Int -> [Param] -> [(Galapagos.Name, Galapagos.Colour, Exp)] -> String
ppConf heightFirst height width params newStrategies =
  ( if heightFirst then "height = " ++ show height ++ "\nwidth = " ++ show width
    else "width = " ++ show width ++ "\nheight = " ++ show height)
  ++ foldl (\ s  param -> s ++ "\n" ++ show param) "\n" params
  ++ foldl (\ s (stratName, stratColour, _) -> s ++ "strategy " ++ stratName ++ " " ++ (ppColour stratColour) ++ "{\n" ++ "groom" ++ "\n}\n") "\n" newStrategies

newtype ConfigAndString = ConfigAndString (Galapagos.Config, String)

instance Show ConfigAndString where
  show (ConfigAndString (conf, s)) = show conf ++ "\n" ++ show s

genConf :: Gen ConfigAndString
genConf = do
  heightFirst <- arbitrary
  height <- arbitrary
  width <- arbitrary
  params <- listOf arbitrary
  strategies <- listOf genStrategy
  
  let params' = foldl updateParams Galapagos.defaultParams params
      conf =
          Galapagos.Config {
            Galapagos.cfgHeight = height,
            Galapagos.cfgWidth = width,
            Galapagos.cfgParams = params',
            Galapagos.cfgStrategies = strategies
          }
      s = ppConf heightFirst height width params strategies
  pure $ ConfigAndString (conf, s)

instance Arbitrary ConfigAndString where
  arbitrary = genConf

parsesConfigCorrectly :: ConfigAndString -> Bool
parsesConfigCorrectly (ConfigAndString (conf, s)) =
  case parseGalapagos "input" s of
    Left _ -> False
    Right conf' -> conf' == conf

genStrategy :: Gen (Galapagos.Name, Galapagos.Colour, Exp)
genStrategy = do
  r <- chooseInt (0,255)
  g <- chooseInt (0,255)
  b <- chooseInt (0,255)
  exp <- pure Groom
  strategyName <- genStrategyName
  pure (strategyName, Galapagos.RGB r g b, exp)

ppColour :: Galapagos.Colour -> String
ppColour (Galapagos.RGB r g b) =
  "#" ++ padShowHex r ++ padShowHex g ++ padShowHex b
  where
    padShowHex i =
      let s = showHex i "" in
      if length s >= 2 then s
      else "0"++s

genStrategyName :: Gen Galapagos.Name
genStrategyName = do
  name <- listOf1 (elements (['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9'] ++ ['-', '_', '.']))
  if name `elem` Galapagos.Parser.keywords
    then pure (name ++ "_")
    else pure name

-- END OF Property based testing for E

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
      Galapagos.finchHP = 14,
      Galapagos.finchRoundsLeft = 23,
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
      Galapagos.finchHP = 14,
      Galapagos.finchRoundsLeft = 23,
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
      Galapagos.finchHP = 14,
      Galapagos.finchRoundsLeft = 23,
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
      -- Property based tests ???
      -- - The model could simply be Data.Set
    ]

taskBtests :: TestTree
taskBtests =
  testGroup
    "Task B"
    [
      parserTest "{}" (Set []),
      parserTest "{   }" (Set []),
      parserTest "{1}" (Set [CstInt 1]),
      parserTest "{1, 2}" (Set [CstInt 1, CstInt 2]),
      parserTest "{1, \\x->x*x, true, {2,3,4}}" (Set [CstInt 1, Lambda "x" (Mul (Var "x") (Var "x")), CstBool True, Set [CstInt 2, CstInt 3, CstInt 4]]),
      parserTest "{1} union {2,3} without {3,4} union {5, 6} without {6,7}" (Union (Set [CstInt 1]) $ Without (Set [CstInt 2, CstInt 3]) $ Union (Set [CstInt 3, CstInt 4]) $ Without (Set [CstInt 5, CstInt 6]) (Set [CstInt 6, CstInt 7])),
      -- Test of each respective precedence (Relating to sets)
      parserTest "1 elem {1,2,3} == 2 elem {1,2,3}" (Eql (Elem (CstInt 1) (Set [CstInt 1, CstInt 2, CstInt 3])) (Elem (CstInt 2) (Set [CstInt 1, CstInt 2, CstInt 3]))),
      parserTest "{1,2,3} without {1,2} elem {{1}} union {{3}}" (Elem (Without (Set [CstInt 1, CstInt 2, CstInt 3]) (Set [CstInt 1, CstInt 2])) (Union (Set [Set [CstInt 1]]) (Set [Set [CstInt 3]]))),
      parserTest "1 + 2 union 1 - 2" (Union (Add (CstInt 1) (CstInt 2)) (Sub (CstInt 1) (CstInt 2))),
      parserTest "1 + 2 without 1 - 2" (Without (Add (CstInt 1) (CstInt 2)) (Sub (CstInt 1) (CstInt 2))),
    testGroup -- DON'T KNOW WHETHER THESE SHOULD STAY OR NOT?
      "Parsing Test from A3"
      [ testGroup
          "Constants"
          [ parserTest "123" $ CstInt 123,
            parserTest " 123" $ CstInt 123,
            parserTest "123 " $ CstInt 123,
            parserTestFail "123f",
            parserTest "true" $ CstBool True,
            parserTest "false" $ CstBool False
          ],
        testGroup
          "Basic operators"
          [ parserTest "x+y" $ Add (Var "x") (Var "y"),
            parserTest "x-y" $ Sub (Var "x") (Var "y"),
            parserTest "x*y" $ Mul (Var "x") (Var "y"),
            parserTest "x/y" $ Div (Var "x") (Var "y")
          ],
        testGroup
          "Operator priority"
          [ parserTest "x+y+z" $ Add (Add (Var "x") (Var "y")) (Var "z"),
            parserTest "x+y-z" $ Sub (Add (Var "x") (Var "y")) (Var "z"),
            parserTest "x+y*z" $ Add (Var "x") (Mul (Var "y") (Var "z")),
            parserTest "x*y*z" $ Mul (Mul (Var "x") (Var "y")) (Var "z"),
            parserTest "x/y/z" $ Div (Div (Var "x") (Var "y")) (Var "z")
          ],
        testGroup
          "Conditional expressions"
          [ parserTest "if x then y else z" $ If (Var "x") (Var "y") (Var "z"),
            parserTest "if x then y else if x then y else z" $
              If (Var "x") (Var "y") $
                If (Var "x") (Var "y") (Var "z"),
            parserTest "if x then (if x then y else z) else z" $
              If (Var "x") (If (Var "x") (Var "y") (Var "z")) (Var "z"),
            parserTest "1 + if x then y else z" $
              Add (CstInt 1) (If (Var "x") (Var "y") (Var "z"))
          ],
        testGroup
          "Lexing edge cases"
          [ parserTest "2 " $ CstInt 2,
            parserTest " 2" $ CstInt 2
          ],
        testGroup
          "Functional application examples"
          [ parserTest "x y z" $  Apply (Apply (Var "x") (Var "y")) (Var "z"),
            parserTest "x(y z)" $ Apply (Var "x") (Apply (Var "y") (Var "z")),
            parserTestFail "x if x then y else z"
          ],
        testGroup
          "Functional application"
          [
            parserTest "ex wy ze" $  Apply (Apply (Var "ex") (Var "wy")) (Var "ze"),
            parserTest "x((w y) z)" $ Apply (Var "x") (Apply (Apply (Var "w") (Var "y")) (Var "z")),
            parserTest "x((x x) x)" $ Apply (Var "x") (Apply (Apply (Var "x") (Var "x")) (Var "x")),
            parserTest "x (if x then y else z)" $ Apply (Var "x") (If (Var "x") (Var "y") (Var "z")),
            parserTest "w (if (x1 x2 x3) then (x1 y) else (z1 z2))" $  Apply  (Var "w") (If (Apply (Apply (Var "x1") (Var "x2")) (Var "x3")) (Apply (Var "x1") (Var "y")) (Apply (Var "z1") (Var "z2"))),
            parserTest "w (if x1 x2 x3 then x1 y else z1 z2)" $  Apply (Var "w") (If (Apply (Apply (Var "x1") (Var "x2")) (Var "x3")) (Apply (Var "x1") (Var "y")) (Apply (Var "z1") (Var "z2")))
          ],
        testGroup
          "** and == examples"
          [ parserTest "x*y**z" $  Mul (Var "x") (Pow (Var "y") (Var "z")),
            parserTest "x+y==y+x" $ Eql (Add (Var "x") (Var "y")) (Add (Var "y") (Var "x")),
            parserTest "a**b**c" $ Pow (Var "a") (Pow (Var "b") (Var "c"))
          ],
        testGroup
          "Math with parentheses"
          [ parserTest "(x+y)*z" $ Mul (Add (Var "x") (Var "y")) (Var "z"),
            parserTest "x*(y+z)" $ Mul (Var "x") (Add (Var "y") (Var "z")),
            parserTest "(x+y)*(z+y)" $ Mul (Add (Var "x") (Var "y")) (Add (Var "z") (Var "y")),
            parserTest "(x+y)==(y+x)" $ Eql (Add (Var "x") (Var "y")) (Add (Var "y") (Var "x")),
            parserTest "(a**b)**c" $ Pow (Pow (Var "a") (Var "b")) (Var "c"),
            parserTest "a**(b**c)" $ Pow (Var "a") (Pow (Var "b") (Var "c")),
            parserTest "((a))" $ Var "a",
            parserTest "(a*b)/c" $ Div (Mul (Var "a") (Var "b")) (Var "c"),
            parserTest "a*(b/c)" $ Mul (Var "a") (Div (Var "b") (Var "c"))
          ],
        testGroup
          "Math without parentheses"
          [ parserTest "x+y*z" $ Add (Var "x") (Mul (Var "y") (Var "z")),
            parserTest "x*y+z" $ Add (Mul (Var "x") (Var "y")) (Var "z"),
            parserTest "x+y*z+y" $ Add (Add (Var "x") (Mul (Var "y") (Var "z"))) (Var "y"),
            parserTest "x+y==y+x" $ Eql (Add (Var "x") (Var "y")) (Add (Var "y") (Var "x")),
            parserTest "a**b**c" $ Pow (Var "a") (Pow (Var "b") (Var "c")), -- right-associative test
            parserTest "a*b/c" $ Div (Mul (Var "a") (Var "b")) (Var "c"),
            parserTest "a*b/c+d" $ Add (Div (Mul (Var "a") (Var "b")) (Var "c")) (Var "d"),
            parserTest "x==y==z" $ Eql (Eql (Var "x") (Var "y")) (Var "z") -- left-associative test
          ],
        testGroup
          "let, lambda, loop and try examples"
          [ parserTest "let x = y in z" $ Let "x" (Var "y") (Var "z"),
            parserTestFail "let true = y in z",
            parserTestFail "x let v = 2 in v",
            parserTest "loop x = y + y2 for i < z - 2 do w ** 5" $ ForLoop ("x",Add (Var "y") (Var "y2")) ("i",Sub (Var "z") (CstInt 2)) (Pow (Var "w") (CstInt 5))
          ],
        testGroup
          "let, lambda and loop edge cases"
          [ 
            parserTestFail "let x = y in",
            parserTestFail "let x = in z",
            parserTestFail "let = y in z",
            parserTestFail "loop x = y for i < do w",
            parserTestFail "loop x = for i < z do w",
            parserTestFail "loop = y for i < z do w",
            parserTestFail "loop x = y for < z do w",
            parserTestFail "loop x = y for i < do w",
            parserTestFail "loop x = y for i < z do"
          ],
        testGroup
          "precedence of =="
          [ 
            parserTest "x + y == z + t" $ Eql (Add x y) (Add z t),
            parserTest "x - y == z - t" $ Eql (Sub x y) (Sub z t),
            parserTest "x * y == z * t" $ Eql (Mul x y) (Mul z t),
            parserTest "x / y == z / t" $ Eql (Div x y) (Div z t),
            parserTest "x**y == z**t" $ Eql (Pow x y) (Pow z t),
            parserTest "if x then x else y == if y then y else x" $ If x x $ Eql y $ If y y x,
            parserTest "let x = y in x == let y = x in y" $ Let "x" y $ Eql x $ Let "y" x y,
            parserTest "loop x = y + y for i < z - y do t ** x == loop x = y + y for i < z - y do t ** x" 
              $ ForLoop ("x", Add y y) ("i", Sub z y) (Eql (Pow t x) (ForLoop ("x", Add y y) ("i", Sub z y) (Pow t x))),
            parserTest "\\ x -> x == \\ x -> x" $ Lambda "x" $ Eql x $ Lambda "x" x, 
            parserTest "y x == y x" $ Eql (Apply y x) (Apply y x)
          ],
        testGroup
          "precedence of **"
          [ 
            parserTest "x + y ** z + t" $ Add (Add x $ Pow y z) t,
            parserTest "x - y ** z - t" $ Sub (Sub x $ Pow y z) t,
            parserTest "x * y ** z * t" $ Mul (Mul x $ Pow y z) t,
            parserTest "x / y ** z / t" $ Div (Div x $ Pow y z) t,
            parserTest "x == y ** z == t" $ Eql (Eql x (Pow y z)) t,
            parserTest "if x then x else y ** if y then y else x" $ If x x $ Pow y $ If y y x,
            parserTest "let x = y in x ** let y = x in y" $ Let "x" y $ Pow x $ Let "y" x y,
            parserTest "loop x = y for i < z do t ** loop x = y for i < z do t" 
              $ ForLoop ("x", y) ("i", z) (Pow t $ ForLoop ("x", y) ("i", z) t),
            parserTest "\\ x -> x ** \\ x -> x" $ Lambda "x" $ Pow x (Lambda "x" x),
            parserTest "y x ** y x" $ Pow (Apply y x) (Apply y x)
          ]
      ]
    ]
  where
    y = Var "y"
    x = Var "x"
    z = Var "z"
    t = Var "t"

taskCtests :: TestTree
taskCtests =
  testGroup
    "Task C"
    [ testCase "Smoothen(0)" $ testEquivalence smoothen 0,
      testCase "Smoothen(1)" $ testEquivalence smoothen 1,
      testCase "Smoothen(2)" $ testEquivalence smoothen 2,
      testCase "Smoothen(20)" $ testEquivalence smoothen 20
    ]

taskDtests :: TestTree
taskDtests =
  testGroup
    "Task D"
    [
      testGroup
        "Correct behaviour"
        [
          testExpectedPayoffResult "Groom Groom" True True (f0 (Let "" Meet (Let "" Groom (CstInt 0)))) (f1 (Let "" Meet (Let "" Groom (CstInt 0)))),
          testExpectedPayoffResult "Ignore Groom" False True (f0 (Let "" Meet (Let "" Ignore (CstInt 0)))) (f1 (Let "" Meet (Let "" Groom (CstInt 0)))),
          testExpectedPayoffResult "Groom Ignore" True False (f0 (Let "" Meet (Let "" Groom (CstInt 0)))) (f1 (Let "" Meet (Let "" Ignore (CstInt 0)))),
          testExpectedPayoffResult "Ignore Ignore" False False (f0 (Let "" Meet (Let "" Ignore (CstInt 0)))) (f1 (Let "" Meet (Let "" Ignore (CstInt 0))))
        ],
      -- Illegal behaviours
      testGroup
        "Illegal behaviour"
        [
          testIllegalBehaviour "first no meet" True False (f0 (CstInt 0)) (f1 (Let "" Meet (Let "" Groom (CstInt 0)))),
          testIllegalBehaviour "second no meet" False True (f0 (Let "" Meet (Let "" Groom (CstInt 0)))) (f1 (CstInt 0)),
          testIllegalBehaviour "both no meet" True True (f0 (CstInt 0)) (f1 (CstInt 0)),
          testIllegalBehaviour "first no ignore/groom, second groom" True False (f0 (Let "" Meet (CstInt 0))) (f1 (Let "" Meet (Let "" Groom (CstInt 0)))),
          testIllegalBehaviour "first no ignore/groom, second ignore" True False (f0 (Let "" Meet (CstInt 0))) (f1 (Let "" Meet (Let "" Ignore (CstInt 0)))),
          testIllegalBehaviour "second no ignore/groom, first groom" False True (f0 (Let "" Meet (Let "" Groom (CstInt 0)))) (f1 (Let "" Meet (CstInt 0))),
          testIllegalBehaviour "second no ignore/groom, first ignore" False True (f0 (Let "" Meet (Let "" Ignore (CstInt 0)))) (f1 (Let "" Meet (CstInt 0))),
          testIllegalBehaviour "both no ignore/groom" True True (f0 (Let "" Meet (CstInt 0))) (f1 (Let "" Meet (CstInt 0)))
        ]
    ]
  where
    makeAFinch k e =
      Galapagos.Finch
        {
          Galapagos.finchID = k,
          Galapagos.finchHP = Galapagos.startHP Galapagos.defaultParams,
          Galapagos.finchRoundsLeft = Galapagos.lifespan Galapagos.defaultParams,
          Galapagos.finchColour = Galapagos.RGB 255 255 255,
          Galapagos.finchStrategy = void $ eval envEmpty e,
          Galapagos.finchStrategyExp = e
        }
    f0 = makeAFinch 0
    f1 = makeAFinch 1
    testExpectedPayoffResult s aGroomOrNot bGroomOrNot a b =
      testCase s $
        let (aHPBefore, bHPBefore) = (Galapagos.finchHP a, Galapagos.finchHP b)
            (aHPDif, bHPDif) = Galapagos.payoff Galapagos.defaultParams aGroomOrNot bGroomOrNot
            (aHPExpected, bHPExpected) = (aHPBefore + aHPDif, bHPBefore + bHPDif)
        in
          case Galapagos.meet Galapagos.defaultParams (a, b) of
            (Just a', Just b') ->
              (Galapagos.finchHP a', Galapagos.finchHP b')
                @?= (aHPExpected, bHPExpected)
            _ -> assertFailure "Expected both to succeed, but one or both failed."
    testIllegalBehaviour s aIllegal bIllegal a b =
      testCase s $
        case Galapagos.meet Galapagos.defaultParams (a,b) of
          (Just a', Nothing) ->
            if not aIllegal && bIllegal then compFinches a' a
            else assertFailure $ "a legal, b illegal, but expected a illegal=" ++ show aIllegal ++ " b illegal="++ show bIllegal
          (Nothing, Just b') ->
            if aIllegal && not bIllegal then compFinches b' b
            else assertFailure $ "a illegal, b legal, but expected a illegal=" ++ show aIllegal ++ " b illegal="++ show bIllegal
          (Nothing, Nothing) ->
            if aIllegal && bIllegal then pure ()
            else assertFailure $ "a illegal, b illegal, but expected a illegal=" ++ show aIllegal ++ " b illegal="++ show bIllegal
          (Just _, Just _) -> assertBool "Both legal?" (not aIllegal && not bIllegal)
    compFinches x y =
      (Galapagos.finchID x, Galapagos.finchHP x, Galapagos.finchRoundsLeft x, Galapagos.finchColour x, Galapagos.finchStrategyExp x)
        @?= (Galapagos.finchID y, Galapagos.finchHP y, Galapagos.finchRoundsLeft y, Galapagos.finchColour y, Galapagos.finchStrategyExp y)

taskEtests :: TestTree
taskEtests =
  testGroup
    "Task E"
    [ 
      testProperty "Configuration Parser Parses Correctly" (property parsesConfigCorrectly),
      testGroup
        "Colour tests"
        [
          -- Colours can be upper case letters also
          let s = "height = 10 width = 10 strategy s.-1 #ABCDEF {groom}"
              stratName = "s.-1"
              stratColour = Galapagos.RGB 171 205 239
          in galapagosParserTest s (defaultWithColor stratName stratColour),
          -- Non-Hex characters not accepted
          galapagosParserTestFail "height = 10 width = 10 strategy s.-1 #gHiJkL {groom}"
        ]
    ]
  where
    defaultWithColor startName stratColour =
      Galapagos.Config
      { Galapagos.cfgHeight = 10,
        Galapagos.cfgWidth = 10,
        Galapagos.cfgParams = Galapagos.defaultParams,
        Galapagos.cfgStrategies =
          [ ( startName, stratColour, Groom)]
      }

taskFtests :: TestTree
taskFtests =
  testGroup
    "Task F"
    [
      testGroup
        "initial"
        [
          testCase "initial makes the correct finch index 0" $
            let cs = Galapagos.initial 0 (defaultConfig {Galapagos.cfgParams = Galapagos.defaultParams {Galapagos.invDensity = 1}}) (0,0)
            in
              case Galapagos.cellFinch cs of
                Just f -> compFinchesNotID f samaritan
                Nothing -> assertFailure "Should have produced a finch.",
          testCase "initial makes the correct finch index 1" $
            let cs = Galapagos.initial 0 (defaultConfig {Galapagos.cfgParams = Galapagos.defaultParams {Galapagos.invDensity = 1}}) (0,1)
            in
              case Galapagos.cellFinch cs of
                Just f -> compFinchesNotID f cheater
                Nothing -> assertFailure "Should have produced a finch.",
          testCase "initial makes the correct finch index 2" $
            let cs = Galapagos.initial 0 (defaultConfig {Galapagos.cfgParams = Galapagos.defaultParams {Galapagos.invDensity = 1}}) (1,1)
            in
              case Galapagos.cellFinch cs of
                Just f -> compFinchesNotID f flipflop
                Nothing -> assertFailure "Should have produced a finch."
        ],
      testGroup
        "reproduce"
        [
          testCase "Reproduce left" $
            let parentFinch = samaritan {Galapagos.finchHP = 4, Galapagos.finchRoundsLeft = 3}
                leftCellState = Galapagos.CellState {Galapagos.cellFinch = Just parentFinch, Galapagos.cellRNG = mkStdGen 0}
                rightCellState = Galapagos.CellState {Galapagos.cellFinch = Nothing, Galapagos.cellRNG = mkStdGen 0}
                (_, rightCellState') = Galapagos.reproduce (Galapagos.defaultParams {Galapagos.invReproductionChance = 1}) (leftCellState, rightCellState)
            in
              case Galapagos.cellFinch rightCellState' of
                Just childFinch -> compFinchesNotID (parentFinch {Galapagos.finchHP = Galapagos.startHP Galapagos.defaultParams, Galapagos.finchRoundsLeft = Galapagos.lifespan Galapagos.defaultParams}) childFinch
                Nothing -> assertFailure "Should have produced a finch.",
          testCase "Reproduce right" $
            let parentFinch = samaritan {Galapagos.finchHP = 4, Galapagos.finchRoundsLeft = 3}
                rightCellState = Galapagos.CellState {Galapagos.cellFinch = Just parentFinch, Galapagos.cellRNG = mkStdGen 0}
                leftCellState = Galapagos.CellState {Galapagos.cellFinch = Nothing, Galapagos.cellRNG = mkStdGen 0}
                (leftCellState', _) = Galapagos.reproduce (Galapagos.defaultParams {Galapagos.invReproductionChance = 1}) (leftCellState, rightCellState)
            in
              case Galapagos.cellFinch leftCellState' of
                Just childFinch -> compFinchesNotID (parentFinch {Galapagos.finchHP = Galapagos.startHP Galapagos.defaultParams, Galapagos.finchRoundsLeft = Galapagos.lifespan Galapagos.defaultParams}) childFinch
                Nothing -> assertFailure "Should have produced a finch."
        ],
      testGroup
        "age"
        [
          testCase "age decreases by one" $
            let finch = samaritan {Galapagos.finchHP = 4, Galapagos.finchRoundsLeft = 3}
                cellState = Galapagos.CellState {Galapagos.cellFinch = Just finch, Galapagos.cellRNG = mkStdGen 0}
                cellState' = Galapagos.age cellState
            in
              case Galapagos.cellFinch cellState' of
                Just finch' -> (Galapagos.finchRoundsLeft finch') @?= (Galapagos.finchRoundsLeft finch - 1)
                Nothing -> assertFailure "Should have a finch."
        ],
      testGroup
        "kill"
        [ -- kill :: CellState -> CellState
          testKill "kill when HP=0" 0 10,
          testKill "kill when HP<0" (-10) 10,
          testKill "kill when LS=0" 10 0,
          testKill "kill when LS<0" 10 (-10),
          testKill "kill when both HP=0 LS=0" 0 0,
          testCase "don't kill when both HP and LS > 0" $
            let finch = samaritan {Galapagos.finchHP = 1, Galapagos.finchRoundsLeft = 1}
                cellState = Galapagos.CellState {Galapagos.cellFinch = Just finch, Galapagos.cellRNG = mkStdGen 0}
                cellState' = Galapagos.kill cellState
            in
              case Galapagos.cellFinch cellState' of
                Just finch' -> Galapagos.finchID finch' @?= Galapagos.finchID finch
                Nothing -> assertFailure "Finch should have been killed."
        ]
    ]
  where
    compFinchesNotID x y =
      (Galapagos.finchHP x, Galapagos.finchRoundsLeft x, Galapagos.finchColour x, Galapagos.finchStrategyExp x)
        @?= (Galapagos.finchHP y, Galapagos.finchRoundsLeft y, Galapagos.finchColour y, Galapagos.finchStrategyExp y)
    testKill s hp lifespan =
      testCase s $
            let finch = samaritan {Galapagos.finchHP = hp, Galapagos.finchRoundsLeft = lifespan}
                cellState = Galapagos.CellState {Galapagos.cellFinch = Just finch, Galapagos.cellRNG = mkStdGen 0}
                cellState' = Galapagos.kill cellState
            in
              case Galapagos.cellFinch cellState' of
                Just finch' -> assertFailure "Finch should have been killed."
                Nothing -> pure ()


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
