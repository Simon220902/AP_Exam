module Galapagos.Parser (parseGalapagos) where

import APL.AST
import APL.Parser (pExp)
import Control.Monad (void)
import Data.Char (isAlphaNum, isDigit, isNumber, isHexDigit, ord)
import Data.Void (Void)
import Galapagos.Rules
import Text.Megaparsec
import Text.Megaparsec.Char

type Parser = Parsec Void String

-- This is a dummy config returned so the visualisation can be run before the
-- parser is implemented. Delete this once you have implemented the parser.
dummyConfig :: Config
dummyConfig =
  Config
    { cfgHeight = 70,
      cfgWidth = 70,
      cfgParams = defaultParams,
      cfgStrategies =
        [ ( "samaritan",
            RGB 255 0 0,
            ForLoop ("x", CstInt 0) ("i", CstInt 100) (Let "unused" Meet Groom)
          ),
          ( "cheater",
            RGB 0 0 255,
            ForLoop ("x", CstInt 0) ("i", CstInt 100) (Let "unused" Meet Ignore)
          ),
          ( "flipflop",
            RGB 0 255 0,
            ForLoop ("x", CstInt 0) ("i", CstInt 100) (Let "unused" Meet (If (Eql (Mul (Div (Var "i") (CstInt 2)) (CstInt 2)) (Var "i")) Ignore Groom))
          )
        ]
    }


lexeme :: Parser a -> Parser a
lexeme p = p <* space

keywords :: [String]
keywords =
  [ "height",
    "width",
    "startHP",
    "invReproductionChance",
    "maxHP",
    "lifespan",
    "invDensity",
    "payoffs",
    "strategy"
  ]

lName :: Parser String
lName = lexeme $ try $ do
  cs <- some $ satisfy (\c -> isAlphaNum c || c == '-' || c == '_' || c == '.')
  let v = cs
  if v `elem` keywords
    then fail "Unexpected keyword"
    else pure v

lColour :: Parser Colour
lColour = lexeme $
  RGB <$> (satisfy (== '#') *> lColourChanel) <*> lColourChanel <*> lColourChanel
  where
    lHexDigit :: Parser Char
    lHexDigit = satisfy isHexDigit

    hexToDigit :: Char -> Int -- Assumes the chars are actually hexdigits.
    hexToDigit c
      | ord c >= 48 && ord c <= 57 = ord c - 48
      | ord c >= 65 && ord c <= 70 = ord c - 65 + 10
      | otherwise = ord c - 97 + 10
    
    lColourChanel :: Parser Int
    lColourChanel = do
      c1 <- lHexDigit
      c2 <- lHexDigit
      pure $ hexToDigit c1 * 16 + hexToDigit c2

lInteger :: Parser Integer
lInteger =
  lexeme $ read <$> some (satisfy isDigit) <* notFollowedBy (satisfy isAlphaNum)

lString :: String -> Parser ()
lString s = lexeme $ void $ chunk s

lKeyword :: String -> Parser ()
lKeyword s = lexeme $ void $ try $ chunk s <* notFollowedBy (satisfy isAlphaNum)

pSize :: Parser Config
pSize = do
  (h, w) <-
    choice
      [ do
          lKeyword "height"
          lString "="
          h <- fromInteger <$> lInteger
          lKeyword "width"
          lString "="
          w <- fromInteger <$> lInteger
          pure (h, w),
        do
          lKeyword "width"
          lString "="
          w <- fromInteger <$> lInteger
          lKeyword "height"
          lString "="
          h <- fromInteger <$> lInteger
          pure (h, w)
      ]
  pure $ Config {cfgHeight = h, cfgWidth = w, cfgParams = defaultParams, cfgStrategies = []}

pParam :: Params -> Parser Params
pParam params =
  choice
    [ do
        lKeyword "startHP"
        lString "="
        x <- fromInteger <$> lInteger
        pure $ params {startHP = x},
      do
        lKeyword "invReproductionChance"
        lString "="
        x <- fromInteger <$> lInteger
        pure $ params {invReproductionChance = x},
      do
        lKeyword "maxHP"
        lString "="
        x <- fromInteger <$> lInteger
        pure $ params {maxHP = x},
      do
        lKeyword "lifespan"
        lString "="
        x <- fromInteger <$> lInteger
        pure $ params {lifespan = x},
      do
        lKeyword "invDensity"
        lString "="
        x <- fromInteger <$> lInteger
        pure $ params {invDensity = x},
      do
        lKeyword "payoffs"
        lString "="
        lString "("
        a <- fromInteger <$> lInteger
        lString ","
        b <- fromInteger <$> lInteger
        lString ","
        c <- fromInteger <$> lInteger
        lString ","
        d <- fromInteger <$> lInteger
        lString ")"
        pure $ params {payoffs = (a,b,c,d)}
    ]

pParams :: Params -> Parser Params
pParams params = do
  choice
    [ do
        params' <- pParam params
        pParams params',
      pure params
    ]

pStrategy :: Parser (Name, Colour, Exp)
pStrategy = do
  lKeyword "strategy"
  name <- lName
  color <- lColour
  exp <- lString "{" *> pExp <* lString "}" 
  pure (name, color, exp)

pStrategies :: Parser [(Name, Colour, Exp)]
pStrategies =
  choice
    [ do
        s <- pStrategy
        ss <- pStrategies
        pure $ s:ss,
      pure []
    ]

pConfig :: Parser Config
pConfig = do
  conf <- pSize
  params' <- pParams (cfgParams conf)
  strategies <- pStrategies
  pure $ conf {cfgParams = params', cfgStrategies = strategies}

-- TODO: change this to be a proper parser instead of just returning the
-- dummyConfig. This definition is only present such that the visualisation
-- program will work (somewhat) before Task E has been implemented.
parseGalapagos :: FilePath -> String -> Either String Config
parseGalapagos fname s =
  case parse (space *> pConfig <* eof) fname s of
    Left err -> Left $ errorBundlePretty err
    Right cnf -> Right cnf
