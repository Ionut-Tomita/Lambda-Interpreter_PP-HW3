module Parser (parseLambda, parseLine) where

import Control.Monad
import Control.Applicative
import Data.Char (isAlpha, isAlphaNum, isUpper, isDigit)

import Lambda
import Binding

newtype Parser a = Parser { parse :: String -> Maybe (a, String) }


-- Monad
instance Monad Parser where
    return v = Parser $ \s -> Just (v,s)
    mp >>= f = Parser $ \s -> case parse mp s of
                                Nothing -> Nothing
                                Just (v,rest) -> parse (f v) rest


-- Applicative --
instance Applicative Parser where
  af <*> mp =
    do
      f <- af
      v <- mp
      return $ f v
  pure = return


-- Functor --
instance Functor Parser where
  fmap f mp =
    do
      x <- mp
      return $ f x


-- Fail parser
failParser :: Parser a
failParser = Parser $ \s -> Nothing


-- Alternative Parser
instance Alternative Parser where
    empty = failParser
    p1 <|> p2 = Parser $ \s -> case parse p1 s of
                                Nothing -> parse p2 s
                                x -> x


-- PlusParser --
plusParser :: Parser a -> Parser [a]
plusParser p = do
                x <- p
                xs <- starParser p
                return (x:xs)


-- StarParser --
starParser :: Parser a -> Parser [a]
starParser p = (plusParser p) <|> (return [])


-- PredicateParser
predicateParser :: (Char -> Bool) -> Parser Char
predicateParser p = Parser $ \s ->
                       case s of
                        [] -> Nothing
                        (x:xs) -> if p x then Just (x,xs) else Nothing


-- CharParser
charParser :: Char -> Parser Char
charParser c = Parser $ \s ->
                case s of
                    [] -> Nothing
                    (x:xs) -> if x == c then Just (x,xs) else Nothing


-- WhitespaceParser --
whitespaceParser :: Parser String
whitespaceParser = starParser (charParser ' ')



variable :: Parser Lambda
variable = do
    first <- predicateParser isAlpha
    rest <- starParser (predicateParser isAlphaNum)
    return $ Var (first:rest)


macro :: Parser Lambda
macro = do
    name <- plusParser (predicateParser isMacro)
    return $ Macro name
  where
    isMacro c = isUpper c || isDigit c


abstraction :: Parser Lambda
abstraction = do
    charParser '\\'
    whitespaceParser
    x <- plusParser (predicateParser isAlpha)
    whitespaceParser
    charParser '.'
    whitespaceParser
    e <- lambda
    return $ Abs x e


application :: Parser Lambda
application = do
    charParser '('
    whitespaceParser
    e1 <- lambda
    whitespaceParser
    e2 <- lambda
    whitespaceParser
    charParser ')'
    return $ App e1 e2


lambda :: Parser Lambda
lambda = macro <|> abstraction <|> application <|> variable


-- 2.1. 3.2.
parseLambda :: String -> Lambda
parseLambda s = case parse lambda s of
    Just (result, _) -> result
    Nothing -> error "Invalid lambda"


binding :: Parser Line
binding = do
    name <- plusParser (predicateParser isMacroChar)
    whitespaceParser
    charParser '='
    whitespaceParser
    expr <- lambda
    return $ Binding name expr
  where
    isMacroChar c = isUpper c || isDigit c



-- 3.3.
parseLine :: String -> Either String Line
parseLine s = case parse (binding <|> (Eval <$> lambda) <* eof) s of
      Just (result, _) -> Right result
      Nothing -> Left "error"
   where
      eof = Parser $ \s -> if null s then Just ((), "") else Nothing



