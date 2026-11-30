module Tokens (
  tokenize,
) where

import Data.Char
import Syntax

tokenize :: [Char] -> Either Error [Token]
tokenize = loop 1
 where
  loop :: Int -> [Char] -> Either Error [Token]
  loop n s = do
    (token, n, s) <- getToken n s
    tokensAfter <- case token of
      (Token _ TEOF) -> Right []
      _ -> loop n s
    Right $ token : tokensAfter

getToken :: Int -> [Char] -> Either Error (Token, Int, [Char])
getToken n "" = Right (Token n TEOF, n, "")
getToken n ('\"' : after) = Right (getStringToken n after)
getToken n ('=' : '=' : after) = Right (Token n TDoubleEqual, n, after)
getToken n ('=' : after) = Right (Token n TSingleEqual, n, after)
getToken n (' ' : after) = getToken n after
getToken n ('&' : after) = Right (Token n TAnd, n, after)
getToken n ('|' : after) = Right (Token n TOr, n, after)
getToken n ('>' : '=' : after) = Right (Token n TGreaterEqual, n, after)
getToken n ('<' : '=' : after) = Right (Token n TLessEqual, n, after)
getToken n ('!' : '=' : after) = Right (Token n TNotEqual, n, after)
getToken n ('>' : after) = Right (Token n TGreater, n, after)
getToken n ('<' : after) = Right (Token n TLess, n, after)
getToken n ('+' : after) = Right (Token n TPlus, n, after)
getToken n ('-' : after) = Right (Token n TMinus, n, after)
getToken n ('*' : after) = Right (Token n TTimes, n, after)
getToken n ('/' : after) = Right (Token n TDivide, n, after)
getToken n ('!' : after) = Right (Token n TNot, n, after)
getToken n (',' : after) = Right (Token n TComma, n, after)
getToken n (';' : after) = Right (Token n TSemicolon, n, after)
getToken n ('(' : after) = Right (Token n TOpenParen, n, after)
getToken n (')' : after) = Right (Token n TCloseParen, n, after)
getToken n ('{' : after) = Right (Token n TOpenBrace, n, after)
getToken n ('}' : after) = Right (Token n TCloseBrace, n, after)
getToken n ('\n' : after) = getToken (n + 1) after
getToken n all@(c : after)
  | isNumber c = Right $ getNumberToken n all
  | isLetter c = Right $ getIdentifierToken n all
  | isSpace c = getToken n after
  | otherwise = Left $ Error n ("Unexpected character: '" ++ c : "'")

getNumberToken :: Int -> [Char] -> (Token, Int, [Char])
getNumberToken n s = (Token n (TNumber (read numericChars)), n, after)
 where
  (numericChars, after) = span isNumber s

getStringToken :: Int -> [Char] -> (Token, Int, [Char])
getStringToken n s = (Token n (TString stringContents), n + lineDelta, drop 1 afterIncludingQuote)
 where
  (stringContents, afterIncludingQuote) = span (/= '\"') s
  lineDelta = length $ filter (== '\n') stringContents

-- TODO: If the identifier is equal to one of the keywords, use that instead
getIdentifierToken :: Int -> [Char] -> (Token, Int, [Char])
getIdentifierToken n s = (Token n input, n, after)
 where
  isIdentifer c = isAlphaNum c || c == '_'
  (identifier, after) = span isIdentifer s
  input = case identifier of
    "let" -> TLet
    "def" -> TDef
    "if" -> TIf
    "else" -> TElse
    "while" -> TWhile
    "return" -> TReturn
    "true" -> TTrue
    "false" -> TFalse
    _ -> TIdentifier identifier
