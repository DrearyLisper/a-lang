{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

-- a-lang is first approach to create simpler compiler
-- Each language should follow the chain:
-- source code -> AST -> IR (Wasm, LLVM)

-- a-lang is going to contain: 
-- integer arithmetic expressions 
-- variables (assignment, dereferencing)
-- print magick function

import Data.Void (Void)
import Data.Text (Text)
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L
import System.Environment (getArgs)
import qualified Data.Text.IO as IO


type Parser = Parsec Void Text

type Id = String

data Statement
    = Assignment Id Expression
    | Print Expression
    deriving Show

data Factor
    = Number Int 
    | Paren Expression
    | Variable Id
    deriving Show

data Term 
    = Multiplication Term Factor
    | Division Term Factor
    | Factor Factor
    deriving Show

data Expression
    = Addition Expression Term
    | Subtraction Expression Term
    | Term Term
    deriving Show

sc :: Parser ()
sc = L.space space1 (L.skipLineComment "//") (L.skipBlockComment "/*" "*/")

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

symbol :: Text -> Parser Text
symbol = L.symbol sc

number :: Parser Int
number = lexeme $ L.signed (pure ()) L.decimal

identifier :: Parser Id
identifier = lexeme $ some $ letterChar

factor :: Parser Factor
factor = (Number <$> number)
         <|> (Variable <$> identifier)
         <|> (Paren <$> (between (symbol "(") (symbol ")") expression))

term :: Parser Term
term = do
    first <- Factor <$> factor
    rest first
    where
        rest l =
            (do
                _ <- symbol "*"
                r <- factor
                rest (Multiplication l r))
            <|>
            (do
                _ <- symbol "/"
                r <- factor
                rest (Division l r))
            <|>
            pure l

expression :: Parser Expression
expression = do
    first <- Term <$> term
    rest first
    where
        rest l =
            (do
                _ <- symbol "+"
                r <- term
                rest (Addition l r))
            <|>
            (do
                _ <- symbol "-"
                r <- term
                rest (Subtraction l r))
            <|>
            pure l

statement :: Parser Statement
statement = 
    (do
        name <- try (identifier <* symbol "=")
        val <- expression
        pure $ Assignment name val)
    <|>
    (do
        _ <- symbol "print"
        val <- (between (symbol "(") (symbol ")") expression)
        pure $ Print val)

program :: Parser [Statement]
program = between sc eof (many statement)

main :: IO ()
main = do
    args <- getArgs
    run args
    where 
        run (filename:_) = do
                            content <- IO.readFile $ filename
                            print $ parse program filename content
        run [] = print ("Specify filename to interpret" :: Text)
    
