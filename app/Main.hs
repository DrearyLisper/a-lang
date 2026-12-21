module Main (main) where

-- a-lang is first approach to create simpler compiler
-- Each language should follow the chain:
-- source code -> AST -> IR (Wasm, LLVM)

-- a-lang is going to contain: 
-- integer arithmetic expressions 
-- variables (assignment, dereferencing)
-- print magick function


main :: IO ()
main = do
    print "Hello, world"
