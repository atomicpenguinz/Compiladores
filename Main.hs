module Main where

import Parser
import Semantico
import Result
import qualified Lex as L

main :: IO ()
main = do
  s <- getContents
  let ast = parser (L.alexScanTokens s)
      Result (temErro, msgs, ast') = semantico ast
  putStr msgs
  if temErro
    then putStrLn "Compilacao abortada: ha erros semanticos."
    else print ast'
