module Main where

import Parser
import Semantico
import Result
import Alocacao
import Assembly
import qualified Lex as L

-- main = do
--   s <- getContents
--   let ast = parser (L.alexScanTokens s)
--       Result (temErro, msgs, ast') = semantico ast
--   putStr msgs
--   if temErro
--     then putStrLn "Compilacao abortada: ha erros semanticos."
--     else print ast'
main = do
  s <- getContents

  let ast = parser (L.alexScanTokens s)
      Result (temErro, msgs, ast') = semantico ast

  putStr msgs

  if temErro
    then putStrLn "Compilacao abortada: ha erros semanticos."
    else do
      let nomeClasse = "Programa"
          astAlocado = alocarSlots ast'
          codigo = gerar nomeClasse astAlocado

      print ast'
      writeFile (nomeClasse ++ ".j") codigo
      putStrLn ("\nCodigo Jasmin gerado: " ++ nomeClasse ++ ".j")
