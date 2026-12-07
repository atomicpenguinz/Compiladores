module Alocacao where

import AST

tamanhoSlot :: Tipo -> Int
tamanhoSlot TDouble = 2
tamanhoSlot TVoid = error "variavel de tipo void nao é aceita"
tamanhoSlot _       = 1

alocarVars :: Int -> [Var] -> [Var]
alocarVars _ [] = []
alocarVars pos ((nome :#: (tipo, _)) : vs) =
    (nome :#: (tipo, pos)) :
    alocarVars (pos + tamanhoSlot tipo) vs

totalSlots :: [Var] -> Int
totalSlots [] = 0
totalSlots ((_ :#: (tipo, _)) : vs) =
    tamanhoSlot tipo + totalSlots vs

alocarSlots :: Programa -> Programa
alocarSlots (Prog fs corpos vars bloco) =
    let alocarFuncao (nome :->: (params, retorno))
                     (nomeCorpo, locais, cmds) =
            let params' = alocarVars 0 params
                locais' = alocarVars (totalSlots params') locais
            in (nome :->: (params', retorno),
                (nomeCorpo, locais', cmds))

        pares = zipWith alocarFuncao fs corpos
    in Prog (map fst pares) (map snd pares)
            (alocarVars 1 vars) bloco
