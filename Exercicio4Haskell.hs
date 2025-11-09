{-Não foi aplicada função de limpeza de acentos-}

import Data.Char (isPunctuation)

type Doc = String
type Line = String
type Word' = String

-------------------------------------------------------------------------

main :: IO ()
main = do
       putStrLn "Insira o nome do arquivo: "
       arq <- getLine
       texto <- readFile arq
       let indexArq = makeIndex texto
       print $ indexArq

------------------------------------------------------------------------- 

makeIndex (x:xs) = shorten (amalgamate (sortLs (allNumWords (numLines (lines (minusculas (removPontuacao (x:xs))))))))

-------------------------------------------------------------------------

--Letra b

numLines xs = zip [1..] xs

-------------------------------------------------------------------------

--Letra c

allNumWords [] = []
allNumWords ((a,b):abs) = numWords a (words b) ++ allNumWords abs

numWords _ [] = []
numWords a (b:bs) = (a,b):numWords a bs

-------------------------------------------------------------------------

--Letra d

sortLs [] = []
sortLs ((a,b):abs) = menor ((a,b):abs) : sortLs (removerElem (menor ((a,b):abs)) ((a,b):abs)) 

menor [ab] = ab
menor ((a,b):abs) = if b < (snd (menor abs)) then (a,b) else menor abs

removerElem a [] = []
removerElem a (x:xs) = if a == x then xs else x : removerElem a xs

-------------------------------------------------------------------------

--Letra e

amalgamate abs = amal (listar abs)

listar [] = []
listar ((a,b):abs) = ([a],b):listar abs

amal [(a,b)] = [(a,b)]
amal ((a,b):((c,d):abs)) = if b == d then amal ((a ++ c,b):abs) else (a,b):amal ((c,d):abs)

-------------------------------------------------------------------------

--Letra f

shorten [] =[]
shorten ((a,b):abs) = (short a,b):shorten abs

short [] = []
short (x:xs) = x:(short (filter (/= x) (x:xs)))   

-------------------------------------------------------------------------

--Funções de limpeza

ma2mi :: Char -> Char
ma2mi x = toEnum ((fromEnum x) + 32)

minusculas [] = []
minusculas (x:xs) = if fromEnum x >= 65 && fromEnum x <= 90 then ma2mi x : minusculas xs else x : minusculas xs

removPontuacao [] =[]
removPontuacao (x:xs) = if isPunctuation x then removPontuacao xs else x:(removPontuacao xs) 
