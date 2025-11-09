import Data.Char (isPunctuation)

data Arv a = No a (Arv a) (Arv a) | Folha deriving Show

main = do
    putStrLn "Inrira o nome do arquivo"
    arq <- getLine
    texto <- readFile arq
    let indexArq = makeIndexTree texto
    print indexArq

makeIndexTree (x:xs) = mIndexTree (allNumWords (numLines (lines (minusculas (removPontuacao (x:xs))))))

-------------------------------------------------------------------------------------------------------

--Repetição do exercício passado

numLines xs = zip [1..] xs
  
allNumWords [] = []
allNumWords ((a,b):abs) = numWords a (words b) ++ allNumWords abs

numWords _ [] = []
numWords a (b:bs) = (b,a):numWords a bs

-------------------------------------------------------------------------------------------------------

--Árvore

ins a b Folha = No (a,[b]) Folha Folha
ins a b (No (x,y) esq dir) | a == x = No (x,(insOrd b y)) esq dir
                           | a < x = No (x,y) (ins a b esq) dir
                           | otherwise = No (x,y) esq (ins a b dir)

insOrd _ [] = []
insOrd a (x:xs) | a == x = x:xs
                | a < x = a:(x:xs)
                | otherwise = x:(insOrd a xs)

-------------------------------------------------------------------------------------------------------

-- Lista para Árvore

mIndexTree [(a,b)] = ins a b Folha
mIndexTree ((a,b):ab) = ins a b (mIndexTree ab)

-------------------------------------------------------------------------------------------------------

--Extra

emOrdem Folha = []
emOrdem (No x esq dir) = emOrdem esq ++ [x] ++ emOrdem dir

--------Funções de limpeza

removPontuacao [] =[]
removPontuacao (x:xs) = if isPunctuation x then removPontuacao xs else x:(removPontuacao xs)

ma2mi :: Char -> Char
ma2mi x = toEnum ((fromEnum x) + 32)

minusculas [] = []
minusculas (x:xs) = if fromEnum x >= 65 && fromEnum x <= 90 then ma2mi x : minusculas xs else x : minusculas xs