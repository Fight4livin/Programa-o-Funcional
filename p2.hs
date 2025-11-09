data Arvore a = No a (Arvore a) (Arvore a) | Folha deriving (Show,Eq) 
 
--Questão 1
{-
(\x\y.(x(\u\v.u))y) (\a\b.a) (\c\d.d)
(\x\y.(x(\u\v.u))y) (\b\c\d.d)
(\y.((\b\c\d.d)(\u\v.u))y)
(\y.(\c\d.d)y)
(\y\d.d)
-}
--Questão 2

compDuplas [] = []
compDuplas (x:xs) = (inv x):compDuplas xs

inv (a,b) = (b,a)

--Questão 3

zip' [] ys = []
zip' xs [] = []
zip' (x:xs) (y:ys) = (x,y):zip' xs ys

--Questão 4

-- São duas funções por que o parâmetro é uma lista de Strings
semVogal [] = []
semVogal (x:xs) = (sVogal x):(semVogal xs)

sVogal [] = []
sVogal (x:xs) | elem x "aeiouAEIOU" = sVogal xs
              | otherwise = x:sVogal xs

--Questão 5

--Existem 2 opções:

--Esta precisa da declaração:
-- data Arvore a = No a (Arvore a) (Arvore a) | Folha deriving (Show,Eq) 
maior (No x esq dir) | dir == Folha = x
                     | otherwise = maior dir

--Esta funciona com apenas:
-- data Arvore a = No a (Arvore a) (Arvore a) | Folha deriving Show
maior' (No x esq Folha) = x
maior' (No x esq dir) = maior' dir

--Levando em conta a assinatura de tipo presente na prova, eu usaria a segunda opção
--mas deve ser possível usar a primeira de você definir a árvore como no comentário

mapTree f Folha = Folha
mapTree f (No x esq dir) = No f x (mapTree f esq) (mapTree f dir)