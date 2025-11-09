pertence a [] = False
pertence a (x:xs) = if a == x then True else pertence a xs

intercessao [] (y:ys) = []
intercessao (x:xs) (y:ys) = if pertence x (y:ys) == True then [x] ++ intercessao xs (y:ys) else intercessao xs (y:ys)

inverso [] = []
inverso (x:xs) = inverso xs ++ [x]

nUltimos a (x:xs) = ultimos a (inverso (x:xs))
ultimos a [] = []
ultimos a (y:ys) = if a > 0 then [y] ++ ultimos (a-1) ys else []

soma2 [] [] = []
soma2 (x:xs) [] = []
soma2 [] (y:ys) = []
soma2 (x:xs) (y:ys) = [x + y] ++ soma2 xs ys

pot2 1 = [2]
pot2 a = inverso (2^a:inverso (pot2 (a-1)))

intercalacao [] [] = []
intercalacao (x:xs) [] = (x:xs)
intercalacao [] (y:ys) = (y:ys)
intercalacao (x:xs) (y:ys) = if x > y then [x] ++ intercalacao xs (y:ys) else [y] ++ intercalacao (x:xs) ys

menor (x:[]) = x
menor (x:xs) = if x < y then x  else y where y = menor xs

removerElem a [] = []
removerElem a (x:xs) = if a == x then xs else [x] ++ removerElem a xs

ordenar [] = []
ordenar (x:xs) = [y] ++ ordenar (removerElem (y) (x:xs)) where y = menor (x:xs)

ins a (x:xs) = if pertence a (x:xs) then (x:xs) else ordenar (a:(x:xs))

enesimo 1 (x:xs) = x
enesimo a (x:xs) = enesimo (a-1) xs

repetir 0 b = []
repetir a b = [b] ++ repetir (a-1) b

d2c :: Int -> Char
d2c x = toEnum (x + 48)
c2d x = fromEnum x - 48

numString 0 = []
numString x = numString (div x 10) ++ [d2c (rem x 10)]

stringNum (x:xs) = stringNum' (inverso (x:xs))
stringNum' [] = 0
stringNum' (x:xs) = c2d x + 10 * stringNum' xs

int2bin :: Int -> String
int2bin 0 = ['0']
int2bin 1 = ['1']
int2bin x = if rem x 2 == 0 then int2bin (div x 2) ++ ['0'] else int2bin (div x 2) ++ ['1']

bin2int :: String -> Int
bin2int (x:xs) = bin2int' (inverso (x:xs))
bin2int' ['0'] = 0
bin2int' ['1'] = 1
bin2int' (x:xs) = c2d x + 2 * bin2int' xs

ma2mi :: Char -> Char
ma2mi x = toEnum ((fromEnum x) + 32)

minusculas [] = []
minusculas (x:xs) = if fromEnum x >= 65 && fromEnum x <= 90 then [ma2mi x] ++ minusculas xs else [x] ++ minusculas xs