ehTriangulo a b c = if a < b + c && b < a + c && c < b + a 
    then True else False

tipoTriangulo a b c = if a == b && b == c then "equilatero" else if a == b || a == c || b ==c 
    then "isosceles" else "escaleno"

triangulo a b c = if ehTriangulo a b c == True then tipoTriangulo a b c else "nao eh um triangulo"

somaPares 0 = 0
somaPares n = if rem n 2 == 0 then n + somaPares (n-2) else somaPares (n-1) 

somaPot2m m 0 = m
somaPot2m m n = 2^n * m + somaPot2m m (n-1)

eprimo n 1 = True
eprimo n m = if rem n m /= 0 then eprimo n (m - 1) else False
primo n = eprimo n (n-1) 

seriePI 1 = 4/1
seriePI n | rem n 2 == 0 = seriePI (n-1)
          | rem (n-1) 4 == 0 = (4 / fromIntegral n) + seriePI (n-2)
          |otherwise = (-4 / fromIntegral n) + seriePI (n-2)

--seriePI n = if rem n 2 == 0 then seriePI (n-1) else if rem (n-1) 4 == 0 then (4 / fromIntegral n) + seriePI (n-2)
-- else (-4 / fromIntegral n) + seriePI (n-2)