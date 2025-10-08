menorPrimo:: [Integer] -> Integer
menorPrimo (x:xs) | esPrimo x (x - 1) == False = menorPrimo xs
                  | recorrerItemsRestantesParaValidarSiEsPrimoMinimo x xs = x
                  | otherwise = menorPrimo xs

-- pasar x y x - 1 de parametros
esPrimo:: Integer -> Integer -> Bool
esPrimo x y | y == 1 = True
            | mod x y == 0 = False
            | otherwise = esPrimo x (y - 1)

recorrerItemsRestantesParaValidarSiEsPrimoMinimo:: Integer -> [Integer] -> Bool
recorrerItemsRestantesParaValidarSiEsPrimoMinimo _ [] = True
recorrerItemsRestantesParaValidarSiEsPrimoMinimo y (x:xs) | (esPrimo x (x - 1)) && (x < y) = False 
                                                          | otherwise = recorrerItemsRestantesParaValidarSiEsPrimoMinimo y xs


