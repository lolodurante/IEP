votosEnBlanco:: [(String, String)] -> [Integer] -> Integer -> Integer 
votosEnBlanco _ xs y = y - (calcularVotosACandidatos xs)


calcularVotosACandidatos:: [Integer] -> Integer
calcularVotosACandidatos [] = 0
calcularVotosACandidatos (x:xs) = x + calcularVotosACandidatos xs

formulasValidas:: [(String, String)] -> Bool 
formulasValidas [] = True
formulasValidas ((a,b):xs) | (laFormulaEsValida (a,b) == True) && (aparicionesDeCandidato a xs == 0) && (aparicionesDeCandidato b xs == 0) = formulasValidas xs
                           | otherwise = False

laFormulaEsValida:: (String, String) -> Bool 
laFormulaEsValida (a,b) | (a == "") || (b == "") = False
                        | (a == b) = False 
                        | otherwise = True

aparicionesDeCandidato:: String -> [(String, String)] -> Integer
aparicionesDeCandidato _ [] = 0
aparicionesDeCandidato x ((a,b):ys) | x == a = 1 + aparicionesDeCandidato x ys
                                    | x == b = 1 + aparicionesDeCandidato x ys 
                                    | otherwise = aparicionesDeCandidato x ys 

porcentajeDeVotos:: String -> 