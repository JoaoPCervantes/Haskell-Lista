module Lista where
 
--3.2 Faça o tipo Temperatura que pode ter valores Celsius, Fahrenheit ou Kelvin.
--Implemente as funções: converterCelsius, converterFahrenheit e converterKelvin
-- recebendo um double e uma temperatura (medida), retornando a conversão.

data Temperatura = Celsius Double | Fahrenheit Double | Kelvin Double
    deriving Show

converterCelsius :: Temperatura -> Temperatura
converterCelsius (Celsius c) = Celsius c
converterCelsius (Fahrenheit f) = Celsius ((f - 32) * 5/9)
converterCelsius (Kelvin k) = Celsius (k - 273.15)

converterFahrenheit :: Temperatura -> Temperatura
converterFahrenheit (Fahrenheit f) = Fahrenheit f
converterFahrenheit (Celsius c) = Fahrenheit (c * 9/5 + 32)
converterFahrenheit (Kelvin k) = Fahrenheit ((k - 273.15) * 9/5 + 32)

converterKelvin :: Temperatura -> Temperatura
converterKelvin (Kelvin k) = Kelvin k
converterKelvin (Celsius c) = Kelvin (c - 273.15)
converterKelvin (Fahrenheit f) = Kelvin ((f - 32) * 5/9 + 273.15)

--3.4 Faça uma função que retorne uma String, com todas as vogais maiúsculas e minúsculas
-- eliminadas de uma String passada por parâmetro usando list comprehension

retornaString :: String -> String
retornaString xs = [x | x <- xs, x `notElem` "aeiouAEIOU"]

--3.10 Faça uma função chamada revNum, que receba uma String s e um Int n. Esta deverá
-- retornar as n primeiras letras em ordem reversa e o restante em sua ordem normal.

revNum :: String -> Int -> String
revNum xs n = reverse (take n xs) ++ drop n xs

--3.16 Faça o tipo Numero, que possui um value constructor Ok com um campo Double e outro value
-- constructor Erro com um campo String. Faça a função dividir que divida dois número e,
-- caso o segundo número seja 0, emita um erro (usando pattern matching).

data Numero =  Ok Double | Erro String
    deriving Show

dividir :: Double -> Double -> Numero
dividir num1 0 = Erro "Impossivel dividir por 0"
dividir num1 num2 = Ok (num1/num2)


--3.20 Crie a função converterTodosReal que recebe uma lista de moedas e retorna outra lista 
-- de moedas com todos os valores convertidos para Real.

data Moeda = Real Double | Dolar Double | Euro Double
    deriving Show

converterReal :: Moeda -> Moeda 
converterReal (Real r) = Real r 
converterReal (Dolar d) = Real (d * 3.57)
converterReal (Euro e) = Real (e * 6)

converterTodosReal :: [Moeda] -> [Moeda]
converterTodosReal lista = map converterReal lista