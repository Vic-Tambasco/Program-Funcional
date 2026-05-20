import Data.Char

{-1.Declare, em Haskell, as funções abaixo, 
contemplando, também, os protótipos (cabeçalhos):-}
f1 :: Float -> Float
f1 x 
    |x >= 0 = (x+4)/(x+2)
    | otherwise = 2/x

f2 :: Int -> Int -> Int
f2 x y
    |x >= y = x+y
    |otherwise = x-y

f3 :: Int->Int->Int->Int
f3 x y z
    |(x+y)>z = x+y+z
    |(x+y)<z = x-y-z
    |otherwise = 0

{-2. Localize, explique e corrija o erro na função que deve 
calcular o fatorial de um número, como se segue:
fat::Int->Int
fat x = x * fat(x-1)

Resposta: essa função não tem um caso base mas tem recursividade, 
logo não terá um ponto de parada e não funcionará. A função deveria ser:
fat :: Int -> Int
fat 0 = 1
fat x = x* fat(x-1
)-}

{-3. Considere a função em Haskell soma::Int->Int->Int que retorna a soma
entre os dois parâmetros. Assim, faça uma função em Haskell que resulte 
a multiplicação de dois parâmetros fazendo uso da função soma.-}
soma :: Int -> Int -> Int
soma x y = x+y

multi :: Int -> Int -> Int
multi x 0 = 0
multi a b = soma a (multi a (b-1))

{-4. Escreva, em Haskell, a função invertInt::Int->Int que inverta os 
dígitos de um número inteiro. 
Main> invertInt 123 = 321-}
{-não consegui pensar nessa lógica-}
invertInt :: Int -> Int
invertInt x = inverter x 0  

-- Função Auxiliar: recebe o número que resta e o resultado que está sendo montado
inverter :: Int -> Int -> Int
inverter 0 acumulador = acumulador  -- Caso Base: quando o número zera, devolve o que foi montado
inverter x acumulador = inverter (x `div` 10) (acumulador * 10 + (x `mod` 10))

{-5. Escreva, em Haskell, a definição de uma função fourPower que 
retorne o seu argumento elevado à quarta potência. Use a função square 
dada em sala de aula na definição de fourPower.-}
square :: Int -> Int
square x = x*x

fourPower :: Int -> Int
fourPower a = square(square a)

{-6. Considere a sequência: √6;√(6 +√6); √(6 +√(6 +√6)); ...; 
com tendência ao +∞. Faça, em Haskell, uma função para calcular 
o i−ésimo termo desta sequência, considerando i0 =√6.-}

r6 :: Int -> Float
r6 0 = sqrt 6
r6 x = sqrt (6 + r6 (x-1))

{-8. Considere a função escrita na linguagem C que calcula o máximo 
denominador comum entre dois números:
int mdc(int m, int n) {
while ((m \% n) != 0) {
int aux = m;
m = n;
n = aux \% n ;
}
return n ;
}
Escreva uma função, em Haskell, que calcule o MDC de maneira recursiva.-}

mdc :: Int -> Int -> Int
mdc x 0 = x
mdc a b = mdc b (a `mod` b)

{-10. Escreva, em Haskell, uma função que retorna o último dígito 
de um número inteiro.
lastDigit 1234 = 4-}
lastD :: Int -> Int
lastD x = x `mod` 10

{-12. Um programador especificou a função allDifferent para identificar
se três números inteiros são todos diferentes entre si, 
da seguinte forma:

allDifferent::Int->Int->Int->Bool
allDifferent m n p = (m/=n) && (n/=p)

(a) O que está errado nessa definição?
resposta: não há a comparação entre p e m então, se ambos forem iguais
a função mesmo assim retornaria que os tres numeros são diferentes

(b) Especifique corretamente uma função allDifferent para o 
propósito necessário.
resposta: allDifferent::Int->Int->Int->Bool
allDifferent m n p = (m/=n) && (n/=p) && (m/=p) -}

{-13. Escreva uma função howManyEqual que retorne quantos dos três
números inteiros fornecidos como argumentos são iguais. A resposta 
poderá ser 3 (todos iguais), 2 (dois iguais e o terceiro diferente) 
ou 0 (todos diferentes).-}

howManyEqual::Int->Int->Int->Int
howManyEqual x y z 
    |(x == y) && (y == z) && (z== x) = 3
    |(x/= y) && (y/=z) && (z/= x) = 0
    |otherwise = 2

{-16. Escreva uma definição equivalente à exibida abaixo, mas usando
 apenas uma única cláusula em casamento de padrão:
funny x y z
| x > z = True
| y >= x = False
| otherwise = True-}

funny x y z = x>z || y<x 

{-17. Implemente uma função que converte uma letra minúsculas como
entrada para seu equivalente em maiúsculo. Caso a entrada não seja
uma letra minúscula, retorne o próprio caractere de entrada-}

myIsLower :: Char -> Bool
myIsLower x = ord x >= 97 && ord x <= 122

minMai :: Char -> Char
minMai x 
    |myIsLower x = chr (ord x - 32)
    |otherwise = x

{-18.Defina uma função charToNum::Char->Int que converte um dígito 
numérico do tipo Char (como ´3´) para o valor que ele representa 
em Int, (3). Se o caractere de entrada não representaum dígito
 numérico, a função deve retornar -1-}

charToNum::Char->Int
charToNum x 
    |isDigit x = ord x - 48
    |otherwise = -1

{-19. Implemente a função duplicate::String ->Int->String que 
recebe uma string s e um número inteiro n. A função deve retornar
a concatenação de n cópias de s. Se n for zero, retorna .-}

duplicate::String->Int->String
duplicate _ 0 = []
duplicate a x = a++ duplicate a (x-1) 

{-20. Implemente a função pushRight::String->Int->String que recebe
uma string s e um número inteiro n e retorna uma nova string t com
k caracteres ’>’ inseridos no início de s. O valor de k deve ser 
tal que o comprimento de t seja igual a n. Obs: se n é menor que o
comprimento de s, a função retorn
a a própria string s.

{-exemplo-}
Main> pushRight "abc" 5 = ">>abc"-}

pushRight::String->Int->String 
pushRight [a] 0 = [a]
pushRight x y 
    |length x >= y = x
    |otherwise     = duplicate ">" (y-length x) ++ x

{-22. Faça em Haskell uma solução para inverter os elementos de uma
 lista de Inteiros.

{-exemplo-}
Main> inverte [1,2,3,4,5,6,150] = [150,6,5,4,3,2,1]-}

inverteL :: [Int] -> [Int]
inverteL [] = []
inverteL (a:b) = (inverteL b) ++ [a]

{-23. Faça em Haskell uma solução para, dada uma lista de inteiros,
retornar uma dupla de listas de inteiros onde a primeira conterá
os elementos ímpares e a segunda os elementos pares passados como 
parâmetro.

{-exemplo-}
Main> separa [1,4,3,4,6,7,9,10] = ([1,3,7,9],[4,4,6,10])-}

separaT :: [Int]->([Int],[Int])
separaT [] = ([],[])
separaT (a:b)
    |a `mod` 2 == 0 = (a: fst(separaT b), snd(separaT b))
    |otherwise = (fst(separaT b), a: snd(separaT b))

{-24. Faça em Haskell uma solução para, dada uma lista de inteiros,
retornar a string contendo as letras do alfabeto cuja posição é 
dada pelos elementos da lista.

{-exemplo-}
Main> converte [1,2,6,1,9] = "ABFAI"
Main> converte [ ] = "".-}

converteNL :: [Int] -> String
converteNL [] = ""
converteNL (a:b) = chr (a + 64) : converteNL b

{-26. Faça em Haskell uma solução para o seguinte problema: 
Dada uma lista de caracteres [Char], e um caractere a, retornar 
quantos caracteres da lista são iguais a a.

{-exemplo-}
Main> conta "ABCAABCDDA" "B" = 2-}
contaC :: String -> Char -> Int
contaC "" _ = 0
contaC (a:b) x 
    |x == a    = 1 + (contaC b x)
    |otherwise = contaC b x