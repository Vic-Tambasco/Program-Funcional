{- menorDeDois: recebe dois valores e retorna o menor -}
min2 :: Int->Int->Int
min2 x y 
	|x <= y = x
	|otherwise  = y
	
{-menorDeTres: recebe três valores e retorna o menor-}
min3 :: Int->Int->Int->Int
min3 a b c = min2 a (min2 b c)

{-fatorial: recebe um numero natural e retorna o seu fatorial-}
fat :: Int->Int
fat 0 = 1
fat x = x * fat (x-1)

{-função length-}
lengthL :: [a]->Int
lengthL [] = 0
lengthL (_:c) = 1 + lengthL c


{-elemento: recebe uma lista e um número inteiro positivo para retornar o n-ésimo elemento da lista-}
elemento :: [a]->Int->a
elemento (x:y) 0 = x
elemento (x:y) cont = elemento y (cont-1)

{-pertence: recebe uma lista e um elemento qualquer e verifica se o elemento pertence à lista-}
pertence :: Eq a =>[a]->a->Bool
pertence [] _ = False
pertence (h:t) n
	|n == h = True
	|otherwise = pertence t n
	
{-conta-ocorrencias: recebe um elemento e uma lista qualquer, retorna
o número de ocorrências do elemento na lista-}
nOc :: Int->[Int]->Int
nOc x [] = 0
nOc a (h:t)
	| a == h = 1 + (nOc a t)
	|otherwise = nOc a t

{-unica-ocorrencia: recebe um elemento e uma lista e verifica
se existe uma única ocorrência do elemento na lista
ex.:
unica-ocorrencia 2 [1,2,3,2] = False
unica-ocorrencia 2 [3,1] = False
unica-ocorrencia 2 [2] = True-}
uOc :: Int->[Int]->Bool
uOc z [] = False
uOc x (h:t) = nOc x (h:t) == 1 

{-maiores-que: recebe um número e uma lista de números, retorna
uma lista com os números que são maiores que o fornecido
ex.:
(maiores-que 10 '(4 6 30 3 15 3 10 7)) ==> (30 15)-}
myMax :: Int->Int->Int
myMax x y
	|x>y = x
	|otherwise = y
	
maiores :: Int->[Int]->[Int]
maiores x [] = []
maiores a (h:t)
	|max a h /= a = h: (maiores a t)
	|otherwise = maiores a t

{-concatena: recebe duas listas quaisquer e retorna uma
terceira lista com os elementos da primeira no início e os
elementos da segunda no fim
ex.:
(concatena '() '()) ==> ()
(concatena '(1 2) '(3 4)) ==> (1 2 3 4)-}
concaT :: [a]->[a]->[a]
concaT [] y = y
concaT (h:t) lista = h: (concaT t lista)

{-remover: recebe um elemento e uma lista e retorna a lista sem
a primeira ocorrência do elemento-}
remo :: Int->[Int]->[Int]
remo x [] = []
remo a (h:t) 
	|a == h = t
	|otherwise = h: remo a t
	
