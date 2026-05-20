

{-Assunto: Listas
  Os conceitos introdutórios sobre listas foram apresentados em sala.
  Agora, considerando os casos mais simples, com apenas listas de inteiros,
  implemente as funções abaixo, considerando os operadores ++ e :
    ++ (concatena listas)
     : (insere um elemento na lista)
-}
     
{- 01 função que soma os elementos de uma lista -}
sumList::[Int]->Int
sumList [] = 0
sumList (h:t) = h + sumList t

{- 02-localiza elemento em lista -}
searchList::Int->[Int]->Bool
searchList _ [] = False
searchList a (h:t)
    |a == h = True
    |otherwise = searchList a t

{-03 remove todas ocorrências de y em uma lista -}
deleteList::Int->[Int]->[Int]   
deleteList  _ [] = []
deleteList x (h:t)
    |x == h = deleteList x t
    |otherwise = h: deleteList x t

{-04 informa o tamanho de uma lista -}
lenghtList::[Int]->Int
lenghtList [] = 0
lenghtList (h:t) = 1+ lenghtList t

{-05 conta a ocorrência de um Int em [Int] -}
contList::Int->[Int]->Int
contList _ [] = 0
contList x (h:t) 
    |x == h = 1+ contList x t
    |otherwise = contList x t
    

{- 06 inverte a lista -}
reverseList:: [Int]->[Int]
reverseList [] = []
reverseList (h:t) = (reverseList t) ++ [h] 

{- 07 inverte elementos das listas internas -}
reList :: [[Int]] -> [[Int]]
reList [] = []
reList (h:t) = reverse h : reList t


{- 08 função que exclui a penúltima ocorrência de um número na lista-}


-------------------------------------------------------------
{- Exercícios
     Implementar as funções: 
       myHead que recebe uma lista x e retorna a cabeça de x
       
       myTail que recebe uma lista x e retorna a lista x sem a cabeça
       myLast que recebe uma lista x e retorna o último elemento de x
       myInit que recebe uma lista x e retorna a lista x sem o último elemento
-}       
myHead :: [Int] -> Int
myHead (h:t) = h

myTail :: [Int] -> [Int]
myTail (h:t) = t

myLast :: [Int] -> Int
myLast (h:t) = myHead(reverseList (h:t))

myInit :: [Int] -> [Int]
myInit (h:t) = reverseList(myTail (reverseList(h:t)))

