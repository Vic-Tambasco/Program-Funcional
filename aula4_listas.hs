{- objetivo: trabalhar tipos distintos entre listas e tuplas -}

import Data.Char

------------------------------------------------------
{- 01 função que separa [(Int,Char)] em ([Int],[Char]) -}
myUnzip :: [(Int,Char)]->([Int],[Char])
myUnzip [] = ([],[])
myUnzip ((a,b):x) = (a: fst (myUnzip x) , b: snd (myUnzip x))

{- 02 versão em uma única função -}
--myUnzipU :: [(Int,Char)]->([Int],[Char])

------------------------------------------------------------
{- 03 função que junta duas listas em lista de duplas -}
myZip::[Bool]->[Char] ->[(Bool,Char)]  
myZip [] [] = []
myZip (y:x) (a:c)  = (y,a) : myZip x c

{- 04 função que recebe [Char] e retorna [(Bool,Char)] 
   True se Char for alfanumérico e False, caso contrário -}
setAlfa::String -> [(Bool,Char)] 
setAlfa [] = [] 
setAlfa (x:y)
   |(ord x >= 65 && ord x <= 90) || (ord x >= 90 && ord x <= 122 )|| (ord x >= 48 && ord x <= 57) = (True, x) : setAlfa y
   |otherwise = (False, x) : setAlfa y


   
{- 05 função que recebe [(Bool, Char)] e filtra alfanuméricos -}
filtraAlfa:: [(Bool,Char)] -> String
filtraAlfa [] = []
filtraAlfa ((b,c):x)
   |b         = c: filtraAlfa x
   |otherwise = filtraAlfa x 

{- 06 função transforma String de alfa em Int -}
alfaToInt::String -> [Int]
alfaToInt [] = []
alfaToInt (x:y) 
   |fst (head (setAlfa [x])) == True =  ord x : alfaToInt y
   |otherwise = alfaToInt y


{-- 07 função que gera tabela ascii -}
--geraASCII::Int->[(Int,Char)]