module TLam where

import Data.List

data Color = Red | Blue | Green deriving (Show,Eq)

data Term = Var Char
          | Abs Char Term 
          | App Term Term deriving (Show, Eq)


freeVars :: Term -> [Char]
freeVars (Var x) = [x]
freeVars (Abs x t1) = remove x (freeVars t1)
freeVars (App t1 t2) = (freeVars t1)++(freeVars t2)


remove :: Char -> [Char] -> [Char]
remove x [] = []
remove x (h:t) = if (x == h) then t else h:(remove x t)

fresh :: [Char] -> Char
fresh usadas = head [c | c <- ['a'..'z'] ++ ['A'..'Z'], c `notElem` usadas]

-- Examples

ex_id = Abs 'x' (Var 'x') 

-- implementar a função de substituição

-- Todo modificar função de subs para nao capturar var e nem liberar
subs :: Char -> Term -> Term -> Term
subs x s (Var y) =
  if x == y then s else Var y
subs x s (Abs y t1) =
  if x == y then
    Abs y t1
  else if y `notElem` freeVars s then
    Abs y (subs x s t1)
  else
    Abs z (subs x s t1')
  where
    z   = fresh (x : freeVars s ++ freeVars t1)
    t1' = subs y (Var z) t1
subs x s (App t1 t2) = App (subs x s t1) (subs x s t2)


-- Testa se é um valor
isVal :: Term -> Bool
isVal (Var y) = True
isVal (Abs x t1) = True
isVal _          = False


--Semantica: eval - função que avalia um passo de redução em um termo lambda
-- Semantica Operacional call-by-value
-- Todo: Verificar casos especiais (t2 já é um valor)
eval :: Term -> Term
eval (App (Abs x t12) t2)
  | isVal t2  = subs x t2 t12              
  | otherwise = App (Abs x t12) (eval t2)  
eval (App t1 t2)
  | not (isVal t1) = App (eval t1) t2     
  | not (isVal t2) = App t1 (eval t2)      
  | otherwise      = App t1 t2             

id1 = Abs 'x' (Var 'x')
exemplo1= (App id1 (App id1 (Abs 'z' (App id1 (Var 'z')))))

tru = Abs 't' (Abs 'f' (Var 't'))
fls = Abs 't' (Abs 'f' (Var 'f'))






--add1 :: (Int, Int) -> Int
--add1 (x,y) = x+y

--add2 :: Int -> Int -> Int
--add2 x y = x + y











