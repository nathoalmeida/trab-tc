module TLam where

import Data.Char (chr, isAlpha)
import Data.List (find, nub)

data Color = Red | Blue | Green deriving (Show,Eq)

data Term = Var Char
          | Abs Char Term
          | App Term Term deriving (Show, Eq)


freeVars :: Term -> [Char]
freeVars (Var x) = [x]
freeVars (Abs x t1) = remove x (freeVars t1)
freeVars (App t1 t2) = nub (freeVars t1 ++ freeVars t2)


remove :: Char -> [Char] -> [Char]
remove x = filter (/= x)

fresh :: [Char] -> Char
fresh usadas =
  case find (`notElem` usadas) candidates of
    Just c  -> c
    Nothing -> error "fresh: nao foi possivel encontrar uma variavel nova"
  where
    -- Prefere letras ASCII; letras Unicode tambem sao aceitas pelo lexer.
    candidates = ['a'..'z'] ++ ['A'..'Z'] ++
      [chr code | code <- [0x80..0x10FFFF], isAlpha (chr code)]

allVars :: Term -> [Char]
allVars (Var x) = [x]
allVars (Abs x t1) = x : allVars t1
allVars (App t1 t2) = allVars t1 ++ allVars t2

-- Examples

ex_id :: Term
ex_id = Abs 'x' (Var 'x')

-- Substituicao sem captura: se o binder puder capturar uma variavel livre
-- do termo substituido, renomeamos o binder antes de continuar.
subs :: Char -> Term -> Term -> Term
subs x s (Var y) =
  if x == y then s else Var y
subs x s absTerm@(Abs y t1)
  | x == y = absTerm
  | x `notElem` freeVars t1 = absTerm
  | y `notElem` freeVars s = Abs y (subs x s t1)
  | otherwise =
      let z = fresh (allVars s ++ allVars t1 ++ [x, y])
          renamedBody = subs y (Var z) t1
      in Abs z (subs x s renamedBody)
subs x s (App t1 t2) = App (subs x s t1) (subs x s t2)


-- Testa se é um valor
isVal :: Term -> Bool
isVal (Var y) = True
isVal (Abs x t1) = True
isVal _          = False


-- Um passo da semantica operacional call-by-value.
-- Variaveis e abstracoes sao valores; termos sem regra de reducao ficam iguais.
eval :: Term -> Term
eval (App (Abs x t12) t2)
  | isVal t2  = subs x t2 t12
  | otherwise = App (Abs x t12) (eval t2)
eval (App t1 t2)
  | not (isVal t1) = App (eval t1) t2
  | not (isVal t2) = App t1 (eval t2)
  | otherwise      = App t1 t2
eval term = term

id1 :: Term
id1 = Abs 'x' (Var 'x')

exemplo1 :: Term
exemplo1 = App id1 (App id1 (Abs 'z' (App id1 (Var 'z'))))

tru, fls :: Term
tru = Abs 't' (Abs 'f' (Var 't'))
fls = Abs 't' (Abs 'f' (Var 'f'))






--add1 :: (Int, Int) -> Int
--add1 (x,y) = x+y

--add2 :: Int -> Int -> Int
--add2 x y = x + y











