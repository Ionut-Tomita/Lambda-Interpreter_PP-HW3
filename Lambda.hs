module Lambda where

import Data.List (nub, (\\), find)
import Data.Maybe (fromJust)

data Lambda = Var String
            | App Lambda Lambda
            | Abs String Lambda
            | Macro String

instance Show Lambda where
    show (Var x) = x
    show (App e1 e2) = "(" ++ show e1 ++ " " ++ show e2 ++ ")"
    show (Abs x e) = "λ" ++ x ++ "." ++ show e
    show (Macro x) = x

instance Eq Lambda where
    e1 == e2 = eq e1 e2 ([],[],[])
      where
        eq (Var x) (Var y) (env,xb,yb) = elem (x,y) env || (not $ elem x xb || elem y yb)
        eq (App e1 e2) (App f1 f2) env = eq e1 f1 env && eq e2 f2 env
        eq (Abs x e) (Abs y f) (env,xb,yb) = eq e f ((x,y):env,x:xb,y:yb)
        eq (Macro x) (Macro y) _ = x == y
        eq _ _ _ = False

-- 1.1.
-- extrage toate variabilele dintr-o expresie lambda
vars :: Lambda -> [String]
vars = nub . move []
  where
    move acc (Var x) = if x `elem` acc then [] else [x]
    move acc (App e1 e2) = move acc e1 ++ move acc e2
    move acc (Abs x e) = x : move acc e
    move acc (Macro x) = []


-- 1.2.
-- extrage toate variabilele libere dintr-o expresie lambda
freeVars :: Lambda -> [String]
freeVars = nub . move []
  where
    move acc (Var x) = if x `elem` acc then [] else [x]
    move acc (App e1 e2) = move acc e1 ++ move acc e2
    move acc (Abs x e) = move (x:acc) e
    move acc (Macro x) = []


-- 1.3.
-- genereaza o noua variabila care nu exista in lista data (prima lexicografic)
newVar :: [String] -> String
newVar xs = fromJust $ find (`notElem` xs) possibleVars
  where
    possibleVars = concatMap (\n -> mapM (const ['a'..'z']) [1..n]) [1..]


-- 1.4.
-- verifica daca o expresie lambda este in forma normala
isNormalForm :: Lambda -> Bool
isNormalForm (Var x) = True
isNormalForm (Abs x e) = isNormalForm e
isNormalForm (App e1 e2) =
    case e1 of
        Var x -> isNormalForm e2
        _ -> False
isNormalForm (Macro x) = False


-- 1.5.
-- oriunde apare variabila x în e_1, este inlocuită cu e_2 ( avand grija la coliziunile de nume pt Abstracții)
reduce :: String -> Lambda -> Lambda -> Lambda
reduce x e1 e2 = replace x e1 e2 (freeVars e2)
  where
    replace :: String -> Lambda -> Lambda -> [String] -> Lambda
    replace x (Var y) e2 fvs = if x == y then e2 else Var y
    replace x (App e1 e2) e2' fvs = App (replace x e1 e2' fvs) (replace x e2 e2' fvs)
    replace x (Abs y e) e2 fvs
      | x == y = (Abs y e)
      | y `elem` fvs =
          let newY = newVar fvs
              renamedExpr = rename y newY e -- Redenumim variabilele
          in Abs newY (replace x renamedExpr e2 fvs)
      | otherwise = Abs y (replace x e e2 fvs)
    replace x (Macro y) e2 fvs = Macro y


-- Functie pentru a redenumi variabilele
rename :: String -> String -> Lambda -> Lambda
rename old new (Var y) = if y == old then Var new else Var y
rename old new (App e1 e2) = App (rename old new e1) (rename old new e2)
rename old new (Abs y e) = if y == old then Abs new (rename old new e) else Abs y (rename old new e)
rename old new (Macro y) = Macro y


-- 1.6.
-- se alege cel mai exterior, cel mai din stânga redex
normalStep :: Lambda -> Lambda
normalStep expr = case expr of
    Var x -> expr
    -- Cazul de baza -> e1[x/e2]
    App (Abs x e1) e2 -> reduce x e1 e2
    App e1 e2 ->
        let e1' = normalStep e1 in
           if e1' /= e1 then
              App e1' e2
           else
              App e1 (normalStep e2)

    Abs x e -> Abs x (normalStep e)
    Macro x -> expr


-- 1.7.
-- se alege cel mai interior, cel mai din stânga redex
applicativeStep :: Lambda -> Lambda
applicativeStep expr = case expr of
    Var x -> expr
    Abs x e -> Abs x (applicativeStep e)
    App e1 e2 ->
        case e1 of
            Abs x e1Body ->
                if isNormalForm e2 then
                    reduce x e1Body e2
                else
                    App e1 (applicativeStep e2)
            _ ->
                let e1' = applicativeStep e1 in
                if e1' /= e1 then
                    App e1' e2
                else
                    App e1 (applicativeStep e2)
    Macro x -> expr





-- 1.8.
-- Aplica o functie de reducere pana cand nu se mai poate reduce
simplify :: (Lambda -> Lambda) -> Lambda -> [Lambda]
simplify step expr = simplifyAux step expr []

-- Functie auxiliara care ajuta la construirea listei de expresii
simplifyAux :: (Lambda -> Lambda) -> Lambda -> [Lambda] -> [Lambda]
simplifyAux step expr acc =
    let expr' = step expr in
       if expr' == expr then
          reverse (expr : acc)
       else
          simplifyAux step expr' (expr : acc)


normal :: Lambda -> [Lambda]
normal = simplify normalStep

applicative :: Lambda -> [Lambda]
applicative = simplify applicativeStep
