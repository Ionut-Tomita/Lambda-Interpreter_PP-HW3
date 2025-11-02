module Binding where

import Lambda

type Context = [(String, Lambda)]

data Line = Eval Lambda
          | Binding String Lambda deriving (Eq)

instance Show Line where
    show (Eval l) = show l
    show (Binding s l) = s ++ " = " ++ show l

-- 3.1.
simplifyCtx :: Context -> (Lambda -> Lambda) -> Lambda -> Either String [Lambda]
simplifyCtx ctx step expr = do
     newExpr <- convert ctx expr
     return $ simplify step newExpr

convert :: Context -> Lambda -> Either String Lambda
convert ctx expr = case expr of
   Var x -> Right (Var x)
   Abs x e -> Abs x <$> (convert ctx e)
   App e1 e2 -> App <$> (convert ctx e1) <*> (convert ctx e2)
   Macro x -> case lookup x ctx of
      Just exp -> convert ctx exp
      Nothing -> Left $ "error"



normalCtx :: Context -> Lambda -> Either String [Lambda]
normalCtx ctx = simplifyCtx ctx normalStep

applicativeCtx :: Context -> Lambda -> Either String [Lambda]
applicativeCtx ctx = simplifyCtx ctx applicativeStep
