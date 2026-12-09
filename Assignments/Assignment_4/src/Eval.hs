module Eval where

import Types

-- --------------------
-- 1. lookupType
-- --------------------

lookupType :: String -> Context -> Maybe Type
lookupType _ [] = Nothing
lookupType x ((name, t): ts)
    | x == name = Just t
    | otherwise = lookupType x ts


-- --------------------
-- 2. typeOf
-- --------------------

typeOf :: Context -> Term -> Maybe Type

-- Base Cases
typeOf _ TmTrue = Just TBool
typeOf _ TmFalse = Just TBool

-- TmIf
typeOf ctx (TmIf t0 t1 t2) = 
    case (typeOf ctx t0, typeOf ctx t1, typeOf ctx t2) of
        (Just TBool, Just ty1, Just ty2)
            | ty1 == ty2 -> Just ty1
        _ -> Nothing

-- Var
typeOf ctx (Var x) = lookupType x ctx

-- Abs
typeOf ctx (Abs x ty t) =
    case typeOf ((x, ty): ctx) t of 
        Just ty1 -> Just (TArrow ty ty1)
        Nothing -> Nothing

-- App
typeOf ctx (App t0 t1) = 
    case (typeOf ctx t0, typeOf ctx t1) of
        (Just (TArrow ty0 ty1), Just ty2)
            | ty0 == ty2 -> Just ty1
        _ -> Nothing

-- --------------------
-- 3. subst
-- --------------------

subst :: String -> Term -> Term -> Term

-- Base Cases
subst _ _ TmTrue = TmTrue
subst _ _ TmFalse = TmFalse

-- Var
subst x s (Var y)
    | x == y = s
    | otherwise = Var y

-- TmIf
subst x s (TmIf t0 t1 t2) = TmIf (subst x s t0) (subst x s t1) (subst x s t2)

-- Abs
subst x s (Abs y ty t) 
    | x == y = Abs y ty t
    | otherwise = Abs y ty (subst x s t)

-- App
subst x s (App t0 t1) = App (subst x s t0) (subst x s t1)

-- --------------------
-- 4. isValue
-- --------------------

isValue :: Term -> Bool

isValue TmTrue = True
isValue TmFalse = True
isValue (Abs x ty t) = True
isValue _ = False

-- --------------------
-- 5. eval1
-- --------------------

eval1 :: Term -> Maybe Term

-- E-IfTrue
eval1 (TmIf TmTrue t0 t1) = Just t0

-- E-IfFalse 
eval1 (TmIf TmFalse t0 t1) = Just t1

-- E-If
eval1 (TmIf t0 t1 t2) = fmap (\t0' -> TmIf t0' t1 t2) (eval1 t0)

-- E-AppAbs
eval1 (App (Abs x ty t0) t1) = 
    if isValue t1
    then Just (subst x t1 t0) 
    else Nothing

-- E-App
eval1 (App t0 t1) = 
    if not (isValue t0)
    then fmap (`App` t1) (eval1 t0) -- E-App1
    else fmap (App t0) (eval1 t1) -- E-App2

-- Default
eval1 _ = Nothing

-- --------------------
-- 6. eval
-- --------------------

eval :: Term -> Term

eval t = maybe t eval (eval1 t)