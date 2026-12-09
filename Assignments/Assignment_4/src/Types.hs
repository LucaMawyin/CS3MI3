module Types where

-- Types
data Type
    = TBool
    | TArrow Type Type
    deriving (Eq, Show)

    
-- Terms
data Term
    = TmTrue
    | TmFalse
    | TmIf Term Term Term -- Conditional: if t1 then t2 else t3
    | Var String
    | Abs String Type Term
    | App Term Term
    deriving (Eq, Show)


-- Typing context (maps variable names to their types)
type Context = [(String, Type)]
