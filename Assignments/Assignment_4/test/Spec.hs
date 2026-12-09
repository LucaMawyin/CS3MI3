
module Main where

import Eval
import Types
import Test.QuickCheck

-- Generate random types
genType :: Int -> Gen Type
genType 0 = return TBool
genType n =
    frequency
        [ (3, return TBool)
        , (2, TArrow <$> genType (n - 1) <*> genType (n - 1))
        ]

-- Generate closed & well typed terms of a given type
genTerm :: Int -> Type -> Gen Term

genTerm 0 TBool =
    elements [TmTrue, TmFalse]

genTerm 0 (TArrow ty1 ty2) =
    Abs "x" ty1 <$> genTerm 0 ty2

genTerm n TBool =
    frequency
        [ (3, elements [TmTrue, TmFalse])
        , (3, TmIf
                <$> genTerm (n - 1) TBool
                <*> genTerm (n - 1) TBool
                <*> genTerm (n - 1) TBool)
        , (2, App
                (Abs "x" TBool (Var "x"))
                <$> genTerm (n - 1) TBool)
        , (2, do
                ty <- genType (min 2 (n - 1))
                body <- genTerm (n - 1) TBool
                arg <- genTerm (n - 1) ty
                return (App (Abs "x" ty body) arg))
        ]

genTerm n (TArrow ty1 ty2) =
    frequency
        [ (4, Abs "x" ty1 <$> genTerm (n - 1) ty2)
        , (2, TmIf
                <$> genTerm (n - 1) TBool
                <*> genTerm (n - 1) (TArrow ty1 ty2)
                <*> genTerm (n - 1) (TArrow ty1 ty2))
        ]

-- Generate random type and a term of that type
genTypedTerm :: Gen (Type, Term)
genTypedTerm =
    sized $ \n -> do
        ty <- genType (min 3 (n `div` 2))
        t <- genTerm (min 5 n) ty
        return (ty, t)

-- Property 1: Generated terms are well typed
prop_typeOf :: Property
prop_typeOf =
    forAll genTypedTerm $ \(ty, t) ->
        typeOf [] t == Just ty

-- Property 2: Evaluation preserves types
prop_evalPreservesType :: Property
prop_evalPreservesType =
    forAll genTypedTerm $ \(ty, t) ->
        typeOf [] (eval t) == Just ty

-- Property 3: One step evaluation preserves types
prop_eval1PreservesType :: Property
prop_eval1PreservesType =
    forAll genTypedTerm $ \(ty, t) ->
        case eval1 t of
            Just t' -> typeOf [] t' == Just ty
            Nothing -> True

-- Property 4: Evaluation is idempotent
prop_evalIdempotent :: Property
prop_evalIdempotent =
    forAll genTypedTerm $ \(_, t) ->
        eval (eval t) == eval t

-- Property 5: Values cannot be evaluated further
prop_valuesDoNotEvaluate :: Property
prop_valuesDoNotEvaluate =
    forAll genTypedTerm $ \(_, t) ->
        if isValue t
        then eval1 t == Nothing
        else True

main :: IO ()
main = do

    putStrLn "\n===== Testing type checker ====="
    quickCheck (withMaxSuccess 100 prop_typeOf)

    putStrLn "\n===== Testing evaluation preserves types ====="
    quickCheck (withMaxSuccess 100 prop_evalPreservesType)

    putStrLn "\n===== Testing one-step evaluation ====="
    quickCheck (withMaxSuccess 100 prop_eval1PreservesType)

    putStrLn "\n===== Testing multi-step evaluation ====="
    quickCheck (withMaxSuccess 100 prop_evalIdempotent)

    putStrLn "\n===== Testing values ====="
    quickCheck (withMaxSuccess 100 prop_valuesDoNotEvaluate)

    putStrLn "\n===== All tests finished ====="
