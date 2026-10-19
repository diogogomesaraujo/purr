module Eval where

import Ast
import Err
import qualified J
import qualified Typed
import Text.Printf (printf)
import Data.Map as M
import Data.List as L

type EvalResult = Either Err Thunk

type Env = Map Identity Thunk

data Thunk = Evaluated Value
           | NotEvaluated Term Env

eval :: Term -> ValueResult
eval e = eval' e M.empty

eval' :: Term -> Env -> ValueResult
eval' (Var "head" :@ e) env
    = case force e env of
           Right (VList [])  -> Left $ Evaluating $ "can't get the head of an empty list"
           Right (VList (v:_)) -> return v
           _ -> Left $ Evaluating $ "invalid argument for head"
eval' (Var "tail" :@ e) env
    = case force e env of
           Right (VList [])  -> Left $ Evaluating $ "can't get the tail of an empty list"
           Right (VList (_:tl)) -> return (VList tl)
           _ -> Left $ Evaluating $ "invalid argument for tail"
eval' (Var x) env
    = case M.lookup x env of
           Just (Evaluated v)         -> return v
           Just (NotEvaluated e env') -> eval' e env'
           Nothing -> Left
                      $ Evaluating "reference to unknown variable"
eval' (Lambda [] e) env
    = eval' e env
eval' e@(Lambda _ _) env
    = force e env
eval' (Lambda [] e1 :@ e2) env
    = eval' (e1 :@ e2) env
eval' (Lambda [x] e1 :@ e2) env
    = eval' e1 (M.insert x (NotEvaluated e2 env) env)
eval' (Lambda (x:xs) e1 :@ e2) env
    = eval' (Lambda xs e1)
               (M.insert x (NotEvaluated e2 env) env)
eval' (TypedLambda xs _ e1 :@ e2) env
    = eval' (Lambda xs e1 :@ e2) env
eval' (If e1 e2 e3) env
    = case force e1 env of
           Right (VBool True)  -> eval' e2 env
           Right (VBool False) -> eval' e3 env
           _ -> Left $ Evaluating "non-boolean condition in if statement"
eval' (Let x xs e1 e2) env
    = eval' e2 (M.insert x (NotEvaluated (lambda xs e1) env) env)
eval' (TypedLet x xs _ e1 e2) env
    = eval' (Let x xs e1 e2) env
eval' (LetRec x xs e1 e2) env
    = eval' e2 (M.insert x (NotEvaluated (Fix $ lambda (x:xs) e1) env) env)
eval' (TypedLetRec x xs _ e1 e2) env
    = eval' (LetRec x xs e1 e2) env
eval' (Fix e) env
    = eval' (e :@ Fix e) env
eval' (Prim (Custom p)) env
    = eval' (Var p) env
eval' (Prim (:&&) :@ e1 :@ e2) env
    = case force e1 env of
           Right (VBool False) -> return $ VBool False
           Right (VBool True) -> eval' e2 env
           _ -> Left $ Evaluating "non-boolean condition in && operation"
eval' (Prim (:||) :@ e1 :@ e2) env
    = case force e1 env of
           Right (VBool True) -> return $ VBool True
           Right (VBool False) -> eval' e2 env
           _ -> Left $ Evaluating "non-boolean condition in || operation"
eval' (Prim (:::) :@ e :@ Const (CList l)) env
    = eval' (Const $ CList $ e:l) env
eval' (Prim (:::) :@ e1 :@ e2) env --todo lazy
    = case (force e1 env, force e2 env) of
           (Right v, Right (VList l)) -> return $ VList $ v:l
           _ -> Left $ Evaluating "invalid arguments for : operation"
eval' (Prim (Custom p) :@ e1 :@ e2) env
    = eval' (Var p :@ e1 :@ e2) env
eval' (Prim p :@ Const c1 :@ Const c2) env
    = evalPrim' p c1 c2 env
eval' (Prim p :@ e1 :@ e2) env
    = forcePrim p e1 e2 env
eval' (e1 :@ e2) env
    = do v <- force e1 env
         case v of
              VClosure [x] e env' -> eval' e (M.insert x (NotEvaluated e2 env) env')
              VClosure (x:xs) e env' -> return $ VClosure xs e
                                    (M.insert x (NotEvaluated e2 env) env')
              _   -> Left $ Evaluating "applying a non-function"
eval' e env = force e env

evalPrim' :: Operation -> Constant -> Constant -> Env -> ValueResult
evalPrim' (:+) (CInt i1) (CInt i2) _
    = return $ VInt $ i1 + i2
evalPrim' (:+) (CFloat f1) (CFloat f2) _
    = return $ VFloat $ f1 + f2
evalPrim' (:-) (CInt i1) (CInt i2) _
    = return $ VInt $ i1 - i2
evalPrim' (:-) (CFloat f1) (CFloat f2) _
    = return $ VFloat $ f1 - f2
evalPrim' (:*) (CInt i1) (CInt i2) _
    = return $ VInt $ i1 * i2
evalPrim' (:*) (CFloat f1) (CFloat f2) _
    = return $ VFloat $ f1 * f2
evalPrim' (:/) (CInt _) (CInt 0) _
    = Left $ Evaluating "division by zero"
evalPrim' (:/) (CFloat _) (CFloat 0.0) _
    = Left $ Evaluating "division by zero"
evalPrim' (:/) (CInt i1) (CInt i2) _
    = return $ VInt $ i1 `div` i2
evalPrim' (:/) (CFloat f1) (CFloat f2) _
    = return $ VFloat $ f1 / f2
evalPrim' (:>) (CInt i1) (CInt i2) _
    = return $ VBool $ i1 > i2
evalPrim' (:>) (CFloat f1) (CFloat f2) _
    = return $ VBool $ f1 > f2
evalPrim' (:<) (CInt i1) (CInt i2) _
    = return $ VBool $ i1 < i2
evalPrim' (:<) (CFloat f1) (CFloat f2) _
    = return $ VBool $ f1 < f2
evalPrim' (:>=) (CInt i1) (CInt i2) _
    = return $ VBool $ i1 >= i2
evalPrim' (:>=) (CFloat f1) (CFloat f2) _
    = return $ VBool $ f1 >= f2
evalPrim' (:<=) (CInt i1) (CInt i2) _
    = return $ VBool $ i1 <= i2
evalPrim' (:<=) (CFloat f1) (CFloat f2) _
    = return $ VBool $ f1 <= f2
evalPrim' (:==) (CInt i1) (CInt i2) _
    = return $ VBool $ i1 == i2
evalPrim' (:==) (CFloat f1) (CFloat f2) _
    = return $ VBool $ f1 == f2
evalPrim' (:==) (CBool b1) (CBool b2) _
    = return $ VBool $ b1 == b2
evalPrim' (:==) (CList (x:xs)) (CList (y:ys)) env
    = eval' (Prim (:&&) :@ (Prim (:==) :@ x :@ y)
                                        :@ (Prim (:==) :@ (Const $ CList xs)
                                                :@ (Const $ CList ys))) env
evalPrim' (:==) (CList []) (CList []) _
    = return $ VBool $ True
evalPrim' (:==) (CList []) (CList _) _
    = return $ VBool $ False
evalPrim' (:==) (CList _) (CList []) _
    = return $ VBool $ False
evalPrim' (:!=) (CInt i1) (CInt i2) _
    = return $ VBool $ i1 /= i2
evalPrim' (:!=) (CFloat f1) (CFloat f2) _
    = return $ VBool $ f1 /= f2
evalPrim' (:!=) (CBool b1) (CBool b2) _
    = return $ VBool $ b1 /= b2
evalPrim' (:!=) (CList (x:xs)) (CList (y:ys)) env
    = eval' (Prim (:||) :@ (Prim (:!=) :@ x :@ y)
                                        :@ (Prim (:!=) :@ (Const $ CList xs)
                                                :@ (Const $ CList ys))) env
evalPrim' (:!=) (CList []) (CList []) _
    = return $ VBool $ False
evalPrim' (:!=) (CList []) (CList _) _
    = return $ VBool $ True
evalPrim' (:!=) (CList _) (CList []) _
    = return $ VBool $ True
evalPrim' p _ _ _ = Left $ Evaluating $ "invalid" ++ showOp p ++ " usage"

force :: Term -> Env -> ValueResult
force (Var x) env
    = case M.lookup x env of
         Just (Evaluated v)         -> return v
         Just (NotEvaluated e env') -> force e env'
         Nothing                    -> Left $ Evaluating "reference to unknown variable"
force e@(Const _) env
    = toValue e env
force (Lambda [] e1 :@ e2) env
    = force (e1 :@ e2) env
force (Lambda [x] e1 :@ e2) env
    = force e1 (M.insert x (NotEvaluated e2 env) env)
force (Lambda (x:xs) e1 :@ e2) env
    = force (lambda xs e1) (M.insert x (NotEvaluated e2 env) env)
force (TypedLambda xs _ e1 :@ e2) env
    = force (Lambda xs e1 :@ e2) env
force e@(Lambda _ _) env
    = toValue e env
force (TypedLambda xs _ e) env
    = force (lambda xs e) env
force (If e1 e2 e3) env
    = do e1' <- force e1 env
         case e1' of
              VBool True  -> force e2 env
              VBool False -> force e3 env
              _           -> Left $ Evaluating "if statement only accepts boolean conditions"
force (Let x xs e1 e2) env
    = force e2 (M.insert x (NotEvaluated (lambda xs e1) env) env)
force (TypedLet x xs _ e1 e2) env
    = force (Let x xs e1 e2) env
force (LetRec x xs e1 e2) env
    = force e2 (M.insert x (NotEvaluated (Fix $ lambda (x:xs) e1) env) env)
force (TypedLetRec x xs _ e1 e2) env
    = force (LetRec x xs e1 e2) env
force (Fix f) env
    = force (f :@ Fix f) env
force (Prim p :@ e1 :@ e2) env
    = forcePrim p e1 e2 env
force (Prim (Custom p)) env
    = force (Var p) env
force e@(_ :@ _) env
    = eval' e env
force _ _ = Left $ Evaluating "couldn't reduce the term into a value"

forcePrim :: Operation -> Term -> Term -> Env -> ValueResult
forcePrim (:+) e1 e2 env
    = case (force e1 env, force e2 env) of
           (Right (VInt i1), Right (VInt i2))     -> return $ VInt $ i1 + i2
           (Right (VFloat f1), Right (VFloat f2)) -> return $ VFloat $ f1 + f2
           _ -> Left $ Evaluating "invalid arguments for +"
forcePrim (:-) e1 e2 env
    = case (force e1 env, force e2 env) of
           (Right (VInt i1), Right (VInt i2))     -> return $ VInt $ i1 - i2
           (Right (VFloat f1), Right (VFloat f2)) -> return $ VFloat $ f1 - f2
           _ -> Left $ Evaluating "invalid arguments for -"
forcePrim (:*) e1 e2 env
    = case (force e1 env, force e2 env) of
           (Right (VInt i1), Right (VInt i2))     -> return $ VInt $ i1 * i2
           (Right (VFloat f1), Right (VFloat f2)) -> return $ VFloat $ f1 * f2
           _ -> Left $ Evaluating "invalid arguments for *"
forcePrim (:/) e1 e2 env
    = case (force e1 env, force e2 env) of
           (Right (VInt i1), Right (VInt i2))     -> return $ VInt $ i1 `div` i2
           (Right (VFloat f1), Right (VFloat f2)) -> return $ VFloat $ f1 / f2
           _ -> Left $ Evaluating "invalid arguments for /"
forcePrim (:&&) e1 e2 env
    = case force e1 env of
           Right (VBool True) -> case force e2 env of
                                       Right v@(VBool _) -> return v
                                       _ -> Left $ Evaluating "invalid arguments for &&"
           Right v@(VBool False) -> return v
           _ -> Left $ Evaluating "invalid arguments for &&"
forcePrim (:||) e1 e2 env
    = case force e1 env of
           Right (VBool False) -> case force e2 env of
                                       Right v@(VBool _) -> return v
                                       _ -> Left $ Evaluating "invalid arguments for ||"
           Right v@(VBool True) -> return v
           _ -> Left $ Evaluating "invalid arguments for ||"
forcePrim (:>) e1 e2 env
    = case (force e1 env, force e2 env) of
           (Right (VInt i1), Right (VInt i2))     -> return $ VBool $ i1 > i2
           (Right (VFloat f1), Right (VFloat f2)) -> return $ VBool $ f1 > f2
           _ -> Left $ Evaluating "invalid arguments for >"
forcePrim (:>=) e1 e2 env
    = case (force e1 env, force e2 env) of
           (Right (VInt i1), Right (VInt i2))     -> return $ VBool $ i1 >= i2
           (Right (VFloat f1), Right (VFloat f2)) -> return $ VBool $ f1 >= f2
           _ -> Left $ Evaluating "invalid arguments for >="
forcePrim (:<=) e1 e2 env
    = case (force e1 env, force e2 env) of
           (Right (VInt i1), Right (VInt i2))     -> return $ VBool $ i1 <= i2
           (Right (VFloat f1), Right (VFloat f2)) -> return $ VBool $ f1 <= f2
           _ -> Left $ Evaluating "invalid arguments for <="
forcePrim (:<) e1 e2 env
    = case (force e1 env, force e2 env) of
           (Right (VInt i1), Right (VInt i2))     -> return $ VBool $ i1 < i2
           (Right (VFloat f1), Right (VFloat f2)) -> return $ VBool $ f1 < f2
           _ -> Left $ Evaluating "invalid arguments for <"
forcePrim (:==) e1 e2 env
    = case (force e1 env, force e2 env) of
           (Right (VInt i1), Right (VInt i2))     -> return $ VBool $ i1 == i2
           (Right (VFloat f1), Right (VFloat f2)) -> return $ VBool $ f1 == f2
           (Right (VBool b1), Right (VBool b2))   -> return $ VBool $ b1 == b2
           (Right (VList l1), Right (VList l2))   -> return $ VBool $ l1 == l2
           _ -> Left $ Evaluating "invalid arguments for =="
forcePrim (:!=) e1 e2 env
    = case (force e1 env, force e2 env) of
           (Right (VInt i1), Right (VInt i2))     -> return $ VBool $ i1 /= i2
           (Right (VFloat f1), Right (VFloat f2)) -> return $ VBool $ f1 /= f2
           (Right (VBool b1), Right (VBool b2))   -> return $ VBool $ b1 /= b2
           (Right (VList l1), Right (VList l2))   -> return $ VBool $ l1 /= l2
           _ -> Left $ Evaluating "invalid arguments for =="
forcePrim (:::) e1 e2 env
    = case force e2 env of
           Right (VList l) -> do e1' <- force e1 env
                                 return $ VList $ e1':l
           _ -> Left $ Evaluating "invalid arguments for :"
forcePrim (Custom p) e1 e2 env
    = force (Var p :@ e1 :@ e2) env

lambda :: [Identity] -> Term -> Term
lambda [] e = e
lambda xs e = Lambda xs e

data Value = VInt Int
           | VFloat Float
           | VBool Bool
           | VList [Value]
           | VClosure [Identity] Term Env

instance Eq Value where
    v1 == v2 = case (v1, v2) of
                    (VInt i1, VInt i2)           -> i1 == i2
                    (VBool b1, VBool b2)         -> b1 == b2
                    (VFloat f1, VFloat f2)       -> f1 == f2
                    (VList [], VList [])         -> True
                    (VList _, VList [])          -> False
                    (VList [], VList _)          -> False
                    (VList (x:xs), VList (y:ys)) -> x == y && xs == ys
                    _ -> error "can't compare"

type ValueResult = Either Err Value

toValue :: Term -> Env -> ValueResult
toValue (Const (CInt i)) _
    = return $ VInt i
toValue (Const (CFloat f)) _
    = return $ VFloat f
toValue (Const (CBool f)) _
    = return $ VBool f
toValue (Const (CList xs)) env
    = do xs' <- mapM (\x -> case toValue x env of
                                 Right x' -> return x'
                                 Left _   -> eval x) xs
         return $ VList xs'
toValue (Lambda [] e) env
    = toValue e env
toValue (Lambda xs e) env
    = return $ VClosure xs e env
toValue _ _
    = Left $ Evaluating "expression is not a value"

showValue :: Value -> String
showValue (VInt i)       = printf "%d" i
showValue (VFloat f)     = printf "%f" f
showValue (VBool True)   = "true"
showValue (VBool False)  = "false"
showValue (VList xs)
    = let l = L.foldl (\acc x -> acc ++ "," ++ showValue x) "" xs in
      case l of
      []    -> "[]"
      _:l' -> "[" ++ l' ++ "]"
showValue (VClosure xs e _)
    = case J.infer J.newJ (Lambda xs e) of
           Right (t, _) -> "fn: " ++ Typed.showPoly t
           Left _       -> "couldn't infer type of closure"
