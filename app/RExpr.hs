module RExpr where

import Control.Monad.State
import qualified Data.Map as M
import Data.Text (pack)
import Expr (Name (Local), Type, Value)
import Prettyprinter
import TExpr (TExpr)
import qualified TExpr as T
import Tuple (mapFst)

data RExpr p
  = Var Type Name p
  | Empty p
  | Char Char p
  | AnyChar p
  | Concat Type [(RExpr p)] p
  | Choice Type [(RExpr p)] p
  | Not (RExpr p) p
  | And Type (RExpr p) p
  | Sem (RExpr p) Type Value p
  deriving (Eq, Show)

typeOf :: RExpr p -> Type
typeOf (Var t _ _) = t
typeOf (Empty _) = "()"
typeOf (Char _ _) = "Char"
typeOf (AnyChar _) = "Char"
typeOf (Concat t _ _) = t
typeOf (Choice t _ _) = t
typeOf (Not _ _) = "()"
typeOf (And t _ _) = t
typeOf (Sem _ t _ _) = t

rename :: Name -> Name -> RExpr p -> RExpr p
rename n n' (Var t n'' pos)
  | n == n'' = Var t n' pos
  | otherwise = Var t n'' pos
rename n n' (Concat t es pos) = Concat t (map (rename n n') es) pos
rename n n' (Choice t es pos) = Choice t (map (rename n n') es) pos
rename n n' (Not e pos) = Not (rename n n' e) pos
rename n n' (And t e pos) = And t (rename n n' e) pos
rename n n' (Sem e t v pos) = Sem (rename n n' e) t v pos
rename _ _ e = e

data RState p = RState
  { rules :: [(Name, TExpr p)],
    changed :: Bool,
    counter :: Int
  }

initState :: RState p
initState =
  RState
    { rules = [],
      changed = False,
      counter = 0
    }

type ReduceM p a = State (RState p) a

change :: ReduceM p ()
change = do
  s <- get
  put $ s {changed = True}

reset :: ReduceM p ()
reset = do
  s <- get
  put $ s {changed = False, rules = []}

insert :: Name -> TExpr p -> ReduceM p ()
insert n e = do
  change
  s <- get
  put $ s {rules = (n, e) : (s.rules)}

freshName :: ReduceM p Name
freshName = do
  s <- get
  let i = s.counter
  put $ s {counter = i + 1}
  return $ Local i

reduceExprStep :: TExpr p -> ReduceM p (TExpr p)
reduceExprStep (T.Many1 t e pos) = do
  change
  let ty = T.typeOf e
  return $ T.Sem (T.Concat (pack $ show $ tupled [pretty ty, pretty t]) [e, T.Many t e pos] pos) t "$0 : $1" pos
reduceExprStep (T.Many t e pos) = do
  x <- freshName
  let ty = T.typeOf e
  let alt0 = T.Sem (T.Concat (pack $ show $ tupled [pretty ty, pretty t]) [(T.Choice ty [e] pos), T.Var t x pos] pos) t "$0 : $1" pos
  let alt1 = T.Sem (T.Empty pos) t "[]" pos
  let e' = T.Choice t [alt0, alt1] pos
  insert x e'
  return $ T.Var t x pos
reduceExprStep (T.Concat t es pos) = do
  es' <- traverse reduceExprStep es
  return $ T.Concat t es' pos
reduceExprStep (T.Choice t es pos) = do
  es' <- traverse reduceExprStep es
  return $ T.Choice t es' pos
reduceExprStep (T.Not e pos) = do
  e' <- reduceExprStep e
  return $ T.Not e' pos
reduceExprStep (T.And t e pos) = do
  e' <- reduceExprStep e
  return $ T.And t e' pos
reduceExprStep (T.Optional e pos) = do
  return $ T.Choice "()" [T.Sem e "()" "()" pos, T.Empty pos] pos
reduceExprStep (T.Sem e t v pos) = do
  e' <- reduceExprStep e
  return $ T.Sem e' t v pos
reduceExprStep e = pure $ e

reduceGrammarStep :: T.Grammar p -> ReduceM p (T.Grammar p)
reduceGrammarStep (T.Grammar g) = do
  g' <- traverse reduceExprStep g
  rs <- (.rules) <$> get
  let g'' = M.fromList rs
  return $ T.Grammar $ M.union g' g''

newtype Grammar p = Grammar (M.Map Name (RExpr p))
  deriving (Eq, Show)

renameG :: Name -> Name -> Grammar p -> Grammar p
renameG n n' (Grammar g) =
  let g' = M.map (rename n n') g
      subst = (\m -> if m == n then n' else m)
   in Grammar $ M.fromList $ mapFst subst `map` (M.assocs g')

reduceGrammar :: T.Grammar p -> Grammar p
reduceGrammar g = convert helper
  where
    helper = fst $ runState (reduce g) initState
    reduce :: T.Grammar p -> ReduceM p (T.Grammar p)
    reduce g' = do
      g'' <- reduceGrammarStep g'
      c <- (.changed) <$> get
      if c
        then do
          reset
          reduce g''
        else
          pure $ g'
    convert :: T.Grammar p -> Grammar p
    convert (T.Grammar g') = Grammar $ M.map convertExpr g'
    convertExpr :: TExpr p -> RExpr p
    convertExpr (T.Var t x pos) = Var t x pos
    convertExpr (T.Empty pos) = Empty pos
    convertExpr (T.Char c pos) = Char c pos
    convertExpr (T.Concat t es pos) = Concat t (map convertExpr es) pos
    convertExpr (T.Choice t es pos) = Choice t (map convertExpr es) pos
    convertExpr (T.Not e pos) = Not (convertExpr e) pos
    convertExpr (T.And t e pos) = And t (convertExpr e) pos
    convertExpr (T.Sem e t v pos) = Sem (convertExpr e) t v pos
    convertExpr (T.AnyChar pos) = AnyChar pos
    convertExpr _ = error "unreachable"
