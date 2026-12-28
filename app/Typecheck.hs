module Typecheck
  ( pattern Sem,
    TypeError,
    Expr (And, AnyChar, Char, Choice, Concat, Empty, Many, Many1, Not, Optional, String, Var),
    TExpr,
    Grammar (..),
    typeOf,
    inferg,
  )
where

import Data.Foldable (find)
import qualified Data.Map as M
import Data.Maybe (fromJust)
import qualified Data.Text as T
import Expr (Expr (And, AnyChar, Char, Choice, Concat, Empty, Many, Many1, Not, Optional, String, Var), Name, Type, Value)
import qualified Expr (Expr (..))
import Prettyprinter
import Stage (Stage (..))
import Syntax (Syntax)
import qualified Syntax as S

type TExpr p = Expr 'Typecheck p

pattern Sem :: TExpr p -> Type -> Value -> p -> TExpr p
pattern Sem e t v pos = Expr.Sem () e t v pos

data TypeError p
  = NotFound Name p
  | IncompatibleTypes Type Type p
  deriving (Eq, Show)

mkIncompatible :: Type -> [Type] -> p -> TypeError p
mkIncompatible t ts pos = IncompatibleTypes t t' pos
  where
    t' = fromJust $ find (/= t) ts

typeOf :: TExpr p -> Type
typeOf (Var t _ _) = t
typeOf (Empty _ _) = "()"
typeOf (Char _ _ _) = "Char"
typeOf (AnyChar _ _) = "Char"
typeOf (String _ _ _) = "String"
typeOf (Concat t _ _) = t
typeOf (Choice t _ _) = t
typeOf (Many t _ _) = t
typeOf (Many1 t _ _) = t
typeOf (Not _ _ _) = "()"
typeOf (And t _ _) = t
typeOf (Optional _ _ _) = "()"
typeOf (Sem _ t _ _) = t
typeOf _ = undefined

position :: TExpr p -> p
position (Var _ _ pos) = pos
position (Empty _ pos) = pos
position (AnyChar _ pos) = pos
position (Char _ _ pos) = pos
position (String _ _ pos) = pos
position (Concat _ _ pos) = pos
position (Choice _ _ pos) = pos
position (Many _ _ pos) = pos
position (Many1 _ _ pos) = pos
position (Not _ _ pos) = pos
position (And _ _ pos) = pos
position (Optional _ _ pos) = pos
position (Sem _ _ _ pos) = pos
position _ = undefined

infer :: S.Grammar p -> Syntax p -> Either (TypeError p) (TExpr p)
infer (S.Grammar g) (S.Var x pos) =
  case M.lookup x g of
    Just (t, _) -> Right $ Var t x pos
    Nothing -> Left $ NotFound x pos
infer _ (S.Empty pos) = Right $ Empty "()" pos
infer _ (S.Char c pos) = Right $ Char "Char" c pos
infer _ (S.String s pos) = Right $ String "String" s pos
infer _ (S.AnyChar pos) = Right $ AnyChar "Char" pos
infer g (S.Concat es pos) = do
  es'' <- sequence es'
  t <- tupled <$> types
  pure $ Concat (T.pack $ show t) es'' pos
  where
    es' = map (infer g) es
    types = sequence $ map (pretty . typeOf <$>) es'
infer g (S.Choice es pos) = do
  es'' <- sequence es'
  ts <- types
  case ts of
    [] -> Right $ Choice "()" [] pos
    (t : ts') ->
      if all (\t' -> t == t') ts'
        then
          Right $ Choice t es'' pos
        else
          Left $ mkIncompatible t ts pos
  where
    es' = map (infer g) es
    types = sequence $ map (typeOf <$>) es'
infer g (S.Many e pos) = do
  e' <- infer g e
  let t = "[" <> typeOf e' <> "]"
  Right $ Many t e' pos
infer g (S.Many1 e pos) = do
  e' <- infer g e
  let t = "[" <> typeOf e' <> "]"
  Right $ Many1 t e' pos
infer g (S.And e pos) = do
  e' <- infer g e
  let t = typeOf e'
  Right $ And t e' pos
infer g (S.Not e pos) = pure (flip (Not "()") $ pos) <*> infer g e
infer g (S.Optional e pos) = pure (flip (Optional "()") $ pos) <*> infer g e
infer g (S.Sem e t v pos) = do
  e' <- infer g e
  Right $ Sem e' t v pos
infer _ _ = undefined

data Grammar p = Grammar (M.Map Name (TExpr p))
  deriving (Show)

inferg :: S.Grammar p -> Either (TypeError p) (Grammar p)
inferg g'@(S.Grammar g) =
  case conflict of
    Just c -> do
      (t, e) <- c
      let t' = typeOf e
      Left $ IncompatibleTypes t t' (position e)
    Nothing -> Grammar <$> M.map snd <$> nameToTExpr
  where
    nameToTExpr = sequence $ sequence <$> M.map (\(t, e) -> (t, infer g' e)) g
    conflict = sequence $ find (\(t, e) -> t /= typeOf e) <$> nameToTExpr
