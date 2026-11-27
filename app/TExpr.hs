module TExpr where

import Data.Foldable
import qualified Data.Map as M
import Data.Maybe (fromJust)
import qualified Data.Text as T
import Expr (Expr, Name, Type, Value)
import qualified Expr as E
import Prettyprinter

data TExpr p
  = Var Type Name p
  | Empty p
  | Char Char p
  | AnyChar p
  | Concat Type [(TExpr p)] p
  | Choice Type [(TExpr p)] p
  | Many Type (TExpr p) p
  | Many1 Type (TExpr p) p
  | Not (TExpr p) p
  | And Type (TExpr p) p
  | Optional (TExpr p) p
  | Sem (TExpr p) Type Value p
  deriving (Eq, Show)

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
typeOf (Empty _) = "()"
typeOf (Char _ _) = "Char"
typeOf (AnyChar _) = "Char"
typeOf (Concat t _ _) = t
typeOf (Choice t _ _) = t
typeOf (Many t _ _) = t
typeOf (Many1 t _ _) = t
typeOf (Not _ _) = "()"
typeOf (And t _ _) = t
typeOf (Optional _ _) = "()"
typeOf (Sem _ t _ _) = t

position :: TExpr p -> p
position (Var _ _ pos) = pos
position (Empty pos) = pos
position (AnyChar pos) = pos
position (Char _ pos) = pos
position (Concat _ _ pos) = pos
position (Choice _ _ pos) = pos
position (Many _ _ pos) = pos
position (Many1 _ _ pos) = pos
position (Not _ pos) = pos
position (And _ _ pos) = pos
position (Optional _ pos) = pos
position (Sem _ _ _ pos) = pos

infer :: E.Grammar p -> Expr p -> Either (TypeError p) (TExpr p)
infer (E.Grammar g) (E.Var x pos) =
  case M.lookup x g of
    Just (t, _) -> Right $ Var t x pos
    Nothing -> Left $ NotFound x pos
infer _ (E.Empty pos) = Right $ Empty pos
infer _ (E.Char c pos) = Right $ Char c pos
infer _ (E.AnyChar pos) = Right $ AnyChar pos
infer g (E.Concat es pos) = do
  es'' <- sequence es'
  t <- tupled <$> types
  pure $ Concat (T.pack $ show t) es'' pos
  where
    es' = map (infer g) es
    types = sequence $ map (pretty . typeOf <$>) es'
infer g (E.Choice es pos) = do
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
infer g (E.Many e pos) = do
  e' <- infer g e
  let t = "[" <> typeOf e' <> "]"
  Right $ Many t e' pos
infer g (E.Many1 e pos) = do
  e' <- infer g e
  let t = "[" <> typeOf e' <> "]"
  Right $ Many1 t e' pos
infer g (E.And e pos) = do
  e' <- infer g e
  let t = typeOf e'
  Right $ And t e' pos
infer g (E.Not e pos) = pure (flip Not $ pos) <*> infer g e
infer g (E.Optional e pos) = pure (flip Optional $ pos) <*> infer g e
infer g (E.Sem e t v pos) = do
  e' <- infer g e
  Right $ Sem e' t v pos

newtype Grammar p = Grammar (M.Map Name (TExpr p))
  deriving (Eq, Show)

inferg :: E.Grammar p -> Either (TypeError p) (Grammar p)
inferg g'@(E.Grammar g) =
  case conflict of
    Just c -> do
      (t, e) <- c
      let t' = typeOf e
      Left $ IncompatibleTypes t t' (position e)
    Nothing -> Grammar <$> M.map snd <$> nameToTExpr
  where
    nameToTExpr = sequence $ sequence <$> M.map (\(t, e) -> (t, infer g' e)) g
    conflict = sequence $ find (\(t, e) -> t /= typeOf e) <$> nameToTExpr
