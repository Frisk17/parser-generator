module Syntax
  ( pattern Var,
    pattern Empty,
    pattern Char,
    pattern AnyChar,
    pattern Concat,
    pattern Choice,
    pattern String,
    pattern Many,
    pattern Many1,
    pattern Not,
    pattern And,
    pattern Optional,
    pattern Sem,
    Grammar (..),
    Syntax,
    reduceG,
  )
where

import qualified Data.Map as M
import Expr (Expr, Name (..), Type, Value)
import qualified Expr (Expr (..))
import Stage (Stage (..))
import Tuple (mapSnd)

type Syntax p = Expr 'Syntax p

pattern Var :: Name -> p -> Syntax p
pattern Var n pos = Expr.Var () n pos

pattern Empty :: p -> Syntax p
pattern Empty pos = Expr.Empty () pos

pattern Char :: Char -> p -> Syntax p
pattern Char c pos = Expr.Char () c pos

pattern AnyChar :: p -> Syntax p
pattern AnyChar pos = Expr.AnyChar () pos

pattern AsciiLetter :: p -> Syntax p
pattern AsciiLetter pos = Expr.AsciiLetter () pos

pattern AsciiLc :: p -> Syntax p
pattern AsciiLc pos = Expr.AsciiLc () pos

pattern AsciiUc :: p -> Syntax p
pattern AsciiUc pos = Expr.AsciiUc () pos

pattern String :: String -> p -> Syntax p
pattern String s pos = Expr.String () s pos

pattern Digit :: p -> Syntax p
pattern Digit pos = Expr.Digit () pos

pattern Concat :: [Syntax p] -> p -> Syntax p
pattern Concat es pos = Expr.Concat () es pos

pattern Choice :: [Syntax p] -> p -> Syntax p
pattern Choice es pos = Expr.Choice () es pos

pattern Many :: Syntax p -> p -> Syntax p
pattern Many e pos = Expr.Many () e pos

pattern Many1 :: Syntax p -> p -> Syntax p
pattern Many1 e pos = Expr.Many1 () e pos

pattern Not :: Syntax p -> p -> Syntax p
pattern Not e pos = Expr.Not () e pos

pattern And :: Syntax p -> p -> Syntax p
pattern And e pos = Expr.And () e pos

pattern Optional :: Syntax p -> p -> Syntax p
pattern Optional e pos = Expr.Optional () e pos

pattern Sem :: Syntax p -> Type -> Value -> p -> Syntax p
pattern Sem e t v pos = Expr.Sem () e t v pos

data Grammar p = Grammar (M.Map Name (Type, Syntax p))
  deriving (Eq, Show)

reduce :: Syntax p -> Syntax p
reduce (Digit pos) = Choice [Char c pos | c <- "0123456789"] pos
reduce (AsciiLetter pos) = Choice [Char c pos | c <- "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"] pos
reduce (AsciiLc pos) = Choice [Char c pos | c <- "abcdefghijklmnopqrstuvwxyz"] pos
reduce (AsciiUc pos) = Choice [Char c pos | c <- "ABCDEFGHIJKLMNOPQRSTUVWXYZ"] pos
reduce (Concat es pos) = Concat (map reduce es) pos
reduce (Choice es pos) = Choice (map reduce es) pos
reduce (Many e pos) = Many (reduce e) pos
reduce (Many1 e pos) = Many1 (reduce e) pos
reduce (Not e pos) = Not (reduce e) pos
reduce (And e pos) = And (reduce e) pos
reduce (Optional e pos) = Optional (reduce e) pos
reduce (Sem e t v pos) = Sem (reduce e) t v pos
reduce e = e

reduceG :: Grammar p -> Grammar p
reduceG (Grammar g) = Grammar $ M.map (mapSnd reduce) g
