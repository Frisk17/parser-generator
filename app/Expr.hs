module Expr (Name (..), Type, Value, Expr (..), XVar) where

import Data.Kind (Constraint)
import qualified Data.Kind (Type)
import Data.Text (Text, unpack)
import Stage (Stage (..))
import Prettyprinter (Pretty (pretty))

type family XVar (s :: Stage) p

type family XEmpty (s :: Stage) p

type family XChar (s :: Stage) p

type family XAnyChar (s :: Stage) p

type family XAsciiLetter (s :: Stage) p

type family XAsciiUc (s :: Stage) p

type family XAsciiLc (s :: Stage) p

type family XString (s :: Stage) p

type family XDigit (s :: Stage) p

type family XConcat (s :: Stage) p

type family XChoice (s :: Stage) p

type family XMany (s :: Stage) p

type family XMany1 (s :: Stage) p

type family XNot (s :: Stage) p

type family XAnd (s :: Stage) p

type family XOptional (s :: Stage) p

type family XSem (s :: Stage) p

type family XExpr (s :: Stage) p

type instance XVar 'Syntax p = ()

type instance XEmpty 'Syntax p = ()

type instance XChar 'Syntax p = ()

type instance XAnyChar 'Syntax p = ()

type instance XAsciiLetter 'Syntax p = ()

type instance XAsciiUc 'Syntax p = ()

type instance XAsciiLc 'Syntax p = ()

type instance XString 'Syntax p = ()

type instance XDigit 'Syntax p = ()

type instance XConcat 'Syntax p = ()

type instance XChoice 'Syntax p = ()

type instance XMany 'Syntax p = ()

type instance XMany1 'Syntax p = ()

type instance XNot 'Syntax p = ()

type instance XAnd 'Syntax p = ()

type instance XOptional 'Syntax p = ()

type instance XSem 'Syntax p = ()

type instance XExpr 'Syntax p = ()

type instance XVar 'Typecheck p = Type

type instance XEmpty 'Typecheck p = Type

type instance XChar 'Typecheck p = Type

type instance XAnyChar 'Typecheck p = Type

type instance XAsciiLetter 'Typecheck p = Type

type instance XAsciiUc 'Typecheck p = Type

type instance XAsciiLc 'Typecheck p = Type

type instance XString 'Typecheck p = Type

type instance XDigit 'Typecheck p = Type

type instance XConcat 'Typecheck p = Type

type instance XChoice 'Typecheck p = Type

type instance XMany 'Typecheck p = Type

type instance XMany1 'Typecheck p = Type

type instance XNot 'Typecheck p = Type

type instance XAnd 'Typecheck p = Type

type instance XOptional 'Typecheck p = Type

type instance XSem 'Typecheck p = ()

type instance XExpr 'Typecheck p = ()

type instance XVar 'Reduce p = Type

type instance XEmpty 'Reduce p = Type

type instance XChar 'Reduce p = Type

type instance XAnyChar 'Reduce p = Type

type instance XAsciiLetter 'Reduce p = Type

type instance XAsciiUc 'Reduce p = Type

type instance XAsciiLc 'Reduce p = Type

type instance XString 'Reduce p = Type

type instance XDigit 'Reduce p = Type

type instance XConcat 'Reduce p = Type

type instance XChoice 'Reduce p = Type

type instance XMany 'Reduce p = Type

type instance XMany1 'Reduce p = Type

type instance XNot 'Reduce p = Type

type instance XAnd 'Reduce p = Type

type instance XOptional 'Reduce p = Type

type instance XSem 'Reduce p = ()

type instance XExpr 'Reduce p = ()

data Name = Str Text | Local Int
  deriving (Eq, Ord)

instance Show Name where
  show (Str t) = unpack t
  show (Local i) = "?" ++ show i

instance Pretty Name where
  pretty (Str t) = pretty t
  pretty (Local i) = "?" <> pretty i

type Type = Text

type Value = Text

data Expr a p
  = Var (XVar a p) Name p
  | Empty (XEmpty a p) p
  | Char (XChar a p) Char p
  | AnyChar (XAnyChar a p) p
  | AsciiLetter (XAsciiLetter a p) p
  | AsciiUc (XAsciiUc a p) p
  | AsciiLc (XAsciiLc a p) p
  | String (XString a p) String p
  | Digit (XDigit a p) p
  | Concat (XConcat a p) [Expr a p] p
  | Choice (XChoice a p) [Expr a p] p
  | Many (XMany a p) (Expr a p) p
  | Many1 (XMany1 a p) (Expr a p) p
  | Not (XNot a p) (Expr a p) p
  | And (XAnd a p) (Expr a p) p
  | Optional (XOptional a p) (Expr a p) p
  | Sem (XSem a p) (Expr a p) Type Value p
  | Expr (XExpr a p) p

type ForallX (c :: Data.Kind.Type -> Constraint) a p =
  ( c (XVar a p),
    c (XEmpty a p),
    c (XChar a p),
    c (XAnyChar a p),
    c (XAsciiLetter a p),
    c (XAsciiUc a p),
    c (XAsciiLc a p),
    c (XString a p),
    c (XDigit a p),
    c (XConcat a p),
    c (XChoice a p),
    c (XMany a p),
    c (XMany1 a p),
    c (XNot a p),
    c (XAnd a p),
    c (XOptional a p),
    c (XSem a p),
    c (XExpr a p)
  )

deriving instance (Show p, ForallX Show a p) => Show (Expr a p)

deriving instance (Eq p, ForallX Eq a p) => Eq (Expr a p)
