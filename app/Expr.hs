module Expr where

import qualified Data.Map as M
import Data.Text (Text)
import qualified Data.Text as T
import Prettyprinter (Pretty (pretty))

type Type = Text

type Value = Text

data Name = Str Text | Local Int
  deriving (Eq, Ord)

instance Pretty Name where
  pretty (Str n) = pretty n
  pretty (Local i) = "?" <> (pretty $ show i)

instance Show Name where
  show (Str t) = T.unpack t
  show (Local i) = "?" ++ show i

data Expr p
  = Var Name p
  | Empty p
  | Char Char p
  | AnyChar p
  | Concat [Expr p] p
  | Choice [Expr p] p
  | Many (Expr p) p
  | Many1 (Expr p) p
  | Not (Expr p) p
  | And (Expr p) p
  | Optional (Expr p) p
  | Sem (Expr p) Type Value p
  deriving (Eq, Show)

newtype Grammar p = Grammar (M.Map Name (Type, (Expr p)))
  deriving (Show)

empty :: Expr ()
empty = Empty ()

ch :: Char -> Expr ()
ch c = Char c ()

(<|>) :: Expr () -> Expr () -> Expr ()
(<|>) e0 e1 = Choice [e0, e1] ()

choice :: [Expr ()] -> Expr ()
choice es = Choice es ()

(<+>) :: Expr () -> Expr () -> Expr ()
(<+>) e0 e1 = Concat [e0, e1] ()

cat :: [Expr ()] -> Expr ()
cat es = Concat es ()

var :: Text -> Expr ()
var = flip Var () . Str

str :: String -> Expr ()
str s = cat $ map ch s

and :: Expr () -> Expr ()
and e = And e ()

neg :: Expr () -> Expr ()
neg e = Not e ()

sem :: Expr () -> Type -> Value -> Expr ()
sem e t v = Sem e t v ()

opt :: Expr () -> Expr ()
opt e = Optional e ()

many :: Expr () -> Expr ()
many e = Many e ()

many1 :: Expr () -> Expr ()
many1 e = Many1 e ()

anyCh :: Expr ()
anyCh = AnyChar ()

infixl 2 <|>

infixl 3 <+>

(<==) :: (Text, Type) -> Expr p -> (Text, Type, Expr p)
a <== b = (fst a, snd a, b)

ty :: Text -> Type -> (Text, Type)
ty a b = (a, b)

infix 1 `ty`

infix 0 <==

fromList :: [(Text, Type, Expr p)] -> Grammar p
fromList triples = Grammar $ M.fromList $ map (\(n, t, e) -> (Str n, (t, e))) triples
