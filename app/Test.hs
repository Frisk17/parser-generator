import Control.Applicative
import Control.Monad
import Control.Monad.Error.Class (MonadError, catchError, throwError)
import Data.Char (isDigit)

data Expr
  = Nat Int
  | Add Expr Expr
  | Mul Expr Expr
  deriving (Show, Eq)

data Result a
  = Ok a Derives
  | Err String
  deriving (Show, Eq)

data Derives
  = Derives
  { dAdd :: Result Expr,
    dMul :: Result Expr,
    dPrim :: Result Expr,
    dNat :: Result String,
    dDigit :: Result Char,
    dChar :: Result Char
  }
  deriving (Show, Eq)

newtype Parser a = Parser (Derives -> Result a)

instance Functor Parser where
  fmap f (Parser p) =
    Parser $ \d ->
      case p d of
        Ok x d' -> Ok (f x) d'
        Err e -> Err e

instance Applicative Parser where
  pure x = Parser $ \d -> Ok x d
  (Parser pf) <*> (Parser p) =
    Parser $ \d ->
      case pf d of
        Ok f d' ->
          case p d' of
            Ok x d'' -> Ok (f x) d''
            Err e -> Err e
        Err e -> Err e

instance Monad Parser where
  (Parser p) >>= andThen =
    Parser $ \d ->
      case p d of
        Ok x d' ->
          let (Parser p') = andThen x in p' d'
        Err e -> Err e

instance MonadError String Parser where
  throwError e = Parser $ \_ -> Err e
  catchError (Parser p) handler =
    Parser $ \d ->
      case p d of
        Ok x d' -> Ok x d'
        Err e ->
          let Parser p' = handler e in p' d

instance Alternative Parser where
  p0 <|> p1 = p0 `catchError` \_ -> p1
  empty = throwError "unexpected error"

instance MonadPlus Parser

guardError :: Parser a -> (a -> Bool) -> (a -> String) -> Parser a
guardError p c e = do
  x <- p
  if c x
    then
      return x
    else
      throwError $ e x

pAdd :: Parser Expr
pMul :: Parser Expr
pPrim :: Parser Expr
pNat :: Parser String
pNat' :: Parser Int
pDigit :: Parser Char
pChar :: Parser Char
pChar' :: Char -> Parser ()
pAdd = pAlt0 <|> (Parser dMul)
  where
    pAlt0 = do
      e0 <- Parser dMul
      pChar' '+'
      e1 <- Parser dAdd
      return $ Add e0 e1

pMul = pAlt0 <|> (Parser dPrim)
  where
    pAlt0 = do
      e0 <- Parser dPrim
      pChar' '*'
      e1 <- Parser dMul
      return $ Mul e0 e1

pPrim = pAlt0 <|> pAlt1
  where
    pAlt0 = do
      pChar' '('
      e <- Parser dAdd
      pChar' ')'
      return e
    pAlt1 = do
      n <- pNat'
      return $ Nat n

pNat =
  ( do
      d <- Parser dDigit
      ds <- Parser dNat
      return $ d : ds
  )
    <|> ( do
            d <- Parser dDigit
            return [d]
        )

pNat' = read <$> pNat

pDigit = guardError (Parser dChar) isDigit (\c -> "expected digit, got '" ++ [c] ++ "'")

pChar' c = do
  _ <- guardError pChar (c ==) (\c' -> "expected '" ++ [c] ++ "', got '" ++ [c'] ++ "'")
  return ()

pChar = Parser dChar

runParser :: Parser a -> Derives -> Result a
runParser (Parser p) d = p d

parse :: String -> Derives
parse s = d
  where
    d = Derives add mul prim nat digit char
    add = runParser pAdd d
    mul = runParser pMul d
    prim = runParser pPrim d
    nat = runParser pNat d
    digit = runParser pDigit d
    char =
      case s of
        [] -> Err "unexpected EOF"
        (c : s') -> Ok c (parse s')

parse' :: String -> Either String Expr
parse' s =
  case dAdd $ parse s of
    Ok e _ -> Right e
    Err e -> Left e


