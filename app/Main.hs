module Main (main) where

import Codegen (gen)
import Control.Monad.Error.Class (MonadError (throwError))
import Data.Map as M
import Expr (Name (..))
import PEG (PEG (..))
import Syntax
import System.Environment (getArgs, getProgName)
import System.Exit (exitFailure)

-- arithGrammar :: Grammar ()
-- arithGrammar =
--   Grammar $
--     M.fromList
--       [ (Str "Start", ("Int", Sem (Concat [ws, expr, Not (AnyChar p) p] p) "Int" "$1" p)),
--         (Str "Ws", ("()", Sem (Many (Choice [Char c p | c <- " \t\n\r"] p) p) "()" "()" p)),
--         (Str "Digit", ("Char", Choice [Char c p | c <- ['0' .. '9']] p)),
--         (Str "Number", ("Int", lexeme "Int" (Sem (Many1 (Var (Str "Digit") p) p) "Int" "read $0" p))),
--         ( Str "Factor",
--           ( "Int",
--             Choice
--               [ Var (Str "Number") p,
--                 Sem (Concat [lexeme "Char" (Char '(' p), expr, lexeme "Char" (Char ')' p)] p) "Int" "$1" p
--               ]
--               p
--           )
--         ),
--         (Str "Term", ("Int", infixL factor "*/" "case op of '*' -> acc * n; '/' -> acc `div` n")),
--         (Str "Expr", ("Int", infixL (Var (Str "Term") p) "+-" "case op of '+' -> acc + n; '-' -> acc - n"))
--       ]
--   where
--     p = ()
--     ws = Var (Str "Ws") p
--     expr = Var (Str "Expr") p
--     factor = Var (Str "Factor") p
--     lexeme t e =
--       Sem (Concat [e, ws] p) t "$0" p
--     infixL e ops opBody =
--       Sem
--         ( Concat
--             [ e,
--               Many
--                 ( Sem
--                     (Concat [lexeme "Char" (Choice [Char c p | c <- ops] p), e] p)
--                     "(Char, Int)"
--                     "($0, $1)"
--                     p
--                 )
--                 p
--             ]
--             p
--         )
--         "Int"
--         ("foldl (\\acc (op, n) -> " <> opBody <> ") $0 $1")
--         p

g :: Grammar ()
g = Grammar $ M.fromList [(Str "A", ("String", String "hello" ()))]

peg :: PEG ()
peg =
  PEG
    { grammar = g,
      imports = []
    }

data ArgError = UnknownOption String | NotFound String

instance Show ArgError where
  show (UnknownOption option) = "unknown option `" ++ option ++ "`"
  show (NotFound arg) = "argument `--" ++ arg ++ "` not found"

parseArgs :: [String] -> Either ArgError (M.Map String (Maybe String))
parseArgs [] = Right M.empty
parseArgs ['-' : '-' : name] = return $ M.singleton name Nothing
parseArgs ['-' : name] = return $ M.singleton name Nothing
parseArgs (('-' : '-' : name) : rest@(('-' : _) : _)) = do
  restArgs <- parseArgs rest
  return $ M.insert name Nothing restArgs
parseArgs (('-' : name) : rest@(('-' : _) : _)) = do
  restArgs <- parseArgs rest
  return $ M.insert name Nothing restArgs
parseArgs (('-' : '-' : name) : value : rest) = do
  restArgs <- parseArgs rest
  return $ M.insert name (Just value) restArgs
parseArgs (('-' : name) : value : rest) = do
  restArgs <- parseArgs rest
  return $ M.insert name (Just value) restArgs
parseArgs (option : _) = do
  throwError $ UnknownOption option

usageMessage :: String -> String
usageMessage n =
  "Usage:\n"
    ++ "\t"
    ++ n
    ++ " --input GRAMMAR.peg --output FILENAME.hs\n\n"
    ++ "Options:\n"
    ++ "\t--help print this message\n"
    ++ "\t--input the grammar file\n"
    ++ "\t--output the generated haskell file"

printHelp :: IO ()
printHelp = do
  progName <- getProgName
  putStrLn $ usageMessage progName

reportError :: (Show e) => Either e a -> IO a
reportError x =
  case x of
    Right y -> return y
    Left err -> do
      putStrLn $ show err
      putStrLn ""
      printHelp
      exitFailure

shouldHelp :: M.Map String a -> Bool
shouldHelp args =
  case M.lookup "help" args of
    Just _ -> True
    Nothing ->
      case M.lookup "h" args of
        Just _ -> True
        Nothing -> False

getArg :: String -> M.Map String (Maybe String) -> Either ArgError String
getArg arg args =
  case M.lookup arg args of
    Just v ->
      case v of
        Just v' -> return v'
        Nothing -> throwError $ NotFound arg
    Nothing -> throwError $ NotFound arg

main :: IO ()
main = do
  args <- getArgs
  args' <- reportError $ parseArgs args
  if shouldHelp args'
    then printHelp
    else do
      contents <- reportError $ gen peg
      output <- reportError $ getArg "output" args'
      writeFile output (show $ contents)
      putStrLn $ "successfully written `" ++ output ++ "`"
