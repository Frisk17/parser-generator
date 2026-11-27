module Main (main) where

import qualified Codegen as C
import Control.Monad.Error.Class (MonadError (throwError))
import qualified Data.Map as M
import Expr
import qualified RExpr as R
import System.Environment (getArgs, getProgName)
import System.Exit (exitFailure)
import qualified TExpr as T

g :: Grammar ()
g =
  fromList
    [ "Ident" `ty` "[Char]" <== sem (var "AlphaUC" <+> many (var "AlNum")) "[Char]" "$0 : $1",
      "AlNum" `ty` "Char" <== var "Alpha" <|> var "Decimal",
      "Alpha" `ty` "Char" <== var "AlphaLC" <|> var "AlphaUC",
      "AlphaLC" `ty` "Char" <== choice (map ch "qwertyuiopasdfghjklzxcvbnm"),
      "AlphaUC" `ty` "Char" <== choice (map ch "QWERTYUIOPASDFGHJKLZXCVBNM"),
      "Decimal" `ty` "Char" <== choice (map ch "0123456789"),
      "StrLit"
        `ty` "[Char]"
        <== sem
          ( ch '"'
              <+> many
                ( sem (neg (ch '"') <+> neg (ch '\\') <+> anyCh) "Char" "$2"
                    <|> sem (str "\\\\") "Char" "'\\\\'"
                    <|> sem (str "\\\"") "Char" "'\"'"
                    <|> sem (str "\\n") "Char" "'\\n'"
                )
              <+> ch '"'
          )
          "[Char]"
          "$1"
    ]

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
      g' <- reportError $ R.reduceGrammar <$> T.inferg g
      contents <- reportError $ C.gen g'
      output <- reportError $ getArg "output" args'
      writeFile output (show $ contents)
      putStrLn $ "successfully written `" ++ output ++ "`"
