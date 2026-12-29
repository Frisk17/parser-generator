module Codegen (Error, gen) where

import Control.Monad.Except (ExceptT, MonadError (throwError), runExceptT)
import Control.Monad.State.Lazy (State, get, put, runState)
import Control.Monad.Trans (lift)
import Data.Either.Extra (mapLeft)
import Data.Foldable
import qualified Data.Map as M
import Data.Sequence ((><))
import qualified Data.Sequence as S
import qualified Data.Text as T
import Data.Text.Read (decimal)
import Data.Tuple.Extra (fst3, snd3, thd3)
import Expr (Name (..), Value)
import PEG (PEG (..))
import Prettyprinter
import qualified Reduce as R
import Syntax as S
import Typecheck as TC

hardvsep :: [Doc ann] -> Doc ann
hardvsep [] = ""
hardvsep [d] = d
hardvsep (d : ds) = d <> hardline <> hardvsep ds

data GenState
  = GenState
  { count :: Int
  }

type NameM = State GenState

newUCName :: NameM Name
newUCName = do
  state <- get
  let i = state.count
  put $ state {count = i + 1}
  return $ Str $ "Temp" <> (T.pack $ show i)

newLCName :: NameM Name
newLCName = do
  state <- get
  let i = state.count
  put $ state {count = i + 1}
  return $ Str $ "temp" <> (T.pack $ show i)

newLCNames :: NameM [Name]
newLCNames = liftA2 (:) newLCName newLCNames

nameLocal :: R.Grammar p -> NameM (R.Grammar p)
nameLocal (R.Grammar g) = do
  let localName =
        find
          ( \n -> case n of
              Str _ -> False
              Local _ -> True
          )
          (fst `map` M.assocs g)
  case localName of
    Just n -> do
      n' <- newUCName
      nameLocal $ R.renameG n n' (R.Grammar g)
    Nothing ->
      return $ R.Grammar g

ppData :: Doc ann -> [Doc ann] -> Doc ann -> Doc ann
ppData n [] e =
  group $
    "data" <> hang (-2) (" " <> n <> line <> "=" <+> e)
ppData n as e =
  group $
    "data" <> hang (-2) (" " <> n <+> hsep as <> line <> "=" <+> e)

ppDeriving :: [Doc ann] -> Doc ann
ppDeriving cs = "deriving" <+> tupled cs

ppDataDeriving :: Doc ann -> [Doc ann] -> Doc ann -> [Doc ann] -> Doc ann
ppDataDeriving n [] e cs =
  group $
    "data" <> hang (-2) (" " <> n <> line <> "=" <+> e <> line <> ppDeriving cs)
ppDataDeriving n as e cs =
  group $
    "data" <> hang (-2) (" " <> n <+> hsep as <> line <> "=" <+> e <> line <> ppDeriving cs)

ppADT :: [(Doc ann, [Doc ann])] -> Doc ann
ppADT [] = ""
ppADT ((c, args) : rest) = vsep (foldl' (<+>) c args : helper rest)
  where
    helper xs = map (\(c', args') -> foldl' (<+>) ("|" <+> c') args') xs

sepWith :: Doc ann -> [Doc ann] -> Doc ann
sepWith _ [] = ""
sepWith s ds = align $ vsep $ map (<> s) ds' ++ [d]
  where
    ds' = take (length ds - 1) ds
    d = last ds

ppRecord :: Doc ann -> [(Doc ann, Doc ann)] -> Doc ann
ppRecord c ds = c <> line <> "{" <+> helper <> line <> "}"
  where
    helper = sepWith "," $ map (\(name, ty) -> name <+> "::" <+> ty) ds

ppArrow :: Doc ann -> Doc ann -> Doc ann
ppArrow t0 t1 = t0 <+> "->" <+> t1

infixr 5 `ppArrow`

ppNewtype :: Doc ann -> [Doc ann] -> Doc ann -> Doc ann
ppNewtype n [] e = group $ "newtype" <> hang (-5) (" " <> n <> line <> "=" <+> n <+> e <> line)
ppNewtype n as e = group $ "newtype" <> hang (-5) (" " <> n <+> hsep as <> line <> "=" <+> n <+> e <> line)

ppDecl :: Doc ann -> Doc ann -> Doc ann
ppDecl n t = n <+> "::" <+> t

ppDef :: Doc ann -> [Doc ann] -> Doc ann -> Doc ann
ppDef n [] e = nest 2 $ n <+> "=" <> line <> e
ppDef n args e = nest 2 $ n <+> hsep args <+> "=" <> line <> e

ppDoDef :: Doc ann -> Doc ann -> Doc ann
ppDoDef n e = group $ nest 2 $ n <+> "<-" <> line <> e

ppInstance :: Doc ann -> [Doc ann] -> [Doc ann] -> Doc ann
ppInstance c ts ds = nest 2 $ "instance" <+> c <+> hsep ts <+> "where" <> line <> vsep ds

ppLet :: Doc ann -> Doc ann -> Doc ann -> Doc ann
ppLet x e0 e1 = group $ nest 1 $ "let" <+> x <+> "=" <> line <> e0 <> line <> "in" <+> e1

ppLets :: [(Doc ann, Doc ann)] -> Doc ann -> Doc ann
ppLets ds e = nest 1 $ "let" <+> (align $ hardvsep ds') <> line <> "in" <+> e
  where
    ds' = map (\(x, e') -> x <+> "=" <+> e') ds

ppDoLet :: Doc ann -> Doc ann -> Doc ann
ppDoLet x e = "let" <+> x <+> align ("=" <> line <> e)

ppCase :: Doc ann -> [(Doc ann, Doc ann)] -> Doc ann
ppCase e ds =
  nest 2 $
    "case"
      <+> e
      <+> "of"
      <> line
      <> hardvsep (map (\(p, e') -> group $ nest 2 $ p <+> "->" <> line <> e') ds)

ppLambda :: [Doc ann] -> Doc ann -> Doc ann
ppLambda xs body = group $ nest 2 $ "\\" <> hsep xs <+> "->" <> line <> body

ppDo :: Doc ann -> Doc ann
ppDo e = nest 2 $ "do" <> line <> e

ppIf :: Doc ann -> Doc ann -> Doc ann -> Doc ann
ppIf cond e0 e1 =
  group $
    nest 2 $
      "if"
        <+> cond
        <> line
        <> nest 2 ("then" <> line <> e0)
        <> line
        <> nest 2 ("else" <> line <> e1)

ppWhere :: Doc ann -> Doc ann
ppWhere d = nest 2 $ "where" <> hardline <> d

genDerives :: R.Grammar p -> Doc ann
genDerives (R.Grammar g) =
  ppDataDeriving
    "Derives"
    []
    (ppRecord "Derives" $ zip fields types)
    ["Show", "Eq"]
  where
    fields = map ("d" <>) $ "Char" : map (pretty . fst) (M.assocs g)
    types = map ("Result" <+>) $ "Char" : map (pretty . R.typeOf . snd) (M.assocs g)

genResult :: Doc ann
genResult =
  ppDataDeriving
    "Result"
    ["a"]
    (ppADT [("Ok", ["a", "Derives"]), ("Err", ["String"])])
    ["Show", "Eq"]

genParser :: Doc ann
genParser = ppNewtype "Parser" ["a"] $ parens $ ppArrow "Derives" "Result a"

genFunctor :: Doc ann
genFunctor =
  ppInstance
    "Functor"
    ["Parser"]
    [ ppDef "fmap" ["f", parens "Parser p"] $
        "Parser"
          <+> "$"
          <+> ppLambda
            ["d"]
            ( ppCase
                ("p" <+> "d")
                [ ("Ok" <+> "x" <+> "d'", "Ok" <+> parens ("f" <+> "x") <+> "d'"),
                  ("Err" <+> "e", "Err" <+> "e")
                ]
            )
    ]

genApplicative :: Doc ann
genApplicative =
  ppInstance
    "Applicative"
    ["Parser"]
    [ ppDef "pure" ["x"] $ "Parser" <+> "$" <+> ppLambda ["d"] ("Ok" <+> "x" <+> "d"),
      ppDef "(<*>)" [parens ("Parser" <+> "pf"), parens ("Parser" <+> "p")] $
        "Parser"
          <+> "$"
          <+> ppLambda
            ["d"]
            ( ppCase
                ("pf" <+> "d")
                [ ( "Ok" <+> "f" <+> "d'",
                    ppCase
                      ("p" <+> "d'")
                      [ ("Ok" <+> "x" <+> "d''", "Ok" <+> parens ("f" <+> "x") <+> "d''"),
                        ("Err" <+> "e", "Err" <+> "e")
                      ]
                  ),
                  ("Err" <+> "e", "Err" <+> "e")
                ]
            )
    ]

genMonad :: Doc ann
genMonad =
  ppInstance
    "Monad"
    ["Parser"]
    [ ppDef "(>>=)" [parens ("Parser" <+> "p"), "andThen"] $
        "Parser"
          <+> "$"
          <+> ppLambda
            ["d"]
            ( ppCase
                ("p" <+> "d")
                [ ( "Ok" <+> "x" <+> "d'",
                    ppLet
                      (parens ("Parser" <+> "p'"))
                      ("andThen" <+> "x")
                      ("p'" <+> "d'")
                  ),
                  ("Err" <+> "e", "Err" <+> "e")
                ]
            )
    ]

genMonadError :: Doc ann
genMonadError =
  ppInstance
    "MonadError"
    ["String", "Parser"]
    [ ppDef "throwError" ["e"] ("Parser" <+> "$" <+> ppLambda ["_"] ("Err" <+> "e")),
      ppDef
        "catchError"
        [parens ("Parser" <+> "p"), "handler"]
        ( "Parser"
            <+> "$"
            <+> ppLambda
              ["d"]
              ( ppCase
                  ("p" <+> "d")
                  [ ("Ok" <+> "x" <+> "d'", "Ok" <+> "x" <+> "d'"),
                    ("Err" <+> "e", ppLet ("Parser" <+> "p'") ("handler" <+> "e") ("p'" <+> "d"))
                  ]
              )
        )
    ]

genAlternative :: Doc ann
genAlternative =
  ppInstance
    "Alternative"
    ["Parser"]
    [ ppDef "(<|>)" ["p0", "p1"] ("p0" <+> "`catchError`" <+> (ppLambda ["_"] "p1")),
      ppDef "empty" [] ("throwError" <+> "\"unexpected error\"")
    ]

genMonadPlus :: Doc ann
genMonadPlus =
  ppInstance
    "MonadPlus"
    ["Parser"]
    []

genImports :: Doc ann
genImports =
  "import"
    <+> "Control.Applicative"
    <> hardline
    <> "import"
    <+> "Control.Monad"
    <> hardline
    <> "import"
    <+> "Control.Monad.Error.Class (MonadError, catchError, throwError)"
    <> hardline

genGuardError :: Doc ann
genGuardError =
  ppDecl
    "guardError"
    ("Parser a" `ppArrow` (parens $ "a" `ppArrow` "Bool") `ppArrow` (parens $ "a" `ppArrow` "String") `ppArrow` "Parser a")
    <> hardline
    <> ppDef
      "guardError"
      ["p", "c", "e"]
      ( ppDo
          ( ("x" <+> "<-" <+> "p")
              <> hardline
              <> ppIf ("c" <+> "x") ("return" <+> "x") ("throwError" <+> "$" <+> "e" <+> "x")
          )
      )

genPChar :: Doc ann
genPChar =
  ppDecl "pChar" ("Parser" <+> "Char")
    <> hardline
    <> ppDef "pChar" [] ("Parser" <+> "dChar")

genPString :: Doc ann
genPString =
  ppDecl "pString" ("String" `ppArrow` "Parser" <+> "String")
    <> hardline
    <> ppDef
      "pString"
      ["s"]
      (ppDo $ hardvsep [ppDoDef "_" ("mapM" <+> "pChar'" <+> "s"), "return" <+> "s"])

genPChar' :: Doc ann
genPChar' =
  ppDecl "pChar'" ("Char" `ppArrow` ("Parser" <+> "()"))
    <> hardline
    <> ppDef
      "pChar'"
      ["c"]
      ( ppDo
          ( ( "_"
                <+> "<-"
                <+> "guardError"
                <+> "pChar"
                <+> parens ("c" <+> "==")
                <+> parens
                  ( ppLambda
                      ["c'"]
                      ( "\"expected"
                          <+> "'\""
                          <+> "++"
                          <+> "[c]"
                          <+> "++"
                          <+> "\"'"
                          <+> "got"
                          <+> "'\""
                          <+> "++"
                          <+> "[c']"
                          <+> "++"
                          <+> "\"'\""
                      )
                  )
            )
              <> hardline
              <> ("return" <+> "()")
          )
      )

data GenError p = NotFound Int p
  deriving (Eq, Show)

type EnvM p = ExceptT (GenError p) NameM

subst :: p -> S.Seq Name -> Value -> EnvM p (Doc ann)
subst pos env v = do
  case T.uncons v of
    Just (c, v') | c == '$' -> do
      let x = decimal v'
      case x of
        Right (y, v'') -> do
          case S.lookup y env of
            Just name -> do
              r' <- subst pos env v''
              return $ (pretty $ name) <> r'
            Nothing -> throwError $ NotFound y pos
        Left _ -> do
          r' <- subst pos env v'
          return $ (pretty [c]) <> r'
    Just (c, v') | otherwise -> do
      r' <- subst pos env v'
      return $ (pretty $ [c]) <> r'
    Nothing -> return $ pretty $ v

escapeChar :: Char -> Doc ann
escapeChar '\0' = "\\0"
escapeChar '\a' = "\\a"
escapeChar '\b' = "\\b"
escapeChar '\f' = "\\f"
escapeChar '\n' = "\\n"
escapeChar '\r' = "\\r"
escapeChar '\t' = "\\t"
escapeChar '\v' = "\\v"
escapeChar '\\' = "\\\\"
escapeChar '\'' = "\\'"
escapeChar '\"' = "\\\""
escapeChar c' = pretty [c']

genP :: R.Grammar p -> EnvM p (Doc ann)
genP (R.Grammar g) = hardvsep <$> mapM genCode (M.assocs g)
  where
    genCode :: (Name, R.RExpr p) -> EnvM p (Doc ann)
    genCode (n, e) = do
      let name = "p" <> pretty n
      let ty = "Parser" <+> (pretty $ R.typeOf e)
      let decl = ppDecl name ty
      (t, _, code) <- genExpr e
      let def = ppDef name [] (pretty t)
      return $ hardvsep [decl, def] <> nest 2 (hardline <> ppWhere code)
    genExpr :: R.RExpr p -> EnvM p (Name, S.Seq Name, Doc ann)
    genExpr (R.Var _ n _) = do
      temp <- lift newLCName
      return $ (temp, S.singleton temp, ppDef (pretty temp) [] ("Parser" <+> "d" <> (pretty n)))
    genExpr (R.Empty _ _) = do
      temp <- lift newLCName
      return $ (temp, S.singleton temp, ppDef (pretty temp) [] ("return" <+> "()"))
    genExpr (R.AnyChar _ _) = do
      temp <- lift newLCName
      return $ (temp, S.singleton temp, ppDef (pretty temp) [] ("pChar"))
    genExpr (R.String _ s _) = do
      let s' = foldl' (<>) "" [escapeChar c | c <- s]
      temp <- lift newLCName
      return $
        ( temp,
          S.singleton temp,
          ppDef
            (pretty temp)
            []
            ("pString" <+> dquotes (pretty s'))
        )
    genExpr (R.Char _ c _) = do
      temp <- lift newLCName
      let c' = escapeChar c
      let code =
            "pChar'"
              <+> squotes c'
              <> hardline
              <> "return"
              <+> squotes c'
      return $ (temp, S.singleton temp, ppDef (pretty temp) [] (ppDo code))
    genExpr (R.Concat _ es _) = do
      triples <- mapM genExpr es
      let ts = map fst3 triples
      let envs = map snd3 triples
      let codes = map thd3 triples
      ts' <- lift $ mapM (const newLCName) ts
      let codes' = zipWith (\t t' -> ppDoDef (pretty t') (pretty t)) ts ts'
      temp <- lift newLCName
      return $
        ( temp,
          foldl' (><) S.empty envs,
          hardvsep codes
            <> hardline
            <> ppDef
              (pretty temp)
              []
              ( ppDo
                  ( hardvsep codes'
                      <> hardline
                      <> ( "return"
                             <+> "$"
                             <+> (nest 2 $ tupled $ map pretty ts')
                         )
                  )
              )
        )
    genExpr (R.Choice _ es _) = do
      triples <- mapM genExpr es
      let ts = map fst3 triples
      let codes = map thd3 triples
      temp <- lift newLCName
      return $
        ( temp,
          S.singleton temp,
          hardvsep codes
            <> hardline
            <> ppDef
              (pretty temp)
              []
              (nest 2 $ encloseSep "" "" " <|> " (map pretty ts))
        )
    genExpr (R.And _ e _) = do
      (name, _, code) <- genExpr e
      temp <- lift newLCName
      let code' = ppDef (pretty temp) [] ("parse''And" <+> (pretty name))
      return $ (temp, S.singleton temp, code <> hardline <> code')
    genExpr (R.Not _ e _) = do
      (name, _, code) <- genExpr e
      temp <- lift newLCName
      let code' = ppDef (pretty temp) [] ("parse''Not" <+> (pretty name))
      return $ (temp, S.singleton temp, code <> hardline <> code')
    genExpr (R.Sem e _ v pos) = do
      (_, env, code) <- genExpr e
      ts' <- lift $ mapM (const newLCName) env
      let code' = S.zipWith (\t t' -> ppDoDef (pretty $ t') (pretty $ t)) env ts'
      expr <- subst pos ts' v
      temp <- lift newLCName
      return $
        ( temp,
          S.singleton temp,
          code
            <> hardline
            <> ppDef
              (pretty $ temp)
              []
              ( ppDo $
                  hardvsep (S.toList code')
                    <> hardline
                    <> "return"
                    <+> "$"
                    <+> expr
              )
        )
    genExpr _ = undefined

genRunParser :: Doc ann
genRunParser =
  ppDecl "runParser" (("Parser" <+> "a") `ppArrow` "Derives" `ppArrow` ("Result" <+> "a"))
    <> hardline
    <> ppDef "runParser" [parens $ "Parser" <+> "p", "d"] ("p" <+> "d")

genParse' :: R.Grammar p -> Doc ann
genParse' (R.Grammar g) =
  let decl = ppDecl "parse'" ("String" `ppArrow` "Derives")
      def = ppDef "parse'" ["s"] "d"
      names = map pretty $ M.keys g
      dDef = ppDef "d" [] ("Derives" <+> "parse'Char" <+> hsep (map ("parse'" <>) names))
      charDef =
        ppDef
          "parse'Char"
          []
          ( ppCase
              "s"
              [ (brackets "", "Err" <+> dquotes "unexpected EOF"),
                ("c" <+> ":" <+> "s'", "Ok" <+> "c" <+> parens ("parse'" <+> "s'"))
              ]
          )
      parseDefs = map (\n -> ppDef ("parse'" <> n) [] ("runParser" <+> ("p" <> n) <+> "d")) names
   in decl
        <> hardline
        <> def
        <> nest
          2
          ( hardline
              <> ppWhere
                ( dDef
                    <> hardline
                    <> charDef
                    <> hardline
                    <> hardvsep parseDefs
                )
          )

genParse :: R.Grammar p -> Doc ann
genParse (R.Grammar g) =
  hardvsep decls
    <> hardline
    <> hardvsep defs
  where
    pairs = map (\(n, e) -> (pretty n, e)) $ M.assocs g
    names = map fst pairs
    decls = map (\(n, e) -> ppDecl ("parse" <> n) ("String" `ppArrow` ("Either" <+> "String" <+> (pretty $ R.typeOf e)))) pairs
    genDef n =
      ppDef
        ("parse" <> n)
        ["s"]
        ( ppCase
            ("d" <> n <+> "$" <+> "parse'" <+> "s")
            [ ("Ok" <+> "e" <+> "_", "Right" <+> "e"),
              ("Err" <+> "e", "Left" <+> "e")
            ]
        )
    defs = map genDef names

genParseAnd :: Doc ann
genParseAnd =
  let decl = ppDecl "parse''And" (("Parser" <+> "a") `ppArrow` ("Parser" <+> "a"))
      def =
        ppDef "parse''And" [parens $ "Parser" <+> "p"] $
          "Parser"
            <+> "$"
            <+> ppLambda
              ["d"]
              ( ppCase
                  ("p" <+> "d")
                  [ ("Ok" <+> "x" <+> "d'", "Ok" <+> "x" <+> "d"),
                    ("Err" <+> "e", "Err" <+> "e")
                  ]
              )
   in decl
        <> hardline
        <> def

genParseNot :: Doc ann
genParseNot =
  let decl = ppDecl "parse''Not" (("Parser" <+> "a") `ppArrow` ("Parser" <+> "()"))
      def =
        ppDef "parse''Not" [parens $ "Parser" <+> "p"] $
          "Parser"
            <+> "$"
            <+> ppLambda
              ["d"]
              ( ppCase
                  ("p" <+> "d")
                  [ ("Ok" <+> "x" <+> "d'", "Err" <+> dquotes "unexpected error"),
                    ("Err" <+> "e", "Ok" <+> "()" <+> "d")
                  ]
              )
   in decl
        <> hardline
        <> def

genImports' :: [T.Text] -> Doc ann
genImports' imports = hardvsep $ map (("import" <+>) . pretty) imports

genM :: R.Grammar p -> [T.Text] -> EnvM p (Doc ann)
genM g imports = do
  g' <- lift $ nameLocal g
  pCode <- genP g'
  return $
    genImports
      <> genImports' imports
      <> hardline
      <> hardline
      <> genResult
      <> hardline
      <> hardline
      <> genDerives g'
      <> hardline
      <> hardline
      <> genParser
      <> hardline
      <> hardline
      <> genFunctor
      <> hardline
      <> hardline
      <> genApplicative
      <> hardline
      <> hardline
      <> genMonad
      <> hardline
      <> hardline
      <> genMonadError
      <> hardline
      <> hardline
      <> genAlternative
      <> hardline
      <> hardline
      <> genMonadPlus
      <> hardline
      <> genGuardError
      <> hardline
      <> hardline
      <> genParseAnd
      <> hardline
      <> hardline
      <> genParseNot
      <> hardline
      <> hardline
      <> genPChar
      <> hardline
      <> hardline
      <> genPChar'
      <> hardline
      <> hardline
      <> genPString
      <> hardline
      <> hardline
      <> pCode
      <> hardline
      <> hardline
      <> genRunParser
      <> hardline
      <> hardline
      <> genParse' g'
      <> hardline
      <> hardline
      <> genParse g'
      <> hardline

data Error p
  = GenError (GenError p)
  | TypeError (TC.TypeError p)
  deriving (Show, Eq)

liftTypeError :: Either (TC.TypeError p) b -> Either (Error p) b
liftTypeError = mapLeft TypeError

liftGenError :: Either (GenError p) b -> Either (Error p) b
liftGenError = mapLeft GenError

-- TODO: check what the biggest `Temp#` is to determine what state to start at
gen :: PEG p -> Either (Error p) (Doc ann)
gen peg = do
  let g = R.reduceGrammar <$> (liftTypeError $ TC.inferg $ S.reduceG peg.grammar)
  let imports = peg.imports
  result <- (liftGenError . fst . flip runState GenState {count = 0}) <$> runExceptT <$> flip genM imports <$> g
  result
