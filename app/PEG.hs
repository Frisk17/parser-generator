module PEG (PEG (..)) where

import Data.Text (Text)
import Syntax (Grammar)

data PEG p = PEG
  { grammar :: Grammar p,
    imports :: [Text]
  }

-- data Error p
--   = TypeError (T.TypeError p)
--   | GenError (GenError p)
--
-- instance (Show p) => Show (Error p) where
--   show (TypeError e) = show e
--   show (GenError e) = show e
--
-- liftTypeError :: Either (T.TypeError p) b -> Either (Error p) b
-- liftTypeError = mapLeft TypeError
--
-- liftGenError :: Either (GenError p) b -> Either (Error p) b
-- liftGenError = mapLeft GenError
--
-- gen :: PEG p -> Either (Error p) (Doc ann)
-- gen g = do
--   g' <- liftTypeError $ R.reduceGrammar <$> T.inferg g.grammar
--   code <- liftGenError $ C.gen g'
--   return $ hardvsep (map (("import" <+>) . pretty) g.imports) <> hardline <> code
