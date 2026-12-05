{-# LANGUAGE ScopedTypeVariables #-}

module Centjes.Parse.TestUtils where

import Centjes.Location
import Centjes.Module
import Centjes.Parse
import Centjes.Parse.Alex
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Stack
import Path
import Test.Syd

shouldParse ::
  (HasCallStack) =>
  -- [allow:HsNoStringError] The parsers that Happy generates fail with a String.
  (Path Abs Dir -> Path Rel File -> Text -> Either String a) ->
  Path Abs Dir ->
  Path Rel File ->
  Text ->
  IO a
shouldParse parser base fp contents = withFrozenCallStack $
  case parser base fp contents of
    Left err -> do
      expectationFailure $
        unlines $
          concat
            [ [ "Failed to parse:",
                err
              ],
              [ "",
                "tokens:",
                ppShow (scanMany base fp (T.unpack contents))
              ]
            ]
    Right m -> pure m

-- | Parse a module that consists of exactly one declaration.
--
-- The parser only parses whole modules, so tests of a single declaration go
-- through a module.
-- [allow:HsNoStringError] The parsers that Happy generates fail with a String.
parseDeclaration :: Path Abs Dir -> Path Rel File -> Text -> Either String (Declaration SourceSpan)
parseDeclaration base fp contents = do
  m <- parseModule base fp contents
  case (moduleImports m, moduleDeclarations m) of
    ([], [Located _ declaration]) -> Right declaration
    _ -> Left (unlines ["Expected a module of exactly one declaration, but got:", ppShow m])

-- [allow:HsNoStringError] The parsers that Happy generates fail with a String.
parseCurrencyDeclaration :: Path Abs Dir -> Path Rel File -> Text -> Either String (CurrencyDeclaration SourceSpan)
parseCurrencyDeclaration = parseOnlyDeclarationOf declarationsCurrencies

-- [allow:HsNoStringError] The parsers that Happy generates fail with a String.
parseAccountDeclaration :: Path Abs Dir -> Path Rel File -> Text -> Either String (AccountDeclaration SourceSpan)
parseAccountDeclaration = parseOnlyDeclarationOf declarationsAccounts

-- [allow:HsNoStringError] The parsers that Happy generates fail with a String.
parseTagDeclaration :: Path Abs Dir -> Path Rel File -> Text -> Either String (TagDeclaration SourceSpan)
parseTagDeclaration = parseOnlyDeclarationOf declarationsTags

-- [allow:HsNoStringError] The parsers that Happy generates fail with a String.
parsePriceDeclaration :: Path Abs Dir -> Path Rel File -> Text -> Either String (PriceDeclaration SourceSpan)
parsePriceDeclaration = parseOnlyDeclarationOf declarationsPrices

-- [allow:HsNoStringError] The parsers that Happy generates fail with a String.
parseTransaction :: Path Abs Dir -> Path Rel File -> Text -> Either String (Transaction SourceSpan)
parseTransaction = parseOnlyDeclarationOf declarationsTransactions

-- [allow:HsNoStringError] The parsers that Happy generates fail with a String.
parseOnlyDeclarationOf ::
  (Declarations SourceSpan -> [GenLocated SourceSpan a]) ->
  Path Abs Dir ->
  Path Rel File ->
  Text ->
  Either String a
parseOnlyDeclarationOf select base fp contents = do
  m <- parseModule base fp contents
  let declarations = moduleDeclarations m
  case (moduleImports m, declarations, select (splitDeclarations declarations)) of
    ([], [_], [Located _ a]) -> Right a
    _ -> Left (unlines ["Expected a module of exactly one declaration of the right kind, but got:", ppShow m])
