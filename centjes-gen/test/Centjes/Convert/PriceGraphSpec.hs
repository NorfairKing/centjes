{-# LANGUAGE TypeApplications #-}

module Centjes.Convert.PriceGraphSpec (spec) where

import Centjes.Convert.PriceGraph (PriceGraph (..))
import qualified Centjes.Convert.PriceGraph as PriceGraph
import Centjes.Convert.PriceGraph.Gen ()
import Centjes.CurrencySymbol
import Centjes.CurrencySymbol.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  genValidSpec @(PriceGraph Int String)
  genValidSpec @(PriceGraph.Direction Int)

  describe "empty" $
    it "is valid" $
      shouldBeValid (PriceGraph.empty @Int @CurrencySymbol)

  describe "insert" $
    it "produces valid values" $
      forAllValid $ \from ->
        forAllValid $ \to ->
          forAllValid $ \rate ->
            forAllValid $ \priority ->
              forAllValid $ \prices ->
                shouldBeValid $ PriceGraph.insert @Int @CurrencySymbol from to rate priority prices
