{-# LANGUAGE TypeApplications #-}

module Centjes.Convert.MemoisedPriceGraphSpec (spec) where

import qualified Centjes.Convert.MemoisedPriceGraph as MemoisedPriceGraph
import Centjes.Convert.PriceGraph (PriceGraph)
import qualified Centjes.Convert.PriceGraph as PriceGraph
import Centjes.Convert.PriceGraph.Gen ()
import Centjes.CurrencySymbol
import Centjes.CurrencySymbol.Gen ()
import qualified Money.ConversionRate as ConversionRate
import Test.QuickCheck
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  describe "fromPriceGraph" $
    it "is valid" $
      producesValid (MemoisedPriceGraph.fromPriceGraph @Int @CurrencySymbol)

  describe "lookup" $ do
    it "produces valid values" $
      forAllValid $ \graph ->
        forAllValid $ \from ->
          forAllValid $ \to ->
            shouldBeValid $
              MemoisedPriceGraph.lookup @CurrencySymbol (MemoisedPriceGraph.fromPriceGraph (graph :: PriceGraph Int CurrencySymbol)) from to

    it "produces one for a currency and itself" $
      forAllValid $ \graph ->
        forAllValid $ \c ->
          MemoisedPriceGraph.lookup @CurrencySymbol (MemoisedPriceGraph.fromPriceGraph (graph :: PriceGraph Int CurrencySymbol)) c c
            `shouldBe` Just ConversionRate.oneToOne

    it "cannot convert anything with empty prices" $
      forAllValid $ \from ->
        forAll (genValid `suchThat` (/= from)) $ \to ->
          MemoisedPriceGraph.lookup @CurrencySymbol (MemoisedPriceGraph.fromPriceGraph (PriceGraph.empty @Int)) from to
            `shouldBe` Nothing

    it "can find a single rate in one direction" $
      forAllValid $ \from ->
        forAll (genValid `suchThat` (/= from)) $ \to ->
          forAllValid $ \rate ->
            forAllValid $ \priority -> do
              let graph = PriceGraph.insert @Int @CurrencySymbol from to rate priority PriceGraph.empty
              MemoisedPriceGraph.lookup (MemoisedPriceGraph.fromPriceGraph graph) from to
                `shouldBe` Just rate

    it "can find a single rate in the reverse direction" $
      forAllValid $ \from ->
        forAll (genValid `suchThat` (/= from)) $ \to ->
          forAllValid $ \rate ->
            forAllValid $ \priority -> do
              let graph = PriceGraph.insert @Int @CurrencySymbol from to rate priority PriceGraph.empty
              MemoisedPriceGraph.lookup (MemoisedPriceGraph.fromPriceGraph graph) to from
                `shouldBe` Just (ConversionRate.invert rate)

    it "can find a one-hop rate" $
      forAllValid $ \c1 ->
        forAll (genValid `suchThat` (/= c1)) $ \c2 ->
          forAll (genValid `suchThat` (\c -> c /= c1 && c /= c2)) $ \c3 ->
            forAllValid $ \(r1, p1) ->
              forAllValid $ \(r2, p2) -> do
                let graph =
                      PriceGraph.insert c2 c3 r2 p2 $
                        PriceGraph.insert @Int @CurrencySymbol c1 c2 r1 p1 PriceGraph.empty
                context (ppShow graph) $
                  MemoisedPriceGraph.lookup (MemoisedPriceGraph.fromPriceGraph graph) c1 c3
                    `shouldBe` Just (ConversionRate.compose r1 r2)

    it "can find a zero-hop rate with higher priority even if multiple hops are available" $
      forAllValid $ \c1 ->
        forAll (genValid `suchThat` (/= c1)) $ \c2 ->
          forAll (genValid `suchThat` (\c -> c /= c1 && c /= c2)) $ \c3 ->
            forAllValid $ \r1 ->
              forAllValid $ \p1 ->
                forAllValid $ \r2 ->
                  forAllValid $ \p2 ->
                    forAllValid $ \r3 ->
                      forAll (genValid `suchThat` (>= min p1 p2)) $ \p3 -> do
                        -- C1 -> C2
                        --   \    \
                        --    \    v
                        --     --> C3
                        let graph =
                              PriceGraph.insert c1 c3 r3 p3 $
                                PriceGraph.insert c2 c3 r2 p2 $
                                  PriceGraph.insert @Int @CurrencySymbol c1 c2 r1 p1 PriceGraph.empty
                        context (ppShow graph) $
                          MemoisedPriceGraph.lookup (MemoisedPriceGraph.fromPriceGraph graph) c1 c3
                            `shouldBe` Just r3

    it "can find a multi-hop rate with higher priority even if a zero-hop rate is available" $
      forAllValid $ \c1 ->
        forAll (genValid `suchThat` (/= c1)) $ \c2 ->
          forAll (genValid `suchThat` (\c -> c /= c1 && c /= c2)) $ \c3 ->
            forAllValid $ \r1 ->
              forAllValid $ \p1 ->
                forAllValid $ \r2 ->
                  forAllValid $ \p2 ->
                    forAllValid $ \r3 ->
                      forAll (genValid `suchThat` (< min p1 p2)) $ \p3 -> do
                        -- C1 -> C2
                        --   \    \
                        --    \    v
                        --     --> C3
                        let graph =
                              PriceGraph.insert c1 c3 r3 p3 $
                                PriceGraph.insert c2 c3 r2 p2 $
                                  PriceGraph.insert @Int @CurrencySymbol c1 c2 r1 p1 PriceGraph.empty
                        context (ppShow graph) $
                          MemoisedPriceGraph.lookup (MemoisedPriceGraph.fromPriceGraph graph) c1 c3
                            `shouldBe` Just (ConversionRate.compose r1 r2)

    it "can find a two-hop rate" $
      forAllValid $ \c1 ->
        forAll (genValid `suchThat` (/= c1)) $ \c2 ->
          forAll (genValid `suchThat` (\c -> c /= c1 && c /= c2)) $ \c3 ->
            forAll (genValid `suchThat` (\c -> c /= c1 && c /= c2 && c /= c3)) $ \c4 ->
              forAllValid $ \(r1, p1) ->
                forAllValid $ \(r2, p2) ->
                  forAllValid $ \(r3, p3) -> do
                    let graph =
                          PriceGraph.insert c3 c4 r3 p3 $
                            PriceGraph.insert c2 c3 r2 p2 $
                              PriceGraph.insert @Int @CurrencySymbol c1 c2 r1 p1 PriceGraph.empty
                    MemoisedPriceGraph.lookup (MemoisedPriceGraph.fromPriceGraph graph) c1 c4
                      `shouldBe` Just (ConversionRate.compose r1 (ConversionRate.compose r2 r3))
