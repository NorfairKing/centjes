{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Centjes.Report.EvaluatedLedger
  ( EvaluatedLedger (..),
    EvaluatedEntry (..),
    EvaluatedTransaction (..),
    EvaluatedPosting (..),
    EvaluatedPrice (..),
    EvaluatedLedgerError (..),
    produceEvaluatedLedger,
    checkEvaluatedLedgerAssertions,
    produceBalanceReportFromEvaluatedLedger,
  )
where

import qualified Centjes.AccountName as AccountName
import Centjes.AccountType as AccountType
import Centjes.Convert
import Centjes.Convert.MemoisedPriceGraph (MemoisedPriceGraph)
import qualified Centjes.Convert.MemoisedPriceGraph as MemoisedPriceGraph
import Centjes.Convert.PriceGraph (PriceGraph)
import qualified Centjes.Convert.PriceGraph as PriceGraph
import Centjes.CurrencySymbol as CurrencySymbol
import Centjes.Filter (Filter)
import Centjes.Ledger
import Centjes.Location
import Centjes.Report.Balance (AccountBalances, BalanceError (..), BalanceReport (..), balanceTransaction, convertAccountBalances, fillAccountBalances, filterAccountBalances)
import qualified Centjes.Timestamp as Timestamp
import Centjes.Validation
import Data.Foldable (traverse_)
import Data.List (intercalate)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe
import qualified Data.Text as T
import Data.Time
import Data.Validity hiding (Validation (..))
import Data.Vector (Vector)
import qualified Data.Vector as V
import Error.Diagnose
import GHC.Generics (Generic)
import qualified Money.Account as Account
import qualified Money.Account as Money (Account)
import qualified Money.MultiAccount as Money (MultiAccount)
import qualified Money.MultiAccount as MultiAccount

data EvaluatedLedger ann = EvaluatedLedger
  { evaluatedLedgerSource :: !(Ledger ann),
    evaluatedLedgerEntries :: !(Vector (EvaluatedEntry ann))
  }

data EvaluatedEntry ann
  = EvaluatedEntryTransaction !(EvaluatedTransaction ann)
  | EvaluatedEntryPrice !(EvaluatedPrice ann)

data EvaluatedTransaction ann = EvaluatedTransaction
  { evaluatedTransactionLocated :: !(GenLocated ann (Transaction ann)),
    evaluatedTransactionPostings :: !(Vector (EvaluatedPosting ann)),
    -- | Cumulative account balances (all accounts) including virtual postings,
    -- right after this transaction has been incorporated
    evaluatedTransactionBalancesWithVirtual :: !(AccountBalances ann),
    -- | Cumulative account balances (all accounts) excluding virtual postings,
    -- right after this transaction has been incorporated
    evaluatedTransactionBalancesWithoutVirtual :: !(AccountBalances ann),
    -- | The cumulative price graph at the time of this transaction
    evaluatedTransactionPriceGraph :: !(MemoisedPriceGraph (Currency ann))
  }

data EvaluatedPosting ann = EvaluatedPosting
  { evaluatedPostingLocated :: !(GenLocated ann (Posting ann)),
    -- | The posting amount (for this posting alone)
    evaluatedPostingAmount :: !(Money.MultiAccount (Currency ann)),
    -- | Cumulative account balances (all accounts) including virtual postings,
    -- right after this posting has been incorporated
    evaluatedPostingBalancesWithVirtual :: !(AccountBalances ann),
    -- | Cumulative account balances (all accounts) excluding virtual postings,
    -- right after this posting has been incorporated
    evaluatedPostingBalancesWithoutVirtual :: !(AccountBalances ann),
    -- | The cumulative price graph at the time of this posting
    evaluatedPostingPriceGraph :: !(MemoisedPriceGraph (Currency ann))
  }

data EvaluatedPrice ann = EvaluatedPrice
  { evaluatedPriceLocated :: !(GenLocated ann (Price ann)),
    -- | The cumulative account balances at this point (unchanged from
    -- the previous entry, since a price doesn't affect balances)
    evaluatedPriceBalancesWithVirtual :: !(AccountBalances ann),
    evaluatedPriceBalancesWithoutVirtual :: !(AccountBalances ann),
    -- | The cumulative price graph right after this price declaration
    evaluatedPricePriceGraph :: !(MemoisedPriceGraph (Currency ann))
  }

data EvaluatedLedgerError ann
  = -- | Error from per-transaction validation (balancing, cost conversion, ratios)
    EvaluatedLedgerErrorBalanceError !(BalanceError ann)
  | -- | Could not add transaction to running total balance
    -- [tag:EVAL_RUNNING_BALANCE]
    EvaluatedLedgerErrorCouldNotAddTransaction !ann !AccountName !(Money.MultiAccount (Currency ann)) !(Money.MultiAccount (Currency ann))
  | -- | Could not add posting to account balances
    -- [tag:EVAL_ACCOUNT_TOTAL]
    EvaluatedLedgerErrorCouldNotAddPostings !ann !AccountName !ann !(Money.MultiAccount (Currency ann)) !(Currency ann) !Money.Account
  | -- | Undeclared account encountered during assertion
    -- [tag:EVAL_UNDECLARED_ACCOUNT]
    EvaluatedLedgerErrorUndeclaredAccount !ann !AccountName
  | -- | Account type assertion failure
    -- [tag:EVAL_ACCOUNT_TYPE_ASSERTION]
    EvaluatedLedgerErrorAccountTypeAssertion !ann !ann !AccountType !(Money.MultiAccount (Currency ann))
  | -- | Explicit assertion failure
    -- [tag:EVAL_ASSERTION]
    EvaluatedLedgerErrorAssertion !ann !(GenLocated ann (Assertion ann)) !(Money.MultiAccount (Currency ann)) !(Maybe Money.Account)
  deriving stock (Show, Generic)

instance (Validity ann, Show ann, Ord ann) => Validity (EvaluatedLedgerError ann)

instance ToReport (EvaluatedLedgerError SourceSpan) where
  toReport = \case
    EvaluatedLedgerErrorBalanceError be -> toReport be
    -- [tag:EVAL_RUNNING_BALANCE] At least one test per error: test_resources/balance/error/EVAL_RUNNING_BALANCE.cent
    EvaluatedLedgerErrorCouldNotAddTransaction s an subtotal current ->
      Err
        (Just "EVAL_RUNNING_BALANCE")
        "Could not add transaction to the running total balance"
        [ (toDiagnosePosition s, Where "While trying to incorporate this transaction into the running balance"),
          (toDiagnosePosition s, This "Could not add the balance of this transaction to the running total."),
          ( toDiagnosePosition s,
            Where
              ( unlines' $
                  concat
                    [ [unwords ["Account: ", AccountName.toString an]],
                      ["Running total:"],
                      multiAccountLines subtotal,
                      ["Balance to add:"],
                      multiAccountLines current
                    ]
              )
          )
        ]
        []
    -- [tag:EVAL_ACCOUNT_TOTAL] At least one test per error: test_resources/balance/error/EVAL_ACCOUNT_TOTAL.cent
    EvaluatedLedgerErrorCouldNotAddPostings st an sp runningTotal c a ->
      Err
        (Just "EVAL_ACCOUNT_TOTAL")
        "Could not add postings to compute the total amount"
        [ (toDiagnosePosition st, Where "While trying to balance this transaction"),
          (toDiagnosePosition st, This "Could not add these amounts together because the result would become too big:"),
          ( toDiagnosePosition st,
            Where $
              unlines' $
                concat
                  [ [unwords ["Account: ", AccountName.toString an]],
                    ["Running total:"],
                    multiAccountLines runningTotal
                  ]
          ),
          (toDiagnosePosition sp, Where "while trying to incorporate this posting"),
          ( toDiagnosePosition sp,
            Where $
              unlines'
                ["Amount to add:", accountLine c a]
          )
        ]
        []
    -- [tag:EVAL_UNDECLARED_ACCOUNT] Internal error, should never trigger past compilation
    EvaluatedLedgerErrorUndeclaredAccount s an ->
      Err
        (Just "EVAL_UNDECLARED_ACCOUNT")
        (unwords ["This account has not been declared:", AccountName.toString an])
        [(toDiagnosePosition s, Where "While trying to balance this transaction")]
        [Note "This is an internal exception and should never trigger past compilation"]
    -- [tag:EVAL_ACCOUNT_TYPE_ASSERTION] At least one test per error: test_resources/balance/error/EVAL_ACCOUNT_TYPE_ASSERTION.cent
    EvaluatedLedgerErrorAccountTypeAssertion s adl at bal ->
      Err
        (Just "EVAL_ACCOUNT_TYPE_ASSERTION")
        "Balance of an account did not match its type"
        [ (toDiagnosePosition s, Where "While trying to balance this transaction"),
          ( toDiagnosePosition adl,
            Where $
              unlines'
                [ unwords ["Based on this account and the account type", AccountType.toString at <> ", "],
                  unwords
                    [ "Which implies that the balance must be",
                      case at of
                        AccountTypeAssets -> "positive"
                        AccountTypeLiabilities -> "negative"
                        AccountTypeEquity -> "negative"
                        AccountTypeExpenses -> "positive"
                        AccountTypeIncome -> "negative"
                        AccountTypeOther -> "any number" -- Unused
                    ]
                ]
          ),
          (toDiagnosePosition s, This $ unlines' ("The balance was" : multiAccountLines bal))
        ]
        []
    -- [tag:EVAL_ASSERTION] At least one test per error: test_resources/balance/error/EVAL_ASSERTION.cent, EVAL_ASSERTION-wrong-currency.cent
    EvaluatedLedgerErrorAssertion s (Located al (AssertionEquals _ (Located _ asserted) (Located _ c))) actual mDifference ->
      Err
        (Just "EVAL_ASSERTION")
        "Assertion failure"
        ( concat
            [ [ (toDiagnosePosition s, Where "While trying to balance this transaction"),
                (toDiagnosePosition al, This "This assertion failed"),
                ( toDiagnosePosition s,
                  Where $
                    unlines' $
                      concat $
                        [ ["Calculated:"],
                          multiAccountLines actual,
                          ["Asserted:", accountLine c asserted]
                        ]
                          ++ ( [ [ "Difference (calculated - asserted):",
                                   accountLine c difference
                                 ]
                               | difference <- maybeToList mDifference
                               ]
                             )
                )
              ],
              [ ( toDiagnosePosition s,
                  Maybe $
                    unlines'
                      [ "The actual balance has no amount in the asserted currency.",
                        "Maybe there is a mistake with the currency?"
                      ]
                )
              | not (M.member c (MultiAccount.unMultiAccount actual))
              ]
            ]
        )
        []

-- | Produce an evaluated ledger from a compiled ledger.
--
-- Transactions are processed in file order (matching the compiled ledger),
-- with price declarations interleaved before the first transaction whose day
-- is >= the price's day. This ensures:
-- 1. Account balances accumulate in file order (matching assertion behavior)
-- 2. Price graphs are cumulative by day (a same-day price is available for
--    same-day transactions)
produceEvaluatedLedger ::
  forall ann.
  (Ord ann) =>
  Ledger ann ->
  Validation (EvaluatedLedgerError ann) (EvaluatedLedger ann)
produceEvaluatedLedger ledger = do
  let transactions = ledgerTransactions ledger
  let prices = ledgerPrices ledger

  -- Validate all transactions (get both assertion balances and with-virtual balances)
  validatedTransactions <-
    mapValidationFailure EvaluatedLedgerErrorBalanceError $
      V.mapM (\t -> (,) t <$> balanceTransaction True t) transactions

  -- Interleave prices into the transaction stream.
  -- Transactions are kept in file order; prices are inserted before the first
  -- transaction whose day is >= the price's day.
  let mergedEntries = mergeEntries validatedTransactions prices

  -- Process entries to build cumulative state
  processEntries ledger mergedEntries

-- | Check account type assertions and explicit assertions on an evaluated ledger.
--
-- This is separated from 'produceEvaluatedLedger' so that reports which don't
-- need assertion checking (e.g. register) can produce the evaluated ledger
-- without failing on assertion violations.
checkEvaluatedLedgerAssertions ::
  (Ord ann) =>
  EvaluatedLedger ann ->
  Validation (EvaluatedLedgerError ann) ()
checkEvaluatedLedgerAssertions evaluatedLedger =
  let ledger = evaluatedLedgerSource evaluatedLedger
      accounts = ledgerAccounts ledger
   in V.mapM_ (checkEntryAssertions accounts) (evaluatedLedgerEntries evaluatedLedger)

checkEntryAssertions ::
  (Ord ann) =>
  Map AccountName (GenLocated ann (Account ann)) ->
  EvaluatedEntry ann ->
  Validation (EvaluatedLedgerError ann) ()
checkEntryAssertions _ (EvaluatedEntryPrice _) = pure ()
checkEntryAssertions accounts (EvaluatedEntryTransaction evaluatedTransaction) = do
  let Located tl t = evaluatedTransactionLocated evaluatedTransaction
      balancesWithoutVirtual = evaluatedTransactionBalancesWithoutVirtual evaluatedTransaction
  checkAccountTypeAssertions accounts tl balancesWithoutVirtual
  traverse_ (checkAssertion tl balancesWithoutVirtual) (transactionAssertions t)

-- | An intermediate merged entry before evaluation
data MergedEntry ann
  = MergedTransaction
      !(GenLocated ann (Transaction ann))
      -- | (forAssertions/withoutVirtual, forUserWithVirtual)
      !(GenLocated ann (AccountBalances ann), GenLocated ann (AccountBalances ann))
  | MergedPrice !(GenLocated ann (Price ann))

-- | Interleave prices into the transaction stream.
--
-- Transactions are kept in their original (file) order. Prices are sorted
-- by day and inserted before the first transaction whose day is >= the
-- price's day. This means a price declared on a given day is available
-- for all transactions on that day, regardless of file order.
mergeEntries ::
  forall ann.
  Vector
    ( GenLocated ann (Transaction ann),
      (GenLocated ann (AccountBalances ann), GenLocated ann (AccountBalances ann))
    ) ->
  Vector (GenLocated ann (Price ann)) ->
  [MergedEntry ann]
mergeEntries transactions prices =
  go (V.toList transactions) (V.toList prices)
  where
    go ::
      [ ( GenLocated ann (Transaction ann),
          (GenLocated ann (AccountBalances ann), GenLocated ann (AccountBalances ann))
        )
      ] ->
      [GenLocated ann (Price ann)] ->
      [MergedEntry ann]
    go [] remainingPrices = map MergedPrice remainingPrices
    go ((lt@(Located _ t), bals) : ts) remainingPrices =
      let tDay = transactionDay t
          -- Take all prices whose day <= this transaction's day
          (pricesBefore, pricesAfter) = span (\lp -> priceDay lp <= tDay) remainingPrices
       in map MergedPrice pricesBefore
            ++ [MergedTransaction lt bals]
            ++ go ts pricesAfter

    transactionDay :: Transaction ann -> Day
    transactionDay t =
      let Located _ ts = transactionTimestamp t
       in Timestamp.toDay ts

    priceDay :: GenLocated ann (Price ann) -> Day
    priceDay (Located _ p) =
      let Located _ ts = priceTimestamp p
       in Timestamp.toDay ts

-- | Running state during entry processing
data ProcessState ann = ProcessState
  { processStateBalancesWithVirtual :: !(AccountBalances ann),
    processStateBalancesWithoutVirtual :: !(AccountBalances ann),
    processStatePriceGraph :: !(PriceGraph Day (Currency ann)),
    processStateMemoisedPriceGraph :: !(MemoisedPriceGraph (Currency ann))
  }

processEntries ::
  forall ann.
  (Ord ann) =>
  Ledger ann ->
  [MergedEntry ann] ->
  Validation (EvaluatedLedgerError ann) (EvaluatedLedger ann)
processEntries ledger mergedEntries = do
  let initialState =
        ProcessState
          { processStateBalancesWithVirtual = M.empty,
            processStateBalancesWithoutVirtual = M.empty,
            processStatePriceGraph = PriceGraph.empty,
            processStateMemoisedPriceGraph = MemoisedPriceGraph.empty
          }

  let go ::
        ProcessState ann ->
        [MergedEntry ann] ->
        Validation (EvaluatedLedgerError ann) [EvaluatedEntry ann]
      go _ [] = pure []
      go state (entry : rest) = do
        (evaluatedEntry, newState) <- processEntry state entry
        restEntries <- go newState rest
        pure (evaluatedEntry : restEntries)

  entries <- go initialState mergedEntries
  pure
    EvaluatedLedger
      { evaluatedLedgerSource = ledger,
        evaluatedLedgerEntries = V.fromList entries
      }

processEntry ::
  forall ann.
  (Ord ann) =>
  ProcessState ann ->
  MergedEntry ann ->
  Validation (EvaluatedLedgerError ann) (EvaluatedEntry ann, ProcessState ann)
processEntry state (MergedPrice lp@(Located _ Price {..})) =
  let Located _ currencyFrom = priceCurrency
      Located _ Cost {..} = priceCost
      Located _ rate = costConversionRate
      Located _ currencyTo = costCurrency
      Located _ timestamp = priceTimestamp
      priority = Timestamp.toDay timestamp
      newPriceGraph = PriceGraph.insert currencyFrom currencyTo rate priority (processStatePriceGraph state)
      newMemoisedPriceGraph = MemoisedPriceGraph.fromPriceGraph newPriceGraph
      newState =
        state
          { processStatePriceGraph = newPriceGraph,
            processStateMemoisedPriceGraph = newMemoisedPriceGraph
          }
      evaluatedPrice =
        EvaluatedPrice
          { evaluatedPriceLocated = lp,
            evaluatedPriceBalancesWithVirtual = processStateBalancesWithVirtual state,
            evaluatedPriceBalancesWithoutVirtual = processStateBalancesWithoutVirtual state,
            evaluatedPricePriceGraph = newMemoisedPriceGraph
          }
   in pure (EvaluatedEntryPrice evaluatedPrice, newState)
processEntry state (MergedTransaction lt@(Located tl t) (Located _ sumForAssertions, Located _ sumForVirtual)) = do
  -- Incorporate assertion balances (without virtual)
  newBalancesWithoutVirtual <- incorporateAccounts tl (processStateBalancesWithoutVirtual state) sumForAssertions

  -- Incorporate user-visible balances (with virtual postings)
  newBalancesWithVirtual <- incorporateAccounts tl (processStateBalancesWithVirtual state) sumForVirtual

  -- Build per-posting evaluated postings
  let currentPriceGraph = processStateMemoisedPriceGraph state
  evaluatedPostings <- buildEvaluatedPostings tl (processStateBalancesWithVirtual state) (processStateBalancesWithoutVirtual state) currentPriceGraph (transactionPostings t)

  let evaluatedTransaction =
        EvaluatedTransaction
          { evaluatedTransactionLocated = lt,
            evaluatedTransactionPostings = evaluatedPostings,
            evaluatedTransactionBalancesWithVirtual = newBalancesWithVirtual,
            evaluatedTransactionBalancesWithoutVirtual = newBalancesWithoutVirtual,
            evaluatedTransactionPriceGraph = currentPriceGraph
          }
      newState =
        state
          { processStateBalancesWithVirtual = newBalancesWithVirtual,
            processStateBalancesWithoutVirtual = newBalancesWithoutVirtual
          }
  pure (EvaluatedEntryTransaction evaluatedTransaction, newState)

incorporateAccounts ::
  (Ord ann) =>
  ann ->
  AccountBalances ann ->
  AccountBalances ann ->
  Validation (EvaluatedLedgerError ann) (AccountBalances ann)
incorporateAccounts l totals currents =
  foldlM (incorporateAccount l) totals (M.toList currents)

incorporateAccount ::
  (Ord ann) =>
  ann ->
  AccountBalances ann ->
  (AccountName, Money.MultiAccount (Currency ann)) ->
  Validation (EvaluatedLedgerError ann) (AccountBalances ann)
incorporateAccount l totals (an, current) = case M.lookup an totals of
  Nothing -> pure $ M.insert an current totals
  Just total -> case MultiAccount.add total current of
    Nothing -> validationFailure $ EvaluatedLedgerErrorCouldNotAddTransaction l an total current
    Just new -> pure $ M.insert an new totals

checkAccountTypeAssertions ::
  Map AccountName (GenLocated ann (Account ann)) ->
  ann ->
  AccountBalances ann ->
  Validation (EvaluatedLedgerError ann) ()
checkAccountTypeAssertions accounts tl =
  traverse_
    ( \(an, ab) -> case M.lookup an accounts of
        Nothing -> validationFailure $ EvaluatedLedgerErrorUndeclaredAccount tl an
        Just (Located adl acc) -> do
          let at = accountType acc
              predicate = AccountType.assertion at
          if all predicate (MultiAccount.unMultiAccount ab)
            then pure ()
            else validationFailure $ EvaluatedLedgerErrorAccountTypeAssertion tl adl at ab
    )
    . M.toList

checkAssertion ::
  (Ord ann) =>
  ann ->
  AccountBalances ann ->
  GenLocated ann (Assertion ann) ->
  Validation (EvaluatedLedgerError ann) ()
checkAssertion tl runningTotal a@(Located _ (AssertionEquals lan la lcs)) = do
  let Located _ an = lan
  let Located _ expected = la
  let Located _ c = lcs
  let actualMulti = fromMaybe MultiAccount.zero $ M.lookup an runningTotal
  let actual = fromMaybe Account.zero $ M.lookup c $ MultiAccount.unMultiAccount actualMulti
  if actual == expected
    then pure ()
    else validationFailure $ EvaluatedLedgerErrorAssertion tl a actualMulti (Account.subtract actual expected)

-- | Strict left fold over a list in a monadic context
foldlM ::
  (Monad m) =>
  (b -> a -> m b) ->
  b ->
  [a] ->
  m b
foldlM _ z [] = pure z
foldlM f z (x : xs) = f z x >>= \z' -> foldlM f z' xs

buildEvaluatedPostings ::
  forall ann.
  (Ord ann) =>
  ann ->
  AccountBalances ann ->
  AccountBalances ann ->
  MemoisedPriceGraph (Currency ann) ->
  Vector (GenLocated ann (Posting ann)) ->
  Validation (EvaluatedLedgerError ann) (Vector (EvaluatedPosting ann))
buildEvaluatedPostings tl initialWithVirtual initialWithoutVirtual priceGraph postings =
  let go ::
        (Int, AccountBalances ann, AccountBalances ann) ->
        Validation
          (EvaluatedLedgerError ann)
          ( EvaluatedPosting ann,
            (Int, AccountBalances ann, AccountBalances ann)
          )
      go (ix, balWithVirtual, balWithoutVirtual) =
        let lp@(Located pl Posting {..}) = V.unsafeIndex postings ix
            Located _ currency = postingCurrency
            Located _ account = postingAccount
            Located _ an = postingAccountName
            amount = MultiAccount.fromAccount currency account
         in do
              -- Update without-virtual balances (real postings only)
              newBalWithoutVirtual <-
                if postingReal
                  then addToBalances tl an pl currency account balWithoutVirtual
                  else pure balWithoutVirtual

              -- Update with-virtual balances (all postings)
              newBalWithVirtual <- addToBalances tl an pl currency account balWithVirtual

              let evaluatedPosting =
                    EvaluatedPosting
                      { evaluatedPostingLocated = lp,
                        evaluatedPostingAmount = amount,
                        evaluatedPostingBalancesWithVirtual = newBalWithVirtual,
                        evaluatedPostingBalancesWithoutVirtual = newBalWithoutVirtual,
                        evaluatedPostingPriceGraph = priceGraph
                      }
              pure (evaluatedPosting, (succ ix, newBalWithVirtual, newBalWithoutVirtual))
   in V.unfoldrExactNM (V.length postings) go (0, initialWithVirtual, initialWithoutVirtual)

addToBalances ::
  (Ord ann) =>
  ann ->
  AccountName ->
  ann ->
  Currency ann ->
  Money.Account ->
  AccountBalances ann ->
  Validation (EvaluatedLedgerError ann) (AccountBalances ann)
addToBalances tl an pl c a bs = case M.lookup an bs of
  Nothing -> pure $ M.insert an (MultiAccount.fromAccount c a) bs
  Just a' ->
    case MultiAccount.addAccount a' c a of
      Nothing -> validationFailure $ EvaluatedLedgerErrorCouldNotAddPostings tl an pl a' c a
      Just a'' -> pure $ M.insert an a'' bs

-- | Produce a balance report from a pre-computed evaluated ledger.
--
-- This extracts the final account balances from the evaluated ledger
-- (optionally truncated to an end date), filters and converts them,
-- and returns a 'BalanceReport'.
produceBalanceReportFromEvaluatedLedger ::
  forall ann.
  (Ord ann) =>
  Filter ->
  Maybe Day ->
  Maybe CurrencySymbol ->
  Bool ->
  EvaluatedLedger ann ->
  Validation (BalanceError ann) (BalanceReport ann)
produceBalanceReportFromEvaluatedLedger f mEnd mCurrencySymbolTo showVirtual evaluatedLedger = do
  let entries = evaluatedLedgerEntries evaluatedLedger
      ledger = evaluatedLedgerSource evaluatedLedger

  -- Truncate entries to end date
  let truncatedEntries = case mEnd of
        Nothing -> entries
        Just end -> V.takeWhile (entryBeforeOrOnDay end) entries

  -- Find the last entry and extract balances + price graph
  let (finalBalances, finalPriceGraph) = case lastEntryState showVirtual truncatedEntries of
        Nothing -> (M.empty, MemoisedPriceGraph.empty)
        Just (bal, pg) -> (bal, pg)

  let balances = filterAccountBalances f finalBalances

  -- Convert currencies if a target currency is specified
  balanceReportBalances <- mapValidationFailure BalanceErrorConvertError $ case mCurrencySymbolTo of
    Nothing -> pure balances
    Just currencySymbolTo -> do
      currencyTo <- lookupConversionCurrency (ledgerCurrencies ledger) currencySymbolTo
      convertAccountBalances
        finalPriceGraph
        currencyTo
        balances

  balanceReportFilledBalances <- fillAccountBalances balanceReportBalances

  balanceReportTotal <- case MultiAccount.sum balanceReportBalances of
    Nothing -> validationFailure $ BalanceErrorCouldNotSumTotal $ M.elems balanceReportBalances
    Just total -> pure total

  pure BalanceReport {..}

-- | Check if an evaluated entry is on or before the given day.
entryBeforeOrOnDay :: Day -> EvaluatedEntry ann -> Bool
entryBeforeOrOnDay end = \case
  EvaluatedEntryTransaction evaluatedTransaction ->
    let Located _ t = evaluatedTransactionLocated evaluatedTransaction
        Located _ ts = transactionTimestamp t
     in Timestamp.toDay ts <= end
  EvaluatedEntryPrice evaluatedPrice ->
    let Located _ p = evaluatedPriceLocated evaluatedPrice
        Located _ ts = priceTimestamp p
     in Timestamp.toDay ts <= end

-- | Get the final account balances and price graph from the last entry in a vector.
--
-- For a transaction entry, uses the last posting's balances.
-- For a price entry, uses the price's balances.
lastEntryState ::
  Bool ->
  Vector (EvaluatedEntry ann) ->
  Maybe (AccountBalances ann, MemoisedPriceGraph (Currency ann))
lastEntryState showVirtual entries
  | V.null entries = Nothing
  | otherwise = Just $ case V.last entries of
      EvaluatedEntryTransaction evaluatedTransaction ->
        let postings = evaluatedTransactionPostings evaluatedTransaction
            pickBalance = if showVirtual then evaluatedPostingBalancesWithVirtual else evaluatedPostingBalancesWithoutVirtual
            balance =
              if V.null postings
                then if showVirtual then evaluatedTransactionBalancesWithVirtual evaluatedTransaction else evaluatedTransactionBalancesWithoutVirtual evaluatedTransaction
                else pickBalance (V.last postings)
            priceGraph =
              if V.null postings
                then evaluatedTransactionPriceGraph evaluatedTransaction
                else evaluatedPostingPriceGraph (V.last postings)
         in (balance, priceGraph)
      EvaluatedEntryPrice evaluatedPrice ->
        let balance = if showVirtual then evaluatedPriceBalancesWithVirtual evaluatedPrice else evaluatedPriceBalancesWithoutVirtual evaluatedPrice
            priceGraph = evaluatedPricePriceGraph evaluatedPrice
         in (balance, priceGraph)

-- Helpers for error formatting

multiAccountLines :: Money.MultiAccount (Currency ann) -> [String]
multiAccountLines = map (uncurry accountLine) . M.toList . MultiAccount.unMultiAccount

accountLine :: Currency ann -> Money.Account -> String
accountLine c a =
  let Located _ qf = currencyQuantisationFactor c
   in unwords
        [ Account.format qf a,
          T.unpack $ currencySymbolText $ currencySymbol c
        ]

unlines' :: [String] -> String
unlines' = intercalate "\n"
