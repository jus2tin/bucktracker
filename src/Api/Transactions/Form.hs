-- | Form data types and 'FromForm' instances for @\/transactions@'s
-- three create forms (AUDIT-27), extracted out of 'Api.Transactions'
-- so that module stays HTTP translation only.
--
-- A split line's amount is *signed*: a positive amount is the usual
-- expense portion, a negative one is a refund/credit against that
-- category — the same 'Domain.Types.negateCents' that turns a typed
-- @40.00@ into a stored @-€40@ turns a typed @-15.00@ into a stored
-- @+€15@, so refunds needed no change to that convention, only to the
-- parser accepting a sign at all. An inflow's amount is signed too
-- (negative = an opening-balance correction, still never zero); a
-- transfer's stays strictly positive (the direction is already chosen
-- by which account is "from"/"to").
--
-- MOD-3b: 'DuplicateRecordFields' lets 'NewInflowForm' and
-- 'NewSpendingForm' share plain field names (@accountId@\/@date@\/
-- @payee@\/@quickAddSource@) instead of the old @inflow*@\/@spending*@
-- prefix soup — each still posts to its own @\<form\>@, so identical
-- HTML @name@ attributes across the three never collide (only *within*
-- one @\<form\>@ would that matter). 'NewTransferForm''s own two
-- account fields keep their @from@\/@to@ prefixes since *that* is a
-- real same-record collision, not a cosmetic one.
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

module Api.Transactions.Form
  ( NewInflowForm (..)
  , NewSpendingForm (..)
  , NewTransferForm (..)
  ) where

import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Web.FormUrlEncoded (Form, FromForm (fromForm), lookupAll, parseUnique)

-- | Each form's own @quickAddSource@ (Track UX Step UX-2) is a manual
-- parse of the one, shared HTML hidden-field name
-- @quickAddSource@ (see 'Api.View.Transactions.Forms.quickAddHiddenField')
-- — present, holding @"quick-add"@, only when this came from the
-- global @+Transaction@ dialog's quick-add panel rather than the
-- @\/transactions@ toolbar; see 'Api.Transactions.withError'\/
-- 'Api.Transactions.renderDefault'.
data NewInflowForm = NewInflowForm
  { accountId      :: Text
  , date           :: Text
  , payee          :: Text
  , amount         :: Text
  , quickAddSource :: Maybe Text
  }

instance FromForm NewInflowForm where
  fromForm :: Form -> Either Text NewInflowForm
  fromForm f =
    NewInflowForm
      <$> parseUnique "accountId" f
      <*> parseUnique "date" f
      <*> parseUnique "payee" f
      <*> parseUnique "amount" f
      <*> pure (listToMaybe (lookupAll "quickAddSource" f))

-- | A manual 'FromForm' instance instead of 'Generic' deriving:
-- @lineCategoryId@/@lineAmount@ each repeat once per split line
-- ('lookupAll' collects every value under that key, in submission
-- order). @quickAddSource@: see 'NewInflowForm'.
data NewSpendingForm = NewSpendingForm
  { accountId       :: Text
  , date            :: Text
  , payee           :: Text
  , lineCategoryIds :: [Text]
  , lineAmounts     :: [Text]
  , quickAddSource  :: Maybe Text
  } deriving stock (Eq, Show)

instance FromForm NewSpendingForm where
  fromForm :: Form -> Either Text NewSpendingForm
  fromForm f =
    NewSpendingForm
      <$> parseUnique "accountId" f
      <*> parseUnique "date" f
      <*> parseUnique "payee" f
      <*> pure (lookupAll "lineCategoryId" f)
      <*> pure (lookupAll "lineAmount" f)
      <*> pure (listToMaybe (lookupAll "quickAddSource" f))

-- | @quickAddSource@: see 'NewInflowForm'.
data NewTransferForm = NewTransferForm
  { fromAccountId  :: Text
  , toAccountId    :: Text
  , date           :: Text
  , amount         :: Text
  , quickAddSource :: Maybe Text
  }

instance FromForm NewTransferForm where
  fromForm :: Form -> Either Text NewTransferForm
  fromForm f =
    NewTransferForm
      <$> parseUnique "fromAccountId" f
      <*> parseUnique "toAccountId" f
      <*> parseUnique "date" f
      <*> parseUnique "amount" f
      <*> pure (listToMaybe (lookupAll "quickAddSource" f))
