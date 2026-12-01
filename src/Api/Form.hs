-- | 'ExceptT' ergonomics and 'Web.HttpApiData' instances shared across
-- 'Api.*' route handlers (AUDIT-26) — lets later handlers flatten
-- nested 'Either'\/'Maybe' chains into a single linear 'ExceptT' do
-- block, and lets route 'Servant.Capture's parse straight into a
-- Domain id\/'Domain.Types.YearMonth' instead of a bare 'Data.Int.Int64'
-- that every handler then has to re-wrap by hand.
{-# OPTIONS_GHC -Wno-orphans #-}
module Api.Form
  ( -- * 'MonadError' ergonomics
    hoistMaybe
  , hoistEither
  , ensure
  , hoistDb
  ) where

import Control.Monad (unless)
import Control.Monad.Except (MonadError, throwError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Bifunctor (first)
import Data.Int (Int64)
import Data.Text (Text)
import Web.HttpApiData (FromHttpApiData (parseUrlPiece), ToHttpApiData (toUrlPiece))

import Domain.Error (DomainError)
import Domain.Parse (parseStrictInt64)
import Domain.Types
  ( AccountId (AccountId)
  , CategoryGroupId (CategoryGroupId)
  , CategoryId (CategoryId)
  , RecurringRuleId (RecurringRuleId)
  , TransactionId (TransactionId)
  , YearMonth
  , parseYearMonth
  , yearMonthToText
  )

-- | Lifts a 'Maybe', failing with @e@ on 'Nothing' — the generic
-- equivalent of @maybe (throwError e) pure@, for "parse this form
-- field, bail out with a specific message if it doesn't parse".
-- Generalized from concrete 'Control.Monad.Except.ExceptT' to any
-- @MonadError e m@ (MTL-01) — 100% source-compatible with existing
-- 'Control.Monad.Except.ExceptT' callers, including "Api.Import" and
-- tests, since @ExceptT e m@ already has @MonadError e@.
hoistMaybe :: MonadError e m => e -> Maybe a -> m a
hoistMaybe e = maybe (throwError e) pure

-- | Lifts an already-computed 'Either', keeping whichever error it
-- already carries — see 'hoistMaybe'.
hoistEither :: MonadError e m => Either e a -> m a
hoistEither = either throwError pure

-- | Fails with @e@ unless the condition holds — the generic
-- equivalent of a guard clause, for checks that don't produce a value
-- of their own (e.g. "this account must not be archived") — see
-- 'hoistMaybe'.
ensure :: MonadError e m => e -> Bool -> m ()
ensure e cond = unless cond (throwError e)

-- | Lifts a 'Db.*' mutation/query returning @IO (Either DomainError a)@
-- into any @MonadError Text@ stack (e.g. 'Api.Monad.ActionM' or
-- @ExceptT Text IO@), mapping 'DomainError' via @toText@
-- ('Api.Error.domainErrorText', or a route-specific override) —
-- shared by every 'Api.*' handler module in place of its own local
-- @hoistDb@ duplicate (MTL-01).
hoistDb :: (MonadIO m, MonadError Text m) => (DomainError -> Text) -> IO (Either DomainError a) -> m a
hoistDb toText action = liftIO action >>= hoistEither . first toText

-- * 'Web.HttpApiData' instances for Domain ids and 'YearMonth'.
--
-- Every id instance accepts the *full* 'Data.Int.Int64' range
-- (AUDIT-20's bounded parser, instead of 'Data.Text.Read.decimal'
-- silently wrapping an overlong digit string): these ids are opaque
-- database keys with no further invariant of their own, so narrowing
-- the range here would only reject values a @Capture \"id\" Int64@
-- used to accept just fine — the handler's own lookup (not this parse)
-- is what decides "not found".

instance FromHttpApiData AccountId where
  parseUrlPiece = fmap AccountId . parseInt64Piece

instance ToHttpApiData AccountId where
  toUrlPiece (AccountId i) = toUrlPiece i

instance FromHttpApiData CategoryGroupId where
  parseUrlPiece = fmap CategoryGroupId . parseInt64Piece

instance ToHttpApiData CategoryGroupId where
  toUrlPiece (CategoryGroupId i) = toUrlPiece i

instance FromHttpApiData CategoryId where
  parseUrlPiece = fmap CategoryId . parseInt64Piece

instance ToHttpApiData CategoryId where
  toUrlPiece (CategoryId i) = toUrlPiece i

instance FromHttpApiData TransactionId where
  parseUrlPiece = fmap TransactionId . parseInt64Piece

instance ToHttpApiData TransactionId where
  toUrlPiece (TransactionId i) = toUrlPiece i

instance FromHttpApiData RecurringRuleId where
  parseUrlPiece = fmap RecurringRuleId . parseInt64Piece

instance ToHttpApiData RecurringRuleId where
  toUrlPiece (RecurringRuleId i) = toUrlPiece i

instance FromHttpApiData YearMonth where
  parseUrlPiece t = maybe (Left "invalid YearMonth (expected YYYY-MM)") Right (parseYearMonth t)

instance ToHttpApiData YearMonth where
  toUrlPiece = yearMonthToText

-- | Shared by every id instance above.
parseInt64Piece :: Text -> Either Text Int64
parseInt64Piece t = maybe (Left "invalid id") Right (parseStrictInt64 minBound maxBound t)
