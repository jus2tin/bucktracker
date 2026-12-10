-- | Commit-row parsing\/validation and 'Domain.Import.CommitAction'
-- resolution for @POST \/import\/commit@ (AUDIT-10\/AUDIT-23),
-- extracted out of 'Api.Import' so that module stays HTTP translation
-- only — see 'resolveCommitBatch''s own Haddock for the full
-- re-validation contract.
module Api.Import.Form
  ( maxCommitRows
  , parseIntParam
  , lookupParam
  , lookupAccount
  , resolveCommitBatch
  , invalidRowsMessage
  ) where

import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.Either (lefts)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Text.Encoding.Error as TextEncodingError
import Network.Wai.Parse (Param)

import Api.Form (parsePositiveAccountId, parsePositiveCategoryId, parsePositiveTransactionId)
import Domain.Account (Account, isArchived, sameBudgetStatus)
import Domain.Category (Category, isArchivedCategory)
import Domain.Id (AccountId, CategoryId, IdMap, TransactionId, lookupId)
import Domain.Import (CommitAction (..), CommitRowInput (..))
import Domain.Money (parseSignedEuros)
import Domain.Parse (parseIsoDashedDate, parseStrictInt)
import Domain.Types (ImportHash (ImportHash), zeroCents)
import Domain.Validation (validatePayee)

-- | The upper bound on how many rows a single commit will ever process
-- (AUDIT-10) — large enough for a genuine 18-month statement (hundreds,
-- maybe low thousands of rows), small enough that a crafted
-- @rowCount@ can't turn one request into millions of wasted lookups.
maxCommitRows :: Int
maxCommitRows = 5000

parseIntParam :: Text -> Maybe Int
parseIntParam = parseStrictInt 0 maxCommitRows

-- | Linear 'lookup' over the raw @[Param]@ list — fine for the handful
-- of one-off, whole-submission fields (@targetAccountId@, @rowCount@,
-- @csvFormat@) this is still used for; 'resolveCommitBatch' below
-- builds its own once-indexed lookup instead, since it probes several
-- fields per row.
lookupParam :: Text -> [Param] -> Maybe Text
lookupParam key params = decodeUtf8Lenient <$> lookup (TextEncoding.encodeUtf8 key) params

decodeUtf8Lenient :: BS.ByteString -> Text
decodeUtf8Lenient = TextEncoding.decodeUtf8With TextEncodingError.lenientDecode

lookupAccount :: AccountId -> [Account] -> Maybe Account
lookupAccount aid = find ((== aid) . (.id))

-- | Re-validates and resolves every posted row into a
-- 'Domain.Import.CommitRowInput' (AUDIT-10 — every check here runs
-- again at commit time, never trusting what the preview page rendered
-- minutes earlier), in $O(N \log N)$ (AUDIT-38): @params@ is indexed
-- into @paramIndex@ exactly once — first-key-wins
-- ('Data.Map.Strict.fromListWith'' own @\_new old -> old@, matching
-- 'Data.List.lookup''s first-occurrence semantics on the original
-- @[Param]@ list exactly, so a crafted request repeating the same
-- field name twice resolves the same way it always did) — rather than
-- 'resolveOneRow' re-scanning the whole list per field, per row; same
-- for @accountsById@\/@categoriesById@ against the once-indexed
-- 'Domain.Id.IdMap' the caller already built, rather than a linear
-- 'Data.List.find' per row.
--
-- @Left errs@ collects every row that *was* checked but is malformed,
-- missing its category selection, or names an invalid\/archived target
-- (AUDIT-23 — this used to be silently dropped as 'Nothing',
-- indistinguishable from an unchecked row), as its 1-based row number
-- and a short, specific reason — a row that wasn't even checked
-- contributes nothing to either the error list or the result.
resolveCommitBatch
  :: Account -> IdMap AccountId Account -> IdMap CategoryId Category -> [Param] -> Int -> Either [(Int, Text)] [CommitRowInput]
resolveCommitBatch targetAccount accountsById categoriesById params rowCount =
  case lefts resolved of
    [] -> Right [r | Right (Just r) <- resolved]
    errs -> Left errs
  where
    paramIndex = Map.fromListWith (\_new old -> old) params
    resolved = [resolveOneRow targetAccount accountsById categoriesById paramIndex i | i <- [0 .. rowCount - 1]]

resolveOneRow
  :: Account -> IdMap AccountId Account -> IdMap CategoryId Category -> Map.Map BS.ByteString BS.ByteString -> Int -> Either (Int, Text) (Maybe CommitRowInput)
resolveOneRow targetAccount accountsById categoriesById paramIndex i
  | not selected = Right Nothing
  | otherwise = either (Left . (,) (i + 1)) (Right . Just) checked
  where
    field suffix = decodeUtf8Lenient <$> Map.lookup (TextEncoding.encodeUtf8 (fieldName suffix)) paramIndex
    selected = field "selected" == Just "on"
    fieldName suffix = "row" <> Text.pack (show i) <> "_" <> suffix

    checked :: Either Text CommitRowInput
    checked = do
      day <- maybe (Left "missing or invalid date") Right (field "date" >>= parseIsoDashedDate)
      amount <- maybe (Left "missing or invalid amount") Right (field "amount" >>= parseSignedEuros)
      when (amount == zeroCents) (Left "amount must not be zero")
      rawPayee <- maybe (Left "missing payee") Right (field "payee")
      payee <- either (const (Left "invalid payee")) Right (validatePayee rawPayee)
      hashRaw <- maybe (Left "missing row hash") Right (field "hash")
      actionText <- maybe (Left "missing action") Right (field "action")
      action <- resolveAction actionText
      let saveRule = field "saveRule" == Just "on"
      pure (CommitRowInput day amount payee (ImportHash hashRaw) action saveRule)

    resolveAction :: Text -> Either Text CommitAction
    resolveAction actionText
      | actionText == "inflow" = Right CommitInflow
      | Just catIdText <- Text.stripPrefix "category:" actionText =
          case parsePositiveCategoryId catIdText >>= (`lookupId` categoriesById) of
            Just cat | not (isArchivedCategory cat) -> Right (CommitCategory cat.id)
            _ -> Left "selected category no longer exists or is archived"
      | Just otherIdText <- Text.stripPrefix "transfer:" actionText =
          case parsePositiveAccountId otherIdText >>= (`lookupId` accountsById) of
            Just otherAcc
              | otherAcc.id /= targetAccount.id && not (isArchived otherAcc) && sameBudgetStatus otherAcc targetAccount ->
                  -- Only ever carries a real id when "Domain.Import"'s
                  -- own duplicate classification already matched this
                  -- exact row against an existing transaction on *this*
                  -- account during preview (see 'Domain.Import.possibleMatch').
                  -- a forged id that doesn't actually meet AUDIT-11's
                  -- scoped WHERE clause (same account, still a transfer,
                  -- still unhashed) is safely rejected there, not here.
                  Right (CommitTransfer otherAcc.id (field "existingId" >>= parseOptionalExistingTransactionId))
            _ -> Left "selected transfer target no longer exists, is archived, or isn't a valid transfer target"
      | actionText == "" = Left "missing category selection"
      | otherwise = Left "invalid action"

-- | An @existingId@ form field is blank for every row but a possible
-- transfer match (AUDIT-11) — never a parse failure in its own right,
-- so an empty field is 'Nothing' rather than falling through to
-- 'Api.Form.parsePositiveTransactionId''s own rejection of it.
parseOptionalExistingTransactionId :: Text -> Maybe TransactionId
parseOptionalExistingTransactionId t
  | Text.null t = Nothing
  | otherwise = parsePositiveTransactionId t

-- | One 1-based row number and a short, specific reason it failed
-- re-validation — e.g. @(3, "missing category selection")@.
invalidRowsMessage :: [(Int, Text)] -> Text
invalidRowsMessage errs =
  "Could not import: nothing was imported. " <> Text.intercalate "; " (map rowMessage errs) <> "."
  where
    rowMessage (rowNum, reason) = "Row " <> Text.pack (show rowNum) <> ": " <> reason
