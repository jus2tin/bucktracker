-- | Track 7 Step T7-1: the lossless, schema-independent portable ledger
-- archive (@docs\/phases\/gdpr-portable-bundle-spec.md@ §2) — pure,
-- zero-'IO' (CLAUDE.md "Architecture"): the canonical JSON shape, its
-- @'Data.Aeson.FromJSON'@\/@'Data.Aeson.ToJSON'@ codecs, and
-- 'validateAndVerifyArchive', the one place a whole archive is checked
-- for internal consistency before "Db.Archive" ever touches a table.
--
-- Every sealed entity ('Domain.Account.Account', 'Domain.Category.Category',
-- 'Domain.Transaction.Transaction', 'Domain.Recurring.RecurringRule',
-- 'Domain.Import.Rules.PayeeRule', 'Domain.Projection.ForecastEvent', a
-- credit card's payment-category coupling, a 'Domain.Goal.CategoryGoal')
-- is decoded through its own real smart constructor\/validator — never
-- its raw, unexported data constructor — so a hand-edited or
-- bit-flipped archive file can never resurrect an entity the rest of
-- the codebase couldn't otherwise construct. Cross-entity invariants
-- that no single entity's own smart constructor can see (a dangling
-- foreign key, a transfer missing its other leg, the Track 6 Step
-- SET-4 credit-card conservation law) are instead checked once, in
-- bulk, by 'validateAndVerifyArchive' itself.
--
-- The 'ToJSON'\/'FromJSON' pair for @AsTextEnum a@ below is this
-- module's one orphan instance (AUDIT-38, mirroring "Db.Field"'s
-- @ToField@\/@FromField@ pair and "Api.Form"'s
-- @FromHttpApiData@\/@ToHttpApiData@ pair at the other two text\/
-- storage edges) — 'parseEnumText' itself still reports its own
-- per-field label on failure rather than switching every call site
-- over to it, but it is the generic, available building block a
-- future enum field that *can* just take Aeson's own generic decode
-- failure should use.
{-# OPTIONS_GHC -Wno-orphans #-}
module Domain.Archive
  ( -- * Envelope & canonical format
    archiveFormat
  , archiveSchemaVersion
  , ArchiveEnvelope (..)
  , LedgerArchiveV1 (..)
  , buildArchiveEnvelope
  , computePayloadSha256
  , verifyPayloadSha256

    -- * Verification
  , ArchiveError (..)
  , VerifiedArchive
  , verifiedLedger
  , validateAndVerifyArchive
  ) where

import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), Value, encode, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Pair, Parser)
import qualified Data.ByteString.Lazy as LBS
import Data.List (sort)
import qualified Data.List.NonEmpty as NE
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)

import Domain.Account (Account, isOnBudget, unsafeReconstructAccount)
import Domain.Budget
  ( Assignment (..)
  , MonthlyBudget (..)
  , available
  , defaultCategoryRolloverPolicy
  , effectivePolicy
  , monthsThrough
  , onBudgetBalanceTotal
  , rolloverMonthsWithDeltas
  )
import Domain.Calendar (parseYearMonth, yearMonthToText)
import Domain.Category (Category, CategoryGroup, unsafeReconstructCategory, unsafeReconstructCategoryGroup)
import Domain.Codec (AsTextEnum (..), TextEnum (..), textEnumFromText)
import Domain.Goal (CategoryGoal, goalKind, goalKindToText, goalTarget, goalTargetMonth, mkCategoryGoal)
import Domain.Id
  ( IdKey (..)
  , IdSet
  , fromListIdSet
  , memberIdSet
  )
import Domain.Import (sha256Hex)
import Domain.Import.Rules
  ( PayeeRule
  , PayeeRuleAction (..)
  , mkPayeeRuleAction
  , payeeMatchModeToText
  , payeeRuleActionParts
  , unsafeReconstructPayeeRule
  , validatePayeeRulePattern
  )
import Domain.Percentage (BasisPoints, basisPointsValue, mkRawBasisPoints)
import Domain.Projection
  ( ForecastAction (..)
  , ForecastEvent
  , ForecastRuleOverride (..)
  , ForecastScenario (..)
  , forecastCadenceToText
  , mkAccountGrowthRate
  , unsafeReconstructForecastEvent
  )
import Domain.Recurring
  ( RecurringRule
  , mkRecurringSchedule
  , scheduleAnchorMonth
  , scheduleCadence
  , unsafeReconstructRecurringRule
  , validateRecurringInputs
  )
import Domain.Settings
  ( SurplusPolicy
  , UserSettings (..)
  , accentPaletteToText
  , defaultLandingToText
  , defaultUserSettings
  , mkSurplusPolicy
  , numberLocaleToText
  , overspendPolicyToText
  , surplusPolicyCap
  , surplusPolicyTag
  , themeModeToText
  , uiDensityToText
  )
import Domain.Transaction
  ( Categorization (..)
  , Transaction
  , TransactionLine (..)
  , transactionAmount
  , unsafeReconstructTransaction
  )
import Domain.Types
  ( AccountId (..)
  , AccountType (..)
  , CategoryGroupId (..)
  , CategoryId (..)
  , ForecastEventId (..)
  , ImportHash (..)
  , PayeeRuleId (..)
  , RecurringRuleId (..)
  , ScenarioId (..)
  , TransactionId (..)
  , TransferId (..)
  , accountTypeToText
  , cadenceFromText
  , cadenceToText
  , cents
  , centsValue
  , dayOfMonthToInt
  , dayToYearMonth
  , ibanToText
  , mkDayOfMonth
  , mkIban
  , mkPositiveCents
  , monthOfYearToInt
  , positiveCentsToCents
  , transactionStatusToText
  , zeroCents
  )
import Domain.Validation (mkNonEmptyName, nonEmptyName, nonEmptyNameToText, validatePayee)

-- * Envelope & canonical format

archiveFormat :: Text
archiveFormat = "bucktracker.ledger.archive"

archiveSchemaVersion :: Int
archiveSchemaVersion = 1

-- | The complete current Track 6 schema (Step SET-4), serialized
-- losslessly: every entity here round-trips through its own real
-- domain type, never a flattened DTO (contrast "Domain.Export", whose
-- DTOs are deliberately one-way).
data LedgerArchiveV1 = LedgerArchiveV1
  { settings          :: Maybe UserSettings
  , accounts          :: [Account]
  , categoryGroups    :: [CategoryGroup]
  , categories        :: [Category]
  , categoryGoals     :: [(CategoryId, CategoryGoal)]
  , assignments       :: [Assignment]
  , transactions      :: [Transaction] -- ^ Transfers paired by shared 'Domain.Types.TransferId'.
  , recurringRules    :: [RecurringRule]
  , payeeRules        :: [PayeeRule]
  , forecastScenarios :: [ForecastScenario]
  } deriving stock (Eq, Show)

-- | The whole archive file's top-level shape: @format@\/@schemaVersion@
-- pin the file to this exact codec (never silently reinterpreted by a
-- future, incompatible version), @payloadSha256@ lets 'verifyPayloadSha256'
-- catch bit-tampering before the ledger inside is ever trusted.
data ArchiveEnvelope = ArchiveEnvelope
  { format        :: Text
  , schemaVersion :: Int
  , exportedAt    :: UTCTime
  , payloadSha256 :: Text
  , ledger        :: LedgerArchiveV1
  } deriving stock (Eq, Show)

-- | Builds a complete, hash-stamped envelope around @ledger'@ — the one
-- place @format@\/@schemaVersion@\/@payloadSha256@ are ever assembled,
-- so "Db.Archive.exportLedgerArchive" never has to compute the hash
-- itself.
buildArchiveEnvelope :: UTCTime -> LedgerArchiveV1 -> ArchiveEnvelope
buildArchiveEnvelope exportedAt' ledger' =
  ArchiveEnvelope
    { format = archiveFormat
    , schemaVersion = archiveSchemaVersion
    , exportedAt = exportedAt'
    , payloadSha256 = computePayloadSha256 ledger'
    , ledger = ledger'
    }

-- | The canonical SHA-256 checksum of @ledger'@'s own JSON encoding
-- (this module's own, deterministic field order — never a bespoke
-- canonicalization scheme) — reuses 'Domain.Import.sha256Hex' (Track C)
-- rather than hand-rolling a second hex-SHA-256 formula.
computePayloadSha256 :: LedgerArchiveV1 -> Text
computePayloadSha256 = sha256Hex . LBS.toStrict . encode

-- | 'True' iff @env@'s own @payloadSha256@ still matches a fresh
-- 'computePayloadSha256' of its @ledger@ — 'False' means the file was
-- bit-tampered (or hand-edited) after it was exported.
verifyPayloadSha256 :: ArchiveEnvelope -> Bool
verifyPayloadSha256 env = env.payloadSha256 == computePayloadSha256 env.ledger

-- * JSON codecs (hand-written: every sealed entity below is decoded
-- through its own real smart constructor/validator, never its raw,
-- unexported data constructor — CLAUDE.md "Invariant Encapsulation").

instance ToJSON LedgerArchiveV1 where
  toJSON l =
    object
      [ "settings" .= fmap userSettingsToJSON l.settings
      , "accounts" .= map accountToJSON l.accounts
      , "categoryGroups" .= map categoryGroupToJSON l.categoryGroups
      , "categories" .= map categoryToJSON l.categories
      , "categoryGoals" .= map categoryGoalPairToJSON l.categoryGoals
      , "assignments" .= map assignmentToJSON l.assignments
      , "transactions" .= map transactionToJSON l.transactions
      , "recurringRules" .= map recurringRuleToJSON l.recurringRules
      , "payeeRules" .= map payeeRuleToJSON l.payeeRules
      , "forecastScenarios" .= map forecastScenarioToJSON l.forecastScenarios
      ]

instance FromJSON LedgerArchiveV1 where
  parseJSON = withObject "LedgerArchiveV1" $ \o -> do
    mSettingsV <- o .:? "settings"
    settings' <- traverse userSettingsFromJSON mSettingsV
    accountsV <- o .: "accounts"
    accounts' <- traverse accountFromJSON accountsV
    groupsV <- o .: "categoryGroups"
    groups' <- traverse categoryGroupFromJSON groupsV
    catsV <- o .: "categories"
    cats' <- traverse categoryFromJSON catsV
    goalsV <- o .: "categoryGoals"
    goals' <- traverse categoryGoalPairFromJSON goalsV
    assignsV <- o .: "assignments"
    assigns' <- traverse assignmentFromJSON assignsV
    txsV <- o .: "transactions"
    txs' <- traverse transactionFromJSON txsV
    rulesV <- o .: "recurringRules"
    rules' <- traverse recurringRuleFromJSON rulesV
    payeeRulesV <- o .: "payeeRules"
    payeeRules' <- traverse payeeRuleFromJSON payeeRulesV
    scenariosV <- o .: "forecastScenarios"
    scenarios' <- traverse forecastScenarioFromJSON scenariosV
    pure
      LedgerArchiveV1
        { settings = settings'
        , accounts = accounts'
        , categoryGroups = groups'
        , categories = cats'
        , categoryGoals = goals'
        , assignments = assigns'
        , transactions = txs'
        , recurringRules = rules'
        , payeeRules = payeeRules'
        , forecastScenarios = scenarios'
        }

instance ToJSON ArchiveEnvelope where
  toJSON env =
    object
      [ "format" .= env.format
      , "schemaVersion" .= env.schemaVersion
      , "exportedAt" .= env.exportedAt
      , "payloadSha256" .= env.payloadSha256
      , "ledger" .= env.ledger
      ]

instance FromJSON ArchiveEnvelope where
  parseJSON = withObject "ArchiveEnvelope" $ \o -> do
    fmt <- o .: "format"
    unless (fmt == archiveFormat) (fail ("unknown archive format: " <> Text.unpack fmt))
    ver <- o .: "schemaVersion"
    unless (ver == archiveSchemaVersion) (fail ("unsupported archive schemaVersion: " <> show ver))
    exportedAt' <- o .: "exportedAt"
    hash' <- o .: "payloadSha256"
    ledger' <- o .: "ledger"
    pure (ArchiveEnvelope fmt ver exportedAt' hash' ledger')

-- ** Account

accountToJSON :: Account -> Value
accountToJSON acc =
  object
    [ "id" .= idKeyInt acc.id
    , "name" .= acc.name
    , "accountType" .= accountTypeToText acc.accountType
    , "archivedAt" .= acc.archivedAt
    , "iban" .= fmap ibanToText acc.iban
    , "lastReconciledAt" .= acc.lastReconciledAt
    , "paymentCategoryId" .= fmap idKeyInt acc.paymentCategoryId
    ]

accountFromJSON :: Value -> Parser Account
accountFromJSON = withObject "Account" $ \o -> do
  aid <- AccountId . fromIntegral <$> (o .: "id" :: Parser Int)
  rawName <- o .: "name"
  tyText <- o .: "accountType"
  ty <- parseEnumText "accountType" tyText
  archivedAt <- o .:? "archivedAt"
  ibanText <- o .:? "iban"
  lastReconciledAt <- o .:? "lastReconciledAt"
  paymentCategoryId <- fmap (CategoryId . fromIntegral @Int) <$> o .:? "paymentCategoryId"
  name <- either (fail . show) pure (nonEmptyName "account" rawName)
  iban <- case ibanText of
    Nothing -> pure Nothing
    Just t -> case mkIban t of
      Just i  -> pure (Just i)
      Nothing -> fail ("invalid IBAN: " <> Text.unpack t)
  pure (unsafeReconstructAccount aid name ty archivedAt iban lastReconciledAt paymentCategoryId)

-- ** CategoryGroup

categoryGroupToJSON :: CategoryGroup -> Value
categoryGroupToJSON cg =
  object
    [ "id" .= idKeyInt cg.id
    , "name" .= cg.name
    , "archivedAt" .= cg.archivedAt
    , "sortOrder" .= cg.sortOrder
    ]

categoryGroupFromJSON :: Value -> Parser CategoryGroup
categoryGroupFromJSON = withObject "CategoryGroup" $ \o -> do
  gid <- CategoryGroupId . fromIntegral <$> (o .: "id" :: Parser Int)
  rawName <- o .: "name"
  archivedAt <- o .:? "archivedAt"
  sortOrder <- o .: "sortOrder"
  name <- either (fail . show) pure (nonEmptyName "category group" rawName)
  pure (unsafeReconstructCategoryGroup gid name archivedAt sortOrder)

-- ** Category

surplusOverrideToJSON :: Maybe SurplusPolicy -> Value
surplusOverrideToJSON Nothing = toJSON (Nothing :: Maybe Value)
surplusOverrideToJSON (Just sp) =
  object ["tag" .= surplusPolicyTag sp, "cap" .= fmap centsValue (surplusPolicyCap sp)]

surplusOverrideFromJSON :: Maybe Value -> Parser (Maybe SurplusPolicy)
surplusOverrideFromJSON Nothing = pure Nothing
surplusOverrideFromJSON (Just v) = flip (withObject "SurplusPolicy") v $ \o -> do
  tag <- o .: "tag"
  mCap <- o .:? "cap"
  case mkSurplusPolicy tag (cents <$> mCap) of
    Right sp -> pure (Just sp)
    Left err -> fail (show err)

categoryToJSON :: Category -> Value
categoryToJSON cat =
  object
    [ "id" .= idKeyInt cat.id
    , "groupId" .= idKeyInt cat.groupId
    , "name" .= cat.name
    , "archivedAt" .= cat.archivedAt
    , "sortOrder" .= cat.sortOrder
    , "overspendOverride" .= fmap overspendPolicyToText cat.overspendOverride
    , "surplusOverride" .= surplusOverrideToJSON cat.surplusOverride
    ]

categoryFromJSON :: Value -> Parser Category
categoryFromJSON = withObject "Category" $ \o -> do
  cid <- CategoryId . fromIntegral <$> (o .: "id" :: Parser Int)
  gid <- CategoryGroupId . fromIntegral <$> (o .: "groupId" :: Parser Int)
  rawName <- o .: "name"
  archivedAt <- o .:? "archivedAt"
  sortOrder <- o .: "sortOrder"
  mOverspendText <- o .:? "overspendOverride"
  overspendOverride <- traverse (parseEnumText "overspendOverride") mOverspendText
  mSurplusV <- o .:? "surplusOverride"
  surplusOverride <- surplusOverrideFromJSON mSurplusV
  name <- either (fail . show) pure (nonEmptyName "category" rawName)
  pure (unsafeReconstructCategory cid gid name archivedAt sortOrder overspendOverride surplusOverride)

-- | AUDIT-38: every one of this module's own @*FromText@ functions is
-- now a thin 'Domain.Codec.textEnumFromText' alias (one shared
-- injective dictionary per enum, instead of a hand-written
-- pattern-match table per enum), so there is no longer a per-call
-- function to pass in here — only the field's own @label@, for this
-- function's own error message.
parseEnumText :: TextEnum a => String -> Text -> Parser a
parseEnumText label t = maybe (fail ("unknown " <> label <> ": " <> Text.unpack t)) pure (textEnumFromText t)

-- | The generic 'ToJSON'\/'FromJSON' pair for @AsTextEnum a@ (AUDIT-38)
-- — see this module's own header for why it lives here rather than in
-- "Domain.Codec" itself (kept free of any @aeson@ dependency).
instance TextEnum a => ToJSON (AsTextEnum a) where
  toJSON (AsTextEnum v) = toJSON (textEnumToText v)

instance TextEnum a => FromJSON (AsTextEnum a) where
  parseJSON v = do
    t <- parseJSON v
    maybe (fail ("unknown enum value: " <> Text.unpack t)) (pure . AsTextEnum) (textEnumFromText t)

-- ** CategoryGoal (paired with its CategoryId)

categoryGoalPairToJSON :: (CategoryId, CategoryGoal) -> Value
categoryGoalPairToJSON (cid, goal) =
  object
    [ "categoryId" .= idKeyInt cid
    , "goalKind" .= goalKindToText (goalKind goal)
    , "targetCents" .= centsValue (positiveCentsToCents (goalTarget goal))
    , "targetYear" .= fmap (.year) (goalTargetMonth goal)
    , "targetMonth" .= fmap (.month) (goalTargetMonth goal)
    ]

categoryGoalPairFromJSON :: Value -> Parser (CategoryId, CategoryGoal)
categoryGoalPairFromJSON = withObject "CategoryGoal" $ \o -> do
  cid <- CategoryId . fromIntegral <$> (o .: "categoryId" :: Parser Int)
  kindText <- o .: "goalKind"
  kind <- parseEnumText "goalKind" kindText
  targetCents <- o .: "targetCents"
  targetYear <- o .:? "targetYear"
  targetMonth <- o .:? "targetMonth"
  case mkCategoryGoal kind (cents targetCents) targetYear targetMonth of
    Right goal -> pure (cid, goal)
    Left err   -> fail (show err)

-- ** Assignment (plain, no cross-field invariant)

assignmentToJSON :: Assignment -> Value
assignmentToJSON a =
  object ["categoryId" .= idKeyInt a.categoryId, "month" .= yearMonthToText a.month, "amountCents" .= centsValue a.amount]

assignmentFromJSON :: Value -> Parser Assignment
assignmentFromJSON = withObject "Assignment" $ \o -> do
  cid <- CategoryId . fromIntegral <$> (o .: "categoryId" :: Parser Int)
  monthText <- o .: "month"
  month' <- maybe (fail ("invalid month: " <> Text.unpack monthText)) pure (parseYearMonth monthText)
  amt <- o .: "amountCents"
  pure (Assignment cid month' (cents amt))

-- ** Transaction

transactionToJSON :: Transaction -> Value
transactionToJSON tx =
  object
    ( [ "id" .= idKeyInt tx.id
      , "accountId" .= idKeyInt tx.accountId
      , "date" .= tx.date
      , "payee" .= tx.payee
      , "status" .= transactionStatusToText tx.status
      , "importHash" .= fmap (\(ImportHash h) -> h) tx.importHash
      ]
        ++ categorizationFields tx.categorization
    )

categorizationFields :: Categorization -> [Pair]
categorizationFields (Categorized ls) =
  ["kind" .= ("categorized" :: Text), "lines" .= map lineToJSON (NE.toList ls)]
categorizationFields (Inflow amt) =
  ["kind" .= ("inflow" :: Text), "amountCents" .= centsValue amt]
categorizationFields (TransferLeg tid otherAcc amt) =
  [ "kind" .= ("transfer" :: Text)
  , "transferId" .= idKeyInt tid
  , "counterAccountId" .= idKeyInt otherAcc
  , "amountCents" .= centsValue amt
  ]

lineToJSON :: TransactionLine -> Value
lineToJSON l = object ["categoryId" .= idKeyInt l.categoryId, "amountCents" .= centsValue l.amount]

lineFromJSON :: Value -> Parser TransactionLine
lineFromJSON = withObject "TransactionLine" $ \o -> do
  cid <- CategoryId . fromIntegral <$> (o .: "categoryId" :: Parser Int)
  amt <- o .: "amountCents"
  pure (TransactionLine cid (cents amt))

transactionFromJSON :: Value -> Parser Transaction
transactionFromJSON = withObject "Transaction" $ \o -> do
  tid <- TransactionId . fromIntegral <$> (o .: "id" :: Parser Int)
  accountId' <- AccountId . fromIntegral <$> (o .: "accountId" :: Parser Int)
  date' <- o .: "date"
  rawPayee <- o .: "payee"
  statusText <- o .: "status"
  status <- parseEnumText "status" statusText
  importHash <- fmap ImportHash <$> o .:? "importHash"
  kindText <- o .: "kind"
  categorization <- case kindText :: Text of
    "categorized" -> do
      linesV <- o .: "lines"
      lines' <- traverse lineFromJSON linesV
      case NE.nonEmpty lines' of
        Just ne -> pure (Categorized ne)
        Nothing -> fail "a categorized transaction's lines must not be empty"
    "inflow" -> Inflow . cents <$> o .: "amountCents"
    "transfer" -> do
      transferId <- TransferId . fromIntegral <$> (o .: "transferId" :: Parser Int)
      counterAccountId <- AccountId . fromIntegral <$> (o .: "counterAccountId" :: Parser Int)
      amt <- o .: "amountCents"
      when (amt == 0) (fail "a transfer leg amount must not be zero")
      pure (TransferLeg transferId counterAccountId (cents amt))
    other -> fail ("unknown transaction kind: " <> Text.unpack other)
  payee <- either (fail . show) pure (validatePayee rawPayee)
  pure (unsafeReconstructTransaction tid accountId' date' payee status categorization importHash)

-- ** RecurringRule

recurringRuleToJSON :: RecurringRule -> Value
recurringRuleToJSON rule =
  object
    [ "id" .= idKeyInt rule.id
    , "name" .= rule.name
    , "payeeMatch" .= rule.payeeMatch
    , "categoryId" .= idKeyInt rule.categoryId
    , "amountCents" .= centsValue (positiveCentsToCents rule.amount)
    , "cadence" .= cadenceToText (scheduleCadence rule.schedule)
    , "anchorMonth" .= fmap monthOfYearToInt (scheduleAnchorMonth rule.schedule)
    , "expectedDay" .= dayOfMonthToInt rule.expectedDay
    , "isFixedObligation" .= rule.isFixedObligation
    , "archivedAt" .= rule.archivedAt
    ]

recurringRuleFromJSON :: Value -> Parser RecurringRule
recurringRuleFromJSON = withObject "RecurringRule" $ \o -> do
  rid <- RecurringRuleId . fromIntegral <$> (o .: "id" :: Parser Int)
  rawName <- o .: "name"
  rawPayeeMatch <- o .: "payeeMatch"
  cid <- CategoryId . fromIntegral <$> (o .: "categoryId" :: Parser Int)
  amtCents <- o .: "amountCents"
  cadenceText <- o .: "cadence"
  anchorMonth <- o .:? "anchorMonth"
  expectedDayInt <- o .: "expectedDay"
  isFixed <- o .: "isFixedObligation"
  archivedAt <- o .:? "archivedAt"
  cadence <- maybe (fail ("unknown cadence: " <> Text.unpack cadenceText)) pure (cadenceFromText cadenceText)
  (validName, validPayee) <- either (fail . show) pure (validateRecurringInputs rawName rawPayeeMatch)
  amt <- either (fail . show) pure (mkPositiveCents (cents amtCents))
  schedule <- either (fail . show) pure (mkRecurringSchedule cadence anchorMonth)
  expectedDay <- either (fail . show) pure (mkDayOfMonth expectedDayInt)
  pure (unsafeReconstructRecurringRule rid validName validPayee cid amt schedule expectedDay isFixed archivedAt)

-- ** PayeeRule

payeeRuleActionToJSON :: PayeeRuleAction -> Value
payeeRuleActionToJSON action =
  object ["kind" .= kind, "targetCategoryId" .= fmap idKeyInt mCid, "targetAccountId" .= fmap idKeyInt mAid]
  where
    (kind, mCid, mAid) = payeeRuleActionParts action

payeeRuleToJSON :: PayeeRule -> Value
payeeRuleToJSON rule =
  object
    [ "id" .= idKeyInt rule.id
    , "pattern" .= rule.rulePattern
    , "matchMode" .= payeeMatchModeToText rule.matchMode
    , "action" .= payeeRuleActionToJSON rule.action
    , "priority" .= rule.priority
    , "archivedAt" .= rule.archivedAt
    ]

payeeRuleFromJSON :: Value -> Parser PayeeRule
payeeRuleFromJSON = withObject "PayeeRule" $ \o -> do
  rid <- PayeeRuleId . fromIntegral <$> (o .: "id" :: Parser Int)
  rawPattern <- o .: "pattern"
  matchModeText <- o .: "matchMode"
  matchMode <- parseEnumText "matchMode" matchModeText
  actionV <- o .: "action"
  action <- flip (withObject "PayeeRuleAction") actionV $ \ao -> do
    kindText <- ao .: "kind"
    mCid <- fmap (CategoryId . fromIntegral @Int) <$> ao .:? "targetCategoryId"
    mAid <- fmap (AccountId . fromIntegral @Int) <$> ao .:? "targetAccountId"
    either (fail . show) pure (mkPayeeRuleAction kindText mCid mAid)
  priority <- o .: "priority"
  archivedAt <- o .:? "archivedAt"
  pattern' <- either (fail . show) pure (validatePayeeRulePattern rawPattern)
  pure (unsafeReconstructPayeeRule rid pattern' matchMode action priority archivedAt)

-- ** ForecastScenario / ForecastEvent / ForecastRuleOverride / growth rate

forecastEventActionToJSON :: ForecastAction -> Value
forecastEventActionToJSON PlannedInflow = object ["kind" .= ("inflow" :: Text)]
forecastEventActionToJSON (PlannedExpense cid) =
  object ["kind" .= ("expense" :: Text), "categoryId" .= idKeyInt cid]
forecastEventActionToJSON (PlannedTransfer aid) =
  object ["kind" .= ("transfer" :: Text), "counterAccountId" .= idKeyInt aid]

forecastEventActionFromJSON :: Value -> Parser ForecastAction
forecastEventActionFromJSON = withObject "ForecastAction" $ \o -> do
  kindText <- o .: "kind"
  case kindText :: Text of
    "inflow" -> pure PlannedInflow
    "expense" -> PlannedExpense . CategoryId . fromIntegral @Int <$> o .: "categoryId"
    "transfer" -> PlannedTransfer . AccountId . fromIntegral @Int <$> o .: "counterAccountId"
    other -> fail ("unknown forecast action kind: " <> Text.unpack other)

forecastEventToJSON :: ForecastEvent -> Value
forecastEventToJSON ev =
  object
    [ "id" .= idKeyInt ev.id
    , "scenarioId" .= idKeyInt ev.scenarioId
    , "name" .= nonEmptyNameToText ev.name
    , "accountId" .= idKeyInt ev.accountId
    , "action" .= forecastEventActionToJSON ev.action
    , "amountCents" .= centsValue (positiveCentsToCents ev.amount)
    , "cadence" .= forecastCadenceToText ev.cadence
    , "startDate" .= ev.startDate
    , "endDate" .= ev.endDate
    , "expectedDay" .= dayOfMonthToInt ev.expectedDay
    ]

forecastEventFromJSON :: Value -> Parser ForecastEvent
forecastEventFromJSON = withObject "ForecastEvent" $ \o -> do
  eid <- ForecastEventId . fromIntegral <$> (o .: "id" :: Parser Int)
  sid <- ScenarioId . fromIntegral <$> (o .: "scenarioId" :: Parser Int)
  rawName <- o .: "name"
  accountId' <- AccountId . fromIntegral <$> (o .: "accountId" :: Parser Int)
  actionV <- o .: "action"
  action <- forecastEventActionFromJSON actionV
  amtCents <- o .: "amountCents"
  cadenceText <- o .: "cadence"
  cadence <- parseEnumText "forecast cadence" cadenceText
  startDate' <- o .: "startDate"
  endDate' <- o .:? "endDate"
  expectedDayInt <- o .: "expectedDay"
  name <- either (fail . show) pure (mkNonEmptyName "forecast event" rawName)
  amt <- either (fail . show) pure (mkPositiveCents (cents amtCents))
  expectedDay <- either (fail . show) pure (mkDayOfMonth expectedDayInt)
  pure (unsafeReconstructForecastEvent eid sid name accountId' action amt cadence startDate' endDate' expectedDay)

ruleOverrideToJSON :: ForecastRuleOverride -> Value
ruleOverrideToJSON PauseRule = object ["tag" .= ("pause" :: Text)]
ruleOverrideToJSON (OverrideAmount amt) =
  object ["tag" .= ("overrideAmount" :: Text), "amountCents" .= centsValue (positiveCentsToCents amt)]

ruleOverridePairToJSON :: (RecurringRuleId, ForecastRuleOverride) -> Value
ruleOverridePairToJSON (rid, ov) =
  object ["recurringRuleId" .= idKeyInt rid, "override" .= ruleOverrideToJSON ov]

ruleOverridePairFromJSON :: Value -> Parser (RecurringRuleId, ForecastRuleOverride)
ruleOverridePairFromJSON = withObject "ForecastRuleOverride" $ \o -> do
  rid <- RecurringRuleId . fromIntegral <$> (o .: "recurringRuleId" :: Parser Int)
  ovV <- o .: "override"
  ov <- flip (withObject "ForecastRuleOverride") ovV $ \oo -> do
    tag <- oo .: "tag"
    case tag :: Text of
      "pause" -> pure PauseRule
      "overrideAmount" -> do
        amtCents <- oo .: "amountCents"
        either (fail . show) (pure . OverrideAmount) (mkPositiveCents (cents amtCents))
      other -> fail ("unknown rule override tag: " <> Text.unpack other)
  pure (rid, ov)

accountRatePairToJSON :: (AccountId, BasisPoints) -> Value
accountRatePairToJSON (aid, bp) = object ["accountId" .= idKeyInt aid, "annualRateBp" .= basisPointsValue bp]

accountRatePairFromJSON :: Value -> Parser (AccountId, BasisPoints)
accountRatePairFromJSON = withObject "AccountGrowthRate" $ \o -> do
  aid <- AccountId . fromIntegral <$> (o .: "accountId" :: Parser Int)
  bpRaw <- o .: "annualRateBp"
  case mkAccountGrowthRate aid (mkRawBasisPoints bpRaw) of
    Right agr -> pure (aid, agr.annualRateBp)
    Left err  -> fail (show err)

forecastScenarioToJSON :: ForecastScenario -> Value
forecastScenarioToJSON scenario =
  object
    [ "id" .= idKeyInt scenario.id
    , "name" .= scenario.name
    , "isBaseline" .= scenario.isBaseline
    , "excludeDiscretionary" .= scenario.excludeDiscretionary
    , "events" .= map forecastEventToJSON scenario.events
    , "ruleOverrides" .= map ruleOverridePairToJSON (Map.toList scenario.ruleOverrides)
    , "accountRates" .= map accountRatePairToJSON (Map.toList scenario.accountRates)
    , "archivedAt" .= scenario.archivedAt
    ]

forecastScenarioFromJSON :: Value -> Parser ForecastScenario
forecastScenarioFromJSON = withObject "ForecastScenario" $ \o -> do
  sid <- ScenarioId . fromIntegral <$> (o .: "id" :: Parser Int)
  rawName <- o .: "name"
  isBaseline' <- o .: "isBaseline"
  excludeDiscretionary' <- o .: "excludeDiscretionary"
  eventsV <- o .: "events"
  events' <- traverse forecastEventFromJSON eventsV
  overridesV <- o .: "ruleOverrides"
  overrides' <- traverse ruleOverridePairFromJSON overridesV
  ratesV <- o .: "accountRates"
  rates' <- traverse accountRatePairFromJSON ratesV
  archivedAt' <- o .:? "archivedAt"
  name' <- either (fail . show) pure (nonEmptyName "forecast scenario" rawName)
  pure
    ForecastScenario
      { id = sid
      , name = name'
      , isBaseline = isBaseline'
      , excludeDiscretionary = excludeDiscretionary'
      , events = events'
      , ruleOverrides = Map.fromList overrides'
      , accountRates = Map.fromList rates'
      , archivedAt = archivedAt'
      }

-- ** UserSettings

userSettingsToJSON :: UserSettings -> Value
userSettingsToJSON s =
  object
    [ "themeMode" .= themeModeToText s.themeMode
    , "accentPalette" .= accentPaletteToText s.accentPalette
    , "uiDensity" .= uiDensityToText s.uiDensity
    , "numberLocale" .= numberLocaleToText s.numberLocale
    , "defaultLanding" .= defaultLandingToText s.defaultLanding
    , "defaultOverspendPolicy" .= overspendPolicyToText s.defaultOverspendPolicy
    , "defaultSurplusPolicy" .= surplusPolicyTag s.defaultSurplusPolicy
    , "defaultSurplusCapCents" .= fmap centsValue (surplusPolicyCap s.defaultSurplusPolicy)
    ]

userSettingsFromJSON :: Value -> Parser UserSettings
userSettingsFromJSON = withObject "UserSettings" $ \o -> do
  themeText <- o .: "themeMode"
  accentText <- o .: "accentPalette"
  densityText <- o .: "uiDensity"
  localeText <- o .: "numberLocale"
  landingText <- o .: "defaultLanding"
  overspendText <- o .: "defaultOverspendPolicy"
  surplusTag <- o .: "defaultSurplusPolicy"
  surplusCap <- o .:? "defaultSurplusCapCents"
  theme <- parseEnumText "themeMode" themeText
  accent <- parseEnumText "accentPalette" accentText
  density <- parseEnumText "uiDensity" densityText
  locale <- parseEnumText "numberLocale" localeText
  landing <- parseEnumText "defaultLanding" landingText
  overspend <- parseEnumText "defaultOverspendPolicy" overspendText
  surplus <- either (fail . show) pure (mkSurplusPolicy surplusTag (cents <$> surplusCap))
  pure
    UserSettings
      { themeMode = theme
      , accentPalette = accent
      , uiDensity = density
      , numberLocale = locale
      , defaultLanding = landing
      , defaultOverspendPolicy = overspend
      , defaultSurplusPolicy = surplus
      }

-- * Verification

-- | Every way a whole archive can fail 'validateAndVerifyArchive' —
-- always a cross-entity problem (a single bad entity already fails to
-- decode at all, via its own smart constructor, long before this ever
-- runs).
data ArchiveError
  = ArchiveDuplicateId Text Int
  | ArchiveNonPositiveId Text Int
  | ArchiveUnknownReference Text Int
  | ArchiveInvalidTransfer TransferId Text
  | ArchiveCategorizedOnTrackingAccount TransactionId
  | ArchiveMixedBudgetStatusTransfer TransferId
  | ArchiveCreditCardCouplingInvalid AccountId Text
  | ArchiveConservationLawViolated Text
  | ArchiveDuplicateAssignment CategoryId Text
  | ArchiveDuplicateImportHash AccountId Text
  | ArchiveMultipleBaselineScenarios
  deriving stock (Eq, Show)

-- | An archive that has already passed 'validateAndVerifyArchive' — the
-- constructor is deliberately not exported, so "Db.Archive.restoreLedgerArchive"
-- can only ever receive one that was actually checked.
newtype VerifiedArchive = VerifiedArchive LedgerArchiveV1
  deriving stock (Eq, Show)

verifiedLedger :: VerifiedArchive -> LedgerArchiveV1
verifiedLedger (VerifiedArchive l) = l

-- | The one place a whole 'LedgerArchiveV1' is checked for internal
-- consistency before any database row is ever touched (@docs\/phases\/gdpr-portable-bundle-spec.md@
-- §2): every entity id is positive and unique within its own table,
-- every foreign key resolves inside the archive itself, no
-- 'Domain.Transaction.Categorized' transaction targets a
-- 'Domain.Types.Tracking' account, every transfer has exactly two legs
-- on distinct accounts of matching budget status summing to
-- 'Domain.Types.zeroCents', every credit card's payment-category
-- coupling is well-formed and distinct per card, and the Track 6 Step
-- SET-4 generalized conservation law
-- ('Domain.Budget.rolloverMonthsWith', folded with 'Domain.Budget.effectivePolicy')
-- holds at every historical month.
validateAndVerifyArchive :: LedgerArchiveV1 -> Either (NonEmpty ArchiveError) VerifiedArchive
validateAndVerifyArchive ledger' =
  case NE.nonEmpty allErrors of
    Nothing -> Right (VerifiedArchive ledger')
    Just ne -> Left ne
  where
    allErrors =
      checkUniquePositive "accounts" (map (.id) ledger'.accounts)
        ++ checkUniquePositive "categoryGroups" (map (.id) ledger'.categoryGroups)
        ++ checkUniquePositive "categories" (map (.id) ledger'.categories)
        ++ checkUniquePositive "transactions" (map (.id) ledger'.transactions)
        ++ checkUniquePositive "recurringRules" (map (.id) ledger'.recurringRules)
        ++ checkUniquePositive "payeeRules" (map (.id) ledger'.payeeRules)
        ++ checkUniquePositive "forecastScenarios" (map (.id) ledger'.forecastScenarios)
        ++ checkUniquePositive "forecastEvents" (map (.id) allEvents)
        ++ checkUniquePositive "categoryGoals" (map fst ledger'.categoryGoals)
        ++ checkFks
        ++ checkTransfers accountsById ledger'.transactions
        ++ checkCategorizedOnBudget accountsById ledger'.transactions
        ++ checkCreditCardCoupling ledger'.accounts (map (.id) ledger'.categories)
        ++ checkConservation
          (fromMaybe defaultUserSettings ledger'.settings)
          ledger'.accounts
          ledger'.categories
          ledger'.assignments
          ledger'.transactions
        ++ checkDuplicateAssignments ledger'.assignments
        ++ checkDuplicateImportHashes ledger'.transactions
        ++ checkBaselineScenarios ledger'.forecastScenarios

    accountsById = Map.fromList [(a.id, a) | a <- ledger'.accounts]
    allEvents = concatMap (.events) ledger'.forecastScenarios

    accountIds = fromListIdSet (map (.id) ledger'.accounts)
    categoryIds = fromListIdSet (map (.id) ledger'.categories)
    categoryGroupIds = fromListIdSet (map (.id) ledger'.categoryGroups)
    recurringRuleIds = fromListIdSet (map (.id) ledger'.recurringRules)
    scenarioIds = fromListIdSet (map (.id) ledger'.forecastScenarios)

    requireMember :: IdKey id => Text -> IdSet id -> id -> [ArchiveError]
    requireMember label set i
      | memberIdSet i set = []
      | otherwise = [ArchiveUnknownReference label (idKeyInt i)]

    checkFks =
      concat
        [ requireMember "categories.groupId" categoryGroupIds cat.groupId | cat <- ledger'.categories ]
        ++ concat
          [ requireMember "accounts.paymentCategoryId" categoryIds pcid
          | a <- ledger'.accounts
          , Just pcid <- [a.paymentCategoryId]
          ]
        ++ concat
          [ requireMember "categoryGoals.categoryId" categoryIds cid | (cid, _) <- ledger'.categoryGoals ]
        ++ concat
          [ requireMember "transactions.accountId" accountIds tx.accountId | tx <- ledger'.transactions ]
        ++ concat
          [ requireMember "transactionLines.categoryId" categoryIds l.categoryId
          | tx <- ledger'.transactions
          , Categorized ls <- [tx.categorization]
          , l <- NE.toList ls
          ]
        ++ concat
          [ requireMember "transferLegs.counterAccountId" accountIds otherAcc
          | tx <- ledger'.transactions
          , TransferLeg _ otherAcc _ <- [tx.categorization]
          ]
        ++ concat
          [ requireMember "assignments.categoryId" categoryIds a.categoryId | a <- ledger'.assignments ]
        ++ concat
          [ requireMember "recurringRules.categoryId" categoryIds r.categoryId | r <- ledger'.recurringRules ]
        ++ concat
          [ requireMember "payeeRules.targetCategoryId" categoryIds cid
          | rule <- ledger'.payeeRules
          , Just cid <- [payeeRuleCategoryTarget rule.action]
          ]
        ++ concat
          [ requireMember "payeeRules.targetAccountId" accountIds aid
          | rule <- ledger'.payeeRules
          , Just aid <- [payeeRuleAccountTarget rule.action]
          ]
        ++ concat
          [ requireMember "forecastEvents.accountId" accountIds ev.accountId | ev <- allEvents ]
        ++ concat
          [ requireMember "forecastEvents.action.categoryId" categoryIds cid
          | ev <- allEvents
          , PlannedExpense cid <- [ev.action]
          ]
        ++ concat
          [ requireMember "forecastEvents.action.counterAccountId" accountIds aid
          | ev <- allEvents
          , PlannedTransfer aid <- [ev.action]
          ]
        ++ concat
          [ requireMember "forecastScenarios.ruleOverrides" recurringRuleIds rid
          | scenario <- ledger'.forecastScenarios
          , rid <- Map.keys scenario.ruleOverrides
          ]
        ++ concat
          [ requireMember "forecastScenarios.accountRates" accountIds aid
          | scenario <- ledger'.forecastScenarios
          , aid <- Map.keys scenario.accountRates
          ]
        ++ concat
          [ requireMember "forecastEvents.scenarioId" scenarioIds ev.scenarioId | ev <- allEvents ]

payeeRuleCategoryTarget :: PayeeRuleAction -> Maybe CategoryId
payeeRuleCategoryTarget (ActionCategory cid) = Just cid
payeeRuleCategoryTarget _ = Nothing

payeeRuleAccountTarget :: PayeeRuleAction -> Maybe AccountId
payeeRuleAccountTarget (ActionTransfer aid) = Just aid
payeeRuleAccountTarget _ = Nothing

-- | Strictly positive, unique ids (within @label@'s own table).
checkUniquePositive :: IdKey id => Text -> [id] -> [ArchiveError]
checkUniquePositive label ids =
  [ArchiveNonPositiveId label (idKeyInt i) | i <- ids, idKeyInt i <= 0]
    ++ [ArchiveDuplicateId label n | n <- duplicateInts]
  where
    duplicateInts = [NE.head grp | grp <- NE.group (sort (map idKeyInt ids)), length grp > 1]

-- | No two assignments may target the same @(categoryId, month)@ pair
-- (mirrors @migrations\/0001_initial_schema.sql@'s own @UNIQUE (category_id,
-- year, month)@ index) — AUDIT T71-03.
checkDuplicateAssignments :: [Assignment] -> [ArchiveError]
checkDuplicateAssignments as =
  [ ArchiveDuplicateAssignment cid (yearMonthToText ym)
  | grp <- NE.group (sort [(a.categoryId, a.month) | a <- as])
  , length grp > 1
  , let (cid, ym) = NE.head grp
  ]

-- | No two transactions on the same account may share an
-- 'Domain.Types.ImportHash' (mirrors @migrations\/0002_transaction_import_hash.sql@'s
-- own unique index) — AUDIT T71-03.
checkDuplicateImportHashes :: [Transaction] -> [ArchiveError]
checkDuplicateImportHashes txs =
  [ ArchiveDuplicateImportHash aid h
  | grp <- NE.group (sort [(tx.accountId, h) | tx <- txs, Just (ImportHash h) <- [tx.importHash]])
  , length grp > 1
  , let (aid, h) = NE.head grp
  ]

-- | At most one 'Domain.Projection.ForecastScenario' may be the
-- baseline — AUDIT T71-03.
checkBaselineScenarios :: [ForecastScenario] -> [ArchiveError]
checkBaselineScenarios scenarios
  | length (filter (.isBaseline) scenarios) > 1 = [ArchiveMultipleBaselineScenarios]
  | otherwise = []

-- | No 'Domain.Transaction.Categorized' transaction on a 'Domain.Types.Tracking'
-- account (Invariant 1's own on-budget requirement).
checkCategorizedOnBudget :: Map AccountId Account -> [Transaction] -> [ArchiveError]
checkCategorizedOnBudget accountsById txs =
  [ ArchiveCategorizedOnTrackingAccount tx.id
  | tx <- txs
  , Categorized _ <- [tx.categorization]
  , Just acc <- [Map.lookup tx.accountId accountsById]
  , acc.accountType == Tracking
  ]

-- | Every 'Domain.Types.TransferId' has exactly 2 legs, on two distinct
-- accounts of matching budget status, summing to 'Domain.Types.zeroCents',
-- and each leg's own @counterAccountId@ actually names the *other*
-- leg's real account (not merely some other, unrelated account that
-- happens to make the leg count/sum/budget-status checks pass —
-- AUDIT T71-03).
checkTransfers :: Map AccountId Account -> [Transaction] -> [ArchiveError]
checkTransfers accountsById txs = concatMap checkGroup (Map.toList grouped)
  where
    legs = [(tid, tx, otherAcc) | tx <- txs, TransferLeg tid otherAcc _ <- [tx.categorization]]
    grouped = Map.fromListWith (++) [(tid, [(tx, otherAcc)]) | (tid, tx, otherAcc) <- legs]
    checkGroup (tid, legGroup)
      | length legGroup /= 2 = [ArchiveInvalidTransfer tid "must have exactly 2 legs"]
      | otherwise = case legGroup of
          [(a, otherA), (b, otherB)]
            | a.accountId == b.accountId -> [ArchiveInvalidTransfer tid "both legs share the same account"]
            | mconcat (map (transactionAmount . fst) legGroup) /= zeroCents ->
                [ArchiveInvalidTransfer tid "legs do not sum to zero"]
            | otherA /= b.accountId || otherB /= a.accountId ->
                [ArchiveInvalidTransfer tid "a leg's counterAccountId does not name the other leg's own account"]
            | not (sameBudgetStatusOf a.accountId b.accountId) -> [ArchiveMixedBudgetStatusTransfer tid]
            | otherwise -> []
          _ -> []
    sameBudgetStatusOf aid bid =
      case (Map.lookup aid accountsById, Map.lookup bid accountsById) of
        (Just aAcc, Just bAcc) -> isOnBudget aAcc == isOnBudget bAcc
        _ -> True -- an unknown account is already reported separately via checkFks

-- | A 'Domain.Types.CreditCard' account must carry its own payment
-- category; every other account type must not. A payment category
-- belongs to at most one card (mirrors @migrations\/0012_credit_card_accounts.sql@'s
-- own unique index).
checkCreditCardCoupling :: [Account] -> [CategoryId] -> [ArchiveError]
checkCreditCardCoupling accounts validCategoryIds =
  [ ArchiveCreditCardCouplingInvalid a.id "CreditCard account is missing its payment category"
  | a <- accounts
  , a.accountType == CreditCard
  , isNothing a.paymentCategoryId
  ]
    ++ [ ArchiveCreditCardCouplingInvalid a.id "non-CreditCard account must not carry a payment category"
       | a <- accounts
       , a.accountType /= CreditCard
       , isJust a.paymentCategoryId
       ]
    ++ [ ArchiveCreditCardCouplingInvalid a.id "payment category is not shared by distinct cards"
       | a <- accounts
       , a.accountType == CreditCard
       , Just pcid <- [a.paymentCategoryId]
       , pcid `elem` validCategoryIds
       , (Map.findWithDefault 0 pcid paymentCategoryCounts :: Int) > 1
       ]
  where
    paymentCategoryCounts = Map.fromListWith (+) [(pcid, 1 :: Int) | a <- accounts, Just pcid <- [a.paymentCategoryId]]

-- | Folds 'Domain.Budget.rolloverMonthsWithDeltas' (with
-- 'Domain.Budget.effectivePolicy') across every historical month and
-- checks the Track 6 Step SET-4 generalized conservation law, which
-- reduces to 'Domain.Budget.budgetBalancesAccounts' when no credit
-- cards exist: @onBudgetBalanceTotal + cumulativeEnvelopeDelta ==
-- sum(available(every category)) + readyToAssign@, every month, where
-- @cumulativeEnvelopeDelta@ is the running sum (across months) of only
-- the *raw* credit-card reservation\/payoff deltas — never
-- @available(each card's payment category)@, which also absorbs any
-- unrelated manual 'Assignment' made directly onto that category and
-- so would falsely report a violation for one (AUDIT T71-02).
checkConservation :: UserSettings -> [Account] -> [Category] -> [Assignment] -> [Transaction] -> [ArchiveError]
checkConservation settings accounts categories assignments txs
  | null allMonths = []
  | otherwise =
      [ ArchiveConservationLawViolated (yearMonthToText mb.month)
      | (mb, cum) <- zip budgets cumulativeDeltas
      , not (holds mb cum)
      ]
  where
    categoriesById = Map.fromList [(c.id, c) | c <- categories]
    policyFor cid = maybe defaultCategoryRolloverPolicy (effectivePolicy settings) (Map.lookup cid categoriesById)

    categoryIdList = map (.id) categories
    activityMonths = map (.month) assignments ++ map (dayToYearMonth . (.date)) txs
    allMonths = case activityMonths of
      [] -> []
      (m0 : ms) -> monthsThrough (foldl' max m0 ms) assignments txs

    budgetsWithDeltas = rolloverMonthsWithDeltas policyFor accounts categoryIdList allMonths assignments txs
    budgets = map fst budgetsWithDeltas
    monthDeltaTotals = [mconcat (Map.elems d) | (_, d) <- budgetsWithDeltas]
    cumulativeDeltas = scanl1 (<>) monthDeltaTotals

    txsThrough m = filter ((<= m) . dayToYearMonth . (.date)) txs

    holds mb cum =
      onBudgetBalanceTotal accounts (txsThrough mb.month) <> cum
        == foldMap available mb.categoryMonths <> mb.readyToAssign
