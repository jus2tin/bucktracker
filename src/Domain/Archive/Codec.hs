-- | Track 7 Step T7-1's portable ledger archive (AUDIT-40, split out of
-- the former ~1050-LOC @Domain.Archive@): the canonical JSON shape and
-- its @'Data.Aeson.FromJSON'@\/@'Data.Aeson.ToJSON'@ codecs — pure,
-- zero-'IO' (CLAUDE.md "Architecture").
--
-- Every sealed entity ('Domain.Account.Account', 'Domain.Category.Category',
-- 'Domain.Transaction.Transaction', 'Domain.Recurring.RecurringRule',
-- 'Domain.Import.Rules.PayeeRule', 'Domain.Projection.ForecastEvent', a
-- credit card's payment-category coupling, a 'Domain.Goal.CategoryGoal')
-- is decoded through its own real smart constructor\/validator — never
-- its raw, unexported data constructor — so a hand-edited or
-- bit-flipped archive file can never resurrect an entity the rest of
-- the codebase couldn't otherwise construct.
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
module Domain.Archive.Codec
  ( buildArchiveEnvelope
  , computePayloadSha256
  , verifyPayloadSha256
  ) where

import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), Value, encode, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Pair, Parser)
import qualified Data.ByteString.Lazy as LBS
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)

import Data.Int (Int64)
import Domain.Account (Account, mkAccountKind)
import Domain.Archive.Types
  ( ArchiveEnvelope (..)
  , LedgerArchiveV1 (..)
  , archiveFormat
  , archiveSchemaVersion
  )
import Domain.Budget (Assignment (..))
import Domain.Calendar (parseYearMonth, yearMonthToText)
import Domain.Category
  ( Category
  , CategoryGroup
  , GroupRole (SavingsGoalsGroup, StandardGroup)
  , inferGroupRoleFromName
  )
import Domain.Codec (AsTextEnum (..), TextEnum (..), textEnumFromText)
import Domain.Goal (CategoryGoal, goalKind, goalKindToText, goalTarget, goalTargetMonth, mkCategoryGoal)
import Domain.Id (AccountId, CategoryId, IdKey, RecurringRuleId, idKeyInt, mkPositiveId)
import Domain.Import (sha256Hex)
import Domain.Import.Rules
  ( PayeeRule
  , PayeeRuleAction (..)
  , mkPayeeRuleAction
  , payeeMatchModeToText
  , payeeRuleActionParts
  , validatePayeeRulePattern
  )
import Domain.Internal.Reconstruct
  ( AccountFields (..)
  , CategoryFields (..)
  , CategoryGroupFields (..)
  , ForecastEventFields (..)
  , PayeeRuleFields (..)
  , RecurringRuleFields (..)
  , TransactionFields (..)
  , unsafeMkTransferLeg
  , unsafeReconstructAccount
  , unsafeReconstructCategory
  , unsafeReconstructCategoryGroup
  , unsafeReconstructForecastEvent
  , unsafeReconstructPayeeRule
  , unsafeReconstructRecurringRule
  , unsafeReconstructTransaction
  )
import Domain.Percentage (BasisPoints, basisPointsValue, mkRawBasisPoints)
import Domain.Projection
  ( ForecastAction (..)
  , ForecastEvent
  , ForecastRuleOverride (..)
  , ForecastScenario (..)
  , forecastCadenceToText
  , mkAccountGrowthRate
  )
import Domain.Recurring
  ( RecurringRule
  , mkRecurringSchedule
  , scheduleAnchorMonth
  , scheduleCadence
  , validateRecurringInputs
  )
import Domain.Settings
  ( SurplusPolicy
  , UserSettings (..)
  , accentPaletteToText
  , defaultLandingToText
  , mkSurplusPolicy
  , numberLocaleToText
  , overspendPolicyToText
  , surplusPolicyCap
  , surplusPolicyTag
  , themeModeToText
  , uiDensityToText
  )
import Domain.Transaction
  ( Categorization (Categorized, Inflow)
  , Transaction
  , TransactionLine (..)
  , pattern TransferLeg
  )
import Domain.Types
  ( accountTypeToText
  , cadenceFromText
  , cadenceToText
  , cents
  , centsValue
  , dayOfMonthToInt
  , ibanToText
  , importHashToText
  , mkDayOfMonth
  , mkIban
  , mkImportHash
  , mkPositiveCents
  , monthOfYearToInt
  , positiveCentsToCents
  , transactionStatusToText
  )
import Domain.Validation (mkNonEmptyName, nonEmptyName, nonEmptyNameToText, validatePayee)

-- | Decodes a positive DB-key id from an archive's own JSON integer
-- (AUDIT-48) — 'fail's with a precise message instead of silently
-- wrapping a zero\/negative value the way the old
-- @XxxId . fromIntegral@ pattern used to.
parsePositiveId :: IdKey a => String -> Int64 -> Parser a
parsePositiveId label n = maybe (fail (label <> " must be a positive id, got " <> show n)) pure (mkPositiveId n)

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
  aid <- parsePositiveId "id" =<< o .: "id"
  rawName <- o .: "name"
  tyText <- o .: "accountType"
  ty <- parseEnumText "accountType" tyText
  archivedAt <- o .:? "archivedAt"
  ibanText <- o .:? "iban"
  lastReconciledAt <- o .:? "lastReconciledAt"
  paymentCategoryId <- traverse (parsePositiveId "paymentCategoryId") =<< o .:? "paymentCategoryId"
  name <- either (fail . show) pure (nonEmptyName "account" rawName)
  iban <- case ibanText of
    Nothing -> pure Nothing
    Just t -> case mkIban t of
      Just i  -> pure (Just i)
      Nothing -> fail ("invalid IBAN: " <> Text.unpack t)
  kind <-
    maybe
      (fail ("archived account " <> show (idKeyInt aid) <> " has an invalid accountType/paymentCategoryId pairing"))
      pure
      (mkAccountKind ty paymentCategoryId)
  pure $ unsafeReconstructAccount AccountFields
    { id = aid
    , name = name
    , kind = kind
    , archivedAt = archivedAt
    , iban = iban
    , lastReconciledAt = lastReconciledAt
    }

-- ** CategoryGroup

categoryGroupToJSON :: CategoryGroup -> Value
categoryGroupToJSON cg =
  object
    [ "id" .= idKeyInt cg.id
    , "name" .= cg.name
    , "archivedAt" .= cg.archivedAt
    , "sortOrder" .= cg.sortOrder
    , "isSavingsGroup" .= (cg.role == SavingsGoalsGroup)
    ]

-- | @isSavingsGroup@ (AUDIT-46) is read with '.:?', not '.:': an archive
-- written before @migrations\/0003_category_group_role.sql@ existed
-- never had this key at all, and must still restore cleanly — falling
-- back to the exact same case-insensitive @"Savings Goals"@ name match
-- 'inferGroupRoleFromName' already applies to a freshly created group,
-- so a pre-AUDIT-46 archive's own savings group round-trips into the
-- same 'GroupRole' it would have gotten from the migration's backfill.
categoryGroupFromJSON :: Value -> Parser CategoryGroup
categoryGroupFromJSON = withObject "CategoryGroup" $ \o -> do
  gid <- parsePositiveId "id" =<< o .: "id"
  rawName <- o .: "name"
  archivedAt <- o .:? "archivedAt"
  sortOrder <- o .: "sortOrder"
  isSavingsGroup <- o .:? "isSavingsGroup"
  name <- either (fail . show) pure (nonEmptyName "category group" rawName)
  let role = maybe (inferGroupRoleFromName name) (\b -> if b then SavingsGoalsGroup else StandardGroup) isSavingsGroup
  pure $ unsafeReconstructCategoryGroup CategoryGroupFields
    { id = gid, name = name, archivedAt = archivedAt, sortOrder = sortOrder, role = role }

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
  cid <- parsePositiveId "id" =<< o .: "id"
  gid <- parsePositiveId "groupId" =<< o .: "groupId"
  rawName <- o .: "name"
  archivedAt <- o .:? "archivedAt"
  sortOrder <- o .: "sortOrder"
  mOverspendText <- o .:? "overspendOverride"
  overspendOverride <- traverse (parseEnumText "overspendOverride") mOverspendText
  mSurplusV <- o .:? "surplusOverride"
  surplusOverride <- surplusOverrideFromJSON mSurplusV
  name <- either (fail . show) pure (nonEmptyName "category" rawName)
  pure $ unsafeReconstructCategory CategoryFields
    { id = cid
    , groupId = gid
    , name = name
    , archivedAt = archivedAt
    , sortOrder = sortOrder
    , overspendOverride = overspendOverride
    , surplusOverride = surplusOverride
    }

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
  cid <- parsePositiveId "categoryId" =<< o .: "categoryId"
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
  cid <- parsePositiveId "categoryId" =<< o .: "categoryId"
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
      , "importHash" .= fmap importHashToText tx.importHash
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
  cid <- parsePositiveId "categoryId" =<< o .: "categoryId"
  amt <- o .: "amountCents"
  pure (TransactionLine cid (cents amt))

transactionFromJSON :: Value -> Parser Transaction
transactionFromJSON = withObject "Transaction" $ \o -> do
  tid <- parsePositiveId "id" =<< o .: "id"
  accountId' <- parsePositiveId "accountId" =<< o .: "accountId"
  date' <- o .: "date"
  rawPayee <- o .: "payee"
  statusText <- o .: "status"
  status <- parseEnumText "status" statusText
  importHash <- fmap mkImportHash <$> o .:? "importHash"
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
      transferId <- parsePositiveId "transferId" =<< o .: "transferId"
      counterAccountId <- parsePositiveId "counterAccountId" =<< o .: "counterAccountId"
      amt <- o .: "amountCents"
      when (amt == 0) (fail "a transfer leg amount must not be zero")
      pure (unsafeMkTransferLeg transferId counterAccountId (cents amt))
    other -> fail ("unknown transaction kind: " <> Text.unpack other)
  payee <- either (fail . show) pure (validatePayee rawPayee)
  pure $ unsafeReconstructTransaction TransactionFields
    { id = tid
    , accountId = accountId'
    , date = date'
    , payee = payee
    , status = status
    , categorization = categorization
    , importHash = importHash
    }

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
  rid <- parsePositiveId "id" =<< o .: "id"
  rawName <- o .: "name"
  rawPayeeMatch <- o .: "payeeMatch"
  cid <- parsePositiveId "categoryId" =<< o .: "categoryId"
  amtCents <- o .: "amountCents"
  cadenceText <- o .: "cadence"
  anchorMonth <- o .:? "anchorMonth"
  expectedDayInt <- o .: "expectedDay"
  isFixed <- o .: "isFixedObligation"
  archivedAt <- o .:? "archivedAt"
  cadence <- maybe (fail ("unknown cadence: " <> Text.unpack cadenceText)) pure (cadenceFromText cadenceText)
  (validName, validPayee) <- either (fail . show) pure (validateRecurringInputs rawName rawPayeeMatch)
  amt <- maybe (fail "amountCents must be positive") pure (mkPositiveCents (cents amtCents))
  schedule <- either (fail . show) pure (mkRecurringSchedule cadence anchorMonth)
  expectedDay <- either (fail . show) pure (mkDayOfMonth expectedDayInt)
  pure $ unsafeReconstructRecurringRule RecurringRuleFields
    { id = rid
    , name = validName
    , payeeMatch = validPayee
    , categoryId = cid
    , amount = amt
    , schedule = schedule
    , expectedDay = expectedDay
    , isFixedObligation = isFixed
    , archivedAt = archivedAt
    }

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
  rid <- parsePositiveId "id" =<< o .: "id"
  rawPattern <- o .: "pattern"
  matchModeText <- o .: "matchMode"
  matchMode <- parseEnumText "matchMode" matchModeText
  actionV <- o .: "action"
  action <- flip (withObject "PayeeRuleAction") actionV $ \ao -> do
    kindText <- ao .: "kind"
    mCid <- traverse (parsePositiveId "targetCategoryId") =<< ao .:? "targetCategoryId"
    mAid <- traverse (parsePositiveId "targetAccountId") =<< ao .:? "targetAccountId"
    either (fail . show) pure (mkPayeeRuleAction kindText mCid mAid)
  priority <- o .: "priority"
  archivedAt <- o .:? "archivedAt"
  pattern' <- either (fail . show) pure (validatePayeeRulePattern rawPattern)
  pure $ unsafeReconstructPayeeRule PayeeRuleFields
    { id = rid
    , rulePattern = pattern'
    , matchMode = matchMode
    , action = action
    , priority = priority
    , archivedAt = archivedAt
    }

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
    "expense" -> PlannedExpense <$> (parsePositiveId "categoryId" =<< o .: "categoryId")
    "transfer" -> PlannedTransfer <$> (parsePositiveId "counterAccountId" =<< o .: "counterAccountId")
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
  eid <- parsePositiveId "id" =<< o .: "id"
  sid <- parsePositiveId "scenarioId" =<< o .: "scenarioId"
  rawName <- o .: "name"
  accountId' <- parsePositiveId "accountId" =<< o .: "accountId"
  actionV <- o .: "action"
  action <- forecastEventActionFromJSON actionV
  amtCents <- o .: "amountCents"
  cadenceText <- o .: "cadence"
  cadence <- parseEnumText "forecast cadence" cadenceText
  startDate' <- o .: "startDate"
  endDate' <- o .:? "endDate"
  expectedDayInt <- o .: "expectedDay"
  name <- either (fail . show) pure (mkNonEmptyName "forecast event" rawName)
  amt <- maybe (fail "amountCents must be positive") pure (mkPositiveCents (cents amtCents))
  expectedDay <- either (fail . show) pure (mkDayOfMonth expectedDayInt)
  pure $ unsafeReconstructForecastEvent ForecastEventFields
    { id = eid
    , scenarioId = sid
    , name = name
    , accountId = accountId'
    , action = action
    , amount = amt
    , cadence = cadence
    , startDate = startDate'
    , endDate = endDate'
    , expectedDay = expectedDay
    }

ruleOverrideToJSON :: ForecastRuleOverride -> Value
ruleOverrideToJSON PauseRule = object ["tag" .= ("pause" :: Text)]
ruleOverrideToJSON (OverrideAmount amt) =
  object ["tag" .= ("overrideAmount" :: Text), "amountCents" .= centsValue (positiveCentsToCents amt)]

ruleOverridePairToJSON :: (RecurringRuleId, ForecastRuleOverride) -> Value
ruleOverridePairToJSON (rid, ov) =
  object ["recurringRuleId" .= idKeyInt rid, "override" .= ruleOverrideToJSON ov]

ruleOverridePairFromJSON :: Value -> Parser (RecurringRuleId, ForecastRuleOverride)
ruleOverridePairFromJSON = withObject "ForecastRuleOverride" $ \o -> do
  rid <- parsePositiveId "recurringRuleId" =<< o .: "recurringRuleId"
  ovV <- o .: "override"
  ov <- flip (withObject "ForecastRuleOverride") ovV $ \oo -> do
    tag <- oo .: "tag"
    case tag :: Text of
      "pause" -> pure PauseRule
      "overrideAmount" -> do
        amtCents <- oo .: "amountCents"
        maybe (fail "amountCents must be positive") (pure . OverrideAmount) (mkPositiveCents (cents amtCents))
      other -> fail ("unknown rule override tag: " <> Text.unpack other)
  pure (rid, ov)

accountRatePairToJSON :: (AccountId, BasisPoints) -> Value
accountRatePairToJSON (aid, bp) = object ["accountId" .= idKeyInt aid, "annualRateBp" .= basisPointsValue bp]

accountRatePairFromJSON :: Value -> Parser (AccountId, BasisPoints)
accountRatePairFromJSON = withObject "AccountGrowthRate" $ \o -> do
  aid <- parsePositiveId "accountId" =<< o .: "accountId"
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
  sid <- parsePositiveId "id" =<< o .: "id"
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
