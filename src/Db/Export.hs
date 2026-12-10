-- | Track G Step G-4's one read-snapshot for the Ledger Export Center
-- (@GET \/export\/ledger.csv@\/@.json@): accounts, category groups\/
-- categories, every assignment ever made, every transaction, every
-- recurring rule, every payee rule, and every (unarchived) forecast
-- scenario — all on one consistent 'Db.Tx.withReadTx' snapshot, so a
-- concurrent write (a category archived, a rule saved) mid-export can
-- never leave the two files describing two different moments in time.
module Db.Export
  ( ExportSnapshot (..)
  , loadExportSnapshot
  ) where

import qualified Db.Account as Account
import qualified Db.Assignment as Assignment
import qualified Db.Category as Category
import qualified Db.Forecast as Forecast
import Db.Handle (DbConn, unwrapDbConn, wrapDbConn)
import qualified Db.PayeeRule as PayeeRule
import qualified Db.Recurring as Recurring
import qualified Db.Settings as Settings
import qualified Db.Transaction as Transaction
import Db.Tx (readTxConn, withReadTx)
import Domain.Account (Account)
import Domain.Budget (Assignment)
import Domain.Category (Category, CategoryGroup)
import Domain.Import.Rules (PayeeRule)
import Domain.Projection (ForecastScenario)
import Domain.Recurring (RecurringRule)
import Domain.Settings (UserSettings)
import Domain.Transaction (Transaction)

data ExportSnapshot = ExportSnapshot
  { settings       :: UserSettings
  , accounts       :: [Account]
  , categoryGroups :: [CategoryGroup]
  , categories     :: [Category]
  , assignments    :: [Assignment]
  , transactions   :: [Transaction]
  , recurringRules :: [RecurringRule]
  , payeeRules     :: [PayeeRule]
  , scenarios      :: [ForecastScenario]
  } deriving stock (Eq, Show)

-- | "Api.Export"'s own single pool checkout per request (Track B
-- §1.4): every collection below is read off the exact same 'ReadTx',
-- composing the same @*Tx@ helpers 'Db.Forecast.loadForecastSnapshot'\/
-- 'Db.Import.loadImportPageSnapshot' already use, plus
-- 'Db.PayeeRule.listPayeeRulesTx' (neither of those two snapshots
-- needs payee rules, so this is its own, export-specific combination).
-- @settings@ (AUDIT-39) was previously fetched by two of
-- "Api.Export"'s handlers via their own separate, unlocked
-- 'Db.Settings.getUserSettings' call.
loadExportSnapshot :: DbConn -> IO ExportSnapshot
loadExportSnapshot dbConn = withReadTx (unwrapDbConn dbConn) $ \tx -> do
  let txConn = wrapDbConn (readTxConn tx)
  settings' <- Settings.getUserSettingsTx tx
  accs <- Account.listAccounts txConn
  groups <- Category.listCategoryGroups txConn
  cats <- Category.listCategories txConn
  assigns <- Assignment.listAllAssignmentsTx tx
  txs <- Transaction.listAllTransactionsTx tx
  rules <- Recurring.listRecurringRulesTx tx
  payeeRulesList <- PayeeRule.listPayeeRulesTx tx
  scenarios <- Forecast.listForecastScenariosTx Forecast.ActiveScenariosOnly tx
  pure
    ExportSnapshot
      { settings = settings'
      , accounts = accs
      , categoryGroups = groups
      , categories = cats
      , assignments = assigns
      , transactions = txs
      , recurringRules = rules
      , payeeRules = payeeRulesList
      , scenarios = scenarios
      }
