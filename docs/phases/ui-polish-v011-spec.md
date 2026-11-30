# UI & UX Polish Specification (`v0.1.1` — Pre-Track-C Visual & Ergonomic Pass)

- **Date:** 2026-11-30
- **Author:** Carbon / Gemini (Architect), for Claude (Developer) & Justin (Product Owner)
- **Prerequisite Release:** `v0.1.0` (`6d1fd85`)
- **Scope:** Pure HTML/CSS/UX refinement across `static/app.css`, `static/app.js`, `src/Api/{Html,Transactions,Budget,Accounts,Categories}.hs`, and `test/Api/TransactionsSpec.hs` — zero DB schema changes, zero `Domain.*` changes, strict `style-src 'self'; script-src 'self'` CSP preserved.

---

## 1. Dark/Light Theme Meta & Accessible Status Banners (`src/Api/Html.hs`, `static/app.css`)

1. **Early viewport color-scheme hint (`src/Api/Html.hs`):**
   - In `page`'s `<head>` (right after `viewport`), add:
     ```haskell
     meta_ [name_ "color-scheme", content_ "light dark"]
     ```
     so the browser sets the root canvas and native scrollbars/date-pickers to dark or light mode before stylesheets finish loading.
2. **Accessible, theme-aware `.banner` alerts (`src/Api/Html.hs`, `static/app.css`):**
   - Replace hardcoded `.error { color: #a00; }` / `.success { color: #070; }` (which have poor contrast on Pico's `#13171f` dark background and rely on color alone) with Pico's calibrated light/dark semantic tokens (`--pico-del-color` / `--pico-ins-color`) plus structural borders and non-color prefixes (WCAG 1.4.1 / 1.4.3 + Forced Colors compatibility):
   - In `src/Api/Html.hs`:
     ```haskell
     errorBanner :: Maybe Text -> Html ()
     errorBanner Nothing = mempty
     errorBanner (Just msg) =
       p_ [class_ "banner error", role_ "alert"] $ do
         strong_ "Error: "
         toHtml msg

     successBanner :: Maybe Text -> Html ()
     successBanner Nothing = mempty
     successBanner (Just msg) =
       p_ [class_ "banner success", role_ "status"] $ do
         strong_ "OK: "
         toHtml msg
     ```
     *(Use `makeAttribute "role"` in `Api.Html` if Lucid's `role_` isn't imported/in scope. Keeping `toHtml msg` unchanged preserves every existing `bodyContains` test substring.)*
   - In `static/app.css`:
     ```css
     .banner {
       padding: 0.65rem 1rem;
       border-radius: var(--pico-border-radius);
       border: 1px solid var(--pico-muted-border-color);
       border-inline-start-width: 0.25rem;
       background-color: var(--pico-card-background-color);
       margin-block-end: var(--pico-spacing);
     }
     .banner.error {
       color: var(--pico-del-color);
       border-color: var(--pico-form-element-invalid-border-color);
       border-inline-start-color: var(--pico-del-color);
     }
     .banner.success {
       color: var(--pico-ins-color);
       border-color: var(--pico-form-element-valid-border-color);
       border-inline-start-color: var(--pico-ins-color);
     }
     ```

---

## 2. Horizontal Month Navigation Bar & RTA Callout (`/budget`, `/transactions`, `static/app.css`)

1. **Horizontal `ul.month-nav` (`static/app.css`):**
   - Keep `<ul class="month-nav">` in `Api.Budget` and `Api.Transactions` (never `<nav>`, which fragment-vs-page tests check for absence!).
   - Style `ul.month-nav` as a horizontal flex bar with zero list bullets:
     ```css
     ul.month-nav {
       display: flex;
       align-items: center;
       gap: 0.75rem;
       list-style: none;
       padding: 0;
       margin-block: 0 var(--pico-spacing);
     }
     ul.month-nav > li {
       list-style: none;
       margin: 0;
       padding: 0;
     }
     ul.month-nav > li:nth-child(2) {
       font-weight: 700;
       font-size: 1.05rem;
       font-variant-numeric: tabular-nums;
       min-inline-size: 5.5rem;
       text-align: center;
     }
     ul.month-nav a {
       display: inline-block;
       padding: 0.3rem 0.75rem;
       border: 1px solid var(--pico-secondary-border);
       border-radius: var(--pico-border-radius);
       color: var(--pico-secondary);
       text-decoration: none;
       font-size: 0.875rem;
     }
     ul.month-nav a:hover {
       border-color: var(--pico-secondary-hover-border);
       color: var(--pico-secondary-hover);
       background-color: var(--pico-card-background-color);
     }
     ```
2. **Ready to Assign callout (`src/Api/Budget.hs`):**
   - Add `class_ "rta-banner"` to `readyToAssignBanner` (`p_ [class_ "rta-banner"] (toHtml ("Ready to Assign: " <> centsToEuroText rta))` — exact text preserved for `Api.BudgetSpec`!) and style `.rta-banner` in `static/app.css` as a clean inline card (`display: inline-block; padding: 0.6rem 1rem; font-weight: 600; font-variant-numeric: tabular-nums; background-color: var(--pico-card-background-color); border: 1px solid var(--pico-muted-border-color); border-radius: var(--pico-border-radius); margin-block-end: var(--pico-spacing);`).

---

## 3. Right-Aligned Numeric Headers, Tabular Figures & Responsive Tables

1. **Right-align every numeric `<th>` to match `<td class="amount">`:**
   - `src/Api/Transactions.hs` (`transactionsTable`): `th_ [class_ "amount"] "Amount"`.
   - `src/Api/Accounts.hs` (`accountsTable`): `th_ [class_ "amount"] "Balance"`.
   - `src/Api/Budget.hs` (`budgetTable`): `th_ [class_ "amount"]` on `"Carried In"`, `"Assigned"`, `"Activity"`, and `"Available"`; add `class_ "group-header"` on `groupSection`'s `tr_` so category-group headings get subtle section styling (`.group-header th { background-color: var(--pico-card-sectioning-background-color); font-size: 0.82rem; text-transform: uppercase; letter-spacing: 0.04em; color: var(--pico-muted-color); }`).
2. **Tabular numerals & keyboard-scrollable table region (`static/app.css`, `src/Api/*`):**
   - Update `.amount` in `static/app.css`:
     ```css
     .amount {
       text-align: right;
       font-variant-numeric: tabular-nums;
       white-space: nowrap;
     }
     ```
   - Wrap the main data `<table>` on `/transactions`, `/budget`, `/accounts`, and `/categories` in `<div class="table-wrapper" tabindex="0" role="region" aria-label="...">` (using `.table-wrapper { overflow-x: auto; max-inline-size: 100%; margin-block-end: var(--pico-spacing); }` in `static/app.css`) so wide tables scroll cleanly by keyboard or touch on narrow windows without horizontal page overflow.
3. **Inline `/budget` `Assigned` affordance (`src/Api/Budget.hs`, `static/app.css`):**
   - Add `class_ "inline-assign-display"` to the `notEditing` `span_` and `class_ "inline-assign-input"` to the `editing` `input_` in `assignedCell`:
     - `.inline-assign-display`: `cursor: pointer; border-block-end: 1px dashed var(--pico-muted-color); padding: 0.1rem 0.25rem;` (clear visual cue that the number is clickable).
     - `.inline-assign-input`: `inline-size: 7rem; text-align: right; padding: 0.2rem 0.45rem; margin: 0; font-variant-numeric: tabular-nums; height: auto;` (no row-height jump when editing).

---

## 4. Quick-Entry Toolbar & Card Drawers on `/transactions` (`src/Api/Transactions.hs`, `static/app.css`, `static/app.js`)

1. **Horizontal button toolbar instead of 3 full-width stacked accordions (`src/Api/Transactions.hs`):**
   - Wrap `newSpendingForm`, `newInflowForm`, and `newTransferForm` (place **New Expense** first as the primary daily action, then **New Inflow**, then **New Transfer**) inside `div_ [class_ "entry-toolbar"]`.
   - On each `<details>` (`#new-expense-details`, `#new-inflow-details`, `#new-transfer-details`), add `class_ "entry-drawer"` and `makeAttribute "name" "entry-drawer"` (mutually exclusive `<details>` group).
   - Style each `<summary>` as a compact button with its chevron adjacent to the label text (never floated to the far right edge) and a subtle `<kbd>` shortcut hint:
     - Expense: `summary_ [role_ "button", class_ "outline"] ("+ New Expense " <> kbdHint "n")` (i.e. `do { "+ New Expense "; kbd_ "n" }`)
     - Inflow: `summary_ [role_ "button", class_ "secondary outline"] $ do { "+ New Inflow "; kbd_ "i" }`
     - Transfer: `summary_ [role_ "button", class_ "secondary outline"] $ do { "+ New Transfer "; kbd_ "t" }`
   - Inside the three entry forms (and their matching `edit*Form` counterparts):
     - Group top-level inputs (`account`, `date`, `payee`, `amount` / `receiptTotal`) in `div_ [class_ "form-grid"]` so fields sit horizontally on desktop and stack cleanly on mobile.
     - Style `.split-line` as a 3-column row (`grid-template-columns: minmax(10rem, 1fr) 11rem auto; gap: 0.5rem; align-items: center; margin-block-end: 0.5rem;`) with `margin: 0` on inputs/buttons inside `.split-line`, and `class_ "secondary outline btn-sm"` on `"+ Add split line"` and `"Remove"`.
2. **Exclusive drawer fallback in `static/app.js`:**
   - In the `keydown` listener (`n` / `i` / `t`), close any other open `.entry-drawer[open]` before setting `details.open = true` so keyboard shortcuts and browsers without `HTMLDetailsElement.prototype.name` behave identically.
3. **CSS for `.entry-toolbar` & `.entry-drawer` (`static/app.css`):**
   ```css
   .entry-toolbar {
     display: flex;
     flex-wrap: wrap;
     gap: 0.6rem;
     align-items: flex-start;
     margin-block-end: var(--pico-spacing);
   }
   details.entry-drawer {
     margin: 0;
   }
   details.entry-drawer[open] {
     flex: 1 1 100%;
   }
   details.entry-drawer > summary[role="button"] {
     display: inline-flex;
     align-items: center;
     gap: 0.45rem;
     inline-size: auto;
     margin: 0;
     padding: 0.4rem 0.85rem;
     font-size: 0.875rem;
   }
   details.entry-drawer > summary::after,
   details.edit-toggle > summary::after {
     float: none;
     display: inline-block;
     margin-inline-start: 0.2rem;
   }
   details.entry-drawer > form {
     margin-block: 0.6rem 0;
     padding: 1rem;
     background-color: var(--pico-card-background-color);
     border: 1px solid var(--pico-muted-border-color);
     border-radius: var(--pico-border-radius);
   }
   .form-grid {
     display: grid;
     grid-template-columns: repeat(auto-fit, minmax(11rem, 1fr));
     gap: 0.75rem;
     align-items: end;
     margin-block-end: 0.75rem;
   }
   .form-grid input,
   .form-grid select,
   .form-grid button,
   .split-line input,
   .split-line select,
   .split-line button {
     margin-block-end: 0;
   }
   ```

---

## 5. Compact Row Actions, Full-Width Sub-Row Edit Panel & Visual Hierarchy

1. **Eliminate table `<form>` margins & oversized primary-blue row buttons (`static/app.css`):**
   ```css
   td form {
     margin: 0;
     display: inline-block;
   }
   .btn-sm,
   details.edit-toggle > summary[role="button"].btn-sm {
     padding: 0.25rem 0.6rem;
     font-size: 0.8125rem;
     line-height: 1.2;
     inline-size: auto;
     margin: 0;
   }
   .btn-danger {
     --pico-color: var(--pico-del-color);
     --pico-border-color: var(--pico-del-color);
     color: var(--pico-del-color);
     border-color: var(--pico-del-color);
   }
   .btn-danger:hover,
   .btn-danger:focus {
     background-color: color-mix(in oklab, var(--pico-del-color) 14%, transparent);
     color: var(--pico-del-color);
     border-color: var(--pico-del-color);
   }
   ```
   *(Note per web color guidance: mix `in oklab`, never `in oklch`, when mixing with `transparent`/neutrals.)*
2. **Consolidate `/transactions` trailing columns & prevent `Edit` from squishing columns (`src/Api/Transactions.hs`, `static/app.css`):**
   - Change `transactionsTable` headers from 9 columns (`3` trailing blank `""` headers) to **7 columns**:
     `["Date", "Account", "Payee", "Category", "Amount", "Status", ""]` (with `class_ "amount"` on `"Amount"` and `class_ "actions-col"` on the trailing `""` header).
   - In `transactionRow`:
     - Render `<tr class="tx-row">`: the 6 data cells (wrapping `transactionStatusToText` in `<span class="status-badge status-<status>">` while keeping the exact lowercase status string inside!), followed by **one** `<td class="actions-cell">` containing `<div class="row-actions">`:
       - `clearButton`: `class_ "secondary outline btn-sm"`
       - When **not** `isLockedTransaction`: `<details id="edit-details-<id>" class="edit-toggle"><summary role="button" class="secondary outline btn-sm">Edit</summary></details>` (containing **only** `<summary>` so toggling it never changes the column's width!).
       - `deleteButton`: `class_ "outline btn-sm btn-danger"` (distinct destructive styling, never primary blue!).
     - Immediately after `<tr class="tx-row">`, when **not** `isLockedTransaction`, emit a companion row in `<tbody>`:
       ```haskell
       tr_ [class_ "tx-edit-row"] $
         td_ [colspan_ "7"] $
           div_ [class_ "edit-panel"] $
             case txCategorization tx of
               Inflow amt -> editInflowForm csrf accounts tx amt
               TransferLeg _ counterpartAcc amt -> editTransferForm csrf accounts tx counterpartAcc amt
               Categorized ls -> editSpendingForm csrf accounts categories tx ls
       ```
   - Reveal `tr.tx-edit-row` purely in CSS via `:has()` (zero JS required, progressive enhancement intact, `Escape` in `app.js` closes it automatically, and `.table-wrapper` never clips it!):
     ```css
     tr.tx-edit-row {
       display: none;
     }
     tr.tx-row:has(details.edit-toggle[open]) + tr.tx-edit-row {
       display: table-row;
     }
     .edit-panel {
       padding: 0.9rem 1rem;
       background-color: var(--pico-card-background-color);
       border: 1px solid var(--pico-muted-border-color);
       border-radius: var(--pico-border-radius);
     }
     .edit-panel form {
       display: block;
       margin: 0;
     }
     .actions-col,
     .actions-cell {
       text-align: right;
       white-space: nowrap;
     }
     .row-actions {
       display: inline-flex;
       align-items: center;
       justify-content: flex-end;
       gap: 0.35rem;
     }
     details.edit-toggle {
       display: inline-block;
       margin: 0;
     }
     ```
3. **Compact forms & buttons on `/accounts` and `/categories` (`src/Api/Accounts.hs`, `src/Api/Categories.hs`):**
   - `Archive` / `Unarchive` buttons on `/accounts` and `/categories`: add `class_ "secondary outline btn-sm"`. *(Keep the button inner text strictly `"Archive"` / `"Unarchive"` with no trailing whitespace so `bodyContains "Archive<"` in `AccountsSpec` and `CategoriesSpec` continues to pass!)*
   - `newAccountForm`, `newCategoryGroupForm`, `newCategoryForm`: lay out inputs + submit button inline via `div_ [class_ "form-grid"]` so creating an account or category takes 1 compact horizontal row instead of 3 full-width stacked inputs.
   - `reconcileForm` on `/accounts`: lay out the `statementBalance` input and `Reconcile` button (`class_ "secondary outline btn-sm"`) inline (`div_ [class_ "reconcile-inline"]`), and style `Create Backup` (`backupButton`) with `class_ "secondary outline"`.

---

## 6. Multi-Line & Same-Category Split Display (`src/Api/Transactions.hs`, `test/Api/TransactionsSpec.hs`)

Multiple split lines targeting the same category (e.g. two separate items on one receipt) are **explicitly allowed** by Product Owner decision. Make multi-line splits unambiguous in the register:

1. **`categorizationText` in `src/Api/Transactions.hs`:**
   - **Single-line `Categorized (l :| [])`:** render just `categoryNameFor categories (tlCategory l)` (no redundant amount, since the row's `Amount` column already shows it).
   - **Multi-line `Categorized ls` (`2+` lines):** include each line's signed euro amount via `centsToEuroText (tlAmount l)`:
     ```haskell
     categorizationText _ categories (Categorized (l :| [])) =
       categoryNameFor categories (tlCategory l)
     categorizationText _ categories (Categorized ls) =
       Text.intercalate
         ", "
         [ categoryNameFor categories (tlCategory l) <> " (" <> centsToEuroText (tlAmount l) <> ")"
         | l <- toList ls
         ]
     ```
     Example: two `€30.00` and `€20.00` lines on `Groceries` render `"Groceries (-30.00), Groceries (-20.00)"`; a purchase + refund renders `"Groceries (-40.00), Household (15.00)"`.
2. **Tests (`test/Api/TransactionsSpec.hs`):**
   - Update the two existing multi-line `categorizationText` assertions (`L203`: `"Groceries (-40.00), Household (-24.30)"`; `L232`: `"Cat1 (-10.00), Cat2 (-10.00), Cat3 (-10.00), Cat4 (-10.00), Cat5 (-10.00)"`).
   - Add a unit/API test confirming a 2-line split on the **same** category (`30.00` and `20.00`) succeeds, records `-50.00` total, and renders `"<CatName> (-30.00), <CatName> (-20.00)"`.
