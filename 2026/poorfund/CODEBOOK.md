# Codebook

The file-level inventory gives the source within the historical project, the number of distributed rows, the number excluded by source, and every omitted source column. For the combined probate count file, the rows are newly calculated aggregates. See [data inventory](docs/data_inventory.csv). The companion dictionary gives each distributed field, its parsing type, and monetary units where encoded in the field name. See [variable definitions](docs/variable_definitions.csv).

| Observation | Key and interpretation |
|---|---|
| Annual ledger account | `account_id` identifies an account in one surviving ledger. Use `year`, `institutional_debtor` and `ledger_fragment` to recover the exhibit population. A missing ledger is a gap in observation. |
| Debtor spell | `spell_id` joins account-years assigned to the same spell. `first_year` and `last_year` delimit observation. Entry, exit and censoring fields distinguish an observed transition from disappearance at the edge of the records. |
| Debt chain | `debt_chain_id` links spells across accepted transfers. A change of debtor can therefore end a spell while the underlying claim continues. |
| Register entry | Original row order aligns `register_entry_classification_v3.csv` with `loans_real_v3.csv`; they include undated and out-of-period entries. `classification` distinguishes new advances, takeovers, brought-forward balances and unclear entries. `volume_reference_present` records whether the workbook supplied a volume reference. |
| Annual fund series | One calendar year per row. Opening capital is a stock on 1 January. Income and relief are flows during the year. |
| Collection and loss | A booked write-off uses `count_in_loss_total`. Positive entries give gross losses. Recoveries reduce net loss. Bound A and bound B in the loss files are alternative treatments of unresolved claims. The loss tables specify the denominator (principal advanced or book-years). |
| Probate | A claim belongs to a document and has a creditor class and instrument code. An inventory may contain several claims and may owe several deaconries. For shares and incidence, use the denominators and creditor groups in the verification tables. |
| Census linkage | Loan-event and panel identifiers link register entries to tax units or households. `in_55` flags the main before-and-after household sample. Eligibility depends on observations on both sides of entry. |

## Amounts, rates and time

The historical ledger records guilders, stuivers and penningen. Convert a triplet as guilders + stuivers/20 + penningen/320. One rixdollar equals three guilders before 1744 and 2.4 thereafter. Variables ending in `_const_unit` use post-1744 guilders, and `_rixdollars` and monetary `_rd` fields use rixdollars. Constant currency units remove the 1744 unit change. Real series additionally adjust for prices, with the 1770s as base. Opening stocks use the previous year's price index and annual flows use the current year's index.

Checked fields incorporate the historical build's reconciliations. The panel's `posting_codes_json` is an ordered array of posting side, category and amount, stripped of posting text. The arrears helper sums eligible credits within each account-year before classifying missed payments. An annual missed charge, accrued interest carried in a balance, and a realised loss have separate measures. The collection, arrears, loss and return analyses in Table 1 begin in 1719.

Shares and rates commonly enter as fractions. Exhibit scripts multiply by 100 for percentages where indicated. IRRs are spell-level internal rates of return, conditional on the cash-flow identification rules. Quantiles, interval bounds, censoring status and eligibility flags should be retained when comparing groups. Blank CSV fields mean missing or inapplicable. A recorded zero remains zero.

## Following a number

For the lifetime collection envelope, start with Table 1 in the output map, then inspect the observed and imputed charges and conditional bounds in `data/fund_lifetime_stockflow_bounds_v3.csv`. For the individual write-offs, use Table A3, its source-row identifiers and the checked gross and recovered amounts in `data/fund_writeoffs_v3.csv`. The paper's 16 positive entries are distinct from its count of 15 debtors.

