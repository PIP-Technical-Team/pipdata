---
date: 2026-12-23
title: "generate_arrow_dataset() ignores module and welfare_type filters"
category: "bugs"
type: "bug"
language: "R"
tags: [arrow-generation, generate_arrow_dataset, survey_ids_from_inventory, inventory, module, welfare_type, data.table, scoping, gpwg]
root-cause: "Filters were lost by re-selecting rows on non-unique survey_id, and were no-ops because dt[...] resolved the argument names to same-named columns"
severity: "P1"
test-written: "yes"
fix-confirmed: "yes"
red-phase-confirmed: "yes"
expected-behavior-source: "user-requirement"
test-gap: "integration-gap"
---

# generate_arrow_dataset() ignores module and welfare_type filters

## Symptom
While regenerating legacy-schema Arrow files for release 20260401_TEST, this call:
`generate_arrow_dataset(inv_master, surveys = c(EGY = 2004), module = "ALL", welfare_type = "CON", overwrite = TRUE)`
processed both `EGY_2004_HIECS_CON_ALL` and `EGY_2004_HIECS_CON_GPWG`. It wrote an
unwanted GPWG parquet file into the same `version=` partition. piptm requires
exactly one parquet file per `version=` folder.

## Expected Behavior Source
User requirement. Only inventory rows that match `surveys`, `module` and
`welfare_type` are processed, and an excluded pip_id is never loaded or written.
For an inventory with `EGY_2004_HIECS_{CON,INC}_{ALL,GPWG}` sharing one
`survey_id`, `module = "ALL", welfare_type = "CON"` must process exactly
`EGY_2004_HIECS_CON_ALL`.

## Root Cause
There were two independent defects, and both had to be fixed:

1. **Re-selection on a non-unique key.** `generate_arrow_dataset()` received
   only the `survey_id`s from `survey_ids_from_inventory()`. It then re-selected
   rows with `inventory[survey_id %in% survey_ids]`. One `survey_id` maps to
   several pip_ids (ALL/GPWG × INC/CON), so this brought back every pip_id the
   filters had removed.
2. **data.table scoping collision.** In `survey_ids_from_inventory()`, the
   filters `dt[toupper(get("module")) %in% toupper(module)]` and
   `dt[welfare_type %in% toupper(welfare_type)]` are evaluated inside `dt[...]`.
   There, `module` and `welfare_type` resolve to the *columns*, not the function
   arguments, so each filter compared a column with itself and kept every row.
   This also affected direct callers of the exported `survey_ids_from_inventory()`.

## Reproduction Test
`tests/testthat/test-arrow-generation.R`:
- `generate_arrow_dataset processes only pip_ids matching module and welfare_type`.
  Uses mocks for `pipload::load_pip_deflated_data`, for
  `pipload::load_pip_master_inventory` (which must not be called), and for
  `prepare_for_arrow` and `write_survey_parquet`. Asserts that the loaded pip_ids,
  the written pip_ids and the result's `pip_id` are all exactly
  `"EGY_2004_HIECS_CON_ALL"`.
- `generate_arrow_dataset module filter alone keeps both welfare types, no GPWG`.
- `survey_ids_from_inventory applies module/welfare_type to rows (no column/arg collision)`.

## Test Gap
integration-gap. No test called `generate_arrow_dataset()` with filters on an
inventory where several pip_ids share one `survey_id`. The existing
welfare_type test rebuilt the row selection inline instead of calling the
function, and single-row inventories cannot show either defect. The scoping
no-op never surfaced because no test asserted that a filter actually removed a
row.

## Fix
`R/arrow_generation.R`:
- Moved the filtering into the internal helper `.filter_inventory()`, which returns
  the filtered rows. `survey_ids_from_inventory()` now returns
  `.filter_inventory(...)[["survey_id"]]`; its exported API is unchanged.
- `generate_arrow_dataset()` works directly on the filtered rows when it is given
  an inventory. The `survey_id %in% survey_ids` lookup is used only when a
  character vector of survey IDs is passed.
- The row index is computed outside `dt[...]`:

```r
keep <- toupper(dt[["module"]]) %in% toupper(module)
dt   <- dt[keep]
keep <- toupper(dt[["welfare_type"]]) %in% toupper(welfare_type)
dt   <- dt[keep]
```

## Lessons Learned
- **Never re-derive rows from a non-unique key.** Once a set of rows has been
  filtered, pass the rows along, not an ID column that maps back to several rows.
- **Function arguments named like columns are silently masked inside `dt[...]`.**
  `get("col")` only avoids the problem on the column side. Compute the logical
  index outside the brackets, or rename the argument locally.
- To close this class of integration gap, every filter test needs a fixture where
  the filter must actually remove a row (several pip_ids per survey_id), and it
  must assert the exact set of pip_ids processed.

## Related
- `2026-05-19-datatable-scoping-column-vs-argument.md`: the same scoping trap.
- `2026-04-03-generate-arrow-dataset-where-param-not-forwarded.md`: another
  argument lost in `generate_arrow_dataset()`.
