# Load DLW survey data and prepare it for the PIP pipeline

Loads a survey from the datalibweb (DLW) storage using
[`pipload::load_dlw_data()`](https://pip-technical-team.github.io/pipload/reference/load_dlw_data.html),
converts it to a `data.table`, attaches survey-ID components as
attributes, and adds the PIP class.

## Usage

``` r
inv_dlw_load(inv)
```

## Arguments

- inv:

  A one-row data.frame (or data.table) from the DLW inventory. Must
  contain a `survey_id` column. When present, `latest_version_id`
  selects the validated raw version. For a valid, available row with a
  `file_path`, use only its `.qs2` filename in the configured DLW store,
  preserving its spelling. The stem must match `survey_id` apart from
  letter case, the extension is checked without regard to case, and the
  row must supply an exact version ID. Rows without a filename keep the
  legacy `survey_id` lookup.

## Value

A `data.table` with PIP class and survey-ID attributes.

## See also

Other pd_process_data pipeline:
[`add_attr()`](https://pip-technical-team.github.io/pipdata/reference/add_attr.md),
[`aux_hash_candidates()`](https://pip-technical-team.github.io/pipdata/reference/aux_hash_candidates.md),
[`build_pip_inventory()`](https://pip-technical-team.github.io/pipdata/reference/build_pip_inventory.md),
[`create_attr()`](https://pip-technical-team.github.io/pipdata/reference/create_attr.md),
[`data_to_dt()`](https://pip-technical-team.github.io/pipdata/reference/data_to_dt.md),
[`filter_aux_data()`](https://pip-technical-team.github.io/pipdata/reference/filter_aux_data.md),
[`filter_aux_inv()`](https://pip-technical-team.github.io/pipdata/reference/filter_aux_inv.md),
[`fix_year_var()`](https://pip-technical-team.github.io/pipdata/reference/fix_year_var.md),
[`get_aux_hashes()`](https://pip-technical-team.github.io/pipdata/reference/get_aux_hashes.md),
[`inv_to_process()`](https://pip-technical-team.github.io/pipdata/reference/inv_to_process.md),
[`log_report()`](https://pip-technical-team.github.io/pipdata/reference/log_report.md),
[`pd_aux_attr()`](https://pip-technical-team.github.io/pipdata/reference/pd_aux_attr.md),
[`pd_deflation()`](https://pip-technical-team.github.io/pipdata/reference/pd_deflation.md),
[`pd_run_pipeline()`](https://pip-technical-team.github.io/pipdata/reference/pd_run_pipeline.md),
[`resolve_force_surveys()`](https://pip-technical-team.github.io/pipdata/reference/resolve_force_surveys.md),
[`save_pip_data()`](https://pip-technical-team.github.io/pipdata/reference/save_pip_data.md),
[`survey_id_to_attr()`](https://pip-technical-team.github.io/pipdata/reference/survey_id_to_attr.md),
[`valid_dlw_load()`](https://pip-technical-team.github.io/pipdata/reference/valid_dlw_load.md)
