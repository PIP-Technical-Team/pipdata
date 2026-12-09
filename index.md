# Prepare survey data for PIP

pipdata · Data pipeline

Follow the path from DataLibWeb inputs to cleaned, deflated and
validated survey data for poverty and inequality estimates.

[Start here](#start-here)[Function
reference](https://pip-technical-team.github.io/pipdata/reference/index.md)

## Start here

Start with a completed validation inventory in an authorized PIP
environment. The executor checks dependencies for the clean, metadata
and deflate stages. Inspect its returned result to see which work ran.

``` r

result <- pipdata::pd_run_pipeline(inv = validated_inventory)
names(result)
```

## Guides and reference

### [Pipeline overview](https://pip-technical-team.github.io/pipdata/articles/PIP-data-pipeline.md)

Follow the stages from raw inputs to prepared records.

### [Validate inputs](https://pip-technical-team.github.io/pipdata/articles/Validating-Data.md)

Review survey checks and validation outputs.

### [Process surveys](https://pip-technical-team.github.io/pipdata/articles/Processing-Data.md)

Follow cleaning, metadata and deflation.

### [Incremental execution](https://pip-technical-team.github.io/pipdata/reference/pd_run_pipeline.md)

Inspect the input contract and stage results.

## Installation

For a coordinated installation, use the [MetaPIP setup
guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).
