# Prepare survey data for PIP

pipdata · Data pipeline

Follow the path from DataLibWeb inputs to cleaned, deflated and
validated survey data for poverty and inequality estimates.

[Install](#installation)[Start here](#start-here)[Function
reference](https://pip-technical-team.github.io/pipdata/reference/index.md)

Start here when harmonized survey files need to become inputs the
estimation code can use. The package validates selected surveys,
standardizes their structure, attaches metadata and deflates welfare.
The incremental executor can run the stages selected by a validation
inventory.

## Installation

Use R 4.4 or later. The installer follows the GitHub dependency
revisions recorded in `DESCRIPTION`. Running the pipeline also requires
DataLibWeb and PIP storage access.

``` r

if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak("PIP-Technical-Team/pipdata@PROD", dependencies = NA)
library(pipdata)
```

For coordinated setup and pinned versions, see the [MetaPIP setup
guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).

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

## Where it fits

pipdata prepares harmonized surveys using auxiliary inputs managed by
pipaux. Use pipload to access prepared data before estimating
indicators.

**From inputs to indicators** · Prepare data → Estimate indicators →
Serve results

### Prepare

- [pipaux](https://pip-technical-team.github.io/pipaux/)
- [pipdata](https://pip-technical-team.github.io/pipdata/)
- [pipload](https://pip-technical-team.github.io/pipload/)

### Estimate

- [wbpip](https://pip-technical-team.github.io/wbpip/)
- [pipster](https://pip-technical-team.github.io/pipster/)

### Serve

- [pipapi](https://pip-technical-team.github.io/pipapi/)

### Set up and coordinate

- [metapip](https://pip-technical-team.github.io/metapip/)
- [pipfun](https://pip-technical-team.github.io/pipfun/)
- [pipsystem](https://pip-technical-team.github.io/pipsystem/)

### Test separately

- [pipfaker (in
  progress)](https://pip-technical-team.github.io/pipfaker/)
