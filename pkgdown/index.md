<div class="pip-hero"><p class="pip-kicker">pipdata · Data pipeline</p><h1>Prepare survey data for PIP</h1><p class="pip-intro">Follow the path from DataLibWeb inputs to cleaned, deflated and validated survey data for poverty and inequality estimates.</p><div class="pip-actions"><a href="#installation">Install</a><a href="#start-here">Start here</a><a href="reference/index.html">Function reference</a></div></div>

Start here when harmonized survey files need to become inputs the estimation code can use. The package validates selected surveys, standardizes their structure, attaches metadata and deflates welfare. The incremental executor can run the stages selected by a validation inventory.

## Installation

Use R 4.4 or later. The installer follows the GitHub dependency revisions recorded in `DESCRIPTION`. Running the pipeline also requires DataLibWeb and PIP storage access.

```r
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak("PIP-Technical-Team/pipdata@PROD", dependencies = NA)
library(pipdata)
```

For coordinated setup and pinned versions, see the [MetaPIP setup guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).

## Start here

Start with a completed validation inventory in an authorized PIP environment. The executor checks dependencies for the clean, metadata and deflate stages. Inspect its returned result to see which work ran.

```r
result <- pipdata::pd_run_pipeline(inv = validated_inventory)
names(result)
```

## Guides and reference

<div class="pip-directory">
<div class="pip-card"><h3><a href="articles/PIP-data-pipeline.html">Pipeline overview</a></h3><p>Follow the stages from raw inputs to prepared records.</p></div>
<div class="pip-card"><h3><a href="articles/Validating-Data.html">Validate inputs</a></h3><p>Review survey checks and validation outputs.</p></div>
<div class="pip-card"><h3><a href="articles/Processing-Data.html">Process surveys</a></h3><p>Follow cleaning, metadata and deflation.</p></div>
<div class="pip-card"><h3><a href="reference/pd_run_pipeline.html">Incremental execution</a></h3><p>Inspect the input contract and stage results.</p></div>
</div>

## Where it fits

pipdata prepares harmonized surveys using auxiliary inputs managed by pipaux. Use pipload to access prepared data before estimating indicators.

<nav class="pip-map" aria-label="PIP ecosystem map">
<p class="pip-map-flow"><strong>From inputs to indicators</strong> · Prepare data → Estimate indicators → Serve results</p>
<div class="pip-stages">
<section><h3>Prepare</h3><ul><li><a href="https://pip-technical-team.github.io/pipaux/">pipaux</a></li><li><a href="https://pip-technical-team.github.io/pipdata/" aria-current="page">pipdata</a></li><li><a href="https://pip-technical-team.github.io/pipload/">pipload</a></li></ul></section>
<section><h3>Estimate</h3><ul><li><a href="https://pip-technical-team.github.io/wbpip/">wbpip</a></li><li><a href="https://pip-technical-team.github.io/pipster/">pipster</a></li></ul></section>
<section><h3>Serve</h3><ul><li><a href="https://pip-technical-team.github.io/pipapi/">pipapi</a></li></ul></section>
<section><h3>Set up and coordinate</h3><ul><li><a href="https://pip-technical-team.github.io/metapip/">metapip</a></li><li><a href="https://pip-technical-team.github.io/pipfun/">pipfun</a></li><li><a href="https://pip-technical-team.github.io/pipsystem/">pipsystem</a></li></ul></section>
<section><h3>Test separately</h3><ul><li><a href="https://pip-technical-team.github.io/pipfaker/">pipfaker (in progress)</a></li></ul></section>
</div>
</nav>
