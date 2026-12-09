<div class="pip-hero"><p class="pip-kicker">pipdata · Data pipeline</p><h1>Prepare survey data for PIP</h1><p class="pip-intro">Follow the path from DataLibWeb inputs to cleaned, deflated and validated survey data for poverty and inequality estimates.</p><div class="pip-actions"><a href="#start-here">Start here</a><a href="reference/index.html">Function reference</a></div></div>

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

## Installation

For a coordinated installation, use the [MetaPIP setup guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).
