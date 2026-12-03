# dsHPCClient 0.5.0 — observe durable analyses

Submit imaging work with [dsImagingClient](https://github.com/isglobal-brge/dsImagingClient)
or another domain client. Use dsHPCClient to discover logical workflows, wait,
inspect approved results and assign reusable server references after login.

```r
library(dsHPCClient)

jobs <- ds.hpc.list(conns, max_items = 20)
jobs
```

Keep the public `trk_...` IDs returned by the domain workflow. If sites have
different IDs, use a named vector with the same names as `conns`:

```r
tracking_ids <- run$reference()$tracking_ids
ds.hpc.status(conns, tracking_ids)
ds.hpc.wait(conns, tracking_ids, timeout = 300)
ds.hpc.outputs(conns, tracking_ids)
ds.hpc.result(conns, tracking_ids)
ds.hpc.load_output(
  conns,
  tracking_ids,
  output_name = "output_001",
  symbol = "reusable"
)
```

`reusable` is an opaque reference at each server. A trusted domain package must
reauthorize it before consuming data. Imaging feature rows do not appear in
`ds.hpc.result()`. Shared state is `queued`, `running` or `terminal`; terminal
includes failure, so inspect the domain's publication status before using results.

`ds.hpc.list()` follows pages by default; `max_items` bounds discovery. For manual
paging use `all = FALSE` and the `next_cursor` attribute. `ds.hpc.studio(conns)`
shows the same safe information interactively. Errors omit remote paths,
commands and bearer secrets; site failures remain in the `ds_errors` attribute.

The default node policy is `dshpc.queue_visibility = "shared"`. Every authenticated
analyst can discover the node's logical workflow count, neutral kind and coarse
states. Private children, owners, labels, timestamps, logs and patient counts
remain hidden. `"scoped"` disables this entire shared surface, including reuse
assignment. It is an administrator policy, not an analyst filter.

An optional execution-unit Resource can select an administrator-prepared unit:
`ds.hpc.unit.init(conns, resource = "project.unit")`. Without a selection, the
site default applies. `ds.hpc.unit.destroy(conns)` clears the selection.

Remote administration is off by default. `ds.hpc.admin.list()` and
`ds.hpc.admin.cancel()` require a node-wide secret and belong on an operator-only
profile. Do not distribute that key in analyst code. See the
[server disclosure contract](https://github.com/isglobal-brge/dsHPC/blob/main/DISCLOSURE_CONTROL.md)
and [NEWS](NEWS.md) for migration. The
[observation article](vignettes/observing-runs.Rmd) uses real public-sample runs.

Build this documentation locally from the checkout with
`Rscript tools/build-docs.R` after installing pkgdown, knitr and rmarkdown.
The build uses precomputed articles and does not deploy.
