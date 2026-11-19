# WebExpo library — vendored copy

This directory contains a copy of the [WebExpo R
library](https://github.com/webexpo/webexpo_r_lib) that provides the Bayesian
statistical engine Tool 1 uses. The files are copied verbatim from upstream,
with only a provenance header prepended to each one.

**Do not edit files here.** Any fix belongs upstream in `webexpo_r_lib`, then
gets re-vendored via the procedure below.

## Why vendored, not installed as a package

`webexpo_r_lib` is not a formal R package: it has no `DESCRIPTION`, no
`NAMESPACE`, and directory names contain spaces. As a result:

- `remotes::install_github()` cannot install it.
- A git submodule complicates cloning and shinyapps.io deployment.
- Vendoring — copying the files into this repository — is the only approach
  that works reliably today.

Long-term, packaging WebExpo properly (with `DESCRIPTION` and `NAMESPACE`)
would remove the need for vendoring and would let Tools 1, 2, 3 share a
single installed dependency. That decision is out of scope here.

## Current vendored state

- Upstream repository: <https://github.com/webexpo/webexpo_r_lib>
- Upstream branch: `master`
- Copied on: 2026-09-18
- Files: 13 (see `.R` files in this directory)

## Directory flattening

Upstream, files live in nested folders with spaces in their names
(`DATA PREPARATION/SEG ANALYSIS/`, `jags models/SEG ANALYSIS/`, etc.). Here
they are flattened into a single directory. The WebExpo files do not `source()`
each other with paths, only refer to functions defined in sibling files — so
`global.R` sources them in dependency order and no path rewriting is needed.

Each file's original upstream path is recorded in its own header, in case one
needs to be traced back for an update.

## Update procedure

When the upstream library gains fixes or features you want to pull in:

1. Clone `webexpo_r_lib` fresh (or `git pull` an existing clone).
2. For each of the 13 files listed below, copy the upstream content, keeping
   the header at the top of this file's local copy and updating its
   `Copied on:` date and (when relevant) `Upstream commit:` hash.
3. Run all validation datasets through Tool 1 and confirm posterior summaries
   have not drifted beyond what you consider Monte Carlo noise.
4. Commit with a message naming the upstream commit hash and what changed.

## Files in this directory

| File                                            | Original upstream path                                              |
|-------------------------------------------------|---------------------------------------------------------------------|
| `webexpo.seg.dataprep.R`                        | `DATA PREPARATION/SEG ANALYSIS/webexpo.seg.dataprep.R`              |
| `webexpo.seg.mainbayesian.R`                    | `jags models/SEG ANALYSIS/webexpo.seg.mainbayesian.R`               |
| `webexpo.seg.informedvarbayesian.R`             | `jags models/SEG ANALYSIS/webexpo.seg.informedvarbayesian.R`        |
| `webexpo.seg.informedvarbayesian.models.R`      | `jags models/SEG ANALYSIS/webexpo.seg.informedvarbayesian.models.R` |
| `webexpo.seg.uninformativebayesian.R`           | `jags models/SEG ANALYSIS/webexpo.seg.uninformativebayesian.R`      |
| `webexpo.seg.uninformativebayesian.models.R`    | `jags models/SEG ANALYSIS/webexpo.seg.uninformativebayesian.models.R` |
| `webexpo.seg.riskbandbayesian.R`                | `jags models/SEG ANALYSIS/webexpo.seg.riskbandbayesian.R`           |
| `webexpo.seg.riskbandbayesian.models.R`         | `jags models/SEG ANALYSIS/webexpo.seg.riskbandbayesian.models.R`    |
| `webexpo.seg.interpretation.R`                  | `RESULT INTERPRETATION/SEG ANALYSIS/webexpo.seg.interpretation.R`   |
| `webexpo.seg.summary.R`                         | `RESULT INTERPRETATION/SEG ANALYSIS/webexpo.seg.summary.R`          |
| `function NDexpo_EN.R`                          | `NDEXPO/function NDexpo_EN.R`                                       |
| `webexpo.seg.randomgeneration.R`                | `RANDOM SAMPLE GENERATION/webexpo.seg.randomgeneration.R`           |
| `webexpo.between.randomgeneration.R`            | `RANDOM SAMPLE GENERATION/webexpo.between.randomgeneration.R`       |

## How Tool 1 uses these files

`R/global.R` sources them in dependency order (models files before their
consumers). The Tool 1 wrapper `fun.bayes.jags()` in
`scripts/Common/Bayesian engine functions.R` is a thin adapter that
delegates to `Webexpo.seg.globalbayesian.jags()` (defined in
`webexpo.seg.mainbayesian.R`). Downstream code in `app.R` and the panels
sees the same function signature and the same return shape
(`list(mu.chain, sigma.chain)`) as before the migration.

## License

WebExpo is Apache 2.0 licensed. See the upstream repository for the full
license text. Attribution: Department of Environmental and Occupational
Health, School of Public Health, University of Montreal, and the Institut de
recherche Robert-Sauvé en santé et en sécurité du travail (IRSST).
