#' Global Setup
#'
#' Load libraries and scripts. Define options scoped to the application (not
#' to the underlying process / R session).
#'
#' @note
#' Shiny sources R files stored in R/ automatically (in alphabetical order).
#' R/global.R is special and always sourced before any other file.
#'
#' @seealso
#' [shiny::loadSupport()]
#'
#' @author Jean-Mathieu Potvin (<jeanmathieupotvin@@ununoctium.dev>)

shiny::shinyOptions(
    # Default in-memory cache for truly static UI elements.
    cache = cachem::cache_mem(
        max_size = 100L * 1024L ^ 2L,  # Max size is 100MB.
        max_age  = Inf,                # Cache never expires (until new release).
        max_n    = Inf,                # Cache can store as many objects as needed.
        evict    = "lru",              # Replace Least Recently Used (LRU) objects.
        logfile  = NULL
    )
)

# Libraries --------------------------------------------------------------------

suppressMessages({
    suppressWarnings(library(rjags)) # rjags returns partial matching warnings.
    library(randtoolbox)
    library(ggplot2)
    library(ggimage)
})

# Scripts ----------------------------------------------------------------------

# Tool 1 own scripts (input parsing, descriptive statistics, plotting).
source(file.path("scripts", "SEG",    "Data formatting functions_SEG.R"))
source(file.path("scripts", "Common", "Simple censored imputation functions.R"))
source(file.path("scripts", "Common", "Descriptive numerical output functions.R"))
source(file.path("scripts", "Common", "Descriptive graphs functions.R"))

# WebExpo library (vendored — see scripts/webexpo/VENDORED.md).
# Sourced in dependency order: the *.models.R files define helpers that the
# main function files consume, so they must load first. The main dispatcher
# (webexpo.seg.mainbayesian.R) loads last because it uses everything above.
webexpo_dir <- file.path("scripts", "webexpo")
source(file.path(webexpo_dir, "webexpo.seg.dataprep.R"))
source(file.path(webexpo_dir, "webexpo.seg.informedvarbayesian.models.R"))
source(file.path(webexpo_dir, "webexpo.seg.uninformativebayesian.models.R"))
source(file.path(webexpo_dir, "webexpo.seg.riskbandbayesian.models.R"))
source(file.path(webexpo_dir, "webexpo.seg.informedvarbayesian.R"))
source(file.path(webexpo_dir, "webexpo.seg.uninformativebayesian.R"))
source(file.path(webexpo_dir, "webexpo.seg.riskbandbayesian.R"))
source(file.path(webexpo_dir, "webexpo.seg.mainbayesian.R"))

# Tool 1 Bayesian engine — thin adapter over the vendored WebExpo library
# above. Must be sourced AFTER the webexpo files because the adapter calls
# Webexpo.seg.globalbayesian.jags() directly.
source(file.path("scripts", "Common", "Bayesian engine functions.R"))

# Tool 1 numerical output and plotting for the Bayesian results.
source(file.path("scripts", "Common", "Numerical output functions.R"))
source(file.path("scripts", "Common", "Main graph functions.R"))
