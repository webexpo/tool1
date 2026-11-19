######################################################
#
# Bayesian engine — adapter to the WebExpo library
#
# This file used to hold three Tool 1-specific Bayesian engines
# (fun.bayes.jags, fun.bayes.stan, fun.bayes.webexpo). All three have
# been replaced by a single thin adapter that delegates to the WebExpo
# library's Webexpo.seg.globalbayesian.jags() function, which is now
# vendored under scripts/webexpo/ and sourced from R/global.R.
#
# The adapter keeps the historical function name (fun.bayes.jags) and
# argument signature so that app.R's `simulations` reactive (line ~107)
# does not need to change. Most of the flag arguments — notcensored,
# leftcensored, rightcensored, intcensored — are unused inside the
# adapter because the WebExpo function reruns its own data preparation
# internally (webexpo.seg.datapreparation, using the same grepl('<', ...)
# calls Tool 1's Part B used). Passing them in costs nothing and avoids
# breaking the caller.
#
# What changed vs. the previous implementation:
#
#   - `seed` argument is ignored. WebExpo's wrapper takes no seed and
#     reproducibility-by-seed is dropped. Reruns of the same dataset
#     now give slightly different numerical results (Monte Carlo noise).
#     Belongs in NEWS.md / the FAQ.
#
#   - `uninformed.prior = TRUE` branch is dropped. Tool 1's own uniform
#     prior (sigma ~ dunif(0, 10)) is NOT re-implemented, and it is NOT
#     mapped onto WebExpo's "uninformative" option — that option uses
#     sd.range = c(0, 2.3), which is a different prior. If TRUE is
#     passed, the adapter still runs the standard "informedvar" model.
#     Tool 1's UI never exposes this argument, so this affects nothing.
#
#   - MCMC settings now come from WebExpo defaults: n.adapt = 500 (was
#     100), n.burnin = 5000 (was 500). More defensible statistically,
#     but slower.
#
#   - Return shape unchanged: list(mu.chain = <numeric>, sigma.chain =
#     <numeric>). Downstream code in all.numeric() and every panel
#     needs no modification.
#
# See scripts/webexpo/VENDORED.md for how the vendored library is
# updated over time.
#
######################################################


fun.bayes.jags <- function(
    observations,
    notcensored,
    leftcensored,
    rightcensored,
    intcensored,
    seed,
    c.oel,
    n.iter,
    uninformed.prior = FALSE,
    updateProgress   = NULL)
{
    # Argument-signature notes:
    #   observations     — the parsed character vector from Part A of
    #                      data.formatting.SEG(). Passed straight through.
    #   c.oel            — the corrected OEL. Passed as WebExpo's `oel`.
    #   n.iter           — number of post-burn-in samples per chain.
    #   notcensored,
    #   leftcensored,
    #   rightcensored,
    #   intcensored,
    #   seed,
    #   uninformed.prior,
    #   updateProgress   — unused. Kept for signature compatibility.

    results <- Webexpo.seg.globalbayesian.jags(
        data.sample  = observations,
        oel          = c.oel,
        is.lognormal = TRUE,
        prior.model  = "informedvar",
        n.iter       = n.iter,
        n.burnin     = 5000
    )

    return(results)
}
