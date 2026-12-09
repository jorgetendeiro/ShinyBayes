# The apps in the package, in the order in which the launcher shows them.
# The names are the folder names in inst/apps.
app_registry <- list(
  "bayesian-inference" = list(
    title = "Bayesian inference",
    description = "See how the prior and the data combine into the posterior.",
    tag = "Posterior"
  ),
  "beta-prior" = list(
    title = "Beta prior",
    description = "Build a beta prior from its shape, mean, or mode.",
    tag = "Priors"
  ),
  "metropolis-islands" = list(
    title = "Metropolis: island hopping",
    description = "Follow a politician from island to island, one step at a time.",
    tag = "MCMC"
  ),
  "metropolis-general" = list(
    title = "Metropolis: sampling a posterior",
    description = "Explore how the proposal SD and chain length affect the samples.",
    tag = "MCMC"
  ),
  "two-coins" = list(
    title = "Two coins: Metropolis and Gibbs",
    description = "Compare two samplers on a posterior with two parameters.",
    tag = "MCMC"
  )
)

#' Start one of the ShinyBayes apps
#'
#' Each function starts one app in the web browser. The app runs on your own
#' computer, leaves the R console free, and stops when you close its browser tab.
#'
#' @return The address of the app, invisibly.
#' @name apps
NULL

#' @rdname apps
#' @export
bayesian_inference <- function() start_background("bayesian-inference")

#' @rdname apps
#' @export
beta_prior <- function() start_background("beta-prior")

#' @rdname apps
#' @export
metropolis_islands <- function() start_background("metropolis-islands")

#' @rdname apps
#' @export
metropolis_general <- function() start_background("metropolis-general")

#' @rdname apps
#' @export
two_coins <- function() start_background("two-coins")
