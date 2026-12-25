assert_stan_file <- function(stan_file) {
  targets::tar_assert_chr(stan_file)
  targets::tar_assert_path(stan_file)
  targets::tar_assert_not_dir(stan_file)
}

tar_stan_deprecate <- function(x, alternative) {
  if (!is.null(x)) {
    targets::tar_warn_deprecate(
      "Argument ",
      deparse(substitute(x)),
      " is deprecated. Use ",
      alternative,
      " instead."
    )
  }
}

deprecate_save_latent_dynamics <- function(save_latent_dynamics) {
  if (!is.null(save_latent_dynamics)) {
    targets::tar_warn_deprecate(
      "Argument save_latent_dynamics is deprecated and ignored for ",
      "optimization because CmdStan does not write latent dynamics ",
      "files for this algorithm."
    )
  }
}

assert_variables_fit <- function(variables, variables_fit) {
  if (!is.null(variables_fit) && length(setdiff(variables, variables_fit))) {
    msg <- paste(
      "the draws target must only have",
      "variables available in the CmdStanFit target. Control these",
      "variables with arguments variables and variables_fit."
    )
    targets::tar_throw_validate(msg)
  }
}

assert_inc_warmup_fit <- function(inc_warmup, inc_warmup_fit) {
  if (isTRUE(inc_warmup) && isFALSE(inc_warmup_fit)) {
    targets::tar_throw_validate(
      "inc_warmup cannot be TRUE if inc_warmup_fit is FALSE."
    )
  }
}

assert_transform <- function(transform) {
  if (is.null(transform)) {
    return()
  }
  if (!is.symbol(transform)) {
    targets::tar_throw_validate("transform must be a symbol or NULL.")
  }
  name <- as.character(transform)
  msg <- "transform must be a function in the pipeline environment."
  if (!(name %in% names(targets::tar_option_get("envir")))) {
    targets::tar_throw_validate(msg)
  }
  fun <- targets::tar_option_get("envir")[[name]]
  if (!is.function(fun)) {
    targets::tar_throw_validate(msg)
  }
  args <- names(formals(fun))
  if (!all(c("data", "draws") %in% args)) {
    msg <- "transform must have arguments \"data\" and \"draws\""
    targets::tar_throw_validate(msg)
  }
}
