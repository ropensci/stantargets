targets::tar_test("rep branches do not force recompilation", {
  tar_stan_example_file("a.stan")
  factories <- list(
    tar_stan_gq_rep_summary,
    tar_stan_mcmc_rep_summary,
    tar_stan_mle_rep_summary,
    tar_stan_vb_rep_summary
  )
  force_recompile <- function(target) {
    as.list(target$command$expr[[1]])$force_recompile
  }
  for (factory in factories) {
    args <- list(quote(x), "a.stan", force_recompile = TRUE)
    if ("fitted_params" %in% names(formals(factory))) {
      args$fitted_params <- quote(fit)
    }
    out <- do.call(factory, args)
    expect_true(force_recompile(out$x_file_a))
    expect_false(force_recompile(out$x_a))
  }
})
