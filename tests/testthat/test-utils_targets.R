targets::tar_test("combined targets use format_df and repository", {
  tar_stan_example_file("a.stan")
  targets::tar_option_set(repository = "aws")
  factories <- list(
    tar_stan_gq_rep_summary,
    tar_stan_mcmc_rep_summary,
    tar_stan_mle_rep_summary,
    tar_stan_vb_rep_summary
  )
  for (factory in factories) {
    args <- list(quote(x), "a.stan", combine = TRUE)
    if ("fitted_params" %in% names(formals(factory))) {
      args$fitted_params <- quote(fit)
    }
    expect_equal(do.call(factory, args)$x$settings$format, "fst_tbl")
    args <- c(args, format_df = "parquet", repository = "local")
    out <- do.call(factory, args)
    expect_equal(out$x$settings$format, "parquet")
    expect_equal(out$x$settings$repository, "local")
  }
})
