# targets::tar_test() runs the test code inside a temporary directory
# to avoid accidentally writing to the user's file space.
targets::tar_test("produce_stan_names()", {
  expect_equal(
    produce_stan_names(c(j = "x/a.stan", k = "x/b.stan")),
    c("j", "k")
  )
  expect_equal(
    produce_stan_names(c("x/a.stan", "x/b.stan")),
    c("a", "b")
  )
  expect_error(
    produce_stan_names(c("x/a.stan", "y/a.stan")),
    class = "tar_condition_validate"
  )
  expect_equal(
    produce_stan_names(c(a = "x/a.stan", b = "y/a.stan")),
    c("a", "b")
  )
  expect_error(
    produce_stan_names(c("x/a.stan", y = "y/asdf.stan")),
    class = "tar_condition_validate"
  )
})

targets::tar_test("CmdStan files persist only if output_dir is supplied", {
  skip_on_cran()
  skip_if_missing_cmdstan()
  restore_compiled_models()
  dir.create("single")
  dir.create("rep")
  targets::tar_script({
    list(
      tar_stan_mle(
        single,
        stan_files = "a.stan",
        data = tar_stan_example_data(),
        output_dir = "single",
        stdout = R.utils::nullfile(),
        stderr = R.utils::nullfile()
      ),
      tar_stan_mle_rep_summary(
        rep,
        stan_files = "a.stan",
        data = tar_stan_example_data(),
        reps = 2,
        output_dir = "rep",
        stdout = R.utils::nullfile(),
        stderr = R.utils::nullfile()
      ),
      tar_stan_mle(
        temporary,
        stan_files = "a.stan",
        data = tar_stan_example_data(),
        stdout = R.utils::nullfile(),
        stderr = R.utils::nullfile()
      )
    )
  })
  targets::tar_make(callr_function = NULL)
  expect_equal(length(list.files("single", pattern = "\\.csv$")), 1L)
  expect_equal(length(list.files("rep", pattern = "\\.csv$")), 2L)
  fit <- targets::tar_read(temporary_mle_a)
  expect_false(any(file.exists(fit$output_files())))
})
