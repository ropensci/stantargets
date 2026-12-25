# targets::tar_test() runs the test code inside a temporary directory
# to avoid accidentally writing to the user's file space.
targets::tar_test("list_nonempty()", {
  expect_equal(
    list_nonempty(list(a = 1, b = NULL, c = 2)),
    list(a = 1, c = 2)
  )
  expect_equal(
    list_nonempty(list(a = 1, c = 2)),
    list(a = 1, c = 2)
  )
  expect_equal(
    list_nonempty(list(a = 1)),
    list(a = 1)
  )
  expect_equal(
    list_nonempty(list()),
    list()
  )
})

targets::tar_test("produce_seed_rep()", {
  skip_on_cran()
  skip_if(!("seed" %in% names(formals(targets::tar_option_set))))
  on.exit(targets::tar_option_reset())
  targets::tar_option_set(seed = 0L)
  out <- produce_seed_rep("x", 1L, 2L, 3L)
  expect_true(is.integer(out))
  targets::tar_option_set(seed = NA_integer_)
  out <- produce_seed_rep("x", 1L, 2L, 3L)
  expect_true(is.integer(out))
})

targets::tar_test("produce_stan_seed()", {
  limit <- .Machine$integer.max
  expect_identical(produce_stan_seed(5L), 6L)
  expect_identical(produce_stan_seed(5L, 10L), 16L)
  expect_identical(produce_stan_seed(5L, c(10, 20)), c(16L, 26L))
  expect_identical(produce_stan_seed(limit - 1L), limit)
  expect_identical(produce_stan_seed(limit), 1L)
  expect_identical(produce_stan_seed(limit, limit), 1L)
  expect_false(anyNA(produce_stan_seed(limit, 4e9)))
  out <- c(produce_stan_seed(NA_integer_), produce_stan_seed(NA_integer_))
  expect_false(anyNA(out))
  expect_false(out[1] == out[2])
})

targets::tar_test("large and missing seeds in pipelines", {
  skip_on_cran()
  skip_if_missing_cmdstan()
  restore_compiled_models()
  targets::tar_script({
    targets::tar_option_set(seed = NA)
    list(
      tar_stan_mle(
        single,
        stan_files = "a.stan",
        data = tar_stan_example_data(),
        stdout = R.utils::nullfile(),
        stderr = R.utils::nullfile()
      ),
      tar_stan_mle_rep_summary(
        rep,
        stan_files = "a.stan",
        data = tar_stan_example_data(),
        reps = 2,
        seed = .Machine$integer.max,
        stdout = R.utils::nullfile(),
        stderr = R.utils::nullfile()
      )
    )
  })
  targets::tar_make(callr_function = NULL)
  expect_true(all(is.finite(targets::tar_read(single_summary_a)$estimate)))
  expect_equal(length(unique(targets::tar_read(rep)$.seed)), 2L)
})
