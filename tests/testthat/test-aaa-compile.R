tar_test("precompile models", {
  skip_if_missing_cmdstan()
  compile_models()
  for (file in compiled_files()) {
    expect_true(file.exists(compiled_path(file)))
  }
})
