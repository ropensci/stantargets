compiled_dir <- function() {
  parent <- if_any(
    getRversion() >= "4.0.0",
    tools::R_user_dir("stantargets", "cache"),
    tempdir()
  )
  file.path(parent, "models")
}

compiled_path <- function(file) {
  file.path(compiled_dir(), file)
}

# Executables have an extension on Windows, and cmdstanr (>= 1.0.0) recompiles
# a model unless the build record is next to the executable.
compiled_files <- function() {
  models <- c("a", "b")
  exe <- if_any(
    identical(.Platform$OS.type, "windows"),
    paste0(models, ".exe"),
    models
  )
  c(paste0(models, ".stan"), exe, paste0(".", exe, ".cmdstanr.json"))
}

compile_models <- function() {
  if (!file.exists(compiled_dir())) {
    dir.create(compiled_dir(), recursive = TRUE)
  }
  withr::local_dir(compiled_dir())
  for (file in c("a.stan", "b.stan")) {
    tar_stan_example_file(file)
    cmdstanr::cmdstan_model(file)
  }
}

restore_compiled_models <- function(to = getwd()) {
  file.copy(compiled_path(compiled_files()), to, copy.date = TRUE)
}

skip_compile_copy <- function() {
  if (identical(Sys.getenv("TAR_STAN_SKIP_TEST_COMPILE_COPY"), "true")) {
    skip("compile = \"copy\"")
  }
}
