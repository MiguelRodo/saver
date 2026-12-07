test_that("save_rds_eval and load_rds_eval work for evaluated functions and calls", {
  tmp_dir <- tempfile("saver-test-")
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  fn <- function(a, b) a + b
  path <- save_rds_eval(fn, filename = "sum_fn", dir_save = tmp_dir, a = 2, b = 3)
  expect_true(file.exists(path))
  expect_match(path, "\\.rds$")
  expect_equal(load_rds_eval("sum_fn", dir_save = tmp_dir), 5)

  res <- save_rds_eval(
    quote(x * y),
    filename = "prod_call.rds",
    dir_save = tmp_dir,
    return_obj = TRUE,
    x = 4,
    y = 7
  )
  expect_equal(res, 28)
  expect_equal(load_rds_eval("prod_call", dir_save = tmp_dir), 28)
})

test_that("save_rds_eval does not enclose large calling environments", {
  tmp_dir <- tempfile("saver-env-")
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  make_and_save <- function() {
    huge_unused <- rnorm(500000)
    save_rds_eval(
      function(a) stats::as.formula(paste("y ~", a)),
      filename = "formula_clean",
      dir_save = tmp_dir,
      a = "x"
    )
  }

  path <- make_and_save()
  expect_lt(file.size(path), 50000)
  f <- load_rds_eval("formula_clean", dir_save = tmp_dir)
  expect_s3_class(f, "formula")
})

test_that("save_rds_eval supports eval = FALSE with .data object, path, and call", {
  tmp_dir <- tempfile("saver-uneval-")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  df <- data.frame(x = 1:5)
  data_rds <- file.path(tmp_dir, "input.rds")
  saveRDS(df, data_rds)

  # Direct data object
  save_rds_eval(
    function(.data, mult) sum(.data$x) * mult,
    .data = df,
    filename = "uneval_obj",
    dir_save = tmp_dir,
    eval = FALSE,
    test = TRUE,
    message_size = 100,
    mult = 2
  )
  expect_equal(load_rds_eval("uneval_obj", dir_save = tmp_dir), 30)

  # Character path to RDS
  save_rds_eval(
    function(.data) nrow(.data),
    .data = data_rds,
    filename = "uneval_path",
    dir_save = tmp_dir,
    eval = FALSE,
    test = TRUE,
    message_size = 100
  )
  expect_equal(load_rds_eval("uneval_path", dir_save = tmp_dir), 5L)

  # Call evaluating to path
  save_rds_eval(
    function(.data) mean(.data$x),
    .data = call("file.path", tmp_dir, "input.rds"),
    filename = "uneval_call",
    dir_save = tmp_dir,
    eval = FALSE,
    test = TRUE,
    message_size = 100
  )
  expect_equal(load_rds_eval("uneval_call", dir_save = tmp_dir), 3)
})

test_that("filename regex only skips actual .rds suffix and errors cleanly on missing file", {
  tmp_dir <- tempfile("saver-regex-")
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  path <- save_rds_eval(quote(1 + 1), filename = "my_xrds", dir_save = tmp_dir)
  expect_equal(basename(path), "my_xrds.rds")
  expect_error(load_rds_eval("does_not_exist", dir_save = tmp_dir), "does not exist")
})

test_that("eval_rds handles parameter named fn without collision", {
  tmp_dir <- tempfile("saver-fn-param-")
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  res <- save_rds_eval(
    fn_or_call = function(fn) paste0("file:", fn),
    filename = "fn_param",
    dir_save = tmp_dir,
    return_obj = TRUE,
    fn = "abc.csv"
  )
  expect_equal(res, "file:abc.csv")
})
