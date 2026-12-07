#' @title Save objects as RDS without enclosing extra calling environments
#'
#' @description
#' Objects such as `ggplot2` plots and formulae enclose their calling
#' environment. Evaluating inside an isolated child of `.GlobalEnv` (or the
#' nearest package namespace) prevents large unrelated objects from being
#' serialized alongside the result. Writes are performed atomically via a
#' temporary file in the destination directory.
#'
#' @param fn_or_call Function or call to evaluate (or save unevaluated).
#' @param .data Optional data object, character path to an `.rds` file, or call
#'   evaluating to a character path to an `.rds` file.
#' @param .data_nm Character. Name under which `.data` is bound in the
#'   evaluation environment. Default `".data"`.
#' @param filename Character. Target file name (`.rds` appended if absent).
#' @param dir_save Optional character directory path. Created if missing.
#' @param return_obj Logical. If `TRUE`, return the evaluated (or unevaluated)
#'   object; otherwise return the normalized path to the saved `.rds` file.
#' @param eval Logical. If `TRUE` (default), evaluate `fn_or_call` before
#'   saving; if `FALSE`, save a `saver_uneval` recipe to be evaluated on load.
#' @param test Logical. If `TRUE`, reload and verify the saved file and warn/
#'   message if its size exceeds `message_size` MB.
#' @param message_size Numeric. Size threshold in MB when `test = TRUE`.
#' @param ... Named arguments bound in the isolated evaluation environment.
#'
#' @return Normalized path to the saved `.rds` file if `return_obj = FALSE`,
#'   otherwise the saved object.
#' @export
save_rds_eval <- function(fn_or_call = NULL,
                          .data = NULL,
                          .data_nm = ".data",
                          filename,
                          dir_save = NULL,
                          return_obj = FALSE,
                          eval = TRUE,
                          test = FALSE,
                          message_size = 1,
                          ...) {
  if (missing(filename) || !is.character(filename) || length(filename) != 1L || !nzchar(filename)) {
    stop("`filename` must be a single non-empty character string.", call. = FALSE)
  }
  if (!is.character(.data_nm) || length(.data_nm) != 1L || !nzchar(.data_nm)) {
    stop("`.data_nm` must be a single non-empty character string.", call. = FALSE)
  }

  filename <- .resolve_rds_path(filename, dir_save = dir_save, create_dir = TRUE)
  p_dots <- list(...)

  env_eval <- .get_env_eval(
    fn_or_call = fn_or_call,
    p_dots = p_dots,
    caller_env = rlang::caller_env()
  )

  if (is.function(fn_or_call)) {
    environment(fn_or_call) <- env_eval
  }

  if (!isTRUE(eval)) {
    obj_out <- structure(
      list(
        fn_or_call = fn_or_call,
        .data = .data,
        .data_nm = .data_nm,
        env_eval = env_eval
      ),
      class = "saver_uneval"
    )
  } else {
    .assign_data_nm(
      .data = .data,
      .data_nm = .data_nm,
      env = rlang::env_parent(env_eval)
    )
    obj_out <- eval_rds(
      fn_or_call = fn_or_call,
      env_eval = env_eval
    )
  }

  .save_rds_atomic(obj_out, filename)

  if (isTRUE(test)) {
    .test_rds_eval(filename = filename, message_size = message_size)
  }

  if (!isTRUE(return_obj)) {
    return(filename)
  }
  obj_out
}

#' @title Evaluate a function or call in an isolated saver environment
#'
#' @param fn_or_call Function or call to evaluate.
#' @param env_eval Environment created by `save_rds_eval()`.
#'
#' @return Result of evaluating `fn_or_call`.
#' @export
eval_rds <- function(fn_or_call, env_eval) {
  if (is.function(fn_or_call)) {
    param_nms <- unique(c(
      ls(envir = parent.env(env_eval), all.names = TRUE),
      ls(envir = env_eval, all.names = TRUE)
    ))
    args <- stats::setNames(
      lapply(param_nms, rlang::sym),
      param_nms
    )
    call_expr <- rlang::call2(fn_or_call, !!!args)
    return(eval(call_expr, envir = env_eval))
  }
  eval(expr = fn_or_call, envir = env_eval)
}

#' @title Load an RDS object saved with `save_rds_eval()`
#'
#' @description
#' Loads an `.rds` file. If it contains an unevaluated `saver_uneval` recipe,
#' resolves `.data` (if provided) and evaluates it before returning.
#'
#' @param filename Character. File name (`.rds` appended if absent).
#' @param dir_save Optional character directory path.
#'
#' @return The loaded (and if needed, evaluated) R object.
#' @export
load_rds_eval <- function(filename, dir_save = NULL) {
  if (missing(filename) || !is.character(filename) || length(filename) != 1L || !nzchar(filename)) {
    stop("`filename` must be a single non-empty character string.", call. = FALSE)
  }

  filename <- .resolve_rds_path(filename, dir_save = dir_save, create_dir = FALSE)
  if (!file.exists(filename)) {
    stop("RDS file does not exist: ", filename, call. = FALSE)
  }

  obj_out <- readRDS(filename)
  if (!inherits(obj_out, "saver_uneval")) {
    return(obj_out)
  }

  # Evaluate in a fresh child of the dots environment so repeated loads don't mutate saved env
  run_env <- new.env(parent = parent.env(obj_out$env_eval))
  for (nm in ls(envir = obj_out$env_eval, all.names = TRUE)) {
    assign(nm, get(nm, envir = obj_out$env_eval, inherits = FALSE), envir = run_env)
  }
  if (!is.null(obj_out$.data)) {
    .assign_data_nm(
      .data = obj_out$.data,
      .data_nm = obj_out$.data_nm,
      env = run_env
    )
  }

  eval_rds(
    fn_or_call = obj_out$fn_or_call,
    env_eval = run_env
  )
}

# Internal helpers -------------------------------------------------------------

.resolve_rds_path <- function(filename, dir_save = NULL, create_dir = FALSE) {
  if (!grepl("\\.rds$", filename, ignore.case = TRUE)) {
    filename <- paste0(filename, ".rds")
  }
  if (!is.null(dir_save)) {
    if (create_dir && !dir.exists(dir_save)) {
      dir.create(dir_save, recursive = TRUE, showWarnings = FALSE)
    }
    filename <- file.path(dir_save, filename)
  } else if (create_dir) {
    parent_dir <- dirname(filename)
    if (!dir.exists(parent_dir)) {
      dir.create(parent_dir, recursive = TRUE, showWarnings = FALSE)
    }
  }
  normalizePath(filename, mustWork = FALSE)
}

.save_rds_atomic <- function(object, filename) {
  tmp <- tempfile(pattern = ".saver-", tmpdir = dirname(filename), fileext = ".rds")
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  saveRDS(object = object, file = tmp)
  if (!file.rename(tmp, filename)) {
    stop("Failed to move temporary RDS file into place: ", filename, call. = FALSE)
  }
  invisible(filename)
}

.test_rds_eval <- function(filename, message_size = 1) {
  obj_test <- try(load_rds_eval(filename = filename), silent = TRUE)
  if (inherits(obj_test, "try-error")) {
    stop(
      sprintf(
        "Could not evaluate saver_uneval object '%s' (msg: %s)",
        basename(filename),
        conditionMessage(attr(obj_test, "condition"))
      ),
      call. = FALSE
    )
  }
  size_mb <- as.numeric(utils::object.size(obj_test)) / 1e6
  if (size_mb >= message_size) {
    message(sprintf("%s is %.1f MB", basename(filename), size_mb))
  }
  invisible(TRUE)
}

.get_nearest_special_env <- function(env) {
  if (isNamespace(env) || identical(env, .GlobalEnv)) {
    return(env)
  }
  parents <- rlang::env_parents(env)
  is_special <- vapply(
    parents,
    function(x) {
      env_nm <- attr(x, "name")
      if (is.null(env_nm)) env_nm <- ""
      isNamespace(x) || grepl("imports", env_nm, fixed = TRUE) || identical(x, .GlobalEnv)
    },
    logical(1)
  )
  idx <- which(is_special)
  if (!length(idx)) {
    return(.GlobalEnv)
  }
  parents[[idx[[1L]]]]
}

.check_if_in_pkg_env <- function(fn_or_call, caller_env) {
  if (is.function(fn_or_call)) {
    rlang::env_parents(environment(fn_or_call))
  } else {
    rlang::env_parents(caller_env)
  }
}

.check_if_in_pkg <- function(fn_or_call, caller_env) {
  any(vapply(.check_if_in_pkg_env(fn_or_call, caller_env), isNamespace, logical(1)))
}

.get_parent_env_to_list <- function(fn_or_call, in_pkg, caller_env) {
  if (!isTRUE(in_pkg)) {
    return(.GlobalEnv)
  }
  if (is.function(fn_or_call)) {
    .get_nearest_special_env(environment(fn_or_call))
  } else {
    .get_nearest_special_env(caller_env)
  }
}

.get_env_eval <- function(fn_or_call, p_dots, caller_env) {
  in_pkg <- .check_if_in_pkg(fn_or_call = fn_or_call, caller_env = caller_env)
  parent_env_to_list <- .get_parent_env_to_list(
    fn_or_call = fn_or_call,
    in_pkg = in_pkg,
    caller_env = caller_env
  )
  new.env(
    parent = list2env(
      x = p_dots,
      parent = parent_env_to_list
    )
  )
}

.assign_data_nm <- function(.data, .data_nm, env) {
  val <- if (is.character(.data) && length(.data) == 1L) {
    readRDS(.data)
  } else if (is.call(.data)) {
    readRDS(eval(.data, envir = env))
  } else {
    .data
  }
  if (!is.null(val)) {
    assign(.data_nm, value = val, envir = env)
  }
  invisible(TRUE)
}
