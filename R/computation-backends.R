# Internal numerical and execution helpers.

.mc_positive_integer <- function(x, name, allow_null = FALSE) {
  if (allow_null && is.null(x)) {
    return(NULL)
  }
  if (length(x) != 1L || is.na(x) || !is.finite(x) || x < 1 || x != as.integer(x)) {
    stop("'", name, "' must be one positive integer.", call. = FALSE)
  }
  as.integer(x)
}

.mc_local_seed <- function(seed, code) {
  if (is.null(seed)) {
    return(force(code))
  }
  seed <- .mc_positive_integer(seed, "seed")
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) {
    old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  }
  on.exit({
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  set.seed(seed)
  force(code)
}

.mc_activate_future_plan <- function(cores) {
  cores <- .mc_positive_integer(cores, "cores")
  noop <- function() invisible(NULL)
  if (cores == 1L) return(noop)
  if (!requireNamespace("future", quietly = TRUE) ||
      !requireNamespace("future.apply", quietly = TRUE)) {
    stop(
      "Using cores > 1 requires the optional packages 'future' and 'future.apply'.",
      call. = FALSE
    )
  }
  if (future::nbrOfWorkers() > 1L) return(noop)

  old_plan <- future::plan()
  future::plan(future::multisession, workers = cores)
  function() future::plan(old_plan)
}

.mc_with_single_thread_blas <- function(code) {
  thread_vars <- c(
    "OMP_NUM_THREADS",
    "OPENBLAS_NUM_THREADS",
    "MKL_NUM_THREADS",
    "BLIS_NUM_THREADS",
    "VECLIB_MAXIMUM_THREADS"
  )
  old_env <- Sys.getenv(thread_vars, unset = NA_character_)
  old_blas <- tryCatch(
    RhpcBLASctl::blas_get_num_procs(),
    error = function(e) NULL
  )
  old_omp <- tryCatch(
    RhpcBLASctl::omp_get_max_threads(),
    error = function(e) NULL
  )

  on.exit({
    present <- !is.na(old_env)
    if (any(present)) {
      do.call(Sys.setenv, as.list(old_env[present]))
    }
    if (any(!present)) {
      Sys.unsetenv(thread_vars[!present])
    }
    if (length(old_blas) == 1L && !is.na(old_blas) && old_blas >= 1L) {
      try(RhpcBLASctl::blas_set_num_threads(old_blas), silent = TRUE)
    }
    if (length(old_omp) == 1L && !is.na(old_omp) && old_omp >= 1L) {
      try(RhpcBLASctl::omp_set_num_threads(old_omp), silent = TRUE)
    }
  }, add = TRUE)

  do.call(
    Sys.setenv,
    as.list(stats::setNames(rep("1", length(thread_vars)), thread_vars))
  )
  try(RhpcBLASctl::blas_set_num_threads(1L), silent = TRUE)
  try(RhpcBLASctl::omp_set_num_threads(1L), silent = TRUE)
  force(code)
}

.mc_lapply <- function(X, FUN, ..., cores = 1L,
                       seed = TRUE, scheduling = 1) {
  cores <- .mc_positive_integer(cores, "cores")
  if (cores == 1L) {
    sequential_seed <- if (isTRUE(seed)) 1L else seed
    return(.mc_local_seed(sequential_seed, lapply(X, FUN, ...)))
  }
  if (!requireNamespace("future", quietly = TRUE) ||
      !requireNamespace("future.apply", quietly = TRUE)) {
    stop(
      "Parallel execution requires the optional packages 'future' and 'future.apply'.",
      call. = FALSE
    )
  }

  old_plan <- NULL
  if (future::nbrOfWorkers() == 1L && cores > 1L) {
    old_plan <- future::plan()
    on.exit(future::plan(old_plan), add = TRUE)
    future::plan(future::multisession, workers = cores)
  }

  future.apply::future_lapply(
    X,
    function(element, worker_fun, thread_guard, ...) {
      thread_guard(worker_fun(element, ...))
    },
    worker_fun = FUN,
    thread_guard = .mc_with_single_thread_blas,
    ...,
    future.seed = seed,
    future.scheduling = scheduling,
    future.stdout = FALSE,
    future.conditions = "condition"
  )
}

.mc_chol <- function(A, context = "matrix", relative_floor = 1e-10,
                     max_tries = 7L) {
  A <- (A + t(A)) / 2
  scale <- max(1, max(abs(diag(A)), na.rm = TRUE))
  if (!all(is.finite(A))) {
    stop(context, " contains non-finite values.", call. = FALSE)
  }
  for (attempt in 0:max_tries) {
    ridge <- if (attempt == 0L) 0 else scale * relative_floor * 10^(attempt - 1L)
    out <- tryCatch(
      chol(A + diag(ridge, nrow(A))),
      error = function(e) NULL
    )
    if (!is.null(out)) {
      attr(out, "ridge") <- ridge
      return(out)
    }
  }
  stop(context, " is not positive definite after regularization.", call. = FALSE)
}

.mc_chol_solve <- function(A, B = diag(nrow(A)), context = "matrix") {
  R <- .mc_chol(A, context = context)
  backsolve(R, forwardsolve(t(R), B))
}

.mc_log_sum_exp <- function(x) {
  xmax <- max(x)
  xmax + log(sum(exp(x - xmax)))
}

.mc_softmax_log <- function(log_weights) {
  if (!all(is.finite(log_weights))) {
    stop("Non-finite log posterior weights were produced.", call. = FALSE)
  }
  exp(log_weights - .mc_log_sum_exp(log_weights))
}

.mc_mvn_log_density <- function(x, mean, covariance) {
  R <- .mc_chol(covariance, context = "classification covariance")
  residual <- x - mean
  whitened <- forwardsolve(t(R), residual)
  -0.5 * (
    length(x) * log(2 * pi) +
      2 * sum(log(diag(R))) +
      sum(whitened^2)
  )
}

.mc_torch_device <- function(device) {
  device <- match.arg(device, c("cpu", "cuda", "mps"))
  if (!requireNamespace("torch", quietly = TRUE)) {
    stop("backend = 'torch' requires the optional package 'torch'.", call. = FALSE)
  }

  ready <- tryCatch({
    torch::torch_zeros(1, device = device)
    TRUE
  }, error = function(e) FALSE)
  if (!ready) {
    stop(
      "The torch package is installed but its Lantern/libtorch runtime is unavailable. ",
      "Run torch::install_torch() before using backend = 'torch'.",
      call. = FALSE
    )
  }
  device
}

.mc_gpu_device <- function() {
  if (!requireNamespace("torch", quietly = TRUE)) {
    stop(
      "backend = 'gpu' requires the optional package 'torch'.",
      call. = FALSE
    )
  }


  device <- tryCatch(
    if (torch::cuda_is_available()) "cuda"
    else if (torch::backends_mps_is_available()) "mps"
    else FALSE,
    error = function(e) FALSE)

  if (isFALSE(device)) {
    stop(
      "GPU execution requires a CUDA- or MPS-enabled torch installation.",
      call. = FALSE
    )
  }
  ready <- tryCatch({
    torch::torch_zeros(1, device = device)
    TRUE
  }, error = function(e) FALSE)

  if (!ready) {
    stop(
      "GPU was detected, but the torch Lantern/libtorch runtime could not ",
      "create a tensor. Check the driver and torch installation.",
      call. = FALSE
    )
  }
   device
}

.mc_torch_crossprod <- function(G, weights, device, dtype) {
  device <- .mc_torch_device(device)
  dtype_object <- if (identical(dtype, "float64")) {
    torch::torch_float64()
  } else {
    torch::torch_float32()
  }
  tensor <- torch::torch_tensor(G, dtype = dtype_object, device = device)
  weight_tensor <- torch::torch_tensor(
    sqrt(weights), dtype = dtype_object, device = device
  )$unsqueeze(2)
  weighted <- tensor * weight_tensor
  as.matrix(as.array(weighted$transpose(1, 2)$matmul(weighted)$cpu()))
}
