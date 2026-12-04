.fit_clustering_combo <- function(combo, p, h, KmData, CData, cov_rank,
                                  backend, device, dtype) {
  current_h <- if (is.null(h)) min(combo$K - 1L, sum(p)) else h
  current_h <- max(1L, as.integer(current_h))
  last_error <- NULL

  while (current_h >= 1L) {
    result <- tryCatch(
      intfclust(
        q = p, h = current_h, K = combo$K, class = combo$class,
        CLUSTData = KmData, pert1 = 0.00001, cov_rank = cov_rank
      ),
      error = function(e) {
        last_error <<- conditionMessage(e)
        NULL
      }
    )

    if (!is.null(result) && length(unique(result$pred$class.pred)) == combo$K) {
      assessed <- tryCatch({
        curve_prediction <- fclust.curvepred(data = result, q = p, KData = KmData)
        metrics <- TTandfDBandSilfunction(
          result = result, KData = KmData, curvepred = curve_prediction,
          G = combo$K, backend = backend, device = device, dtype = dtype
        )
        result$pred$subjID <- unique(CData$subjID)
        list(metrics = metrics, result = result)
      }, error = function(e) {
        last_error <<- conditionMessage(e)
        NULL
      })
      if (!is.null(assessed)) {
        return(list(
          TTandfDBandSil = assessed$metrics,
          CfitandParameters = assessed$result,
          h = current_h,
          freq = combo$freq
        ))
      }
    } else if (!is.null(result)) {
      last_error <- paste0(
        "Prediction returned ", length(unique(result$pred$class.pred)),
        " clusters instead of ", combo$K, "."
      )
    }
    current_h <- current_h - 1L
  }

  if (is.null(last_error)) last_error <- "unknown error"
  message <- paste0("No valid fit was found: ", last_error)
  list(
    TTandfDBandSil = list(Error = message),
    CfitandParameters = list(Error = message),
    h = 1,
    freq = combo$freq
  )
}

.fit_clustering_model <- function(combo, p, h, KmData, cov_rank) {
  current_h <- if (is.null(h)) min(combo$K - 1L, sum(p)) else h
  current_h <- max(1L, as.integer(current_h))
  last_error <- NULL

  while (current_h >= 1L) {
    result <- tryCatch(
      intfclust(
        q = p, h = current_h, K = combo$K, class = combo$class,
        CLUSTData = KmData, pert1 = 0.00001, cov_rank = cov_rank
      ),
      error = function(e) {
        last_error <<- conditionMessage(e)
        NULL
      }
    )
    if (!is.null(result) && length(unique(result$pred$class.pred)) == combo$K) {
      return(list(
        result = result,
        h = current_h,
        freq = combo$freq,
        error = NULL
      ))
    }
    if (!is.null(result)) {
      last_error <- paste0(
        "Prediction returned ", length(unique(result$pred$class.pred)),
        " clusters instead of ", combo$K, "."
      )
    }
    current_h <- current_h - 1L
  }

  list(
    result = NULL,
    h = 1L,
    freq = combo$freq,
    error = if (is.null(last_error)) "unknown error" else last_error
  )
}

.assess_clustering_model_gpu <- function(fitted, p, KmData, CData,
                                          device, dtype) {
  if (!is.null(fitted$error)) {
    message <- paste0("No valid fit was found: ", fitted$error)
    return(list(
      TTandfDBandSil = list(Error = message),
      CfitandParameters = list(Error = message),
      h = fitted$h,
      freq = fitted$freq
    ))
  }

  assessed <- tryCatch({
    curve_prediction <- fclust.curvepred(
      data = fitted$result, q = p, KData = KmData
    )
    metrics <- .mc_gpu_clustering_metrics(
      result = fitted$result,
      KData = KmData,
      curvepred = curve_prediction,
      device = device,
      dtype = dtype
    )
    fitted$result$pred$subjID <- unique(CData$subjID)
    list(metrics = metrics, result = fitted$result)
  }, error = function(e) e)

  if (inherits(assessed, "error")) {
    message <- paste0("GPU assessment failed: ", conditionMessage(assessed))
    return(list(
      TTandfDBandSil = list(Error = message),
      CfitandParameters = list(Error = message),
      h = fitted$h,
      freq = fitted$freq
    ))
  }

  list(
    TTandfDBandSil = assessed$metrics,
    CfitandParameters = assessed$result,
    h = fitted$h,
    freq = fitted$freq
  )
}

.mc_cluster_candidates <- function(KmData, G, runs, cores, seed) {
  requested_groups <- rep(G, each = runs)
  starts <- .mc_lapply(seq_along(requested_groups), function(run_index) {
    tryCatch(
      justKmeans(CLUSTData = KmData, K = requested_groups[[run_index]]),
      error = function(e) {
        list(Error = paste("ERROR in justKmeans :", conditionMessage(e), "\n"))
      }
    )
  }, cores = cores, seed = seed, scheduling = 2)

  grouped_starts <- split(starts, requested_groups)
  frequencies <- lapply(grouped_starts, function(group) {
    valid <- group[vapply(group, is.numeric, logical(1))]
    if (length(valid) == 0L) {
      stop("All k-means initialisations failed for one value of G.", call. = FALSE)
    }
    kmeansGroup(valid)
  })

  combinations <- list()
  for (k in as.numeric(names(frequencies))) {
    n_patterns <- length(frequencies[[as.character(k)]]$patterns)
    for (pattern in seq_len(n_patterns)) {
      combinations[[length(combinations) + 1L]] <- list(
        K = k,
        class = frequencies[[as.character(k)]]$patterns[[pattern]],
        freq = frequencies[[as.character(k)]]$counts[[pattern]]
      )
    }
  }
  combinations
}

.mc_validate_cluster_inputs <- function(CONNECTORData, G, h, runs, seed,
                                        cores, cov_rank) {
  cores <- .mc_positive_integer(cores, "cores")
  runs <- .mc_positive_integer(runs, "runs")
  if (!is.null(seed)) seed <- .mc_positive_integer(seed, "seed")
  if (!is.null(h)) h <- .mc_positive_integer(h, "h")
  if (!is.null(cov_rank)) cov_rank <- .mc_positive_integer(cov_rank, "cov_rank")
  if (anyNA(G) || any(!is.finite(G)) || any(G != as.integer(G)) || any(G < 2L)) {
    stop("'G' must contain integer cluster counts >= 2.", call. = FALSE)
  }
  n_subjects <- length(unique(CONNECTORData@curves$subjID))
  if (any(G > n_subjects)) {
    stop("No value of 'G' may exceed the number of subjects.", call. = FALSE)
  }
  list(
    G = as.integer(G), h = h, runs = runs, seed = seed,
    cores = cores, cov_rank = cov_rank
  )
}

.mc_estimate_cluster_gpu <- function(CONNECTORData, G, p, h, runs, seed,
                                     cores, dtype, cov_rank) {
  start <- Sys.time()
  dtype <- match.arg(dtype, c("float64", "float32"))
  device <- .mc_gpu_device()
  validated <- .mc_validate_cluster_inputs(
    CONNECTORData, G, h, runs, seed, cores, cov_rank
  )
  restore_plan <- .mc_activate_future_plan(validated$cores)
  on.exit(restore_plan(), add = TRUE)

  p <- process_p(p, CONNECTORData)
  CData <- CONNECTORData@curves
  KmData <- presetKmeans(CData, q = p)
  combinations <- .mc_cluster_candidates(
    KmData, validated$G, validated$runs, validated$cores, validated$seed
  )

  # Model fitting is CPU work and may use future workers.  No worker touches
  # torch: all GPU assessment below is owned by this main R process.
  fitted <- .mc_lapply(
    combinations,
    .fit_clustering_model,
    p = p,
    h = validated$h,
    KmData = KmData,
    cov_rank = validated$cov_rank,
    cores = validated$cores,
    seed = if (is.null(validated$seed)) TRUE else validated$seed + 1L,
    scheduling = 1
  )
  results <- lapply(
    fitted,
    .assess_clustering_model_gpu,
    p = p,
    KmData = KmData,
    CData = CData,
    device = device,
    dtype = dtype
  )

  failed <- vapply(results, function(res) {
    is.list(res$TTandfDBandSil) && "Error" %in% names(res$TTandfDBandSil)
  }, logical(1))
  if (any(failed)) {
    warning("Some clustering runs encountered errors. Check the 'Error' messages in the results for details.")
  }

  KmData$annotations <- CONNECTORData@annotations
  output <- list(
    Clusterings = results,
    KData = KmData,
    Seed = validated$seed,
    Backend = list(
      backend = "gpu",
      device = device,
      dtype = dtype,
      cores = validated$cores,
      gpu_processes = 1L
    )
  )
  time_diff <- Sys.time() - start
  print(paste(
    "Total time:", round(as.numeric(time_diff), 2), attr(time_diff, "units")
  ))
  output
}

#' Fit functional clustering solutions on the CPU
#'
#' Fits the functional clustering model on the CPU for several requested
#' numbers of clusters and random k-means initialisations. Equivalent initial
#' partitions are grouped before model fitting and their occurrence frequency
#' is retained. Use [estimateClusterGPU()] for GPU-accelerated assessment.
#'
#' @param CONNECTORData A [CONNECTORData-class] object.
#' @param G Integer vector containing the numbers of clusters to fit.
#' @param p Named integer vector specifying the natural-spline basis dimension
#'   for each measure, or one integer to use for every measure. See
#'   [estimatepDimension()] for guidance.
#'   If a single integer is supplied it is recycled for all measures with a warning.
#'   If a vector is supplied, its length must equal the number of measures; otherwise
#'   an error is raised.
#' @param h Optional positive integer projection dimension. If `NULL`, it is
#'   selected automatically from `G` and `p`; failed fits are retried with a
#'   smaller dimension.
#' @param runs Positive integer giving the number of k-means initialisations for
#'   each value of `G`.
#' @param seed Integer random seed, or `NULL` to use the current random-number
#'   state.
#' @param cores Positive integer controlling execution. `cores = 1` is always
#'   sequential; `cores > 1` activates future execution for distinct candidate
#'   partitions. An active [future::plan()] is honoured; otherwise a temporary
#'   multisession plan with `cores` workers is created and restored on exit.
#'   Each future worker is temporarily limited to one BLAS/OpenMP thread to
#'   prevent oversubscription. Small searches can be faster with `cores = 1`.
#' @param cov_rank Optional positive integer rank for the random-effect
#'   covariance. `NULL` uses `min(5, sum(p), n_subjects)`.
#'
#' @return A list with:
#'   \itemize{
#'     \item `Clusterings`: fitted models for the distinct initial partitions,
#'       including `TT`, `fDB`, and silhouette metrics, fitted parameters, `h`,
#'       and partition frequency;
#'     \item `KData`: the preprocessed spline bases and longitudinal data;
#'     \item `Seed`: the supplied random seed;
#'     \item `Backend`: numerical backend, resolved device, dtype, and requested
#'       core count.
#'   }
#'
#' @details
#' \strong{Clustering Approach:}
#' The function implements functional clustering based on the Sugar & James model, which:
#' \itemize{
#'   \item Projects curves onto a lower-dimensional space using spline coefficients
#'   \item Clusters curves based on their projected representations
#'   \item Accounts for within-curve correlation and measurement error
#' }
#'
#' \strong{Parameter Selection Guidelines:}
#' \itemize{
#'   \item \strong{G}: Start with 2-6 clusters, extend based on domain knowledge
#'   \item \strong{p}: Use \code{estimatepDimension()} to find optimal spline dimensions
#'   \item \strong{h}: Usually 2-3, must be no greater than `min(p, G - 1)`
#'   \item \strong{runs}: 50-100 for final analysis, 10-20 for exploration
#' }
#'
#' \strong{Quality Assessment:}
#' The fitted quality metrics are total tightness (`TT`), the functional
#' Davies--Bouldin index (`fDB`), and mean silhouette width (`Sil`).
#'
#' @examples
#' \dontrun{
#' # Basic clustering analysis
#' results <- estimateCluster(
#'   CONNECTORData = my_data,
#'   G = 2:5,
#'   p = c("measure1" = 4, "measure2" = 3),
#'   h = 2,
#'   runs = 50,
#'   cores = 4
#' )
#'
#' # Quick exploration with fewer runs
#' quick_results <- estimateCluster(
#'   CONNECTORData = my_data,
#'   G = 2:4,
#'   p = 3,
#'   h = 2,
#'   runs = 10,
#'   cores = 2
#' )
#' }
#'
#' @author Cordero Francesca, Pernice Simone, Sirovich Roberta
#'
#' @seealso
#' \code{\link{ConnectorData}} for creating input data objects,
#' \code{\link{estimatepDimension}} for selecting spline dimensions,
#' [estimateClusterGPU()] for GPU-accelerated assessment,
#' \code{\link{selectCluster}} for choosing optimal solutions,
#' \code{\link{validateCluster}} for validating results
#'
#' @import RColorBrewer statmod parallel splines RhpcBLASctl
#' @importFrom Matrix bdiag
#' @importFrom dplyr summarise ungroup pull
#' @export
setGeneric("estimateCluster", function(CONNECTORData,
                                       G,
                                       p,
                                       h = NULL,
                                       runs = 50,
                                       seed = 2404,
                                       cores = 1,
                                       cov_rank = NULL) {
  standardGeneric("estimateCluster")
})

#' @rdname estimateCluster
setMethod("estimateCluster", signature("CONNECTORData"), function(CONNECTORData,
                                                                  G,
                                                                  p,
                                                                  h = NULL,
                                                                  runs = 50,
                                                                  seed = 2404,
                                                                  cores = 1,
                                                                  cov_rank = NULL) {
  start <- Sys.time()
  backend <- "cpu"
  dtype <- "float64"
  device <- "cpu"
  distance_backend <- "cpu"
  cores <- .mc_positive_integer(cores, "cores")
  restore_plan <- .mc_activate_future_plan(cores)
  on.exit(restore_plan(), add = TRUE)
  runs <- .mc_positive_integer(runs, "runs")
  if (!is.null(seed)) {
    seed <- .mc_positive_integer(seed, "seed")
  }
  if (!is.null(h)) {
    h <- .mc_positive_integer(h, "h")
  }
  if (!is.null(cov_rank)) {
    cov_rank <- .mc_positive_integer(cov_rank, "cov_rank")
  }
  if (anyNA(G) || any(!is.finite(G)) || any(G != as.integer(G)) || any(G < 2L)) {
    stop("'G' must contain integer cluster counts >= 2.", call. = FALSE)
  }
  n_subjects <- length(unique(CONNECTORData@curves$subjID))
  if (any(G > n_subjects)) {
    stop("No value of 'G' may exceed the number of subjects.", call. = FALSE)
  }
  p <- process_p(p, CONNECTORData)
  # CONNECTORData deve essere il dataset
  CData <- CONNECTORData@curves
  KmData <- presetKmeans(CData, q = p)

  i <- rep(G, each = runs)
  ALL.runs <- .mc_lapply(seq_along(i), function(run_index) {
    tryCatch(
      {
        justKmeans(CLUSTData = KmData, K = i[[run_index]])
      },
      error = function(e) {
        err <- paste("ERROR in justKmeans :", conditionMessage(e), "\n")
        err.list <- list(Error = err)
        # print(err)
        return(err.list)
      }
    )
  }, cores = cores, seed = seed, scheduling = 2)

  ALL.runs_grouped <- split(ALL.runs, i)

  groupsFrequency <- lapply(ALL.runs_grouped, function(group) {
    valid <- group[vapply(group, is.numeric, logical(1))]
    if (length(valid) == 0L) {
      stop("All k-means initialisations failed for one value of G.", call. = FALSE)
    }
    kmeansGroup(valid)
  })

  all_combinations <- list()
  for (k in as.numeric(names(groupsFrequency))) {
    n_patterns <- length(groupsFrequency[[as.character(k)]]$patterns)
    for (i in 1:n_patterns) {
      all_combinations[[length(all_combinations) + 1]] <- list(
        K = k,
        class = groupsFrequency[[as.character(k)]]$patterns[[i]],
        freq = groupsFrequency[[as.character(k)]]$counts[i]
      )
    }
  }
  results <- .mc_lapply(
    all_combinations,
    .fit_clustering_combo,
    p = p,
    h = h,
    KmData = KmData,
    CData = CData,
    cov_rank = cov_rank,
    backend = distance_backend,
    device = device,
    dtype = dtype,
    cores = cores,
    seed = if (is.null(seed)) TRUE else seed + 1L,
    scheduling = 1
  )

  # Check possible errors in results
  error_indices <- sapply(results, function(res) {
    is.list(res) && "Error" %in% names(res$TTandfDBandSil)
  })

  if (any(error_indices)) {
    warning("Some clustering runs encountered errors. Check the 'Error' messages in the results for details.")
  }

  KmData$annotations <- CONNECTORData@annotations

  output <- list(
    Clusterings = results,
    KData = KmData,
    Seed = seed,
    Backend = list(
      backend = backend,
      device = device,
      dtype = "float64",
      cores = cores
    )
  )

  # output$KData = KmData
  # output$plot<- IndexPlotExtrapolation(output)
  time_diff <- Sys.time() - start

  # Estrai il valore numerico e l'unità
  time_value <- round(as.numeric(time_diff), 2)
  time_unit <- attr(time_diff, "units")
  print(paste("Total time:", time_value, time_unit))
  return(output)
})


setGeneric("TTandfDBandSilfunction", function(result, KData, curvepred, G,
                                               backend = "cpu", device = "cpu",
                                               dtype = "float64") {
  standardGeneric("TTandfDBandSilfunction")
})

setMethod("TTandfDBandSilfunction", signature(), function(result, KData, curvepred, G,
                                                           backend = "cpu", device = "cpu",
                                                           dtype = "float64") {
  allsubjdist2mu <- DistAllSubjCurve2mu(result, KData, curvepred)
  # sono ordinate per jamesID
  TT <- sum(allsubjdist2mu)
  G <- ncol(result$cfit$vars$piigivej)

  essek <- sapply(1:G, function(g) {
    sqrt(sum(allsubjdist2mu[result$pred$class.pred == g]^2) / sum(result$pred$class.pred == g))
  })

  errek <- sapply(1:G, function(g, result, KData, curvepred) {
    essekprimo <- essek[-g]
    emmekkprimo <- numeric(G - 1)
    indice <- 1
    for (kprimo in (1:G)[-g]) {
      emmekkprimo[indice] <- Distmu2mu(result, KData, curvepred, g, kprimo)
      indice <- indice + 1
    }
    ratios <- (essekprimo + essek[g]) / emmekkprimo
    if (any(!is.finite(ratios))) {
      return(Inf)
    }
    return(max(ratios))
  }, result = result, KData = KData, curvepred = curvepred)
  fDB <- sum(errek) / G

  all_distances <- DistAllSubjCurves2Curves.sapl(
    KData, curvepred, backend = backend, device = device, dtype = dtype
  )
  cluster_assignments <- result$pred$class.pred

  silCoeff <- do.call(
    rbind,
    lapply(1:max(KData$CData$jamesID), function(jID) {
      current_cluster <- cluster_assignments[jID]
      in_cluster_indices <- which(cluster_assignments == current_cluster)
      out_cluster_indices <- cluster_assignments[cluster_assignments != current_cluster]

      denomin <- table(cluster_assignments)[current_cluster] - 1
      denomin <- ifelse(denomin == 0, 1, denomin)
      # since it is tringular I have to sum both the row and column
      ai <- sum(all_distances[jID, in_cluster_indices] + all_distances[in_cluster_indices, jID]) * 1 / (denomin)

      bi_all <- sapply(unique(out_cluster_indices), function(cl) {
        cluster_indices <- which(cluster_assignments == cl)
        denomin <- table(cluster_assignments)[cl]
        sum(all_distances[jID, cluster_indices] + all_distances[cluster_indices, jID]) * 1 / denomin
      })

      bi <- min(bi_all)

      if (table(cluster_assignments)[current_cluster] > 1) {
        denom_si <- max(ai, bi)
        si <- if (denom_si > 0) (bi - ai) / denom_si else 0
      } else {
        si <- 0
      }

      return(data.frame(jamesID = jID, ai = ai, bi = bi, si = si, cluster = current_cluster))
    })
  )
  silhouette_scores <- silCoeff %>%
    summarise(Smean = mean(si)) %>%
    ungroup() %>%
    pull(Smean)


  return(data.frame(fDB = fDB, TT = TT, G = G, Sil = silhouette_scores))
})

.mc_torch_silhouette <- function(KData, curvepred, cluster_assignments,
                                  device, dtype) {
  device <- .mc_torch_device(device)
  dtype_object <- if (identical(dtype, "float64")) {
    torch::torch_float64()
  } else {
    torch::torch_float32()
  }
  q <- vapply(KData$FullS, ncol, integer(1))
  n <- max(KData$CData$jamesID)
  n_clusters <- max(cluster_assignments)
  quadrature <- gauss.quad(10)
  gram <- torch::torch_zeros(
    c(n, n), dtype = dtype_object, device = device
  )

  for (m in seq_along(KData$TimeGrids)) {
    x_obs <- KData$TimeGrids[[m]]
    a <- min(x_obs)
    b <- max(x_obs)
    xk <- (b + a) / 2 + (b - a) / 2 * quadrature$nodes
    weights <- (b - a) / 2 * quadrature$weights
    ns_obs <- ns(x_obs, df = q[[m]], intercept = TRUE)
    ns_xk <- ns(
      xk,
      knots = attr(ns_obs, "knots"),
      Boundary.knots = attr(ns_obs, "Boundary.knots"),
      intercept = TRUE
    )
    projection <- ns_xk %*% solve(crossprod(ns_obs), t(ns_obs))
    projected <- projection %*% t(curvepred[[m]]$gpred)

    projected_tensor <- torch::torch_tensor(
      projected, dtype = dtype_object, device = device
    )
    weight_tensor <- torch::torch_tensor(
      sqrt(weights), dtype = dtype_object, device = device
    )$unsqueeze(2)
    weighted <- projected_tensor * weight_tensor
    gram <- gram + weighted$transpose(1, 2)$matmul(weighted)
  }

  diagonal <- gram$diag()
  distance_squared <- diagonal$unsqueeze(2) +
    diagonal$unsqueeze(1) - 2 * gram
  distances <- distance_squared$clamp_min(0)$sqrt()

  membership <- matrix(0, nrow = n, ncol = n_clusters)
  membership[cbind(seq_len(n), cluster_assignments)] <- 1
  membership_tensor <- torch::torch_tensor(
    membership, dtype = dtype_object, device = device
  )

  # Keep the N x N matrix on the device. Only N x K cluster-distance sums
  # cross back to R, which is much smaller when K << N.
  cluster_sums <- as.matrix(as.array(
    distances$matmul(membership_tensor)$cpu()
  ))
  cluster_sizes <- colSums(membership)
  cluster_means <- sweep(cluster_sums, 2L, cluster_sizes, "/")
  own_size <- cluster_sizes[cluster_assignments]
  own_sum <- cluster_sums[cbind(seq_len(n), cluster_assignments)]
  a_distance <- ifelse(own_size > 1, own_sum / (own_size - 1), 0)
  cluster_means[cbind(seq_len(n), cluster_assignments)] <- Inf
  b_distance <- apply(cluster_means, 1L, min)
  denominator <- pmax(a_distance, b_distance)
  silhouette <- ifelse(
    own_size > 1 & denominator > 0,
    (b_distance - a_distance) / denominator,
    0
  )
  mean(silhouette)
}

.mc_gpu_clustering_metrics <- function(result, KData, curvepred,
                                       device, dtype) {
  subject_to_mean <- DistAllSubjCurve2mu(result, KData, curvepred)
  total_tightness <- sum(subject_to_mean)
  assignments <- result$pred$class.pred
  n_clusters <- ncol(result$cfit$vars$piigivej)

  within_spread <- vapply(seq_len(n_clusters), function(cluster) {
    members <- assignments == cluster
    sqrt(sum(subject_to_mean[members]^2) / sum(members))
  }, numeric(1))
  db_terms <- vapply(seq_len(n_clusters), function(cluster) {
    other_clusters <- setdiff(seq_len(n_clusters), cluster)
    centroid_distances <- vapply(other_clusters, function(other) {
      Distmu2mu(result, KData, curvepred, cluster, other)
    }, numeric(1))
    ratios <- (within_spread[[cluster]] + within_spread[other_clusters]) /
      centroid_distances
    if (any(!is.finite(ratios))) Inf else max(ratios)
  }, numeric(1))

  silhouette <- .mc_torch_silhouette(
    KData = KData,
    curvepred = curvepred,
    cluster_assignments = assignments,
    device = device,
    dtype = dtype
  )
  data.frame(
    fDB = sum(db_terms) / n_clusters,
    TT = total_tightness,
    G = n_clusters,
    Sil = silhouette
  )
}

setGeneric("DistAllSubjCurve2mu", function(result, KData, curvepred) {
  standardGeneric("DistAllSubjCurve2mu")
})

setMethod("DistAllSubjCurve2mu", signature(), function(result, KData, curvepred) {
  q <- sapply(1:length(KData$FullS), function(x) ncol(KData$FullS[[x]]))
  M <- length(KData$TimeGrids)
  N <- max(KData$CData$jamesID)
  cluster_assignments <- result$pred$class.pred

  ptgauss <- gauss.quad(10)

  # Accumulate per-subject squared distances across measures
  dist2 <- numeric(N)

  for (m in 1:M) {
    x_obs <- KData$TimeGrids[[m]]
    a <- min(x_obs)
    b <- max(x_obs)
    xk <- (b + a) / 2 + (b - a) / 2 * ptgauss$nodes
    w <- (b - a) / 2 * ptgauss$weights

    # ns(x, df=q, intercept=TRUE) spans the constant function, so adding a
    # column of 1s (formula intercept) would be redundant and rank-deficient.
    # Using ns_obs directly gives the full-rank q x q system with the same
    # column space as lm(y ~ ns(x, df=q, intercept=TRUE)).
    ns_obs <- ns(x_obs, df = q[m], intercept = TRUE) # [n_grid x q]
    kts <- attr(ns_obs, "knots")
    bkts <- attr(ns_obs, "Boundary.knots")
    ns_xk <- ns(xk,
      knots = kts, Boundary.knots = bkts,
      intercept = TRUE
    ) # [10 x q]

    # Pre-compute projection matrix once; apply to all subjects + means together
    P_m <- ns_xk %*% solve(crossprod(ns_obs), t(ns_obs)) # [10 x n_grid]

    Y_subj <- t(curvepred[[m]]$gpred) # [n_grid x N]
    Y_mean <- curvepred[[m]]$meancurves # [n_grid x K]
    G_subj <- P_m %*% Y_subj # [10 x N]
    G_mean <- P_m %*% Y_mean # [10 x K]

    for (i in 1:N) {
      diff <- G_subj[, i] - G_mean[, cluster_assignments[i]]
      dist2[i] <- dist2[i] + sum(w * diff^2)
    }
  }

  return(sqrt(dist2))
})


setGeneric("Distmu2mu", function(result, KData, curvepred, k, h) {
  standardGeneric("Distmu2mu")
})

setMethod("Distmu2mu", signature(), function(result, KData, curvepred, k, h) {
  q <- sapply(1:length(KData$FullS), function(x) ncol(KData$FullS[[x]]))
  M <- length(KData$TimeGrids)

  ptgauss <- gauss.quad(10)

  dist2 <- 0

  for (m in 1:M) {
    x_obs <- KData$TimeGrids[[m]]
    a <- min(x_obs)
    b <- max(x_obs)
    xk <- (b + a) / 2 + (b - a) / 2 * ptgauss$nodes
    w <- (b - a) / 2 * ptgauss$weights

    ns_obs <- ns(x_obs, df = q[m], intercept = TRUE)
    kts <- attr(ns_obs, "knots")
    bkts <- attr(ns_obs, "Boundary.knots")
    ns_xk <- ns(xk, knots = kts, Boundary.knots = bkts, intercept = TRUE)

    P_m <- ns_xk %*% solve(crossprod(ns_obs), t(ns_obs)) # [10 x n_grid]

    mk_xk <- P_m %*% curvepred[[m]]$meancurves[, k]
    mh_xk <- P_m %*% curvepred[[m]]$meancurves[, h]

    diff <- mk_xk - mh_xk
    dist2 <- dist2 + sum(w * diff^2)
  }

  return(sqrt(dist2))
})

setGeneric("DistAllSubjCurves2Curves.sapl", function(KData, curvepred,
                                                      backend = "cpu",
                                                      device = "cpu",
                                                      dtype = "float64") {
  standardGeneric("DistAllSubjCurves2Curves.sapl")
})

setMethod("DistAllSubjCurves2Curves.sapl", signature(), function(KData, curvepred,
                                                                  backend = "cpu",
                                                                  device = "cpu",
                                                                  dtype = "float64") {
  backend <- match.arg(backend, c("cpu", "torch"))
  device <- match.arg(device, c("cpu", "cuda", "mps"))
  dtype <- match.arg(dtype, c("float64", "float32"))
  q <- sapply(1:length(KData$FullS), function(x) ncol(KData$FullS[[x]]))
  M <- length(KData$TimeGrids)
  n <- max(KData$CData$jamesID)

  ptgauss <- gauss.quad(10)

  # Accumulate the weighted cross-product matrix D across measures:
  #   D[i,j] = sum_m  sum_k  w[k] * G_m[k,i] * G_m[k,j]
  # Pairwise squared distances then follow from:
  #   d(i,j)^2 = D[i,i] + D[j,j] - 2*D[i,j]
  # No pair-loop needed — this reduces to two matrix operations per measure.
  D_total <- matrix(0, n, n)

  for (m in 1:M) {
    x_obs <- KData$TimeGrids[[m]]
    a <- min(x_obs)
    b <- max(x_obs)
    xk <- (b + a) / 2 + (b - a) / 2 * ptgauss$nodes
    w <- (b - a) / 2 * ptgauss$weights

    # ns(x, df=q, intercept=TRUE) spans the constant: no extra column of 1s needed.
    # The resulting q-column matrix is full rank and spans the same space as
    # cbind(1, ns(..., intercept=TRUE)), which lm() internally reduces to.
    ns_obs <- ns(x_obs, df = q[m], intercept = TRUE) # [n_grid x q]
    kts <- attr(ns_obs, "knots")
    bkts <- attr(ns_obs, "Boundary.knots")
    ns_xk <- ns(xk,
      knots = kts, Boundary.knots = bkts,
      intercept = TRUE
    ) # [10 x q]

    # Projection matrix computed once per measure [10 x n_grid]
    P_m <- ns_xk %*% solve(crossprod(ns_obs), t(ns_obs))

    # Project all N curves at once: [10 x N]
    G_m <- P_m %*% t(curvepred[[m]]$gpred)

    D_total <- D_total + if (backend == "torch") {
      .mc_torch_crossprod(G_m, w, device = device, dtype = dtype)
    } else {
      crossprod(G_m, w * G_m)
    }
  }

  # Build pairwise distance matrix without a pair-loop
  d_diag <- diag(D_total)
  dist_sq <- outer(d_diag, d_diag, FUN = "+") - 2 * D_total
  dist_sq[dist_sq < 0] <- 0 # numerical safety

  # Return upper-triangular to preserve the original interface
  # (callers sum dist[i,j] + dist[j,i] to get the distance for each pair)
  dist_matrix <- matrix(0, n, n)
  dist_matrix[upper.tri(dist_matrix)] <- sqrt(dist_sq)[upper.tri(dist_sq)]

  return(dist_matrix)
})


setGeneric("process_p", function(p, CONNECTORData) {
  standardGeneric("process_p")
})

setMethod("process_p", signature(), function(p, CONNECTORData) {
  n_measures <- length(CONNECTORData@TimeGrids)
  valid_names <- getMeasures(CONNECTORData)

  if (!is.null(names(p))) {
    if (anyDuplicated(names(p)) || !setequal(names(p), valid_names)) {
      stop(
        "The names provided in 'p' must match every measure exactly: ",
        paste(valid_names, collapse = ", ")
      )
    }
    # Align p values with the order of measures in CONNECTORData
    p <- p[valid_names]
  }

  if (length(p) == 1) {
    warning(
      "'p' is a single value (", p, "). It will be repeated for all ",
      n_measures, " measure(s)."
    )
    p <- rep(p, n_measures)
    names(p) <- valid_names
  } else if (length(p) != n_measures) {
    stop(
      "The length of 'p' (", length(p), ") does not match the number of ",
      "measures (", n_measures, "). ",
      "Please provide either a single value (recycled for all measures) or ",
      "one value per measure."
    )
  } else if (is.null(names(p))) {
    # If p is an unnamed vector of correct length, assume order matches valid_names
    names(p) <- valid_names
  }

  if (anyNA(p) || any(!is.finite(p)) || any(p < 2) || any(p != as.integer(p))) {
    stop("Every value of 'p' must be an integer >= 2.", call. = FALSE)
  }
  grid_lengths <- lengths(CONNECTORData@TimeGrids[valid_names])
  if (any(p > grid_lengths)) {
    stop(
      "Basis dimensions exceed the number of distinct time points for: ",
      paste(valid_names[p > grid_lengths], collapse = ", "),
      call. = FALSE
    )
  }

  return(stats::setNames(as.integer(p), valid_names))
})
