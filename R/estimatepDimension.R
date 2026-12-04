#' Select spline dimensions by cross-validation
#'
#' Evaluates candidate natural-spline basis dimensions separately for each
#' measure. Curves are split into at most ten folds; each fold is held out in
#' turn and scored with the functional clustering-model log-likelihood.
#'
#' @param data A [CONNECTORData-class] object.
#' @param i Optional character vector naming measures to analyse. `NULL` analyses
#'   every measure.
#' @param p Integer vector of candidate spline-basis dimensions.
#' @param cores Positive integer controlling execution. `cores = 1` is always
#'   sequential; `cores > 1` activates future execution across CV folds. An
#'   active [future::plan()] is honoured; otherwise a temporary multisession
#'   plan is created. Each worker is temporarily limited to one BLAS/OpenMP
#'   thread. There are at most ten independent folds per measure.
#' @param seed Positive integer seed used to construct folds and parallel RNG
#'   streams, or `NULL` to use the current RNG state.
#'
#' @return A named list containing one patchwork diagnostic plot per analysed
#' measure, plus:
#' \itemize{
#'   \item `summary`: a matrix of mean cross-validated log-likelihoods, with
#'     measures in rows and candidate dimensions in columns;
#'   \item `p_suggested`: the suggested dimension for each measure, selected
#'     near the maximum mean score.
#' }
#'
#' @examples
#' \dontrun{
#' dimension_search <- estimatepDimension(data, p = 2:6, cores = 2)
#' dimension_search$summary
#' dimension_search$p_suggested
#' }
#'
#' @seealso [estimateCluster()], [ConnectorData()]
#' @importFrom rlang .data
#' @importFrom MASS ginv
#' @importFrom dplyr filter arrange
#' @import parallel ggplot2 splines patchwork rlist
#' @export
setGeneric("estimatepDimension", function(data,
                                          i = NULL,
                                          p,
                                          cores = 1,
                                          seed = 2404) {
  standardGeneric("estimatepDimension")
})

#' @rdname estimatepDimension
setMethod("estimatepDimension",
  signature = c("CONNECTORData"),
  function(data,
           i = NULL,
           p,
           cores = 1,
           seed = 2404) {
    cores <- .mc_positive_integer(cores, "cores")
    restore_plan <- .mc_activate_future_plan(cores)
    on.exit(restore_plan(), add = TRUE)
    if (!is.null(seed)) {
      seed <- .mc_positive_integer(seed, "seed")
    }
    start <- Sys.time()
    res <- list()
    measures <- sort(as.character(unique(data@curves$measureID)))
    
    if (length(measures) == 1) {
      resOne <- estimatepDimensionPerObs(data, p, cores, seed)

      time_diff <- Sys.time() - start
      time_value <- round(as.numeric(time_diff), 2)
      time_unit <- attr(time_diff, "units")
      print(paste("Total time:", time_value, time_unit))
      res = list()
      res[[measures]] <- resOne
    } else if (is.null(i)) {
      res <- lapply(measures, function(j) {
        curve <- filter(data@curves, measureID == j)
        invisible(capture.output(connect <- ConnectorData(curve, data@annotations)))
        result <- estimatepDimensionPerObs(connect, p, cores, seed)
        return(result)
      })
      names(res) <- measures
    } else if (all(i %in% measures)) {
      res <- lapply(i, function(j) {
        curve <- filter(data@curves, measureID == j)
        invisible(capture.output(connect <- ConnectorData(curve, data@annotations)))
        result <- estimatepDimensionPerObs(connect, p, cores, seed)
        return(result)
      })
      names(res) <- i
    } else {
      stop("'i' contains measures that are not present in the CONNECTORData object.",
           call. = FALSE)
    }

    time_diff <- Sys.time() - start

    finalres = lapply(names(res), function(m) res[[m]]$plot)
    names(finalres) <- names(res)
    
    finalres$summary <- do.call(
      "rbind",
      lapply(names(res), function(m) {
        df <- res[[m]]$data
        v <- df$mean
        matrix(v, nrow = 1, ncol = length(v), dimnames = list(m, df$p))
      })
    )

    finalres$p_suggested <- apply(finalres$summary, 1, first_relmax_col, colnames_x = colnames(finalres$summary), tol = 0.05)

    time_value <- round(as.numeric(time_diff), 2)
    time_unit <- attr(time_diff, "units")
    print(paste("Total time:", time_value, time_unit))
    return(finalres)
  }
)

setGeneric("estimatepDimensionPerObs", function(data, p, cores, seed = 2404) {
  standardGeneric("estimatepDimensionPerObs")
})

setMethod("estimatepDimensionPerObs",
  signature = c("CONNECTORData"),
  function(data, p, cores, seed = 2404) {
    start <- Sys.time()

    if (length(unique(data@dimensions$curvesID)) > 9) {
      splits <- 10
    } else {
      splits <- length(unique(data@dimensions$curvesID))
    }

    curve <- .mc_local_seed(seed, sample(data@dimensions$curvesID))
    Allsplits <-
      split(curve, cut(seq_along(data@dimensions$curvesID), breaks = splits))

    grid <- data@TimeGrids[[1]]
    Lgrid <- length(data@TimeGrids[[1]])
    # pmax <- min(data@dimensions$nTimePoints)
    if (anyNA(p) || any(!is.finite(p)) || any(p != as.integer(p)) || any(p < 2L)) {
      stop("Every candidate in 'p' must be an integer >= 2.", call. = FALSE)
    }
    p <- sort(unique(as.integer(p)))
    if (max(p) > Lgrid) {
      removed <- p[p > Lgrid]
      p <- p[p <= Lgrid]
      warning(
        paste(
          "Removed basis dimensions larger than the time grid:",
          paste(removed, collapse = ", ")
        )
      )
      if (length(p) == 0L) {
        stop("No valid candidate basis dimensions remain.", call. = FALSE)
      }
    }
    crossvalid <- .mc_lapply(
      seq_len(splits),
      function(step) {
        tryCatch({
          SampleTestSet <- sort(Allsplits[[step]])
          SampleTrainSet <- unname(unlist(Allsplits[-step]))
          TestSet <- data@curves[data@curves$curvesID %in% SampleTestSet, ]
          TrainingSet <- data@curves[data@curves$curvesID %in% SampleTrainSet, ]
          TrainingSet$IDnum <- as.numeric(as.factor(TrainingSet$curvesID))
          TestSet$IDnum <- as.numeric(as.factor(TestSet$curvesID))

          Crosslikelihood <- vapply(p, function(p_value) {
            names(p_value) <- unique(data@curves$measureID)
            Calclikelihood(
              p = p_value,
              data.funcit = TrainingSet,
              TestSet = TestSet
            )
          }, numeric(1))

          tibble(
            p = p,
            Crosslikelihood = Crosslikelihood,
            fold = step
          )
        }, error = function(e) {
          structure(conditionMessage(e), class = "mc_cv_error")
        })
      },
      cores = cores,
      seed = seed,
      scheduling = 1
    )
    
    crossvalid <- crossvalid[sapply(crossvalid, is_tibble)]
    
    if(length(crossvalid) == 0) {
      stop("All cross-validation folds failed. Please check your data and try again.")
    }
    
    Knots.list <- lapply(p, function(p) {
      Spline <- ns(grid, df = (p - 1))
      df <-
        tibble(
          Knots = c(attr(Spline, "Boundary.knots"), attr(Spline, "knots")),
          Name = c(rep("Boundary knots", 2), rep("Knots", length(
            attr(Spline, "knots")
          )))
        )
      df$p <- paste("p =", p)
      return(df)
    })
    Knots.df <- do.call("rbind", Knots.list)
    Knots.df$p.num <-
      as.numeric(sub("p = ", "", Knots.df$p))
    Knots.Plot <- ggplot(Knots.df) +
      scale_x_continuous(breaks = as.integer(seq(
        min(grid),
        max(grid),
        length.out = max(2, length(grid) /
          5)
      ))) +
      geom_hline(aes(yintercept = p.num),
        linetype = "dashed",
        color = "grey"
      ) +
      geom_point(aes(x = Knots, y = p.num, col = Name), shape = 3) +
      scale_color_manual(values = c(`Boundary knots` = "Orange", Knots = "blue")) +
      geom_boxplot(
        data = data.frame(y = max(Knots.df$p.num) + 1, x = grid),
        aes(x, y),
        width = 0.4,
        col = "black"
      ) +
      scale_y_continuous(
        breaks = c(unique(Knots.df$p.num), max(Knots.df$p.num) + 1),
        labels = c(
          paste("p = ", unique(Knots.df$p.num)),
          "Time points \n distribution"
        )
      ) +
      theme(
        axis.text = element_text(size = 15, hjust = 0.5),
        axis.text.x = element_text(angle = +90),
        axis.title = element_text(size = 18, face = "bold"),
        axis.line = element_line(colour = "black"),
        plot.title = element_text(
          size = 20,
          face = "bold",
          vjust = 1,
          lineheight = 0.6
        ),
        legend.text = element_text(size = 14),
        legend.position = "bottom",
        legend.title = element_blank(),
        legend.key = element_blank(),
        legend.key.size = unit(.9, "cm"),
        legend.key.width = unit(.9, "cm"),
        panel.background = element_rect(colour = NA),
        plot.background = element_rect(colour = NA),
        plot.margin = unit(c(10, 5, 5, 5), "mm"),
        strip.background = element_blank(),
        strip.text.x = element_blank()
      ) +
      labs(x = "Time", y = "")


    GrowthCurve <-
      ggplot(data = data@curves, aes(
        x = time,
        y = data@curves$value,
        group = curvesID
      )) +
      scale_x_continuous(breaks = as.integer(seq(
        min(grid), max(grid),
        length.out = max(2, length(grid) / 5)
      ))) +
      geom_line() +
      geom_point() +
      labs(x = "", y = "") +
      theme(
        plot.title = element_text(hjust = 0.5),
        title = element_text(size = 10, face = "bold")
      )
    allCrossvalid <- do.call("bind_rows", crossvalid)
    meanCrossvalid <-
      sapply(p, function(x) {
        mean(allCrossvalid$Crosslikelihood[allCrossvalid$p == x])
      })
    meanCrossvalidData <-
      tibble(p = p, mean = meanCrossvalid)
    measure_id <- data@curves$measureID[[1]]
    title_text <- paste("Cross-LogLikelihood Plot of", measure_id)
    ValidationPlot <- ggplot() +
      geom_line(
        data = meanCrossvalidData,
        aes(
          x = p,
          y = mean,
          linetype = "mean",
          col = "mean"
        ),
        linewidth = 1.2
      ) +
      geom_line(
        data = allCrossvalid,
        aes(
          x = p,
          y = Crosslikelihood,
          group = fold,
          linetype = "test",
          col = "test"
        ),
        linewidth = 1.1
      ) +
      geom_point(
        data = meanCrossvalidData, aes(x = p, y = mean), size =
          2
      ) +
      labs(title = title_text, y = "LogLikelihood ", x = "Natural Spline Dimension (p)") +
      scale_color_manual("",
        breaks = c("mean", "test"),
        values = c("black", "grey")
      ) +
      scale_linetype_manual("",
        breaks = c("mean", "test"),
        values = c("solid", "dashed")
      ) +
      theme(
        legend.title = element_blank(),
        plot.title = element_text(hjust = 0.5)
      )

    time_diff <- Sys.time() - start
    time_value <- round(as.numeric(time_diff), 2)
    time_unit <- attr(time_diff, "units")
    print(paste(
      "Total time for ", unique(data@curves$measureID[data@curves$curvesID %in% curve]),
      ":", time_value, time_unit
    ))

    pl = (GrowthCurve / Knots.Plot) | ValidationPlot
    return(list(plot = pl , data =meanCrossvalidData) )
  }
)


setGeneric("Calclikelihood", function(p, data.funcit, TestSet) { # , grid)
  standardGeneric("Calclikelihood")
})

setMethod("Calclikelihood",
  signature = c(),
  function(p, data.funcit, TestSet) { # , grid) {
    perc <- max(TestSet$IDnum) # TODO
    # points <- data.funcit$value
    # ID <- data.funcit$curvesID
    # timeindex = data.funcit$timepos
    KmData <-
      presetKmeans(
        CData = data.funcit,
        q = p
        # h = 1,
        # K = 1
      )
    runs <- justKmeans(CLUSTData = KmData, K = 1)
    fcm.fit <- intfclust(
      q = p,
      h = 1,
      K = 1,
      class = runs,
      CLUSTData = KmData
    )

    # Li <- sapply(1:perc, Likelihood, TestSet, fcm.fit)
    Li <-
      sapply(1:perc, function(per) {
        Likelihood(per, TestSet, fcm.fit, p, KmData)
      })

    Likelihood <- sum(Li)
    return(Likelihood)
  }
)

setGeneric("Likelihood", function(x, TestSet, fcm.fit, p, KmData) { # , grid)
  standardGeneric("Likelihood")
})

setMethod("Likelihood",
  signature = c(),
  function(x, TestSet, fcm.fit, p, KmData) { # , grid) {

    Gamma <- fcm.fit$cfit$parameters$Gamma
    sigma <- fcm.fit$cfit$parameters$sigma
    Lambda <- fcm.fit$cfit$parameters$Lambda
    alpha <- fcm.fit$cfit$parameters$alpha
    mu <-
      fcm.fit$cfit$parameters$lambda.zero + Lambda * c(alpha)

    base <- KmData$FullS[[1]]
    data.temp <- TestSet[TestSet$IDnum == x, ]
    data.temp <- arrange(data.temp, time)
    time.temp <- data.temp$time
    #####
    newGrid <- time.temp
    Snew <- matrix(1, ncol = p, nrow = length(newGrid))
    Snew[, 1:p] <- sapply(1:p, function(i) stats::spline(x = KmData$TimeGrids[[1]], y = KmData$FullS[[1]][, i], xout = newGrid)$y)
    #####
    base.i <- Snew
    Yi <- data.temp$value
    n.i <- length(time.temp)

    meas <- names(KmData$FullS)[1]
    sigma_m <- unname(sigma[meas])
    Vi <- base.i %*% Gamma %*% t(base.i) + sigma_m * diag(n.i)

    #Vi <- base.i %*% Gamma %*% t(base.i) + sigma^2 * diag(n.i)
    mui <- base.i %*% mu
    result <- .mc_mvn_log_density(Yi, as.vector(mui), Vi)

    return(result)
  }
)


first_relmax_col <- function(x, colnames_x, tol = 0.1) {
  if (!any(is.finite(x))) {
    return(NA_real_)
  }
  m <- max(x, na.rm = TRUE)
  threshold <- m - tol * max(1, abs(m))
  idx <- which(is.finite(x) & x >= threshold)
  p <- colnames_x[idx[1]]

  return(as.numeric(p))
}
