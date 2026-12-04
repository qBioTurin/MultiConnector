## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  fig.width = 7,
  fig.height = 4.5
)

## ----data---------------------------------------------------------------------
library(MultiConnector)

n_subjects <- 12L
curves <- do.call(rbind, lapply(seq_len(n_subjects), function(subject) {
  latent_group <- if (subject <= n_subjects / 2) -1 else 1
  do.call(rbind, lapply(c("marker_a", "marker_b"), function(measure) {
    times <- seq(0, 1, length.out = 6L + subject %% 3L)
    signal <- if (measure == "marker_a") sin(pi * times) else cos(pi * times)
    data.frame(
      subjID = paste0("S", subject),
      measureID = measure,
      time = times,
      value = signal + 1.5 * latent_group + subject / 100
    )
  }))
}))

annotations <- data.frame(
  subjID = paste0("S", seq_len(n_subjects)),
  known_group = rep(c("A", "B"), each = n_subjects / 2)
)

data <- ConnectorData(curves, annotations)
getMeasures(data)

## ----p-search, eval=FALSE-----------------------------------------------------
# p_search <- estimatepDimension(
#   data,
#   p = 2:5,
#   cores = 4,
#   seed = 68511
# )
# p_vector <- p_search$p_suggested

## ----p-vector-----------------------------------------------------------------
p_vector <- setNames(c(3L, 3L), getMeasures(data))
p_vector

## ----clustering---------------------------------------------------------------
fits <- estimateCluster(
  data,
  G = 2L,
  p = p_vector,
  h = 1L,
  runs = 2L,
  cores = 1L,
  seed = 68511
)

selected <- selectCluster(fits, G = 2L, best = "MinfDB")
getClusters(selected)

## ----validation, fig.show='hide'----------------------------------------------
validation <- validateCluster(selected)
head(validation$entropy_silhouette_table)
clusterDistribution(selected, "known_group", include_totals = TRUE)

## ----gpu, eval=FALSE----------------------------------------------------------
# gpu_fits <- estimateClusterGPU(
#   data,
#   G = 2:6,
#   p = p_vector,
#   runs = 50,
#   cores = 4,
#   dtype = "float64"
# )

## ----session------------------------------------------------------------------
packageVersion("MultiConnector")
sessionInfo()

