# Standalone heavy benchmark for comparing installed MultiConnector versions.
#
# Run each version in a fresh R process so that namespaces and native libraries
# cannot leak between measurements:
#
# Rscript inst/benchmarks/heavy-comparison.R LABEL OUTPUT_RDS DATA_RDS CORES RUNS
#
# The workload preserves the original p = 2:10 and G = 2:6 grids. Five
# restarts were calibrated to give a roughly 30-minute two-version comparison
# on the test host; override the final command-line argument for other hosts.

args <- commandArgs(trailingOnly = TRUE)
label <- if (length(args) >= 1L) args[[1L]] else "current"
output_file <- if (length(args) >= 2L) args[[2L]] else
  file.path(tempdir(), paste0("MultiConnector-heavy-", label, ".rds"))
data_file <- if (length(args) >= 3L) args[[3L]] else
  "/Users/simonepernice/Downloads/SimuNewS2sUniform3_seed68511.RDs"
cores <- if (length(args) >= 4L) as.integer(args[[4L]]) else 1L
runs <- if (length(args) >= 5L) as.integer(args[[5L]]) else 5L

stopifnot(
  file.exists(data_file),
  !is.na(cores), cores >= 1L,
  !is.na(runs), runs >= 1L
)

suppressPackageStartupMessages({
  library(MultiConnector)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(bench)
})

call_supported <- function(fun, arguments) {
  do.call(fun, arguments[names(arguments) %in% names(formals(fun))])
}

mark_summary <- function(x) {
  data.frame(
    expression = as.character(x$expression),
    median_seconds = as.numeric(x$median),
    total_seconds = as.numeric(x$total_time),
    memory_bytes = as.numeric(x$mem_alloc),
    iterations = x$n_itr,
    gc = x$n_gc,
    row.names = NULL
  )
}

sim <- readRDS(data_file)
wide_data <- sim$Data$Dat

long_data <- wide_data %>%
  rename(subjID = id, Time = obs) %>%
  pivot_longer(
    cols = starts_with("y_"),
    names_to = "measureID",
    values_to = "value"
  ) %>%
  select(subjID, Time, value, measureID)

annotations <- merge(
  sim$res$Dat.label %>%
    select(id, label.CH, label.Gapb) %>%
    rename(subjID = id) %>%
    distinct(),
  wide_data %>%
    select(id, label) %>%
    rename(subjID = id) %>%
    distinct(),
  by = "subjID",
  sort = FALSE
)

invisible(capture.output(
  connector_data <- ConnectorData(tibble(long_data), tibble(annotations))
))

seed <- 68511L
p_arguments <- list(
  data = connector_data,
  p = 2:10,
  cores = cores,
  seed = seed
)

cat(sprintf("[%s] estimating basis dimensions\n", label))
p_holder <- new.env(parent = emptyenv())
p_mark <- bench::mark(
  p_dimension = {
    p_holder$value <- call_supported(estimatepDimension, p_arguments)
    NULL
  },
  iterations = 1L,
  check = FALSE,
  # Allocation tracing materially distorts this multi-minute workload. The
  # component benchmark in inst/benchmarks/clustering.R measures allocations.
  memory = FALSE,
  filter_gc = FALSE
)
p_analysis <- p_holder$value
p_vector <- p_analysis$p_suggested

cluster_arguments <- list(
  CONNECTORData = connector_data,
  G = 2:6,
  p = p_vector,
  runs = runs,
  cores = cores,
  seed = seed,
  backend = "cpu"
)

cat(sprintf(
  "[%s] clustering with runs=%d, cores=%d, p={%s}\n",
  label, runs, cores, paste(p_vector, collapse = ",")
))
cluster_holder <- new.env(parent = emptyenv())
cluster_mark <- bench::mark(
  clustering = {
    cluster_holder$value <- call_supported(estimateCluster, cluster_arguments)
    NULL
  },
  iterations = 1L,
  check = FALSE,
  memory = FALSE,
  filter_gc = FALSE
)
clusters <- cluster_holder$value
indexes <- suppressMessages(show(clusters)) %>% ungroup()

truth <- annotations %>% arrange(subjID) %>% pull(label)
best_rows <- list(
  MinfDB = indexes[which.min(indexes$fDB), , drop = FALSE],
  MaxSilhouette = indexes[which.max(indexes$Sil), , drop = FALSE]
)

ari <- bind_rows(lapply(names(best_rows), function(criterion) {
  selected <- best_rows[[criterion]]
  clustered <- selectCluster(
    clusters,
    selected$G[[1L]],
    best = criterion
  )
  predicted <- getClusters(clustered) %>%
    arrange(subjID) %>%
    pull(cluster)
  data.frame(
    criterion = criterion,
    G = selected$G[[1L]],
    index_value = if (criterion == "MinfDB") {
      selected$fDB[[1L]]
    } else {
      selected$Sil[[1L]]
    },
    adjusted_rand_index = mclust::adjustedRandIndex(predicted, truth)
  )
}))

result <- list(
  label = label,
  package_version = as.character(packageVersion("MultiConnector")),
  timestamp = format(Sys.time(), tz = "UTC", usetz = TRUE),
  machine = list(
    R = R.version.string,
    platform = R.version$platform,
    logical_cores = parallel::detectCores(logical = TRUE)
  ),
  workload = list(
    subjects = n_distinct(wide_data$id),
    measures = sum(startsWith(names(wide_data), "y_")),
    wide_rows = nrow(wide_data),
    long_rows = nrow(long_data),
    p_candidates = 2:10,
    G = 2:6,
    runs = runs,
    cores = cores,
    seed = seed
  ),
  selected_p = p_vector,
  timing = bind_rows(mark_summary(p_mark), mark_summary(cluster_mark)),
  indexes = as.data.frame(indexes),
  ari = ari
)

saveRDS(result, output_file)
print(result$timing)
print(result$ari)
cat(sprintf("[%s] result written to %s\n", label, normalizePath(output_file)))
