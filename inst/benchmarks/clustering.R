# Run manually from the package root after installing Suggests.
pkgload::load_all(".", quiet = TRUE)

time_series <- readRDS("inst/Data/Synthetic/TimeSeries.RDs")
annotations <- readRDS("inst/Data/Synthetic/Annotations.RDs")
invisible(capture.output(data <- ConnectorData(time_series, annotations)))
p <- stats::setNames(rep(3L, length(data@TimeGrids)), names(data@TimeGrids))
kdata <- MultiConnector:::presetKmeans(data@curves, q = p)
set.seed(2404)
initial <- MultiConnector:::justKmeans(kdata, 2L)
fit <- MultiConnector:::intfclust(
  q = p, h = 1L, K = 2L, class = initial, CLUSTData = kdata, pert1 = 1e-5
)
curves <- MultiConnector:::fclust.curvepred(fit, q = p, KData = kdata)

bench::mark(
  preset = MultiConnector:::presetKmeans(data@curves, q = p),
  fit = MultiConnector:::intfclust(
    q = p, h = 1L, K = 2L, class = initial,
    CLUSTData = kdata, pert1 = 1e-5
  ),
  quality = MultiConnector:::TTandfDBandSilfunction(fit, kdata, curves, 2L),
  iterations = 5,
  check = FALSE,
  memory = TRUE
)
