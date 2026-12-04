# MultiConnector

<p align="center">
  <img src="inst/Images/multiconnectorLogo.png" alt="MultiConnector logo" width="180">
</p>

MultiConnector is an R package for model-based functional clustering of
irregular, multivariate longitudinal data. It represents each measure with a
natural-spline basis and implements the clustering model of James and Sugar
(2003). The package supports data preparation, spline-dimension selection,
model selection, validation, visualisation, classification of new curves,
parallel CPU execution, and optional GPU-accelerated assessment.

## Main features

- Handles one or more longitudinal measures per subject.
- Accepts irregular observation times and different numbers of observations.
- Selects measure-specific spline dimensions by cross-validation.
- Compares candidate numbers of clusters and independent random starts.
- Reports total tightness, functional Davies--Bouldin index, and silhouette.
- Uses `future` automatically when `cores > 1`.
- Prevents BLAS/OpenMP oversubscription inside parallel workers.
- Provides a separate, optional `torch` GPU path.
- Uses S4 objects with documented accessors, plotting, and validation methods.

## Installation

Install the development version from GitHub:

```r
install.packages("remotes")
remotes::install_github("qBioTurin/MultiConnector", build_vignettes = TRUE)
```

The default CPU path does not require `torch`. Optional parallel and GPU
dependencies can be installed with:

```r
install.packages(c("future", "future.apply", "parallelly", "torch"))
```

After installing `torch`, follow its platform-specific instructions to install
the native runtime. CUDA or Apple MPS must be available to use
`estimateClusterGPU()`; the function does not silently fall back to the CPU.

## Input data

Longitudinal measurements must be in long format with four columns:

| Column | Meaning |
|---|---|
| `subjID` | Subject identifier |
| `measureID` | Longitudinal measure or marker |
| `time` | Observation time |
| `value` | Observed value |

Annotations contain one row per subject and must include `subjID`. Additional
columns can contain treatment, outcome, demographic, or other subject-level
features.

```r
curves <- data.frame(
  subjID = rep(c("S1", "S2", "S3"), each = 4),
  measureID = "marker",
  time = rep(0:3, 3),
  value = c(1, 2, 4, 7, 2, 3, 3, 4, 7, 5, 3, 1)
)

annotations <- data.frame(
  subjID = c("S1", "S2", "S3"),
  group = c("A", "A", "B")
)

library(MultiConnector)
connector_data <- ConnectorData(curves, annotations)
```

`ConnectorData()` also accepts CSV, delimited text, and Excel files.

## Standard workflow

The following workflow uses the ovarian-cancer example distributed with the
package:

```r
time_series_path <- system.file(
  "Data/OvarianCancer/Ovarian_TimeSeries.xlsx",
  package = "MultiConnector"
)
annotation_path <- system.file(
  "Data/OvarianCancer/Ovarian_Annotations.csv",
  package = "MultiConnector"
)
connector_data <- ConnectorData(time_series_path, annotation_path)
```

### 1. Inspect the data

```r
show(connector_data)
getMeasures(connector_data)
getAnnotations(connector_data)
plot(connector_data)
```

### 2. Select spline dimensions

```r
p_search <- estimatepDimension(
  connector_data,
  p = 2:6,
  cores = 4,
  seed = 68511
)

p_vector <- p_search$p_suggested
p_search$summary
```

Each measure is evaluated separately. For small datasets, `cores = 1` can be
faster because it avoids worker startup and data serialisation.

### 3. Fit candidate clustering solutions

```r
fits <- estimateCluster(
  connector_data,
  G = 2:6,
  p = p_vector,
  runs = 50,
  cores = 4,
  seed = 68511
)

plot(fits)
```

`estimateCluster()` is the CPU implementation and the default entry point.
Equivalent initial partitions are fitted only once, while their frequency is
retained for model selection.

### 4. Select and validate a solution

```r
selected <- selectCluster(fits, G = 3, best = "MinfDB")

plot(selected)
validation <- validateCluster(selected)
validation$plot
validation$entropy_silhouette_table
validation$assignmentProbs
```

Available selection criteria are:

- `"MinfDB"`: minimum functional Davies--Bouldin index;
- `"MaxSilhouette"`: maximum mean silhouette;
- `"MaxFreq"`: most frequent initial partition.

Always combine numerical criteria with domain knowledge, stability checks, and
inspection of the fitted curves.

## Parallel CPU execution

The `cores` argument is sufficient for ordinary local execution:

```r
fits <- estimateCluster(
  connector_data,
  G = 2:6,
  p = p_vector,
  runs = 50,
  cores = 8
)
```

When `cores > 1`, MultiConnector creates a temporary `future::multisession`
plan unless the user has already selected another future backend. Every worker
is temporarily limited to one BLAS/OpenMP thread, preventing nested numerical
libraries from creating more threads than requested. The previous future and
threading configuration is restored when the operation finishes.

Independent datasets are usually best parallelised at the dataset level. Avoid
nested parallelism: when an outer `future_lapply()` distributes datasets, use
`cores = 1` inside each MultiConnector call.

## Optional GPU execution

GPU assessment uses a separate function:

```r
gpu_fits <- estimateClusterGPU(
  connector_data,
  G = 2:6,
  p = p_vector,
  runs = 50,
  cores = 4,
  seed = 68511,
  dtype = "float64"
)
```

The current GPU path keeps model fitting on the CPU and accelerates the dense
pairwise-distance and silhouette assessment. A single R process owns the GPU;
`cores` controls only independent CPU work. GPU acceleration is therefore most
useful when the number of subjects is large enough for the pairwise distance
matrix to dominate runtime. For small datasets, the CPU path is usually faster.

Start with `dtype = "float64"` and compare the results with the CPU reference
before considering `float32`.

## Classify new curves

```r
classified <- ClassificationCurves(
  data = new_connector_data,
  CONNECTORDataClustered = selected,
  cores = 4,
  seed = 68511
)

classified@ClassMatrix_entropy
plot(classified)
```

The new data must contain the same measures used by the fitted model.

## Interpretation and reporting

```r
DiscriminantPlot(selected)
splinePlot(selected)
MaximumDiscriminationFunction(selected)
SubjectInfo(selected, subjIDs = "S1")
clusterDistribution(selected, feature = "group")

generateReport(
  data = connector_data,
  clustered_data = selected,
  G_analysis = fits,
  output_file = "multiconnector-report.html"
)
```

## Main functions

| Function | Purpose |
|---|---|
| `ConnectorData()` | Validate and prepare longitudinal data |
| `estimatepDimension()` | Cross-validate spline-basis dimensions |
| `estimateCluster()` | Fit candidate models on the CPU |
| `estimateClusterGPU()` | Fit models with GPU-accelerated assessment |
| `selectCluster()` | Select a fitted solution |
| `validateCluster()` | Compute subject-level validation diagnostics |
| `ClassificationCurves()` | Assign new curves to fitted clusters |
| `DiscriminantPlot()` | Visualise cluster separation |
| `MaximumDiscriminationFunction()` | Identify discriminating time regions |
| `generateReport()` | Produce an HTML analysis report |

## Documentation

```r
help(package = "MultiConnector")
vignette("MultiConnector", package = "MultiConnector")
```

Additional CPU, GPU, and SLURM guides are available in the GitHub repository.
The reproducible comparison scripts are kept under `project/` and are excluded
from the installed R package.

## Reproducibility

Set `seed` in dimension selection, clustering, and classification calls. Save
the fitted object together with `sessionInfo()` and the package version:

```r
saveRDS(
  list(
    fit = fits,
    package_version = as.character(packageVersion("MultiConnector")),
    session = sessionInfo()
  ),
  "analysis-result.rds"
)
```

## Citation

Use:

```r
citation("MultiConnector")
```

The statistical model is described in:

> James, G. M. and Sugar, C. A. (2003). Clustering for sparsely sampled
> functional data. *Journal of the American Statistical Association*, 98(462),
> 397–408. <https://doi.org/10.1198/016214503000189>

## Authors

- Francesca Cordero — author
- Simone Pernice — author and maintainer
- Roberta Sirovich — author
- Marco Frattarola — contributor

## License

MultiConnector is distributed under the GNU General Public License version 3
or later.
