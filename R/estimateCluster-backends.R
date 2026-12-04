#' Fit functional clustering with GPU-optimised assessment
#'
#' `estimateClusterGPU()` is the explicit GPU entry point. Model fits remain
#' CPU computations and can use future workers, but GPU assessment is executed
#' only by the main R process. This prevents several workers from competing for
#' one GPU and duplicating tensors in device memory.
#'
#' @inheritParams estimateCluster
#' @param dtype GPU floating-point type. `"float64"` is the default for
#'   numerical stability; `"float32"` uses less device memory and may be faster,
#'   but can change assignments close to cluster boundaries.
#'
#' @return The same clustering result structure returned by [estimateCluster()].
#'   Its `Backend` element records the selected device and that one process owns
#'   the GPU.
#'
#' @details
#' torch with an available CUDA or MPS device is required; there is no silent
#' CPU fallback. During silhouette calculation the pairwise distance matrix is
#' retained on the GPU. Only cluster-wise distance sums of size `N` by `G` are
#' copied back to R, instead of the full `N` by `N` matrix.
#'
#' `cores` controls only independent CPU work before GPU assessment. On a SLURM
#' GPU node it should normally match the CPUs allocated to the job, while one R
#' process remains the sole owner of the GPU.
#'
#' @examples
#' \dontrun{
#' fit_gpu <- estimateClusterGPU(
#'   my_data, G = 2:5, p = 3, runs = 20,
#'   cores = 4, dtype = "float64"
#' )
#' }
#'
#' @seealso [estimateCluster()]
#' @export
estimateClusterGPU <- function(CONNECTORData,
                               G,
                               p,
                               h = NULL,
                               runs = 50,
                               seed = 2404,
                               cores = 1,
                               dtype = c("float64", "float32"),
                               cov_rank = NULL) {
  .mc_estimate_cluster_gpu(
    CONNECTORData = CONNECTORData,
    G = G,
    p = p,
    h = h,
    runs = runs,
    seed = seed,
    cores = cores,
    dtype = dtype,
    cov_rank = cov_rank
  )
}
