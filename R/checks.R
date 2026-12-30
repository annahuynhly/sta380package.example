#' Validate the arguments shared by the three bivariate samplers
#'
#' @param N,burn,Y0,sigma_matrix,mu_vec See [rbivariate.mh_ind()].
#' @return `NULL`, invisibly, if every argument is valid. Otherwise an error
#' describing the first problem found.
#' @noRd
check_sampler_args <- function(N, burn, Y0, sigma_matrix, mu_vec) {
  if (!is.numeric(N) || length(N) != 1 || is.na(N) || N < 1 || N %% 1 != 0) {
    stop("`N` must be a single positive integer.", call. = FALSE)
  }
  if (!is.numeric(burn) || length(burn) != 1 || is.na(burn) || burn < 0 ||
      burn %% 1 != 0) {
    stop("`burn` must be a single non-negative integer.", call. = FALSE)
  }
  if (!is.numeric(Y0) || length(Y0) != 2 || anyNA(Y0) || any(!is.finite(Y0))) {
    stop("`Y0` must be a numeric vector of length 2 with finite values.",
         call. = FALSE)
  }
  if (!is.numeric(mu_vec) || length(mu_vec) != 2 || anyNA(mu_vec) ||
      any(!is.finite(mu_vec))) {
    stop("`mu_vec` must be a numeric vector of length 2 with finite values.",
         call. = FALSE)
  }
  if (!is.matrix(sigma_matrix) || !is.numeric(sigma_matrix) ||
      !identical(dim(sigma_matrix), c(2L, 2L)) || anyNA(sigma_matrix) ||
      any(!is.finite(sigma_matrix))) {
    stop("`sigma_matrix` must be a numeric 2x2 matrix with finite values.",
         call. = FALSE)
  }
  if (!isTRUE(all.equal(sigma_matrix[1, 2], sigma_matrix[2, 1]))) {
    stop("`sigma_matrix` must be symmetric.", call. = FALSE)
  }
  if (sigma_matrix[1, 1] <= 0 ||
      sigma_matrix[1, 1] * sigma_matrix[2, 2] - sigma_matrix[1, 2]^2 <= 0) {
    stop("`sigma_matrix` must be positive definite.", call. = FALSE)
  }
  invisible(NULL)
}
