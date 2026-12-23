#' Extraction of Covariate Parts from Character Vector
#'
#' @param covariates (`character`)\cr specification in the usual way, see examples.
#'
#' @return Character vector of the covariates involved in `covariates` specification.
#' @keywords internal
h_get_covariate_parts <- function(covariates) {
  assert_character(covariates, any.missing = FALSE, null.ok = TRUE)
  if (is.null(covariates) || length(covariates) == 0) {
    NULL
  } else {
    covariates <- covariates[nzchar(trimws(covariates))]
    if (length(covariates) == 0) {
      return(character(0))
    }
    covariates_formula <- stats::as.formula(paste("~", paste(covariates, collapse = " + ")))
    all.vars(covariates_formula)
  }
}
