#' CCAPS-62 subscale cut points
#'
#' @name ccaps62_cutpoints
#'
#' @description A named list of CCAPS-62 low and high cut points by norm
#'   version. Each element is a matrix with one row per subscale and columns
#'   `low` and `hi`. Row order determines the order in which cut variables are
#'   appended by [ccaps62_cuts()].
#'
#' @keywords internal
#' @noRd

ccaps62_cutpoints <- list(

  "2018" = rbind(Depression62     = c(low = 1.09, hi = 1.92),
                 Anxiety62        = c(low = 1.25, hi = 1.89),
                 Social_Anxiety62 = c(low = 1.72, hi = 2.57),
                 Academics62      = c(low = 1.42, hi = 2.40),
                 Eating62         = c(low = 1.09, hi = 1.80),
                 Hostility62      = c(low = 0.82, hi = 1.43),
                 Substance62      = c(low = 0.70, hi = 1.00),
                 Family62         = c(low = 0.98, hi = 1.83)),

  "2019" = rbind(Depression62     = c(low = 1.23, hi = 1.92),
                 Anxiety62        = c(low = 1.22, hi = 1.89),
                 Social_Anxiety62 = c(low = 1.43, hi = 2.57),
                 Academics62      = c(low = 1.20, hi = 2.40),
                 Eating62         = c(low = 1.02, hi = 1.80),
                 Hostility62      = c(low = 1.00, hi = 1.43),
                 Substance62      = c(low = 0.69, hi = 1.00),
                 Family62         = c(low = 1.31, hi = 1.83)),

  "2025" = rbind(Depression62     = c(low = 1.23, hi = 1.90),
                 Anxiety62        = c(low = 1.33, hi = 1.86),
                 Social_Anxiety62 = c(low = 1.57, hi = 2.57),
                 Academics62      = c(low = 1.40, hi = 2.40),
                 Eating62         = c(low = 1.10, hi = 1.62),
                 Hostility62      = c(low = 0.97, hi = 1.29),
                 Substance62      = c(low = 0.54, hi = 0.83),
                 Family62         = c(low = 1.42, hi = 2.00)),
                 
  "2026" = rbind(Depression62     = c(low = 1.08, hi = 1.83),
                 Anxiety62        = c(low = 1.22, hi = 1.86),
                 Social_Anxiety62 = c(low = 1.57, hi = 2.57),
                 Academics62      = c(low = 1.20, hi = 2.40),
                 Eating62         = c(low = 1.07, hi = 1.50),
                 Hostility62      = c(low = 0.93, hi = 1.29),
                 Substance62      = c(low = 0.48, hi = 1.00),
                 Family62         = c(low = 1.39, hi = 2.00))
)

#' Norm provenance notes for each CCAPS-62 cut point version
#'
#' @name ccaps62_cut_notes
#'
#' @keywords internal
#' @noRd

ccaps62_cut_notes <- c(
  "2018" = "CCAPS-62 low cut scores are based on the original 2012 norms, while high cut scores are based on the 2018 norms.",
  "2019" = "CCAPS-62 low cut scores are based on 2019 norms, while high cut scores are based on 2018 norms.",
  "2025" = "CCAPS-62 low and high cut scores are based on 2025 norms.",
  "2026" = "CCAPS-62 low and high cut scores are based on 2026 norms."
)

#' Create CCAPS-62 cut points
#'
#' @name ccaps62_cuts
#'
#' @description Creates binary variables for CCAPS-62 subscales indicating whether each subscale score is equal to, below (0), or above (1) the low and high cut scores, respectively.
#'
#' @param data A data file containing CCAPS-62 subscales scores.
#' @param version A numeric value to indicate the version of CCAPS cut point scores to use. Options include 2018, 2019, 2025, and 2026. By default, `2026`.
#' @param first A logical argument that indicates if the cut points should be based on variables ending with "\_first" (e.g., Depression62_first; variables created by [CCAPS_change()]). If `TRUE`, the cut points are based on variable names ending with "\_first" and the resulting cut variables also carry the "\_first" suffix (e.g., Depression62_first_low_cut). By default, `FALSE`.
#' @param last A logical argument that indicates if the cut points should be based on variables ending with "\_last" (e.g., Depression62_last; variables created by [CCAPS_change()]). If `TRUE`, the cut points are based on variable names ending with "\_last" and the resulting cut variables also carry the "\_last" suffix (e.g., Depression62_last_low_cut). By default, `FALSE`. `first` and `last` may both be `TRUE`, in which case both sets of cut variables are created.
#' @param quiet A logical argument indicating whether to suppress the message describing which norms the cut points are based on. By default, `FALSE`.
#'
#' @note If the data frame does not contain the proper CCAPS subscale names, it will return an error naming the missing columns. Two different variables are created for each scored subscale. Variables that end "\_low_cut" (e.g., "Depression62_low_cut") indicate whether or not the client's score was below (0) or above (1) the low cut. Variables that end "\_hi_cut" (e.g., "Depression62_hi_cut") indicate whether or not the client's score was below (0) or above (1) the high cut. When `first` and/or `last` are `TRUE`, the corresponding suffix is retained in the cut variable names (e.g., "Depression62_first_low_cut", "Depression62_last_hi_cut"), so both sets can coexist in a single data frame. When both `first` and `last` are `FALSE`, cut points are based on the unsuffixed subscale columns. The Distress Index (DI) cut scores are not included and a DI column is not required. To add DI cut scores, run [ccaps34_cuts()] and `ccaps62_cuts()` on the same data frame in either order. Note that [ccaps34_cuts()] creates cut scores for all CCAPS-34 subscales, not DI alone.
#'
#' @return A data frame with all the original data and several additional columns of cut scores.
#'
#' @seealso [ccaps34_cuts()] for CCAPS-34 subscale cut points, including the Distress Index.
#'
#' @export

ccaps62_cuts <- function(data,
                         version = 2026,
                         first = FALSE,
                         last = FALSE,
                         quiet = FALSE) {

  # Validating the data argument
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }

  # Validating the logical arguments
  flags <- list(first = first, last = last, quiet = quiet)

  for (nm in names(flags)) {
    if (!is.logical(flags[[nm]]) || length(flags[[nm]]) != 1L || is.na(flags[[nm]])) {
      stop("`", nm, "` must be either TRUE or FALSE.", call. = FALSE)
    }
  }

  # Validating the version argument; numeric (2025) and character ("2025") are both accepted
  version <- as.character(version)

  if (length(version) != 1L || !version %in% names(ccaps62_cutpoints)) {
    stop("`version` must be one of: ",
         paste(names(ccaps62_cutpoints), collapse = ", "), ".",
         call. = FALSE)
  }

  cuts      <- ccaps62_cutpoints[[version]]
  subscales <- rownames(cuts)

  # Determining which sets of subscale columns to score.
  # When neither first nor last is TRUE, the unsuffixed columns are used.
  suffixes <- c(if (first) "_first", if (last) "_last")

  if (length(suffixes) == 0L) {
    suffixes <- ""
  }

  # Checking that the required columns are present
  score_cols <- paste0(rep(subscales, times = length(suffixes)),
                       rep(suffixes,  each  = length(subscales)))

  missing_cols <- setdiff(score_cols, names(data))

  if (length(missing_cols) > 0L) {
    stop("CCAPS columns not named correctly. Missing: ",
         paste(missing_cols, collapse = ", "), ".",
         call. = FALSE)
  }

  # Checking that the score columns are numeric; all-NA columns read in as logical are allowed
  is_score <- vapply(score_cols,
                     function(col) is.numeric(data[[col]]) || is.logical(data[[col]]),
                     logical(1))

  non_numeric <- score_cols[!is_score]

  if (length(non_numeric) > 0L) {
    stop("CCAPS columns must be numeric. Not numeric: ",
         paste(non_numeric, collapse = ", "), ".",
         call. = FALSE)
  }

  # Creating the low and high cut variables for each subscale
  for (suffix in suffixes) {
    for (i in seq_along(subscales)) {

      stem  <- paste0(subscales[i], suffix)
      score <- round(data[[stem]], 2)

      data[[paste0(stem, "_low_cut")]] <- as.numeric(score >= cuts[i, "low"])
      data[[paste0(stem, "_hi_cut")]]  <- as.numeric(score >= cuts[i, "hi"])

    }
  }

  # Reporting which norms the cut points are based on
  if (!quiet) {
    message(ccaps62_cut_notes[[version]])
  }

  # Restoring data.table over-allocation so later := calls do not warn
  if (inherits(data, "data.table")) {
    data <- data.table::setalloccol(data)
  }

  data

}

#' @rdname ccaps62_cuts
#' @export
CCAPS62_cuts <- ccaps62_cuts