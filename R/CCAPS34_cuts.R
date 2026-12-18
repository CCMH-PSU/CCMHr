#' CCAPS-34 subscale cut points
#'
#' @name ccaps34_cutpoints
#'
#' @description A named list of CCAPS-34 low and high cut points by norm
#'   version. Each element is a matrix with one row per subscale and columns
#'   `low` and `hi`. Row order determines the order in which cut variables are
#'   appended by [ccaps34_cuts()].
#'
#' @keywords internal
#' @noRd

ccaps34_cutpoints <- list(

  "2018" = rbind(Depression34     = c(low = 1.00, hi = 1.83),
                 Anxiety34        = c(low = 1.30, hi = 2.10),
                 Social_Anxiety34 = c(low = 1.65, hi = 2.50),
                 Academics34      = c(low = 1.45, hi = 2.50),
                 Eating34         = c(low = 1.07, hi = 1.50),
                 Hostility34      = c(low = 0.74, hi = 1.17),
                 Alcohol34        = c(low = 0.64, hi = 1.10),
                 DI               = c(low = 1.21, hi = 2.25)),

  "2019" = rbind(Depression34     = c(low = 1.00, hi = 1.83),
                 Anxiety34        = c(low = 1.33, hi = 2.10),
                 Social_Anxiety34 = c(low = 1.40, hi = 2.50),
                 Academics34      = c(low = 1.25, hi = 2.50),
                 Eating34         = c(low = 0.96, hi = 1.50),
                 Hostility34      = c(low = 0.84, hi = 1.17),
                 Alcohol34        = c(low = 0.60, hi = 1.10),
                 DI               = c(low = 1.30, hi = 2.25)),

  "2025" = rbind(Depression34     = c(low = 1.00, hi = 1.80),
                 Anxiety34        = c(low = 1.33, hi = 2.17),
                 Social_Anxiety34 = c(low = 1.60, hi = 2.50),
                 Academics34      = c(low = 1.25, hi = 2.50),
                 Eating34         = c(low = 1.03, hi = 1.67),
                 Hostility34      = c(low = 0.80, hi = 1.17),
                 Alcohol34        = c(low = 0.44, hi = 1.00),
                 DI               = c(low = 1.30, hi = 2.20)),

  "2026" = rbind(Depression34     = c(low = 0.83, hi = 1.80),
                 Anxiety34        = c(low = 1.33, hi = 2.00),
                 Social_Anxiety34 = c(low = 1.40, hi = 2.60),
                 Academics34      = c(low = 1.25, hi = 2.50),
                 Eating34         = c(low = 1.01, hi = 1.67),
                 Hostility34      = c(low = 0.76, hi = 1.00),
                 Alcohol34        = c(low = 0.39, hi = 1.00),
                 DI               = c(low = 1.20, hi = 2.10))
)

#' Norm provenance notes for each CCAPS-34 cut point version
#'
#' @name ccaps34_cut_notes
#'
#' @keywords internal
#' @noRd

ccaps34_cut_notes <- c(
  "2018" = "CCAPS-34 low cut scores are based on the original 2012 norms, while high cut scores are based on the 2018 norms.",
  "2019" = "CCAPS-34 low cut scores are based on 2019 norms, while high cut scores are based on 2018 norms.",
  "2025" = "CCAPS-34 low and high cut scores are based on 2025 norms.",
  "2026" = "CCAPS-34 low and high cut scores are based on 2026 norms."
)

#' Create CCAPS-34 cut points
#'
#' @name ccaps34_cuts
#'
#' @description Creates binary variables for CCAPS-34 subscales indicating whether each subscale score is equal to, below (0), or above (1) the low and high cut scores, respectively.
#'
#' @param data A data file containing CCAPS-34 subscales scores.
#' @param version A numeric value to indicate the version of CCAPS cut point scores to use. Options include 2018, 2019, 2025, and 2026. By default, `2026`.
#' @param first A logical argument that indicates if the cut points should be based on variables ending with "\_first" (e.g., Depression34_first; variables created by [CCAPS_change()]). If `TRUE`, the cut points are based on variable names ending with "\_first" and the resulting cut variables also carry the "\_first" suffix (e.g., Depression34_first_low_cut). By default, `FALSE`.
#' @param last A logical argument that indicates if the cut points should be based on variables ending with "\_last" (e.g., Depression34_last; variables created by [CCAPS_change()]). If `TRUE`, the cut points are based on variable names ending with "\_last" and the resulting cut variables also carry the "\_last" suffix (e.g., Depression34_last_low_cut). By default, `FALSE`. `first` and `last` may both be `TRUE`, in which case both sets of cut variables are created.
#' @param quiet A logical argument indicating whether to suppress the message describing which norms the cut points are based on. By default, `FALSE`.
#'
#' @note If the data frame does not contain the proper CCAPS subscale names, it will return an error naming the missing columns. Two different variables are created for each scored subscale. Variables that end "\_low_cut" (e.g., "Depression34_low_cut") indicate whether or not the client's score was below (0) or above (1) the low cut. Variables that end "\_hi_cut" (e.g., "Depression34_hi_cut") indicate whether or not the client's score was below (0) or above (1) the high cut. When `first` and/or `last` are `TRUE`, the corresponding suffix is retained in the cut variable names (e.g., "Depression34_first_low_cut", "Depression34_last_hi_cut"), so both sets can coexist in a single data frame. When both `first` and `last` are `FALSE`, cut points are based on the unsuffixed subscale columns.
#'
#' @return A data frame with all the original data and several additional columns of cut scores.
#'
#' @export

ccaps34_cuts <- function(data,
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

  if (length(version) != 1L || !version %in% names(ccaps34_cutpoints)) {
    stop("`version` must be one of: ",
         paste(names(ccaps34_cutpoints), collapse = ", "), ".",
         call. = FALSE)
  }

  cuts      <- ccaps34_cutpoints[[version]]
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
    message(ccaps34_cut_notes[[version]])
  }

  # Restoring data.table over-allocation so later := calls do not warn
  if (inherits(data, "data.table")) {
    data <- data.table::setalloccol(data)
  }

  data

}

#' @rdname ccaps34_cuts
#' @export
CCAPS34_cuts <- ccaps34_cuts
