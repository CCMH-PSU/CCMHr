items34 <- sprintf("CCAPS_%02d", c(
  3, 5, 6, 11, 13, 16, 17, 18, 21, 22, 24, 27, 29, 30, 31, 33, 34,
  36, 39, 40, 45, 46, 48, 49, 51, 52, 54, 57, 58, 59, 63, 64, 66, 68
))

ccaps_responses <- function(n) {
  items62 <- sprintf("CCAPS_%02d", setdiff(1:70, c(2, 7, 12, 20, 42, 55, 62, 67)))
  data <- as.data.frame(matrix(1, nrow = n, ncol = 62, dimnames = list(NULL, items62)))
  data$CCAPS_11 <- 4
  data$CCAPS_18 <- 0
  data$CCAPS_39 <- 4
  data$CCAPS_61 <- 4
  data
}

# Ignore only the .data selector deprecations from tidyselect >= 1.2.0.
score_responses <- function(...) {
  withCallingHandlers(score_CCAPS(...), lifecycle_warning_deprecated = function(w) {
    if (startsWith(conditionMessage(w), "Use of .data in tidyselect expressions")) {
      invokeRestart("muffleWarning")
    }
  })
}

test_that("score_CCAPS distinguishes full and short forms in the same data", {
  data <- ccaps_responses(2)
  data[2, setdiff(names(data), items34)] <- NA_real_
  data$ID <- c("full", "short")
  scored <- score_responses(data)

  expect_identical(scored[names(data)], data)
  expect_equal(scored$Is_CCAPS62, c(1, 0))
  expect_equal(scored$Is_CCAPS34, c(0, 1))
  expect_equal(scored$Is_ValidCCAPS, c(1, 1))
  expect_equal(scored$Is_ValidCCAPS62, c(1, 0))
  expect_equal(scored$Is_ValidCCAPS34, c(0, 1))

  # Only item 11 differs from 1 in Depression34 and DI.
  expect_equal(scored$Depression34, c(9/6, 9/6))
  expect_equal(scored$DI, c(23/20, 23/20))
  # Items 18 and 39 reverse to 4 and 0. The long form also reverses item 8.
  expect_equal(scored$Academics34, c(7/4, 7/4))
  expect_equal(scored$Social_Anxiety34, c(4/5, 4/5))
  expect_equal(scored$Academics62, c(10/5, NA))
  expect_equal(scored$Depression62, c(17/13, NA))
  expect_false(any(grepl("(_MISS|_Tmiss|[0-9]r|variance)$", names(scored))))
})

test_that("the short form averages available items only up to the missing item limit", {
  data <- ccaps_responses(2)[items34]
  data$CCAPS_06 <- NA_real_
  data$CCAPS_16 <- 4
  data$CCAPS_29 <- c(0, NA)
  scored <- score_responses(data, CCAPS62 = FALSE)

  expect_equal(scored$Is_ValidCCAPS, c(1, 0))
  expect_equal(scored$Eating34, c(2, NA))
  expect_equal(scored$Social_Anxiety34, c(4/5, NA))
  expect_equal(scored$Academics34, c(7/4, NA))
  expect_equal(scored$DI, c(23/20, NA))
  expect_false("Depression62" %in% names(scored))
})

test_that("long forms with half a subscale missing are invalid", {
  data <- ccaps_responses(4)
  data[1, ] <- NA_real_
  data[2, ] <- 1
  # Both rows have every short form item, but miss two or three of six Family62 items.
  data[3:4, c("CCAPS_01", "CCAPS_09")] <- NA_real_
  data$CCAPS_14[4] <- NA_real_
  scored <- score_responses(data)

  expect_equal(scored$Has_CCAPS, c(0, 1, 1, 1))
  expect_equal(scored$Is_ValidCCAPS, c(0, 0, 1, 0))
  expect_equal(scored$Is_ValidCCAPS62, c(0, 0, 1, 0))
  expect_equal(scored$Family62, c(NA, NA, 6/4, NA))
  expect_true(all(is.na(scored[c(1, 2, 4), c("DI", "Depression34", "Depression62")])))
})

test_that("missing item columns are rejected for the requested form", {
  data <- ccaps_responses(1)[items34]
  expect_error(score_CCAPS(data), "CCAPS items not present")
  data$CCAPS_03 <- NULL
  expect_error(score_CCAPS(data, CCAPS62 = FALSE), "CCAPS items not present")
})
