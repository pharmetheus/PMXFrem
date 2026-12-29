## Sampled parameter vectors with a negative variance. The samples are the rows
## of a small raw results file, used as they are (n = NULL), so nothing here
## depends on a seed or on how PMXForest draws samples.

modDevDir <- system.file("extdata/SimNeb/", package = "PMXFrem")

## A copy of the first 12 rows of the bundled bootstrap in a temporary folder.
## `edit` changes the data frame of the file. Column names are those of the file.
bootstrapCopy <- function(edit = identity, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  from <- file.path(modDevDir, "bs31.dir")
  file.copy(file.path(from, "raw_results_structure"), dir)
  raw <- read.csv(file.path(from, "raw_results_run31.csv"), check.names = FALSE)
  path <- file.path(dir, "raw_results_run31.csv")
  write.csv(edit(raw[1:12, ]), path, row.names = FALSE)
  path
}

parTable <- function(bsFile, ...) {
  fremParameterTable(
    runno = 31, modDevDir = modDevDir, bsFile = bsFile, includeRSE = TRUE,
    thetaNum = 2:7, omegaNum = c(1, 3, 4, 5), sigmaNum = 1,
    parNames = c("CL", "V", "MAT"), n = NULL, quiet = TRUE, ...
  )
}

## The columns with the variance of the residual error, with the variance of CL
## and with the first variance of a parameter outside the FREM block
sigmaCol <- "1. RUV"
clCol <- "3. IIV on CL"
ruvCol <- "1. IIV on RUV"

test_that("the columns edited here are in the bundled bootstrap file", {
  raw <- read.csv(file.path(modDevDir, "bs31.dir", "raw_results_run31.csv"), check.names = FALSE)
  expect_true(all(c(sigmaCol, clCol, ruvCol) %in% names(raw)))
  expect_true(all(raw[c(sigmaCol, clCol, ruvCol)] > 0))
})

test_that("samples with a negative variance are dropped with one warning", {
  bad <- bootstrapCopy(function(x) {
    x[[sigmaCol]][4] <- -0.01
    ## The variance of CL is positive, but smaller than the part explained by the
    ## covariates, so the variance left once the covariates are known is negative
    x[[clCol]][7] <- 1e-6
    x
  })
  good <- bootstrapCopy(function(x) x[-c(4, 7), ])
  nAll <- nrow(read.csv(bad))

  for (uncertainty in c("RSE", "CI")) {
    for (sd in c(TRUE, FALSE)) {
      warnings <- capture_warnings(
        res <- parTable(bad, omegaSD = sd, sigmaSD = sd, uncertainty = uncertainty)
      )
      expect_length(warnings, 1)
      expect_match(warnings, paste0("Dropped 2 of ", nAll, " sampled parameter vectors"), fixed = TRUE)
      expect_match(warnings, "(OMEGA3, SIGMA1)", fixed = TRUE)

      ## Every part of the result is that of a file without the two samples
      expect_warning(ref <- parTable(good, omegaSD = sd, sigmaSD = sd, uncertainty = uncertainty), NA)
      expect_equal(res, ref)
      expect_equal(nrow(res$Samples), nAll - 2)
      expect_false(anyNA(res$parameterTable))
    }
  }
})

test_that("the warning names the parameters by their labels", {
  bad <- bootstrapCopy(function(x) {
    x[[ruvCol]][3] <- -0.01
    x
  })
  expect_warning(
    parTable(bad, omegaLabels = c("IIV on RUV", "IIV on CL", "IIV on V", "IIV on MAT")),
    "negative variance (IIV on RUV)",
    fixed = TRUE
  )
})

test_that("a variance of 0 or a negative THETA is not a reason to drop a sample", {
  zero <- bootstrapCopy(function(x) {
    x[[ruvCol]][3] <- 0
    x
  })
  expect_warning(res <- parTable(zero), NA)
  expect_true(any(res$Samples[["THETA6"]] < 0))
  expect_equal(nrow(res$Samples), nrow(read.csv(zero)))
})

## A file in which only the first `nLeft` samples have no negative variance
dropTo <- function(nLeft, env = parent.frame()) {
  bootstrapCopy(function(x) {
    x[[sigmaCol]][seq_len(nrow(x)) > nLeft] <- -0.01
    x
  }, env = env)
}

test_that("everything calculated from the samples is NA when more than half of the samples are dropped", {
  nAll <- nrow(read.csv(dropTo(1)))
  complete <- list(RSE = parTable(dropTo(nAll)), CI = parTable(dropTo(nAll), uncertainty = "CI"))

  ## 1 and 0: too few samples for an RSE is not an error
  for (nLeft in c(ceiling(nAll / 2) - 1, 1, 0)) {
    for (uncertainty in c("RSE", "CI")) {
      warnings <- capture_warnings(res <- parTable(dropTo(nLeft), uncertainty = uncertainty))
      expect_length(warnings, 1)
      expect_match(warnings, paste0("Dropped ", nAll - nLeft, " of ", nAll, " sampled"), fixed = TRUE)
      expect_match(warnings, "are NA, because more than half", fixed = TRUE)

      column <- if (uncertainty == "RSE") "RSE (%)" else "90% CI"
      expect_true(all(is.na(res$parameterTable[[column]])))
      sampled <- if (uncertainty == "RSE") c("SD", "RSE (%)") else c("CI_Lower", "CI_Upper")
      expect_true(all(is.na(res$coefficientTable_long[c(sampled, "Uncertainty")])))
      wide <- res$coefficientTable_wide
      isUncertainty <- grepl(paste0(" ", if (uncertainty == "RSE") "RSE" else column, "$"), names(wide))
      expect_equal(sum(isUncertainty), 3)
      expect_true(all(is.na(wide[isUncertainty])))

      expect_true(is.na(res$Condition))

      ## The estimates and the samples that are left are still returned
      expect_false(anyNA(wide[!isUncertainty]))
      ref <- complete[[uncertainty]]
      expect_equal(res$parameterTable$Estimate, ref$parameterTable$Estimate)
      expect_equal(res$coefficientTable_long$Estimate, ref$coefficientTable_long$Estimate)
      ## The tables have the columns and types of a table without dropped samples
      for (table in c("parameterTable", "coefficientTable_long", "coefficientTable_wide")) {
        expect_equal(sapply(res[[table]], class), sapply(ref[[table]], class))
      }
      expect_equal(nrow(res$Samples), nLeft)
    }
  }
})

test_that("RSEs are given when exactly half of the samples are dropped", {
  nAll <- nrow(read.csv(dropTo(1)))
  expect_equal(nAll %% 2, 0)
  warnings <- capture_warnings(res <- parTable(dropTo(nAll / 2)))
  expect_length(warnings, 1)
  expect_match(warnings, paste0("Dropped ", nAll / 2, " of ", nAll, " sampled"), fixed = TRUE)
  expect_false(grepl("NA", warnings, fixed = TRUE))
  expect_false(anyNA(res$parameterTable))
  expect_false(anyNA(res$coefficientTable_long))
  expect_false(is.na(res$Condition))
})

test_that("a single sample left of two gives NA and a warning that says why", {
  samples <- data.frame(OMEGA1 = c(0.1, -1))
  warnings <- capture_warnings(valid <- .fremValidVariances(samples, TRUE, drawn = FALSE))
  expect_equal(valid$keep, c(TRUE, FALSE))
  expect_false(valid$enough)
  expect_match(warnings, "are NA, because fewer than two", fixed = TRUE)
})

test_that("a bootstrap is advised only for samples drawn from a normal distribution", {
  samples <- data.frame(TVCL = 1:5, `IIV on CL` = c(0.1, -1, -1, -1, 0.2), check.names = FALSE)
  isVariance <- c(FALSE, TRUE)
  advice <- "Use the parameter vectors of a bootstrap"

  drawn <- capture_warnings(valid <- .fremValidVariances(samples, isVariance, drawn = TRUE))
  expect_equal(valid$keep, c(TRUE, FALSE, FALSE, FALSE, TRUE))
  expect_match(drawn, advice, fixed = TRUE)
  given <- capture_warnings(.fremValidVariances(samples, isVariance, drawn = FALSE))
  expect_false(grepl(advice, given, fixed = TRUE))
})
