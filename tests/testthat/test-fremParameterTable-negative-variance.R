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

test_that("the warning says so when more than half of the samples are dropped", {
  here <- environment()
  dropTo <- function(nLeft) {
    bootstrapCopy(function(x) {
      x[[sigmaCol]][-seq_len(nLeft)] <- -0.01
      x
    }, env = here)
  }
  nAll <- nrow(read.csv(dropTo(1)))

  few <- capture_warnings(res <- parTable(dropTo(5)))
  expect_length(few, 1)
  expect_match(few, "more than half", fixed = TRUE)
  expect_equal(nrow(res$Samples), 5)

  most <- capture_warnings(parTable(dropTo(ceiling(nAll / 2))))
  expect_length(most, 1)
  expect_false(grepl("more than half", most, fixed = TRUE))
})

test_that("fewer than two samples without a negative variance is an error", {
  one <- bootstrapCopy(function(x) {
    x[[sigmaCol]][-1] <- -0.01
    x
  })
  nAll <- nrow(read.csv(one))
  expect_error(
    parTable(one),
    paste0(nAll - 1, " of ", nAll, " sampled parameter vectors have a negative variance (SIGMA1)"),
    fixed = TRUE
  )
})

test_that("a bootstrap is advised only for samples drawn from a normal distribution", {
  samples <- data.frame(TVCL = 1:5, `IIV on CL` = c(0.1, -1, -1, -1, 0.2), check.names = FALSE)
  isVariance <- c(FALSE, TRUE)
  advice <- "Use the parameter vectors of a bootstrap"

  drawn <- capture_warnings(keep <- .fremValidVariances(samples, isVariance, drawn = TRUE))
  expect_equal(keep, c(TRUE, FALSE, FALSE, FALSE, TRUE))
  expect_match(drawn, advice, fixed = TRUE)
  given <- capture_warnings(.fremValidVariances(samples, isVariance, drawn = FALSE))
  expect_false(grepl(advice, given, fixed = TRUE))

  expect_error(.fremValidVariances(samples[-1, ], isVariance, drawn = TRUE), advice, fixed = TRUE)
})
