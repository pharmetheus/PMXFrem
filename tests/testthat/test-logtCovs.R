## `logtCovs` in createFREMmodel() and updateFREMmodel(): every covariate named
## is log-transformed, wherever it is in the list of covariates.

modDevDir <- system.file("extdata/SimNeb", package = "PMXFrem")
dataFile <- file.path(modDevDir, "DAT-2-MI-PMX-2-onlyTYPE2-new.csv")

## The model and the data set of createFREMmodel() for the bundled run30
fremFiles <- function(covariates, dataFile, ..., keep = NULL, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  suppressWarnings(files <- createFREMmodel(
    modName = "run30", modDevDir = modDevDir, dataFile = dataFile,
    covariates = covariates, catCovs = intersect(c("SEX", "RACEL"), covariates),
    outputDir = dir, numSkipOm = 2, bRecodeDichotomous = TRUE, quiet = TRUE,
    cstrKeepCols = c("ID", "TIME", "AMT", "EVID", "RATE", "FOOD", "DV", keep), ...
  ))
  list(model = readLines(files$model), data = read.csv(files$data), path = files)
}

## `data` with columns on the log scale, missing values left as they are
logColumns <- function(data, columns) {
  for (column in columns) {
    ok <- data[[column]] != -99
    data[[column]][ok] <- log(data[[column]][ok])
  }
  data
}

rawData <- read.csv(dataFile)

test_that("every covariate in logtCovs is on the log scale, whatever the order", {
  ## Some subjects without a weight, so that missing values are covered
  data <- rawData
  data$WT[data$ID %in% unique(data$ID)[c(2, 5)]] <- -99

  cases <- list(
    list(covariates = c("WT", "AGE"), logt = c("WT", "AGE")),
    list(covariates = c("AGE", "WT"), logt = c("WT", "AGE")),
    list(covariates = c("AGE", "WT", "SEX", "RACEL"), logt = "WT"),
    list(covariates = c("RACEL", "BMI", "SEX", "WT", "AGE"), logt = c("AGE", "BMI"))
  )
  for (case in cases) {
    res <- fremFiles(case$covariates, data, logtCovs = case$logt)
    ## The same model as from data with the columns already on the log scale
    ref <- fremFiles(case$covariates, logColumns(data, case$logt))
    info <- paste(case$covariates, collapse = " ")
    expect_equal(res$model, ref$model, info = info)
    expect_equal(res$data, ref$data, info = info)
  }
})

test_that("the values, the mean and the variance of a later covariate are those of the log", {
  first <- rawData[!duplicated(rawData$ID), ]
  res <- fremFiles(c("AGE", "WT"), rawData, logtCovs = "WT")
  first <- first[first$ID %in% res$data$ID & first$WT != -99, ]

  weight <- res$data[res$data$FREMTYPE == 200, ]
  expect_equal(weight$DV, log(first$WT[match(weight$ID, first$ID)]))
  theta <- grep("TV_WT", grep("^\\$THETA", res$model, value = TRUE), value = TRUE)
  expect_match(theta, paste0("^\\$THETA +", round(mean(weight$DV), 2), " "))
  ## AGE is not in logtCovs
  expect_gt(min(res$data$DV[res$data$FREMTYPE == 100]), 10)

  prepared <- prepareNewCovariates(rawData[rawData$ID %in% first$ID, ],
    cstrCatCovsToAdd = NULL, cstrContCovsToAdd = "WT", cstrCovsToAddOrder = NULL,
    existingCovNames = list(covNames = character(), orgCovNames = character()),
    lastFremType = 0, iFremTypeIncrease = 100, strID = "ID",
    overrideExistingCheck = FALSE, logtCovs = "WT", quiet = TRUE
  )
  expect_equal(prepared$covList$WT$Var, var(log(first$WT)))
})

test_that("a kept column stays on the original scale", {
  res <- fremFiles(c("AGE", "WT"), rawData, logtCovs = "WT", keep = "WT")
  expect_equal(res$data$WT, rawData$WT[match(res$data$ID, rawData$ID)])
})

test_that("a later covariate with a value of 0 or less cannot be log-transformed", {
  data <- rawData
  data$WT[data$ID == data$ID[1]] <- 0
  expect_error(fremFiles(c("AGE", "WT"), data, logtCovs = "WT"),
    "Cannot apply log-transformation to covariate WT because it contains values <= 0",
    fixed = TRUE
  )
})

test_that("logtCovs is checked against the covariates", {
  expect_error(fremFiles(c("AGE", "SEX"), rawData, logtCovs = "SEX"),
    "categorical",
    fixed = TRUE
  )
  expect_error(fremFiles(c("AGE", "RACEL"), rawData, logtCovs = c("AGE", "RACEL")),
    "categorical",
    fixed = TRUE
  )

  dir <- withr::local_tempdir()
  warnings <- capture_warnings(createFREMmodel(
    modName = "run30", modDevDir = modDevDir, dataFile = dataFile, covariates = c("AGE", "WT"),
    logtCovs = c("WT", "HGT"), outputDir = dir, numSkipOm = 2, quiet = TRUE,
    cstrKeepCols = c("ID", "TIME", "AMT", "EVID", "RATE", "FOOD", "DV")
  ))
  expect_equal(sum(grepl("`logtCovs` names HGT", warnings, fixed = TRUE)), 1)
})

test_that("updateFREMmodel() adds covariates on the log scale", {
  base <- fremFiles("AGE", rawData)
  addTo <- function(data, ...) {
    updateFREMmodel(
      strFREMModel = base$path$model, fremDataFile = base$data, dataFile = data,
      cstrContCovsToAdd = c("WT", "BMI"), numNonFREMThetas = 7, numSkipOm = 2,
      cstrKeepCols = c("ID", "TIME", "AMT", "EVID", "RATE", "FOOD", "DV", "FREMTYPE"),
      bWriteData = FALSE, bWriteMod = FALSE, quiet = TRUE, ...
    )
  }
  file.copy(file.path(modDevDir, "run30.ext"), sub("mod$", "ext", base$path$model))
  res <- suppressWarnings(addTo(rawData, logtCovs = "WT"))
  ref <- suppressWarnings(addTo(logColumns(rawData, "WT")))
  expect_equal(res, ref)
})

test_that("updateFREMmodel() puts new subjects on the log scale of the FREM model", {
  frem <- as.data.frame(data.table::fread(file.path(modDevDir, "frem_dataset.dta")))
  names(frem)[names(frem) == "ODV"] <- "LNDV"
  new <- rawData[rawData$ID %in% unique(rawData$ID)[1:5], ]
  new$ID <- new$ID + max(frem$ID)
  addNew <- function(data, ...) {
    suppressWarnings(updateFREMmodel(
      strFREMModel = file.path(modDevDir, "run31.mod"), fremDataFile = frem, dataFile = data,
      numNonFREMThetas = 7, numSkipOm = 2, bWriteData = FALSE, bWriteMod = FALSE, quiet = TRUE, ...
    ))$data
  }
  res <- addNew(new, logtCovs = c("WT", "AGE"))
  expect_true(any(res$ID %in% new$ID))
  expect_equal(res, addNew(logColumns(new, c("WT", "AGE"))))
  expect_false(isTRUE(all.equal(res$DV, addNew(new)$DV)))
})
