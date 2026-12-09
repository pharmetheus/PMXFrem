## FFEM data sets of new subjects (uniqueIDs).
##
## The "new studies" are studies 1 and 2 of the data of the bundled FREM model
## run31, and a copy of study 1 as study 98 with 20% lower weight and the same
## IDs. Every ID is also in run31.phi, and the 21 IDs of study 1 are each used
## by two subjects.

simNeb <- system.file("extdata", "SimNeb", package = "PMXFrem")
simNebData <- file.path(simNeb, "DAT-2-MI-PMX-2-onlyTYPE2-new.csv")

newStudies <- function() {
  d <- utils::read.csv(simNebData)
  s1 <- d[d$STUDYID == 1, ]
  s98 <- s1
  s98$STUDYID <- 98
  s98$WT <- round(s98$WT * 0.8, 1)
  rbind(s1, d[d$STUDYID == 2, ], s98)
}

ffemNew <- function(dataFile, ...) {
  createFFEMdata(
    modName = "run31", modDevDir = simNeb, parNames = c("CL", "V", "MAT"),
    numNonFREMThetas = 7, numSkipOm = 2, dataFile = dataFile,
    newDataFile = NULL, quiet = TRUE, ...
  )$newData
}

## One row per subject: the first record of each run of records with one ID.
firstRecords <- function(d) {
  d[c(TRUE, d$ID[-1] != d$ID[-nrow(d)]), , drop = FALSE]
}

test_that("uniqueIDs = TRUE gives each subject of a new data set an ID of its own", {
  newDat <- newStudies()
  expect_length(unique(newDat$ID), 51)

  expect_message(ffem <- ffemNew(newDat, uniqueIDs = TRUE), "1001 to 1072")
  expect_identical(nrow(ffem), nrow(newDat))
  subjects <- firstRecords(ffem)
  expect_identical(nrow(subjects), 72L)
  expect_false(anyDuplicated(subjects$ID) > 0)
  ## Above the largest ID of the FREM fit (760), so none is in the .phi file.
  phiIds <- getPhi(file.path(simNeb, "run31.phi"), warn = FALSE)$ID
  expect_false(any(ffem$ID %in% phiIds))
  expect_identical(range(ffem$ID), c(1001, 1072))
})

test_that("the original IDs are kept in the last column, ORIGID", {
  newDat <- newStudies()
  ffem <- suppressMessages(ffemNew(newDat, uniqueIDs = TRUE))
  expect_identical(names(ffem)[ncol(ffem)], "ORIGID")
  expect_equal(ffem$ORIGID, newDat$ID)
  expect_identical(ffem$STUDYID, newDat$STUDYID)
})

test_that("two subjects that shared an ID get their own covariate effects", {
  ffem <- suppressMessages(ffemNew(newStudies(), uniqueIDs = TRUE))
  subjects <- firstRecords(ffem)
  s1 <- subjects[subjects$STUDYID == 1, ]
  s98 <- subjects[subjects$STUDYID == 98, ]
  expect_identical(s1$ORIGID, s98$ORIGID)
  ## Study 98 has a lower weight, so clearance has other covariate effects.
  expect_false(any(s1$CLFREMCOV == s98$CLFREMCOV))
})

test_that("an ID used by two subjects gives a warning when uniqueIDs = FALSE", {
  expect_warning(
    ffem <- ffemNew(newStudies(), keepDoseOnlySubjects = TRUE),
    "more than one subject"
  )
  subjects <- firstRecords(ffem)
  s1 <- subjects[subjects$STUDYID == 1, ]
  s98 <- subjects[subjects$STUDYID == 98, ]
  ## The effects are matched by ID, so the copies get those of study 1.
  expect_identical(s1$CLFREMCOV, s98$CLFREMCOV)
})

test_that("subjects with IDs of the FREM fit get new IDs, even when no ID is shared", {
  newDat <- newStudies()
  newDat <- newDat[newDat$STUDYID != 98, ]
  expect_false(anyDuplicated(firstRecords(newDat)$ID) > 0)
  expect_message(ffem <- ffemNew(newDat, uniqueIDs = TRUE), "1001 to 1051")
  expect_equal(ffem$ORIGID, newDat$ID)
})

test_that("subjects sharing an ID get new IDs, even when no ID is an ID of the FREM fit", {
  newDat <- newStudies()
  newDat <- newDat[newDat$STUDYID != 2, ]
  newDat$ID <- newDat$ID + 5000
  expect_message(ffem <- ffemNew(newDat, uniqueIDs = TRUE), "1001 to 1042")
  expect_false(anyDuplicated(firstRecords(ffem)$ID) > 0)
})

test_that("the IDs are kept when none is shared or in the .phi file", {
  newDat <- newStudies()
  newDat <- newDat[newDat$STUDYID != 98, ]
  newDat$ID <- newDat$ID + 5000
  ## Messages are collected by hand: expect_no_message() of testthat 3.1.7
  ## never fails.
  msgs <- character()
  ffem <- withCallingHandlers(ffemNew(newDat, uniqueIDs = TRUE), message = function(m) {
    msgs <<- c(msgs, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  expect_false(any(grepl("ORIGID", msgs)))
  expect_identical(ffem$ID, newDat$ID)
  expect_identical(ffem$ORIGID, newDat$ID)
  expect_length(unique(ffem$ID), 51)
})

test_that("uniqueIDs = TRUE keeps the subjects whose IDs are not in the .phi file", {
  newDat <- newStudies()
  newDat <- newDat[newDat$STUDYID != 98, ]
  newDat$ID <- newDat$ID + 5000
  ## Without uniqueIDs, only subjects of the FREM fit are kept, and none is left.
  expect_error(ffemNew(newDat))
  expect_length(unique(ffemNew(newDat, uniqueIDs = TRUE)$ID), 51)
})

test_that("uniqueIDs = TRUE with keepDoseOnlySubjects = FALSE is an error", {
  expect_error(
    ffemNew(newStudies(), uniqueIDs = TRUE, keepDoseOnlySubjects = FALSE),
    "keepDoseOnlySubjects"
  )
})

test_that("uniqueIDs = TRUE stops when the data already has a column ORIGID", {
  newDat <- newStudies()
  newDat$ORIGID <- newDat$ID
  expect_error(ffemNew(newDat, uniqueIDs = TRUE), "ORIGID")
})

test_that("the default adds no column ORIGID and keeps the IDs", {
  ffem <- ffemNew(simNebData)
  expect_false("ORIGID" %in% names(ffem))
  expect_identical(ffem$ID, utils::read.csv(simNebData)$ID)
})

test_that("createFFEMmodel() with uniqueIDs = TRUE has ORIGID last on $INPUT", {
  td <- withr::local_tempdir()
  out <- file.path(td, "ffemNew.csv")
  ffemMod <- suppressMessages(createFFEMmodel(
    modName = "run31", modDevDir = simNeb, baseModName = "run30",
    parNames = c("CL", "V", "MAT"), numNonFREMThetas = 7, numSkipOm = 2,
    dataFile = newStudies(), newDataFile = out, quiet = TRUE,
    uniqueIDs = TRUE
  ))
  written <- utils::read.csv(out)
  first <- grep("^\\$INPUT", ffemMod)
  last <- grep("^\\$", ffemMod)
  last <- min(last[last > first]) - 1
  items <- strsplit(trimws(sub("^\\$INPUT", "", paste(ffemMod[first:last], collapse = " "))), "\\s+")[[1]]
  expect_length(items, ncol(written))
  expect_identical(items[length(items)], "ORIGID")
  expect_identical(nrow(firstRecords(written)), 72L)
  ## The argument also turns off the filter on the IDs of the FREM fit.
  expect_false(any(written$ID %in% getPhi(file.path(simNeb, "run31.phi"), warn = FALSE)$ID))
})
