#' Create a new FFEM data set with the FREM covariat effect appended as columns
#'
#'
#' Add combined FFEM coefficients to the data set for the specified covariates.
#'
#' This function computes a combined term of all (FREM) covariate effects for
#' each parameter in the FFEM model (individual covariate coefficients) and
#' creates a new data file with these combined effects appended. The individual
#' covariate coefficients are added to the FFEM data set with names that appends
#' COV to the parameter name, e.g. the column with the combined covariate
#' effects for parameter PAR will be called PARCOV. All rows for an individual
#' in the data set will have the same value for PARCOV.
#'
#' The function  [calcFFEM()] is used to calculate the individual covariate
#' coefficients. It is called once per individual in the data set and takes any
#' missing covariates into account. This means that two subjects with identical
#' covariate values, except that one subject has a missing value for one of the
#' covariate, will have different covariate coefficients for the non-missing
#' covariates.
#'
#' If the original NONMEM model file use IGNORE statements to subset the data
#' file, it is necessary to provide a filter expression as a character string to
#' obtain an FFEM data set that only include the rows used in the original
#' model. This is done with the `filterString` argument, e.g. `STUDYID==7` to
#' only include STUDYID 7 (this is the same as saying `IGNORE.NE.7` in the
#' NM-TRAN model file.) If IGNORE statements are used in original model file and
#' `filterString` is not specified, then the resulting FFEM data set will have
#' the same number of rows as the the original data set.
#'
#' @section Data sets of new subjects:
#'
#' An FFEM data set can also be made for subjects the FREM model was not fitted
#' to, such as the subjects of new studies, for predictions or a visual
#' predictive check (VPC) of those studies. Use `uniqueIDs = TRUE` for such a
#' data set. Two problems with the IDs are then avoided:
#'
#' * **IDs shared by two subjects:** the covariate effects are matched to the
#'   records by ID, so two subjects with the same ID, for example in two
#'   studies, would both get the covariate effects of the first subject.
#' * **IDs of the FREM fit:** with the default `keepDoseOnlySubjects = FALSE`,
#'   only the subjects whose ID is in the `.phi` file of the FREM fit are kept,
#'   so a new subject would be kept only if the ID happened to be an ID of the
#'   fit.
#'
#' With `uniqueIDs = TRUE`, every subject of `dataFile` is kept. The subjects
#' get new IDs if any ID is used by two subjects or is also an ID of the FREM
#' fit; the new IDs are numbered from above the largest ID of the FREM fit, from
#' 1001 when the largest ID is 760. The original IDs are kept in a column
#' `ORIGID`, after the FFEM columns. A subject is a run of consecutive records
#' with the same ID, as NONMEM reads the data, so two subjects with the same ID
#' on adjacent records are one subject.
#'
#' With `uniqueIDs = FALSE`, an ID used by more than one subject gives a
#' warning. The deep dive "Predicting New Data with a FREM Model" has an
#' example.
#'
#' @inheritParams calcFFEM
#' @inheritParams getFileNames
#' @param numNonFREMThetas Number of structural (non-FREM-covariate) THETAs in the
#'   FREM model. If `NULL` (default) it is derived from the FREM model file (found
#'   via `runno` / `modName` / `modDevDir`) and the ext via [fremModelInfo()]; a
#'   supplied value that disagrees with the derived one triggers a warning and is
#'   kept.
#' @param numSkipOm Number of diagonal OMEGAs before the FREM block that are not
#'   part of the FREM calculations. If `NULL` (default) it is derived via
#'   [fremModelInfo()] (warn-and-keep on a disagreeing explicit value).
#' @param dataFile The name of the data file used in the base model, i.e. the
#'   original data file, or a data.frame with the same data.
#' @param newDataFile The name of a new data file with the FFEM columns added.
#'   Default is vpcData{runno}.csv. If NULL, will return a data frame with the
#'   data instead of writing it to disk.
#' @param ... Additional arguments passed on to \code{getFileNames()}.
#' @param idvar The name of the ID column,
#' @param cores How many cores to use in the calculations of the FFEM
#'   expressions.
#'   On Windows the workers are new R sessions. They load the same package
#'   versions as this session, including a package loaded from a folder that
#'   is not on `.libPaths()`, and the run stops if they cannot.
#' @param covSuffix Use to create the column name fo rthe covariate effects
#'   columns. The column names will be the parameter name followed by this
#'   string.
#' @param filterString A character string with a filter expression to subset the
#'   amended FFEM data set so that the number of rows matches the original data
#'   file. Useful if IGNORE statements were used in the original model file.
#' @param omegaToData Logical. If \code{TRUE}, the variance-covariance matrix elements
#'   are appended to the output dataset as V-columns (e.g., V11, V21). Defaults to \code{FALSE}.
#' @param availCov `"all"` (the default) or the names of the covariates the
#'   FFEM may use. For each subject, the covariates that subject has a value
#'   for (not `missVal`) are used, among these.
#' @param missVal Numeric. The value representing missing data in the covariates. Defaults to -99.
#' @param keepDoseOnlySubjects Logical. If `FALSE`, the FFEM data set keeps
#'   the subjects of the FREM fit, as listed in the `.phi` file of the FREM
#'   model, so that it has the same subjects as the FREM data set. A FREM
#'   model from [createFREMmodel()] leaves out subjects without observations,
#'   such as subjects with only dose records, unless its own
#'   `keepDoseOnlySubjects` is `TRUE`. Without a `.phi` file, every subject is
#'   kept, with a warning. If `TRUE`, every subject of `dataFile` is kept. The
#'   default is the value of `uniqueIDs`, so `FALSE` unless `uniqueIDs = TRUE`;
#'   `FALSE` together with `uniqueIDs = TRUE` is an error.
#' @param uniqueIDs Logical. If `TRUE`, `dataFile` is taken to hold new
#'   subjects, such as the subjects of studies the FREM model was not fitted
#'   to, and each subject gets an ID of its own: every subject is kept, the
#'   subjects get new IDs above the largest ID of the FREM fit if an ID is used
#'   by two subjects or is also an ID of the FREM fit, and the original IDs are
#'   kept in a column `ORIGID` after the FFEM columns. The data must not have a
#'   column `ORIGID` already. Details are in the section "Data sets of new
#'   subjects" of [createFFEMdata()]. Default `FALSE`.
#' @seealso [createFFEMmodel()]
#' @return A list with objects:
#'
#' * Omega: The omega prim matrix to be used in the model file. The upper triangle is set to NAs.
#' * Coefficients: An nPar x nCov matrix with covariate coefficients used to compute the individual covariate effects.
#' * indCovEff: A character vector with the labels for the individual covariate effects. Used for the new columns in the new data set.
#' * newData: A data.frame with the new data set, i.e. the same as dataFile with individual covariate effects appended.
#'
#' @section Side effetcs:
#'
#'   If `newDataFile` is not NULL, `newData` will be printed as a csv to disk
#'   with the name `newDataFile`.
#'
#'   If quiet is FALSE, the FFEM expressions and new OMEGA matrix is printed in
#'   the console.
#'
#' @export
#'
#' @examples
#' # Setup paths using package extdata
#' modDevDir <- system.file("extdata/SimNeb", package = "PMXFrem")
#' dataFile <- file.path(modDevDir, "DAT-2-MI-PMX-2-onlyTYPE2-new.csv")
#'
#' # Isolate outputs to a temporary directory
#' td <- tempdir()
#'
#' # Example 1: Basic usage, returning a data.frame
#' ffemData <- createFFEMdata(
#'   runno            = 31,
#'   modDevDir        = modDevDir,
#'   parNames         = c("CL", "V", "MAT"),
#'   numNonFREMThetas = 7,
#'   numSkipOm        = 2,
#'   dataFile         = dataFile,
#'   newDataFile      = NULL,
#'   quiet            = TRUE
#' )
#'
#' # Example 2: Writing to a file and including Cholesky matrix columns
#' out_data <- file.path(td, "ffem_data_chol.csv")
#' ffemDataChol <- createFFEMdata(
#'   runno            = 31,
#'   modDevDir        = modDevDir,
#'   parNames         = c("CL", "V", "MAT"),
#'   numNonFREMThetas = 7,
#'   numSkipOm        = 2,
#'   dataFile         = dataFile,
#'   newDataFile      = out_data,
#'   quiet            = TRUE,
#'   omegaToData      = TRUE
#' )
#'
#' # Example 3: numNonFREMThetas / numSkipOm omitted -- derived from the FREM
#' # model located via runno / modDevDir (see fremModelInfo())
#' ffemDataDerived <- createFFEMdata(
#'   runno       = 31,
#'   modDevDir   = modDevDir,
#'   parNames    = c("CL", "V", "MAT"),
#'   dataFile    = dataFile,
#'   newDataFile = NULL,
#'   quiet       = TRUE
#' )
#'
#' @family FFEM Conversion
#' @concept ffem_conversion
createFFEMdata <- function(runno = NULL,
                           numNonFREMThetas = NULL,
                           modName = NULL,
                           numFREMThetas = length(grep("THETA", names(dfext))) - numNonFREMThetas,
                           covSuffix = "FREMCOV",
                           parNames = paste("Par", 1:numParCov, sep = ""),
                           numParCov = NULL,
                           numSkipOm = NULL,
                           dataFile,
                           newDataFile = paste("vpcData", runno, ".csv", sep = ""),
                           filterString = NULL,
                           availCov = "all",
                           idvar = "ID",
                           modDevDir = NULL,
                           quiet = FALSE,
                           cores = 1,
                           dfext = NULL,
                           missVal = -99,
                           omegaToData = FALSE,
                           keepDoseOnlySubjects = uniqueIDs,
                           uniqueIDs = FALSE,
                           ...) {
  if (uniqueIDs && !keepDoseOnlySubjects) {
    stop("createFFEMdata: `uniqueIDs = TRUE` is for a data set of new subjects, whose IDs are not ",
      "those of the FREM fit, so it needs `keepDoseOnlySubjects = TRUE` (the default with `uniqueIDs = TRUE`).",
      call. = FALSE
    )
  }
  retList <- list()
  retList$newDataFileName <- newDataFile

  fileNames <- getFileNames(runno = runno, modName = modName, modDevDir = modDevDir, ...)
  modFile <- fileNames$mod
  extFile <- fileNames$ext
  phiFile <- fileNames$phi

  covNames <- getCovNames(modFile)$covNames
  fremCovs <- getCovNames(modFile)$polyCatCovs
  orgCovs <- getCovNames(modFile)$orgCovNames

  # It is much faster to send in extdf than to create it fo reach ID.
  # Only read it from file if it isn't passed via dfext
  if (is.null(dfext)) {
    dfext <- getExt(extFile)
  } else {
    dfext <- dfext
  }

  ## Derive numNonFREMThetas / numSkipOm from the FREM model when not supplied,
  ## and validate them (warn, keep the explicit value) when they are.
  .info <- fremModelInfo(
    modFile = modFile, dfext = dfext,
    numNonFREMThetas = numNonFREMThetas, numSkipOm = numSkipOm
  )
  numNonFREMThetas <- .info$numNonFREMThetas
  numSkipOm <- .info$numSkipOm

  # dfPhi   <- getPhi(phiFile)

  if (is.null(numParCov)) {
    numParCov <- calcNumParCov(dfext, numNonFREMThetas, numSkipOm)
  }


  ## Run this to get the omega matrix to use in the vpc
  if (length(availCov) == 1 && availCov == "all") availCov <- covNames

  tmp <- calcFFEM(dfext = dfext, numNonFREMThetas, covNames = covNames, parNames = parNames, availCov = availCov, quiet = quiet, numSkipOm = numSkipOm)

  ## Create the omega matrix information to put in the return value. This function
  ## takes the full omega, removes any skipped omega and sets the upper triangle to NA.
  makeMat <- function(myMat, skip = numSkipOm) {
    myMat[upper.tri(myMat)] <- NA
    if (skip != 0) {
      retVal <- myMat[-(1:skip), -(1:skip)]
    } else {
      retVal <- myMat
    }

    return(retVal)
  }


  ## Collect Coefficients and omegaprim to return object
  retList$Omega <- makeMat(tmp$FullVars)
  retList$Coefficients <- tmp$Coefficients
  retList$FullVars <- tmp$FullVars
  retList$Expr <- tmp$Expr

  ## Create a data set with all the original covariates + the frem-specific ones
  # Read the FFEM data set and rename the id column to ID (to simplify the coding below. The id column will get its original name in the new data file.)
  if (!is.data.frame(dataFile)) {
    data <- fread(dataFile, header = TRUE, data.table = FALSE, showProgress = FALSE) %>%
      rename("ID" = all_of(idvar))
  } else { ## The dataFile was supplied as a data frame and not a name
    data <- dataFile %>%
      rename("ID" = all_of(idvar))
  }
  ## Keep the subjects of the FREM fit: a FREM model from createFREMmodel()
  ## leaves out subjects without observations, PsN keeps them, and the .phi
  ## file says which it was.
  if (!keepDoseOnlySubjects) {
    if (!is.null(phiFile) && file.exists(phiFile)) {
      fitIds <- getPhi(phiFile, warn = FALSE)$ID
      data <- data[data$ID %in% fitIds, , drop = FALSE]
    } else {
      warning("createFFEMdata: the FREM model has no .phi file (", phiFile, "), so the FFEM data set keeps ",
        "every subject of `dataFile`, including any the FREM fit left out.",
        call. = FALSE
      )
    }
  }

  ## One ID per subject. NONMEM starts a new subject when the ID changes from
  ## one record to the next, but the covariate effects are matched to the
  ## records by ID alone, so subjects sharing an ID would share effects.
  if (uniqueIDs) {
    data <- .fremUniqueIds(data, phiFile)
  } else {
    sharedIds <- .fremSharedIds(data$ID)
    if (length(sharedIds) > 0) {
      warning("createFFEMdata: the ID(s) ", paste(utils::head(sharedIds, 5), collapse = ", "),
        if (length(sharedIds) > 5) ", ...", " are used by more than one subject (on records that are not ",
        "next to each other). The covariate effects are matched to the records by ID, so these subjects ",
        "get the effects of the first subject with the ID. Use `uniqueIDs = TRUE` to give each subject ",
        "an ID of its own.",
        call. = FALSE
      )
    }
  }

  ## Add the FREM covariates to the data file
  data <- addFREMcovariates(data = data, modFile = modFile, missVal = missVal)

  dataI <- data %>% distinct(ID, .keep_all = TRUE)
  dataI <- dataI[, c("ID", orgCovs, covNames)]

  ## Go through the individuals to make sure that missing values for polycats are coded properly

  ## Register to allow for parallel computing. Tear the cluster down on exit
  ## (including on error), not only on a clean finish.
  if (cores > 1) {
    stopWorkers <- .fremStartWorkers(cores)
    on.exit(stopWorkers(), add = TRUE)
  }

  mapFun <- function(data, orgCovs) {
    for (cov in orgCovs) {
      own <- .fremCovColumns(cov, names(data))
      if (data[[cov]][1] == missVal && sum(own) > 1) {
        data[1, own] <- missVal
      }
    }
    return(data)
  }

  if (cores > 1) {
    ## No `.export`: foreach finds what mapFun() needs, and naming it again
    ## warned "already exporting variable(s)" on fresh workers.
    dataI <- foreach(
      k = seq_len(nrow(dataI))
    ) %dopar% {
      mapFun(data = dataI[k, ], orgCovs = orgCovs)
    }
    dataI <- data.frame(data.table::rbindlist(dataI))
  } else {
    dataI2 <- data.frame()
    for (k in seq_len(nrow(dataI))) {
      # REMOVED: cov = cov
      dataI2 <- rbind(dataI2, mapFun(data = dataI[k, ], orgCovs = orgCovs))
    }
    dataI <- dataI2
  }

  dataI <- dataI[, c("ID", covNames)]
  dataMap <- dataI[]
  dataMap[, covNames] <- TRUE

  for (c in covNames) {
    dataMap[, c] <- ifelse(dataI[, c] == missVal, FALSE, TRUE)
  }

  ## Loop over each individual to compute their covariate contributions ##
  myFun <- function(data, parNames, dataMap = dataMap, availCov = NULL, covSuffix, omegaToData = FALSE, numSkipOm = 0) {
    ID <- data$ID
    if (is.null(availCov)) {
      availCov <- covNames[as.logical(dataMap[dataMap$ID == ID, -1])]
    } else {
      myCov <- covNames[as.logical(dataMap[dataMap$ID == ID, -1])]
      availCov <- myCov[myCov %in% availCov]
    }
    ffemObj <- calcFFEM(dfext = dfext, numNonFREMThetas, covNames = covNames, availCov = availCov, quiet = TRUE, parNames = parNames, numSkipOm = numSkipOm)

    retDf <- data.frame(ID = ID)
    for (i in seq_along(parNames)) {
      colName <- paste0(parNames[i], covSuffix)
      retDf[[colName]] <- as.numeric(eval(parse(text = ffemObj$Expr[i])))
    }

    # ----------------------------------------------------------------------
    # INJECTION: Extract the variance/covariance matrix as V-columns with offset
    # ----------------------------------------------------------------------
    if (omegaToData) {
      myOmega <- ffemObj$FullVars

      # Safely handle matrix subsetting for skipped omegas
      if (numSkipOm > 0) {
        myOmega <- myOmega[-(1:numSkipOm), -(1:numSkipOm), drop = FALSE]
      }

      n_par <- nrow(myOmega)

      # Extract lower triangle (including diagonal) using the offset
      for (j in seq_len(n_par)) {
        jo <- j + numSkipOm
        for (i in j:n_par) {
          io <- i + numSkipOm
          colName <- paste0("V", io, jo)
          retDf[[colName]] <- as.numeric(myOmega[i, j])
        }
      }
    }
    # ----------------------------------------------------------------------

    return(retDf)
  }

  dataOne <- data %>% distinct(ID, .keep_all = TRUE)



  if (cores > 1) {
    covEff <- foreach(
      k = seq_len(nrow(dataOne)),
      .packages = "PMXFrem"
    ) %dopar% {
      myFun(data = dataOne[k, ], parNames = parNames, dataMap = dataMap, availCov = availCov, covSuffix = covSuffix, omegaToData = omegaToData, numSkipOm = numSkipOm)
    }
    covEff <- data.frame(rbindlist(covEff))
  } else {
    covEff2 <- data.frame()
    for (k in seq_len(nrow(dataOne))) {
      covEff2 <- bind_rows(covEff2, myFun(data = dataOne[k, ], parNames = parNames, dataMap = dataMap, availCov = availCov, covSuffix = covSuffix, omegaToData = omegaToData, numSkipOm = numSkipOm))
    }
    covEff <- covEff2
  }


  ## Add the individual covariateCoefficients to the return object
  retList$indCovEff <- names(covEff)[-1]

  data2 <- left_join(data, covEff, by = "ID")

  # Remove the frem covariates
  data3 <- data2[, !(names(data2) %in% fremCovs)]

  ## The original IDs go last, after the FFEM columns, as on $INPUT of the
  ## model from createFFEMmodel()
  if (uniqueIDs) {
    data3 <- data3[, c(setdiff(names(data3), "ORIGID"), "ORIGID")]
  }

  ## Give the ID column back its original name
  data3 <- data3 %>% rename(!!idvar := "ID")

  ## Add the modified data set to the return object
  if (!is.null(filterString)) {
    retList$newData <- data3 %>% filter(!!rlang::parse_expr(filterString))
  } else {
    retList$newData <- data3
  }

  # Write the data to file
  if (!is.null(newDataFile)) {
    write.csv(retList$newData, file = newDataFile, quote = FALSE, row.names = FALSE)
  }

  ## (cluster teardown is handled by on.exit() registered above)
  invisible(retList)
}
