#' Prepare New Covariates for Addition to a FREM Model
#'
#' This function processes lists of continuous and categorical covariates to be
#' added to a FREM model. It handles the re-classification of binary
#' categorical variables, calculates initial estimates for the mean (THETA) and
#' variance (OMEGA), assigns new FREMTYPEs, and creates binarized columns in the
#' data set for polytomous categorical covariates.
#'
#' @param dfData The data frame of the base model containing covariate information for all subjects.
#'   This data frame may be modified by adding new binarized columns.
#' @param cstrCatCovsToAdd A character vector of categorical covariate names to add.
#' @param cstrContCovsToAdd A character vector of continuous covariate names to add.
#' @param cstrCovsToAddOrder An optional character vector specifying the order of
#'   processing. If NULL, covariates are processed alphabetically.
#' @param existingCovNames A list of existing covariate names (from getCovNames)
#'   to prevent adding duplicates.
#' @param lastFremType The last (highest) FREMTYPE value currently in use.
#' @param iFremTypeIncrease The integer value by which to increment FREMTYPE for
#'   each new covariate.
#' @param strID The name of the subject identifier column.
#' @param overrideExistingCheck A logical flag to allow adding covariates that
#'   already exist.
#' @param bRecodeDichotomous Logical. If TRUE, dichotomous covariates (e.g., coded 1/2)
#'   will be automatically recoded to 0/1, and a new variable (e.g., SEX_1) will be
#'   created. If FALSE (the default), dichotomous covariates must be strictly coded
#'   as 0/1 in the input data; otherwise, a strict validation error will be thrown.
#' @param allowNon01 Logical. If TRUE, bypasses strict 0/1 validation and allows
#'   dichotomous covariates with non-standard coding (e.g., 1/2) to pass through
#'   untouched without being recoded. This provides 100% compatibility with PsN
#'   legacy behavior. Defaults to FALSE.
#' @param missVal Numeric. Missing value indicator.
#' @param roundMeanTo The rounding of the covariate means, the initial values of
#'   their THETAs. `NULL` (the default) keeps 3 significant digits and never
#'   fewer than 2 decimals, so 0.004321 is written as 0.00432 and 86.857 as
#'   86.86. A number is the number of decimals.
#' @param fixTheta Logical. Should initial THETA estimates for covariates without missing values be fixed? Defaults to TRUE.
#' @param logtCovs Names of the continuous covariates to log-transform. Their columns in `dfData` are not changed.
#' @param quiet A logical flag to suppress printed messages. Defaults to FALSE.
#'
#' @return A list containing four elements:
#'   \item{covList}{A list where each element contains the prepared information for a new covariate (Name, Mean, Var, Fremtype, Data, Fix).}
#'   \item{addedList}{A character vector of the names of the covariates that were successfully prepared for addition (e.g., c("AGE", "SITE_2", "SITE_3")).}
#'   \item{dfData}{The potentially modified dfData data frame with new binarized columns.}
#'   \item{lastFremType}{The updated last (highest) FREMTYPE value.}
#'
#' @family Data Assembly Internal
#' @concept data_assembly
#' @keywords internal
prepareNewCovariates <- function(dfData,
                                 cstrCatCovsToAdd,
                                 cstrContCovsToAdd,
                                 cstrCovsToAddOrder,
                                 existingCovNames,
                                 lastFremType,
                                 iFremTypeIncrease,
                                 strID,
                                 overrideExistingCheck,
                                 bRecodeDichotomous = FALSE,
                                 allowNon01 = FALSE,
                                 roundMeanTo = NULL,
                                 missVal = -99,
                                 fixTheta = TRUE,
                                 logtCovs = NULL,
                                 quiet = FALSE) {
  printq <- function(str, quiet) {
    if (!quiet) print(str)
  }

  printq(paste0("Variables already in FREM model (n=", length(existingCovNames$orgCovNames), "): ", paste0(existingCovNames$orgCovNames, collapse = " ")), quiet = quiet)
  if (!is.null(cstrContCovsToAdd)) printq(paste0("Continuous covariates that will be added to FREM (n=", length(cstrContCovsToAdd), "): ", paste0(cstrContCovsToAdd, collapse = " ")), quiet = quiet)
  if (!is.null(cstrCatCovsToAdd)) printq(paste0("Categorical covariates that will be added to FREM (n=", length(cstrCatCovsToAdd), "): ", paste0(cstrCatCovsToAdd, collapse = " ")), quiet = quiet)

  iFremType <- lastFremType

  if (is.null(cstrCovsToAddOrder)) cstrCovsToAddOrder <- sort(c(cstrContCovsToAdd, cstrCatCovsToAdd))

  covList <- list()
  addedList <- c()

  for (strCov in cstrCovsToAddOrder) {
    # Safely handle dichotomous covariates
    if (strCov %in% cstrCatCovsToAdd && length(unique(dfData[[strCov]][dfData[[strCov]] != missVal])) == 2) {
      valid_vals <- unique(dfData[[strCov]])
      valid_vals <- valid_vals[valid_vals != missVal & !is.na(valid_vals)]

      if (bRecodeDichotomous) {
        covVal <- sort(valid_vals)[2]
        new_name <- paste0(strCov, "_", covVal)

        dfData[[new_name]] <- ifelse(dfData[[strCov]] == missVal, missVal,
          ifelse(dfData[[strCov]] == covVal, 1, 0)
        )

        cstrContCovsToAdd <- c(new_name, cstrContCovsToAdd)
        cstrCatCovsToAdd <- cstrCatCovsToAdd[-which(cstrCatCovsToAdd == strCov)]
        printq(paste0("Categorical covariate ", strCov, " is dichotomous, recoded to ", new_name, " (0/1)"), quiet = quiet)
        strCov <- new_name
      } else {
        if (!allowNon01 && !all(sort(valid_vals) == c(0, 1))) {
          stop(sprintf("Strict Validation Error: Dichotomous covariate '%s' is coded as %s/%s. It must be strictly 0/1. To bypass this check, set allowNon01 = TRUE, or to auto-recode it, set bRecodeDichotomous = TRUE.", strCov, min(valid_vals), max(valid_vals)), call. = FALSE)
        }

        cstrContCovsToAdd <- c(strCov, cstrContCovsToAdd)
        cstrCatCovsToAdd <- cstrCatCovsToAdd[-which(cstrCatCovsToAdd == strCov)]
        printq(paste0("Categorical covariate ", strCov, " is dichotomous, treating as continuous without recoding"), quiet = quiet)
      }
    }

    if (strCov %in% cstrContCovsToAdd) { # Add a continuous covariate
      if (!strCov %in% existingCovNames$covNames || overrideExistingCheck == TRUE) {
        # Estimated, not fixed, when some subject has no value at all
        has_missing <- .fremCovHasMissing(dfData, strCov, strID = strID, missVal = missVal)
        shouldFix <- if (fixTheta && !has_missing) 1 else 0

        tmp <- dfData[dfData[[strCov]] != missVal, ]
        tmp <- tmp[!duplicated(tmp[[strID]]), c(strID, strCov)]
        if (strCov %in% logtCovs) tmp[[strCov]] <- .fremLogCov(tmp[[strCov]], strCov)
        iFremType <- iFremType + iFremTypeIncrease
        calculated_mean <- .fremRoundMean(mean(tmp[[strCov]], na.rm = TRUE), roundMeanTo)
        l <- list(Name = strCov, Mean = calculated_mean, Var = var(tmp[[strCov]]), Fremtype = iFremType, Fix = shouldFix)
        l[["Data"]] <- tmp
        covList[[strCov]] <- l
        printq(paste0("Identifying new covariate: ", strCov, " with fremtype ", iFremType, ifelse(shouldFix, " (FIXED)", " (ESTIMATED)")), quiet = quiet)
        addedList <- c(addedList, strCov)
      } else {
        printq(paste0("Skipping continuous covariate: ", strCov, ", already existing as fremtype"), quiet = quiet)
      }
    } else { # Add a categorical covariate
      covValues <- sort(unique(dfData[[strCov]][dfData[[strCov]] != missVal]))
      for (j in 2:length(covValues)) {
        strCov2 <- paste0(strCov, "_", covValues[j])

        if (!strCov2 %in% existingCovNames$covNames || overrideExistingCheck == TRUE) {
          # Evaluate missingness on the parent categorical variable
          has_missing <- .fremCovHasMissing(dfData, strCov, strID = strID, missVal = missVal)
          shouldFix <- if (fixTheta && !has_missing) 1 else 0

          dfData[[strCov2]] <- dfData[[strCov]]
          dfData[[strCov2]][dfData[[strCov]] != missVal & dfData[[strCov]] == covValues[j]] <- 1
          dfData[[strCov2]][dfData[[strCov]] != missVal & dfData[[strCov]] != covValues[j]] <- 0

          tmp <- dfData[dfData[[strCov2]] != missVal, ]
          tmp <- tmp[!duplicated(tmp[[strID]]), c(strID, strCov2)]
          iFremType <- iFremType + iFremTypeIncrease
          calculated_mean <- .fremRoundMean(mean(tmp[[strCov2]], na.rm = TRUE), roundMeanTo)
          l <- list(Name = strCov2, Mean = calculated_mean, Var = var(tmp[[strCov2]]), Fremtype = iFremType, Fix = shouldFix)
          l[["Data"]] <- tmp
          covList[[strCov2]] <- l
          printq(paste0("Identifying new covariate: ", strCov2, " with fremtype ", iFremType, ifelse(shouldFix, " (FIXED)", " (ESTIMATED)")), quiet = quiet)
          addedList <- c(addedList, strCov2)
        } else {
          printq(paste0("Skipping category: ", strCov2, ", already existing as fremtype"), quiet = quiet)
        }
      }
    }
  }

  return(list(
    covList = covList,
    addedList = addedList,
    dfData = dfData,
    lastFremType = iFremType
  ))
}

#' A covariate mean rounded for its THETA
#'
#' @param x The mean.
#' @param roundMeanTo `NULL` for 3 significant digits and at least 2
#'   decimals, or a number of decimals.
#' @return `x`, rounded.
#' @keywords internal
#' @noRd
.fremRoundMean <- function(x, roundMeanTo = NULL) {
  if (!is.null(roundMeanTo)) {
    return(round(x, digits = roundMeanTo))
  }
  digits <- if (x == 0 || !is.finite(x)) 2 else max(2, 2 - floor(log10(abs(x))))
  round(x, digits)
}
