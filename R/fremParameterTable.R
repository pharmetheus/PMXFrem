### FILE: fremParameterTable.R ###

#' Generate the input to a parameter table for a FREM model
#'
#' The data for a parameter estimates table for a FREM model is assembled,
#' including the calculation of the appropriate omega prims given the covariates
#' to take into account. It also computes the covariate coefficients (Individual
#' Covariate Effects) mapping each covariate to each structural parameter.
#'
#' @inheritParams getFileNames
#' @inheritParams createFFEMdata
#' @inheritParams calcFFEM
#' @inheritParams calcParameterEsts
#' @param numNonFREMThetas Number of structural (non-FREM-covariate) THETAs in
#'   the FREM model. If `NULL` (default) it is derived from the model file (found
#'   via `runno` / `modName` / `modDevDir`) and the ext via [fremModelInfo()]; a
#'   supplied value that disagrees with the derived one triggers a warning and is
#'   kept.
#' @param numSkipOm Number of diagonal OMEGAs before the FREM block that are not
#'   part of the FREM calculations. If `NULL` (default) it is derived via
#'   [fremModelInfo()] (warn-and-keep on a disagreeing explicit value).
#' @param thetaLabels A character vector with labels for the THETAs. Should be exactly as long as \code{thetaNum}. Note: This is used strictly for the base parameter table, which may include non-FREM structural parameters.
#' @param omegaLabels A vector with labels for the OMEGAs. Should be as long as `omegaNum`.
#' @param sigmaLabels A vector with labels for the SIGMAs Should be as long as `sigmaNum`.
#' @param parNames A character vector with labels for the structural parameters affected by covariates (which will become the rows in the coefficient table). Should be exactly as long as \code{numParCov}.
#' If \code{NULL}, defaults to Par1, Par2, etc. Note: Do not confuse this with \code{thetaLabels}, as the number of structural ETAs (\code{numParCov}) often differs from the total \code{thetaNum}.
#' @param availCov `"all"` (the default) or the names of the covariates in the
#'   coefficient table. The coefficients are those of the FFEM with only these
#'   covariates (see [calcFFEM()]).
#' @param covLabels A character vector with labels for the covariates (columns in the coefficient table). Should match the length of `availCov`.
#' @param omegaSD Logical. If the omega prims should be reported on the SD scale (i.e. the square root of omega prim). Default is `TRUE`.
#' @param sigmaSD Logical. If the sigmas should be reported on the SD scale (i.e. the square root of sigma). Default is `TRUE`.
#' @param includeRSE Logical. Should the output include relative standard errors (RSE). Default is \code{FALSE}.
#' @param includeShrinkage Logical. If \code{TRUE}, calculates and includes shrinkages in the table using a specified FFEM model output. Defaults to \code{FALSE}.
#' @param shrinkageType Character string specifying which type of shrinkage to report. Options are \code{"ETA_Var"}, \code{"ETA_SD"}, \code{"EBV_Var"}, or \code{"EBV_SD"}. Defaults to \code{"ETA_SD"} (the legacy NONMEM ETA SD shrinkage).
#' @param rawShrinkage Logical. If \code{FALSE} (default), negative shrinkages are floored and reported as \code{1.0000e-10} to exactly mimic NONMEM's standard output. If \code{TRUE}, the raw (potentially negative) calculated shrinkages are reported.
#' @param ffemModName A character string specifying the model name of the FFEM run (typically a MAX=0 run) to be used exclusively for shrinkage calculations. Required if \code{includeShrinkage} is \code{TRUE}.
#' @param shkDigs An integer specifying the number of decimal places to use when formatting the shrinkage output. Default is 2.
#' @param uncertainty A character string specifying how uncertainty should be summarized. Either \code{"RSE"} (default) or \code{"CI"}.
#' @param ciLevel A numeric value between 0 and 1 specifying the confidence interval level. Default is 0.90.
#' @param sigDigs An integer specifying the number of significant digits to use for formatting output estimates and uncertainties. Default is 3.
#' @param bsFile The name of a PsNbootstrap or sir file raw_results file. To be used for RSE calculations based on bootstrap output.
#' @param n The number of samples (default 175) to draw from a covariance matrix
#'   when `includeRSE = TRUE`, where a sample is one parameter vector. The
#'   covariance matrix is from the `.cov` file of the model or, with a bootstrap
#'   in `bsFile`, from the bootstrap. The samples in the raw results file
#'   `bsFile` are used as they are with `n = NULL` for a bootstrap, and always
#'   for a sampling importance resampling (SIR), where `n` is ignored. For
#'   relative standard errors, a bootstrap with `n = NULL` is recommended
#'   instead of the default.
#' @param seed Integer seed set before the uncertainty sampling, so that RSE and
#'   CI are reproducible for the same inputs. Defaults to \code{1}. RSE and CI
#'   are Monte-Carlo quantities computed from \code{n} sampled parameter
#'   vectors; left unseeded they depend on whatever random numbers were drawn
#'   earlier in the session, and consecutive calls can differ by 20%. Pass
#'   \code{NULL} to inherit the session's RNG state instead. The caller's
#'   random stream is restored afterwards either way.
#' @param ... Additional arguments passed directly to \code{PMXForest::getSamples()}.
#'
#' @return A list of five components:
#'
#' * parameterTable: A data frame with information for the base parameter table.
#' * coefficientTable_long: A tidy, long-format data frame of the covariate coefficients (optimal for internal reporting APIs).
#' * coefficientTable_wide: A document-ready wide-format data frame of the covariate coefficients (Covariates x Parameters). Estimates and uncertainties are separated into distinct columns.
#' * Samples: A data frame with the parameter vector samples used to derive the RSE information. Samples dropped for a negative variance are not included.
#' * Condition: The condition number for the variance-covariance matrix of the parameters.
#'
#' @section Uncertainty of the coefficients and the remaining IIV:
#'
#' For relative standard errors (RSEs), use the samples (parameter vectors) of
#' a PsN bootstrap as they are: give the raw results file in `bsFile` and set
#' `n = NULL` instead of the default 175. About 25 bootstrap samples are
#' enough. Use `n = NULL` with a bootstrap file only.
#'
#' Percentile confidence intervals (`uncertainty = "CI"`) need about 200
#' bootstrap samples or more, and are otherwise too narrow. With about 25
#' samples, calculate a 90% interval for a coefficient as the estimate plus and
#' minus 1.645 times the standard deviation. The standard deviation is in the
#' column `SD` of `coefficientTable_long` with `uncertainty = "RSE"`.
#'
#' The remaining inter-individual variability (IIV) is the variability left
#' when the covariates in `availCov` are known. With a number in `n`, samples
#' are drawn from a covariance matrix, also with a bootstrap file. With version
#' 1.5.0 or earlier of the package PMXForest, the RSEs of the coefficients and
#' of the remaining IIV can then be several times too large. These RSEs are
#' dominated by a few samples in which the covariance matrix of the covariates
#' is close to singular. The estimates are not affected. With version 1.6.0 or
#' later, the RSEs do not have this problem, except when a block of OMEGAs has
#' an RSE above 100%. The samples are then drawn as in earlier versions, and a
#' warning is given. With version 1.6.0 or later, a warning is also given for a
#' block of OMEGAs with an RSE above 50% and up to 100%. The RSEs of the
#' remaining IIV can then be too small instead of too large, and the confidence
#' intervals of the remaining IIV too narrow. Bootstrap and SIR samples used as
#' they are have neither of the two problems.
#'
#' Either of two causes is enough to make the RSEs too large:
#'
#' - A covariate has a poorly determined variance, for example a category with
#'   few subjects or a skewed laboratory value.
#' - There are few subjects per covariate, for example 50 subjects and 10
#'   covariates.
#'
#' An RSE that changes much between two values of `seed` is a sign of RSEs
#' that are too large. A warning about dropped samples is another sign, but the
#' RSEs can be too large without any warning. A larger `n` does not help.
#'
#' With PMXForest 1.5.0 or earlier and only a `.cov` file, do not rely on the
#' RSEs when either cause is present. Run a bootstrap, or report confidence
#' intervals of the coefficients, which can be too wide but are much less
#' affected. With these versions, the 90% intervals in the included example (14
#' covariates) are about 7% too wide with 760 subjects. They are about 60% too
#' wide with the covariance matrix scaled to 200 subjects.
#'
#' With many covariates and few subjects, the variance of the remaining IIV is
#' itself estimated too low, by about 7% in simulated data with 200 subjects
#' and 14 covariates. The confidence interval is placed too low as well, with
#' every kind of samples. No correction is made.
#'
#' @section Samples with a negative variance:
#'
#' With `includeRSE = TRUE`, `fremParameterTable()` calculates relative
#' standard errors and confidence intervals from sampled parameter vectors
#' (samples). A sample with a negative variance is dropped, because no model
#' can have a negative variance. The number of dropped samples and the negative
#' OMEGAs and SIGMAs of the parameter table are given in a warning. Dropped
#' samples are left out of all tables and of `Samples` and `Condition` (the
#' condition number) in the returned list.
#'
#' A sample can be dropped although every variance drawn is positive. For a
#' parameter in the coefficient tables, the OMEGA in the parameter table is the
#' variance left when the covariates in `availCov` are known. That OMEGA is
#' calculated from the drawn OMEGAs. The result can be negative when the drawn
#' matrix is not positive definite, which can happen when the OMEGAs are drawn
#' from a normal distribution.
#'
#' When more than half of the samples are dropped, the estimates are still
#' reported. The relative standard errors, the confidence intervals and
#' `Condition` are then `NA`, as stated in the warning.
#'
#' Relative standard errors can be too large although no sample is dropped.
#' Advice on which samples to use is in the section "Uncertainty of the
#' coefficients and the remaining IIV".
#'
#' @export
#' @seealso [PMXForest::getSamples()] [calcFFEM()] [calcFremShrinkage()]
#'
#' @examples
#'
#' if (requireNamespace("kableExtra", quietly = TRUE)) {
#'   library(kableExtra)
#'   library(dplyr)
#'
#'   set.seed(123)
#'   runno <- 31
#'   modName <- "run31"
#'   ffemModName <- "run31max0"
#'   modDevDir <- system.file("extdata/SimNeb/", package = "PMXFrem")
#'   numNonFREMThetas <- 7
#'   numSkipOm <- 2
#'
#'   ## numNonFREMThetas / numSkipOm omitted: derived from the model located via
#'   ## runno / modDevDir (see fremModelInfo())
#'   tmpDerived <- fremParameterTable(
#'     runno     = runno,
#'     modDevDir = modDevDir,
#'     thetaNum  = 2:7,
#'     omegaNum  = c(1, 3, 4, 5),
#'     sigmaNum  = 1,
#'     parNames  = c("CL", "V", "MAT"),
#'     availCov  = "all",
#'     quiet     = TRUE
#'   )
#'
#'   ## Full output, numNonFREMThetas / numSkipOm passed explicitly
#'   tmp <- fremParameterTable(
#'     runno            = runno,
#'     modName          = modName,
#'     modDevDir        = modDevDir,
#'     thetaNum         = 2:7,
#'     omegaNum         = c(1, 3, 4, 5),
#'     sigmaNum         = 1,
#'     thetaLabels      = c("CL (L/h)", "V (L)", "MAT (h)", "D1 (h)", "Food on Frel", "Food on MAT"),
#'     omegaLabels      = c("IIV on RUV", "IIV on CL", "IIV on V", "IIV on MAT"),
#'     sigmaLabels      = c("RUV"),
#'     parNames         = c("CL", "V", "MAT"),
#'     includeRSE       = TRUE,
#'     includeShrinkage = TRUE,
#'     shrinkageType    = "ETA_SD",
#'     rawShrinkage     = FALSE,
#'     ffemModName      = ffemModName,
#'     shkDigs          = 2,
#'     uncertainty      = "CI",
#'     numNonFREMThetas = numNonFREMThetas,
#'     numSkipOm        = numSkipOm,
#'     availCov         = "all",
#'     quiet            = TRUE
#'   )
#'
#'   ## Use kable_extra to generate a nice looking table of the main parameters
#'   tmp$parameterTable %>%
#'     mutate(Estimate = as.character(signif(Estimate, 3))) %>%
#'     kbl() %>%
#'     kable_classic(full_width = FALSE, html_font = "Cambria")
#'
#'   ## Use kable_extra to generate a nice looking table of the covariate coefficients
#'   tmp$coefficientTable_wide %>%
#'     kbl() %>%
#'     kable_classic(full_width = FALSE, html_font = "Cambria")
#' }
#' @family Diagnostics & Plotting
#' @concept diagnostics
fremParameterTable <- function(runno = NULL,
                               modDevDir = NULL,
                               numNonFREMThetas = NULL,
                               numSkipOm = NULL,
                               thetaNum,
                               omegaNum,
                               sigmaNum,
                               thetaLabels = paste0("THETA", thetaNum),
                               omegaLabels = paste0("OMEGA", omegaNum),
                               sigmaLabels = paste0("SIGMA", sigmaNum),
                               parNames = NULL,
                               covLabels = NULL,
                               omegaSD = TRUE,
                               sigmaSD = TRUE,
                               includeRSE = FALSE,
                               includeShrinkage = FALSE,
                               shrinkageType = "ETA_SD",
                               rawShrinkage = FALSE,
                               ffemModName = NULL,
                               shkDigs = 2,
                               uncertainty = c("RSE", "CI"),
                               ciLevel = 0.90,
                               sigDigs = 3,
                               bsFile = NULL,
                               n = 175,
                               availCov = "all",
                               dfext = NULL,
                               modName = NULL,
                               modExt = ".mod",
                               lstExt = ".lst",
                               quiet = FALSE,
                               seed = 1,
                               ...) {
  ## 1. Input checks & File Resolution
  if (is.null(runno) & is.null(modName)) stop("Either runno or modName has to be specified")
  if (is.null(availCov)) stop("availCov must be part of the FREM model or 'all'")

  fileNames <- getFileNames(runno = runno, modName = modName, modDevDir = modDevDir)
  modFile <- fileNames$mod
  extFile <- fileNames$ext
  covFile <- fileNames$cov

  if (!file.exists(modFile)) stop(paste("Can not find model file", modFile))
  if (!file.exists(extFile)) stop(paste("Can not find ext file", extFile))

  uncertainty <- match.arg(uncertainty)

  if (includeRSE) {
    rseFile <- ifelse(is.null(bsFile), covFile, bsFile)
    if (!file.exists(rseFile)) stop(paste("Can not find the file for RSE calculations:", rseFile))
  }

  if (length(thetaNum) != length(thetaLabels)) stop("The number of theta labels must be the same as the number of thetas in the parameter table")
  if (length(omegaNum) != length(omegaLabels)) stop("The number of omega labels must be the same as the number of omegas in the parameter table")
  if (length(sigmaNum) != length(sigmaLabels)) stop("The number of sigma labels must be the same as the number of sigmas in the parameter table")

  ## 2. Process Initial Estimates
  if (is.null(dfext)) {
    dfExt <- getExt(extFile)
  } else {
    dfExt <- dfext
  }
  extRes <- dfExt %>% dplyr::filter(ITERATION == -1000000000)

  ## Derive numNonFREMThetas / numSkipOm from the model when not supplied, and
  ## validate them (warn, keep the explicit value) when they are.
  .info <- fremModelInfo(
    modFile = modFile, dfext = dfExt,
    numNonFREMThetas = numNonFREMThetas, numSkipOm = numSkipOm
  )
  numNonFREMThetas <- .info$numNonFREMThetas
  numSkipOm <- .info$numSkipOm

  ## 3. Sort out Covariates
  extractedCovNames <- getCovNames(modFile)$covNames
  if (length(availCov) == 1 && availCov == "all") availCov <- extractedCovNames
  if (any(!(availCov %in% extractedCovNames))) stop("availCov must be part of the FREM model or 'all'")

  if (!is.null(covLabels) && length(covLabels) != length(availCov)) {
    stop("covLabels must have the same length as the evaluated covariates (availCov).")
  }
  cov_names_display <- if (!is.null(covLabels)) covLabels else availCov

  ## 4. Compute Point Estimates (Base & Coefficients)
  fremParEsts <- calcParameterEsts(extRes, thetaNum, omegaNum, sigmaNum, numNonFREMThetas, numSkipOm,
    covNames = extractedCovNames, availCov = availCov, quiet = quiet
  )

  ffem_point <- calcFFEM(
    dfext = extRes, numNonFREMThetas = numNonFREMThetas, numSkipOm = numSkipOm,
    covNames = extractedCovNames, availCov = availCov, quiet = TRUE
  )

  point_coeff <- as.matrix(ffem_point$Coefficients)
  # Handle potential dimension drop if only 1 covariate exists
  if (ncol(point_coeff) != length(availCov)) point_coeff <- t(point_coeff)

  if (!is.null(parNames) && length(parNames) != nrow(point_coeff)) {
    stop("parNames must match the number of structural parameters affected by covariates.")
  }
  par_names_display <- if (!is.null(parNames)) parNames else paste0("Par", seq_len(nrow(point_coeff)))

  rownames(point_coeff) <- par_names_display
  colnames(point_coeff) <- cov_names_display

  ## Assemble Output Base
  retList <- list()
  retList$parameterTable <- data.frame(
    Type      = c(rep("THETA", length(thetaLabels)), rep("OMEGA", length(omegaLabels)), rep("SIGMA", length(sigmaLabels))),
    Parameter = c(thetaLabels, omegaLabels, sigmaLabels),
    Estimate  = fremParEsts
  )
  retList$Samples <- data.frame()

  ## 5. RSE / Uncertainty Engine
  if (includeRSE) {
    ## RSE and CI are computed from `n` sampled parameter vectors, so they are
    ## Monte-Carlo quantities. With the seed left alone they inherited whatever
    ## RNG state the caller happened to arrive with - two consecutive calls
    ## could differ by 20%, and the value depended on what had drawn random
    ## numbers earlier in the session. Seeded by default so the same inputs give
    ## the same number; pass `seed = NULL` for the old behaviour.
    ##
    ## The caller's stream is restored afterwards: reporting a table should not
    ## silently move someone else's simulation along.
    if (!is.null(seed)) {
      if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
        .oldSeed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
        on.exit(assign(".Random.seed", .oldSeed, envir = globalenv()), add = TRUE)
      } else {
        on.exit(
          suppressWarnings(rm(".Random.seed", envir = globalenv())),
          add = TRUE
        )
      }
      set.seed(seed)
    }

    # Capture arguments in ... for getSamples
    dfSamplesBS <- PMXForest::getSamples(rseFile, extFile = extFile, n = n, ...)
    dfSamplesBS <- cbind(ITER = 1, dfSamplesBS)

    # Pre-allocate containers
    fremParRses <- data.frame(matrix(NA, nrow = nrow(dfSamplesBS), ncol = length(omegaNum) + length(thetaNum) + length(sigmaNum)))
    coeff_samples <- array(NA, dim = c(nrow(point_coeff), ncol(point_coeff), nrow(dfSamplesBS)))

    for (i in seq_len(nrow(dfSamplesBS))) {
      # Sample Base Parameters
      fremParRses[i, ] <- calcParameterEsts(dfSamplesBS[i, ], thetaNum, omegaNum, sigmaNum, numNonFREMThetas, numSkipOm,
        covNames = extractedCovNames, availCov = availCov, quiet = TRUE
      )

      # Sample Coefficients
      tmp_ffem <- calcFFEM(
        dfext = dfSamplesBS[i, , drop = FALSE], numNonFREMThetas = numNonFREMThetas,
        numSkipOm = numSkipOm, covNames = extractedCovNames, availCov = availCov, quiet = TRUE
      )
      c_mat <- as.matrix(tmp_ffem$Coefficients)
      if (ncol(c_mat) != ncol(point_coeff)) c_mat <- t(c_mat)
      coeff_samples[, , i] <- c_mat
    }

    names(fremParRses) <- retList$parameterTable$Parameter

    ## Also when the variances are not turned into SDs: a sample with a negative
    ## variance has no valid covariance matrix, and its values can be far off.
    valid <- .fremValidVariances(
      fremParRses,
      isVariance = retList$parameterTable$Type %in% c("OMEGA", "SIGMA"),
      drawn = !is.null(n)
    )
    fremParRses <- fremParRses[valid$keep, , drop = FALSE]
    rownames(fremParRses) <- NULL
    coeff_samples <- coeff_samples[, , valid$keep, drop = FALSE]

    # Condition Number Logic
    col_sds <- sapply(fremParRses, sd, na.rm = TRUE)
    fremParRses_for_cor <- fremParRses[, valid$enough & col_sds > 1e-9, drop = FALSE]
    if (ncol(fremParRses_for_cor) > 1) {
      correlation_matrix <- suppressWarnings(cor(fremParRses_for_cor))
      if (anyNA(correlation_matrix) || any(is.infinite(correlation_matrix))) {
        retList$Condition <- NA
      } else {
        eigen_values <- eigen(correlation_matrix)$values
        retList$Condition <- max(eigen_values) / min(eigen_values)
      }
    } else {
      retList$Condition <- NA
    }
  }

  ## 5.5 SD Scale Transformations
  if (omegaSD) {
    idx_om <- which(retList$parameterTable$Type == "OMEGA")
    retList$parameterTable$Estimate[idx_om] <- sqrt(retList$parameterTable$Estimate[idx_om])
    retList$parameterTable$Parameter[idx_om] <- paste(retList$parameterTable$Parameter[idx_om], "(SD)")
    if (includeRSE) fremParRses[, idx_om] <- sqrt(fremParRses[, idx_om])
  }

  if (sigmaSD) {
    idx_sig <- which(retList$parameterTable$Type == "SIGMA")
    retList$parameterTable$Estimate[idx_sig] <- sqrt(retList$parameterTable$Estimate[idx_sig])
    retList$parameterTable$Parameter[idx_sig] <- paste(retList$parameterTable$Parameter[idx_sig], "(SD)")
    if (includeRSE) fremParRses[, idx_sig] <- sqrt(fremParRses[, idx_sig])
  }

  if (includeRSE) {
    names(fremParRses) <- retList$parameterTable$Parameter
    retList$Samples <- fremParRses
  }

  ## ------------------------------------------------------------------------
  ## 6. Build Coefficient Tables
  ## ------------------------------------------------------------------------
  fmt_val <- paste0("%#.", sigDigs, "g")
  fmt_base_ci <- paste0("[", fmt_val, " - ", fmt_val, "]")

  coeff_long <- expand.grid(Parameter = par_names_display, Covariate = cov_names_display, stringsAsFactors = FALSE)
  coeff_long$Estimate <- as.vector(point_coeff)

  if (includeRSE) {
    if (uncertainty == "RSE") {
      sampleMeans <- fremParRses %>% dplyr::summarise_all(mean)
      sampleSD <- fremParRses %>% dplyr::summarise_all(sd)
      unc_col <- "RSE (%)"
      retList$parameterTable[[unc_col]] <- signif(as.numeric(abs(100 * sampleSD / sampleMeans)), sigDigs)

      coeff_mean <- apply(coeff_samples, c(1, 2), mean, na.rm = TRUE)
      coeff_sd <- apply(coeff_samples, c(1, 2), sd, na.rm = TRUE)
      coeff_long$SD <- signif(as.vector(coeff_sd), sigDigs)
      coeff_long$`RSE (%)` <- signif(as.vector(abs(100 * coeff_sd / coeff_mean)), sigDigs)

      coeff_long$Estimate_String <- sprintf(fmt_val, signif(coeff_long$Estimate, sigDigs))
      coeff_long$Uncertainty <- sprintf(paste0("(", fmt_val, "%%)"), coeff_long$`RSE (%)`)
      unc_label <- "RSE"
    } else if (uncertainty == "CI") {
      alpha <- 1 - ciLevel

      ci_lower <- as.numeric(apply(fremParRses, 2, quantile, probs = alpha / 2, na.rm = TRUE))
      ci_upper <- as.numeric(apply(fremParRses, 2, quantile, probs = 1 - (alpha / 2), na.rm = TRUE))
      unc_col <- sprintf("%g%% CI", ciLevel * 100)
      retList$parameterTable[[unc_col]] <- sprintf(fmt_base_ci, signif(ci_lower, sigDigs), signif(ci_upper, sigDigs))

      coeff_long$CI_Lower <- signif(as.vector(apply(coeff_samples, c(1, 2), quantile, probs = alpha / 2, na.rm = TRUE)), sigDigs)
      coeff_long$CI_Upper <- signif(as.vector(apply(coeff_samples, c(1, 2), quantile, probs = 1 - (alpha / 2), na.rm = TRUE)), sigDigs)

      coeff_long$Estimate_String <- sprintf(fmt_val, signif(coeff_long$Estimate, sigDigs))
      coeff_long$Uncertainty <- sprintf(fmt_base_ci, coeff_long$CI_Lower, coeff_long$CI_Upper)
      unc_label <- sprintf("%g%% CI", ciLevel * 100)
    }

    ## The columns and their types stay, so that the tables look as always
    if (!valid$enough) {
      retList$parameterTable[[unc_col]][] <- NA
      sampled_cols <- setdiff(names(coeff_long), c("Parameter", "Covariate", "Estimate", "Estimate_String"))
      coeff_long[sampled_cols] <- lapply(coeff_long[sampled_cols], function(x) replace(x, TRUE, NA))
    }

    # Pivot into separated wide format
    coeff_wide <- coeff_long %>%
      dplyr::select(Covariate, Parameter, Estimate_String, Uncertainty) %>%
      tidyr::pivot_wider(
        names_from = Parameter,
        values_from = c(Estimate_String, Uncertainty),
        names_glue = "{Parameter}_{.value}"
      )

    # Sort columns cleanly: Covariate, Par1, Par1 Unc, Par2, Par2 Unc...
    param_cols <- unlist(lapply(par_names_display, function(p) c(paste0(p, "_Estimate_String"), paste0(p, "_Uncertainty"))))
    coeff_wide <- coeff_wide[, c("Covariate", intersect(param_cols, names(coeff_wide)))]

    # Rename for final output table
    names(coeff_wide) <- gsub("_Estimate_String$", "", names(coeff_wide))
    names(coeff_wide) <- gsub("_Uncertainty$", paste0(" ", unc_label), names(coeff_wide))
  } else {
    # No uncertainty generated
    coeff_long$Estimate_String <- sprintf(fmt_val, signif(coeff_long$Estimate, sigDigs))

    coeff_wide <- coeff_long %>%
      dplyr::select(Covariate, Parameter, Estimate_String) %>%
      tidyr::pivot_wider(names_from = Parameter, values_from = Estimate_String)
  }

  retList$coefficientTable_long <- coeff_long
  retList$coefficientTable_wide <- coeff_wide

  ## ------------------------------------------------------------------------
  ## 7. Shrinkage Integration
  ## ------------------------------------------------------------------------
  if (includeShrinkage) {
    if (is.null(ffemModName)) {
      stop("ffemModName must be provided when includeShrinkage is TRUE.", call. = FALSE)
    }

    ## Unclamped: this function applies its own documented rule below -
    ## negatives floored to 1.0000e-10 like NONMEM, or reported raw. With
    ## calcFremShrinkage()'s default clamp they arrived here as 0 and neither
    ## rule could ever fire.
    shk_df <- calcFremShrinkage(
      modName           = ffemModName,
      modDevDir         = modDevDir,
      dropUninformative = TRUE,
      clamp             = FALSE,
      quiet             = quiet
    )

    if (!(shrinkageType %in% names(shk_df))) {
      stop(sprintf(
        "Invalid shrinkageType '%s'. Valid options are: %s",
        shrinkageType, paste(names(shk_df)[-1], collapse = ", ")
      ))
    }

    if (!rawShrinkage) {
      shk_df[[shrinkageType]][!is.na(shk_df[[shrinkageType]]) & shk_df[[shrinkageType]] < 0] <- 1.0000e-10
    }

    # Format to user-specified decimals or scientific notation for the floor
    shk_fmt <- paste0("%.", shkDigs, "f")
    shk_formatted <- sapply(shk_df[[shrinkageType]], function(x) {
      if (is.na(x)) {
        return(NA_character_)
      }
      if (x == 1e-10) {
        return("1.0000e-10")
      }
      return(sprintf(shk_fmt, x))
    })

    # Map the structural ETA numbers back to the parameterTable's row labels
    eta_names <- paste0("ETA", omegaNum)
    idx_om <- which(retList$parameterTable$Type == "OMEGA")

    shk_map <- data.frame(
      ETA_Name = eta_names,
      Shrinkage = NA_character_,
      stringsAsFactors = FALSE
    )

    for (i in seq_along(shk_map$ETA_Name)) {
      match_idx <- which(shk_df$Parameter == shk_map$ETA_Name[i])
      if (length(match_idx) > 0) {
        shk_map$Shrinkage[i] <- shk_formatted[match_idx]
      }
    }

    # Apply to main table
    retList$parameterTable$`Shrinkage (%)` <- "-"
    if (length(idx_om) == nrow(shk_map)) {
      retList$parameterTable$`Shrinkage (%)`[idx_om] <- ifelse(is.na(shk_map$Shrinkage), "-", shk_map$Shrinkage)
    }
  }

  return(retList)
}

## Which sampled parameter vectors have no negative variance.
##
## `samples` has one row per parameter vector and one column per row of the
## parameter table; `isVariance` says which columns are variances, and `drawn`
## whether the vectors were drawn from a normal distribution. Returns `keep`,
## TRUE for the vectors without a negative variance, and `enough`, FALSE when
## the RSEs, the confidence intervals and the condition number are not to be
## reported: more than half of the vectors are dropped, or fewer than two are
## left. Warns when any is dropped.
.fremValidVariances <- function(samples, isVariance, drawn) {
  negative <- as.matrix(samples[, isVariance, drop = FALSE]) < 0
  ## A missing value is not a negative variance and is left to the caller
  negative[is.na(negative)] <- FALSE
  keep <- rowSums(negative) == 0
  if (all(keep)) {
    return(list(keep = keep, enough = TRUE))
  }

  nAll <- length(keep)
  nDropped <- sum(!keep)
  reason <- if (nDropped > nAll / 2) {
    "more than half of the vectors were dropped."
  } else if (nAll - nDropped < 2) {
    "fewer than two vectors are left."
  }

  parameters <- paste(names(samples)[isVariance][colSums(negative) > 0], collapse = ", ")
  warning("Dropped ", nDropped, " of ", nAll, " sampled parameter vectors with a negative variance (",
    parameters, ").",
    if (!is.null(reason)) {
      paste0(" The RSEs, confidence intervals and condition number are NA, because ", reason)
    },
    if (!is.null(reason) && drawn) {
      paste(
        " A normal distribution does not describe the uncertainty of this model.",
        "Use the parameter vectors of a bootstrap or a SIR as they are, with `bsFile` and `n = NULL`."
      )
    },
    call. = FALSE
  )
  list(keep = keep, enough = is.null(reason))
}
