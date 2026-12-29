# PMXFrem (development version)

## Log-transformed covariates

`createFREMmodel()` now log-transforms every covariate named in `logtCovs`. In
versions 2.0.0 to 2.5.1, only the first covariate in `covariates` could be
log-transformed. Any other covariate named in `logtCovs` stayed on the original
scale, without a warning, in the FREM data set and in the initial values. To
check an existing model, look at the THETA for the covariate mean, with the
comment `TV_WT` for WT. For a mean weight near 85 kg, the THETA is about 4.4 on
the log scale.

`createFREMmodel()` now stops with an error when a categorical covariate is
named in `logtCovs`, and warns when a covariate named there is not in
`covariates`.

`updateFREMmodel()` has the new argument `logtCovs`, for covariates to
log-transform when they are added, and for covariates already on the log scale
when subjects are added. Log-transformed covariates must be on the log scale in
the data for `createFFEMmodel()` and in `dfCovs` for `getForestDFFREM()`.

## Comparing a FREM and an SCM Forest plot in one call

`compareFREMSCM()` draws the Forest plot of a model built by stepwise
covariate modelling (SCM) next to the Forest plot of a full random effects
model (FREM) of the same data, one plot per parameter. For the two plots to
be comparable, the rows of a parameter hold the covariates that the SCM model
has on that parameter, the FREM predictions are integrated over the other FREM
covariates, and both plots have the same reference subject. A table of the
effects of both models, a text that describes the differences and a figure
legend per plot are returned with the plots. No verdict on agreement is given in the text: the direction of each
pair of effects relative to 1 is described, with effects in opposite
directions first. The deep dive "Reconciling FREM and SCM Forest Plots" uses
the function on the SCM and FREM models of the PMXForest example data, and the
worked example of the deep dive now conditions the FREM plot on the covariates
that the SCM model has on the parameter.

## Worked example with a stepwise covariate search and FREM on one data set

The PMXFrem website has a new article, "Worked Example: A Stepwise Covariate
Search and FREM on One Data Set". A simulated data set with known covariate
effects is analysed with PsN scm+ and with FREM, from the base model to
directly comparable Forest plots. The article is on the website only. The data
and the NONMEM and PsN output are in the package:
`system.file("extdata/WorkedExample", package = "PMXFrem")`.

## Predictions for new studies with the FFEM model

`createFFEMmodel()` and `createFFEMdata()` have a new argument, `uniqueIDs`,
for the full fixed effects model (FFEM) and data set of subjects that the FREM
model was not fitted to, such as the subjects of new studies for a visual
predictive check (VPC). With `uniqueIDs = TRUE`, every subject of the data is
kept, and each subject gets an ID of its own, numbered from above the IDs of
the FREM fit, when an ID is used by two subjects or is also an ID of the fit.
The original IDs are kept in a new column, `ORIGID`, which is added to `$INPUT`.

Until now, two subjects with the same ID, for example in two studies, got the
covariate effects of the first subject with that ID. With `uniqueIDs = FALSE`,
a warning is now given. The new deep dive "Predicting New Data with a FREM
Model" shows the steps.

## Advice on relative standard errors in FREM parameter tables

The help of `fremParameterTable()` now has advice on relative standard errors
(RSEs): use the samples of a bootstrap as they are, with the raw results file
in `bsFile` and `n = NULL`. With PMXForest 1.5.0 or earlier, RSEs from
samples drawn from a covariance matrix can be several times too large when a
covariate has a poorly determined variance, or when there are few subjects
per covariate. The remaining inter-individual variability (IIV) is estimated
too low with many covariates and few subjects. No calculation has changed.

# PMXFrem 2.5.1

## Negative variances in the samples of `fremParameterTable()`

With `includeRSE = TRUE`, `fremParameterTable()` calculates relative standard
errors (RSEs) and confidence intervals from sampled parameter vectors
(samples). A sample with a negative variance is now dropped. A warning gives
the number of dropped samples and the OMEGAs and SIGMAs that were negative.
Before, one such sample made the RSE `NA` on the standard deviation scale (the
default). On the variance scale, the RSE could be far too large, without a
warning.

Dropped samples are also left out of the coefficient tables and of `Samples`
and `Condition` in the returned list. When more than half of the samples are
dropped, `Condition` and the RSEs and confidence intervals in the parameter
table and in the coefficient tables are `NA`, and the warning says so. The
estimates are always reported. Tables are unchanged when no sample has a
negative variance. What to do when many samples are dropped is described in
`?fremParameterTable`.

# PMXFrem 2.5.0

## A reference subject at any level of a categorical covariate

The reference subject of a Forest plot from `getForestDFFREM()` can now be at
any level of a categorical covariate, set with `catRef` in
`PMXForest::setupDfCovs()`. In a full random effects model (FREM), a
categorical covariate has one indicator column per level but one: in the
bundled example, `RACEL_2` and `RACEL_3`, with level 1 left out. `catRef`
sets both the level of the reference subject and the level left out, so
`catRef = list(RACEL = 2)` gives the columns `RACEL_1` and `RACEL_3` in
`dfCovs`, the data frame with the covariate values of each row, and in the
reference row `dfRefRow`. `getForestDFFREM()` now recodes such columns to
the columns of the model, so that each row describes the same subject as
before the recoding.

Until now, a reference subject at level 2 needed the coding of the model,
with `RACEL_2 = 1` written by hand into `dfRefRow`. With
`useMissVal = FALSE`, the same value had to be written into every row of
`dfCovs` that does not vary `RACEL`. The deep dive "Reconciling FREM and SCM
Forest Plots" has an example.

## Checking covariate names in Forest plots and explained variability

`getForestDFFREM()` and `getExplainedVar()` now warn when `dfCovs` has a
column that is not a covariate of the model and lacks a covariate of the
model, as with `RACEL2` for `RACEL_2`. Until now, the misspelled covariate
had no effect, and no message was given. `getForestDFFREM()` also warns when
`dfRefRow` has a column that `dfCovs` lacks.

When the model file is given, `getForestDFFREM()` and `fremEqLatex()` stop
if `covNames` differs from the FREM covariates of the model in names or
order. The coefficients of the full fixed effects model (FFEM) are matched to
`covNames` by position, so the effects would go to the wrong covariates.

`getExplainedVar()` with `type` 1, 2 or 3 stops with the name of a column of
`dfCovs` that `data` lacks.

## LaTeX equations of the covariate effects for reports

`fremEqLatex()` writes the covariate effects of the FFEM as LaTeX equations, one per parameter, for use in a report. Each term
is a coefficient times a covariate minus the mean of the covariate, such as
`-0.00591 (WT - 86.9)`. The covariates, and the levels of the categorical
covariates, are labelled with `name_map` and `level_map`, the same maps that
`generateCovNames()` uses for the labels of a Forest plot.

## Changes to existing behaviour

* **PMXForest 1.4.1 or later is required.** PMXFrem 2.4.0 required PMXForest
  1.4.0. PMXFrem is tested with PMXForest 1.4.1, and one test of
  `verifyFREMParamFunction()` needs it.

* **FFEM data sets have the subjects of the FREM fit.** `createFFEMdata()`
  and `createFFEMmodel()` now keep only the subjects in the `.phi` file of
  the FREM model, the file of individual estimates, so that the FFEM model
  has the same subjects as the FREM model. Until now, every subject of the
  data set was kept, including subjects left out of the FREM fit, such as
  subjects with only dose records. An FFEM data set made again with 2.5.0 can
  therefore have fewer subjects than before. With
  `keepDoseOnlySubjects = TRUE`, every subject is kept, as before.

* **Two warnings of `getForestDFFREM()` are removed.** The warning "Not all
  covariates in frem model are present in dfCovs" was given with
  `quiet = FALSE` whenever FREM covariates were left out of `dfCovs`, which
  is usual. The warning that starts "Can't find some of the covariates" was
  given once for every row of `dfCovs` and every parameter vector in
  `dfParameters`, also for structural covariates that were read correctly. A
  misspelled name is now reported by the covariate-name check.

## Bug fixes

* **A raw categorical column in a one-row `dfRefRow` is encoded with
  `oneHot`.** In `getForestDFFREM()` with the argument `oneHot`, no indicator
  columns were made for a raw categorical column, such as `RACEL = 2`, in a
  one-row `dfRefRow`, so the reference subject did not have that level. The
  levels are now taken from `dfCovs`, as in `PMXForest::getForestDFSCM()`.

* **A `dfRefRow` that sets no FREM covariate is accepted.** In
  `getForestDFFREM()`, a reference row with only structural covariates, or
  with every covariate missing, stopped with "replacement has length zero".
  The reference subject now gets no covariate effect, as a row of `dfCovs`
  without FREM covariates does.

## Documentation

* The deep dive "Reconciling FREM and SCM Forest Plots" has a worked example
  on two models of one data set from PMXForest: a model built by stepwise
  covariate modelling (SCM) and a FREM model. The SCM Forest plot is shown
  next to the fully conditioned FREM plot, and the default FREM plot next to
  the recommended one, which is unconditional with a reference per covariate.
* On the help page of `getForestDFFREM()`, the default of `quiet` was given
  as `TRUE`; the default is `FALSE`. The help pages of `getForestDFFREM()`
  and `getExplainedVar()` now describe what is printed with `quiet = FALSE`:
  the FFEM of each calculation.
* The walkthrough vignette has a section on the covariate equations from
  `fremEqLatex()`, with the labels of the Forest plot deep dive.
* In the deep dive "Reconciling FREM and SCM Forest Plots", level 3 of
  `RACEL` is called Other, as in the level maps of the other vignettes. Until
  now, level 3 was called Asian in the text.

# PMXFrem 2.4.0

## Consistent names for data set arguments

The arguments that take the data set of the base model, or the FREM data set,
now have the same names in every function. "FFEM data" now only means the
data set `createFFEMdata()` writes. The old names still work for now, with a
warning.

| Function | Old name | New name |
|---|---|---|
| `createFREMmodel()` | `ffemDataFile` | `dataFile` |
| `createFREMData()` | `strFFEMData`, `strFREMDataFileName` | `dataFile`, `fremDataFile` |
| `updateFREMmodel()` | `strFREMData`, `strFFEMData`, `strNewFREMData` | `fremDataFile`, `dataFile`, `newFremDataFile` |
| `addFREMcovariates()` | `dfFFEM` | `data` |

## Other notable additions

* `createFREMmodel()` gains `fremDataFile`, the path of the FREM data set. It
  is written there and named in `$DATA` exactly as given, for example
  `$DATA ../../ProducedData/Dataset/frem_data.csv`. Without it, the data set
  goes next to the model, as before.

## Changes to existing behaviour

* **Small covariate means are no longer written as 0.** The initial value of
  a covariate mean THETA was rounded to 2 decimals, so a mean of 0.0043
  started from 0. The new default, `roundMeanTo = NULL`, keeps 3 significant
  digits and never fewer than 2 decimals. Initial values of new FREM models
  can therefore differ slightly from those of version 2.3.
* **Small coefficients in the FFEM equations are no longer written as 0.**
  `calcFFEM()` wrote the equations in `eqFile` with 3 decimals, so an effect
  below 0.0005 appeared as 0. It now keeps 3 significant digits where that
  needs more decimals. The layout of the file is unchanged.

## Bug fixes

* **`createFFEMmodel()` dropped the bounds, `FIX` and comments of the
  THETAs.** It wrote `$THETA 6.14514 ; TH2` where the base model has
  `$THETA (0,7.62228) ; 2. TVCL`. The FFEM model now keeps the bounds, `FIX`
  and comments, with the FREM estimates as initial values:
  `$THETA (0,6.14514) ; 2. TVCL`.

## Documentation

* The help for `calcFFEM()` now says that "missing covariates" means the
  FFEM for a subset of the covariates (`availCov`), the same for every
  subject. Missing values in the data, such as -99, are handled per subject
  by `createFFEMdata()`.
* It also says that each FFEM expression is added to the ETA of its
  parameter: with `CL = TVCL*EXP(ETA(3))`, the FFEM is
  `CL = TVCL*EXP(<expression> + ETA(3))`.

# PMXFrem 2.3.1

## Bug fixes

* **`getExplainedVar()` and `createFFEMdata()` no longer warn on parallel
  workers on Windows.** With more than one core, `getExplainedVar()` gave
  about a hundred warnings `... may be used in an incorrect context`, and both
  functions warned `already exporting variable(s)`. The results were not
  affected.
* **`createFFEMdata()` dropped a covariate whose name contains a missing
  one.** A subject missing `WT` also lost `LBWT`, so the individual covariate
  effects for that subject left out a covariate it has. Present since at least
  version 1.2.1; `getExplainedVar()` had the same fault, fixed in 2.3.0.

# PMXFrem 2.3.0

## FREM models from the base models you actually have

`createFREMmodel()` now reads a base model exactly the way NONMEM does:

* `=DROP` and `=SKIP` columns in `$INPUT` are read by position and removed
  after the `IGNORE` / `ACCEPT` filters. Data columns after the last `$INPUT`
  item are ignored, with a message.
* `$THETA` bounds are kept, with the final estimates of the base model as
  initial values. An estimate on a bound is moved just inside it, with a
  message.
* `$TABLE` records are kept. Items the FREM data set does not carry are left
  out with a message, `FREMTYPE` is added, and the table file is renamed
  (`xptab30` becomes `xptab31`, or `xptab30_<fremModName>`) so the tables from
  the base run are not overwritten.
* `IGNORE` / `ACCEPT` compare values as text where NONMEM does (`=`, `.EQ.`,
  `.NE.`, `/=`), so `1.0` no longer equals `1`.
* A `label=synonym` item such as `CP=DV` is read as the reserved name, `DV`,
  and either name may be used in `covariates` and `cstrKeepCols`.
* `$THETA (value)xN` is expanded to N THETAs.

## Forest plot labels from PMXForest

`generateCovNames()` now lives in PMXForest instead of in PMXFrem and is
re-exported, so existing calls keep working. It gains the arguments `name_map`
and `level_map` - one display name per covariate, one label per level - which
`print_template = TRUE` now prints. The help page is in PMXForest:
`?PMXForest::generateCovNames`.

## Changes to existing behaviour

* **PMXFrem now requires PMXForest 1.4.0 or later.**
* **The mean value of a covariate THETA is fixed only when every subject has a
  value for it.** A categorical first covariate was fixed despite missing
  values, and a subject missing the covariate on some records counted as
  missing. A 0/1 first covariate is now named as the others are (`SMOK`, not
  `SMOK_1`).
* `generateCovNames()` stops on a key given twice in a map, warns about map
  entries that match nothing (`warn_unused = FALSE` silences it), and labels
  the reference row of a one-hot covariate from `catRef`.
* The warning about a single-character `IGNORE` is given once, and only when it
  could remove data records.

## Bug fixes

* **Recoding a dichotomous covariate ignored a non-default `missVal`,** writing
  `-99` for a missing value.
* **`createFFEMmodel()` damaged the `$DATA` record:** a Windows path lost its
  backslashes, and options after the file name were lost.
* **A one-covariate FREM model** named a deleted data file in `$DATA` and did
  not start from the final estimates of the base model.

## Under the hood

* The parallel workers are started by `PMXForest::startParallelWorkers()`, so
  the two packages share one implementation.

## Vignettes

The `createFREMmodel()` Deep Dive vignette now covers what the base model
needs, choosing `cstrKeepCols`, recoded dichotomous covariates, the choices
`createFREMmodel()` makes for you, and base models with dropped columns.

# PMXFrem 2.2.0

PMXFrem 2.1.0 was published but never promoted, so its changes are described
here together with 2.2.0's.

## Automatically generate the parameter function from the NONMEM code

`createFREMParamFunction()` writes the parameter function `getForestDFFREM()`
and `getExplainedVar()` need, by translating the FREM model's `$PK` block,
similar to what `PMXForest::createParamFunction()` does for non-FREM models.

One generated function serves both Forest plots and explained variability
plots: `etas = 0` for a Forest plot, sampled etas for explained variability.

`verifyFREMParamFunction()` is the check to run before trusting it. It compares
the function against the FFEM version of the same model.

## Extending an established FREM model

`addFremStructuralTheta()` adds a structural `$THETA`, and with `addEta = TRUE`
a matching IIV. `addFremIIV()` adds the random effect on its own.

The THETAs and ETAs are added before the FREM part of the model and renumber
every `THETA()`, `ETA()`, `MU_` and `COV` reference that follows.

## Individual variances for each missing covariate pattern

`omegaToData = TRUE` in `createFFEMdata()` / `createFFEMmodel()` use Cholesky
decomposition to write each subject's variance-covariance elements into the
data set and sets `$OMEGA` to an identity matrix. Each subject's variance then
follows their own missing-covariate pattern, instead assuming that there are no
missing covariates.

## Other notable additions

* **`numNonFREMThetas` and `numSkipOm` no longer have to be specified by the
  user.** `fremModelInfo()` works them out from a model and its `.ext`, so they
  no longer have to be passed to `fremParameterTable()`, `createFFEMmodel()`,
  `createFFEMdata()`, `calcEtas()` or `updateFREMmodel()`.
* `createFREMmodel()` warns about `$EST` settings FREM struggles with: `SAEM`
  with missing covariates, no `IMP` / `IMPMAP`, `NITER` below 150, `PHITYPE=0`.
* `missVal` replaces the hardcoded `-99` through the data assembly functions.
* `getForestDFFREM()` one-hot encodes categorical covariates if requested
  (`oneHot` / `oneHotSep`).
* `add.stamp` on `plotExplainedVar()`, `traceplot()`, `plotEtasCov()` and
  `plotCovDist()` records where and when a figure was made.

## Changes to existing behaviour

* **`setupDfCovsEV()`'s `additionalCovs` is renamed `conditionalCovs`, and they
  are on in every row.** Each FREM covariate's row now reports what it explains
  with them in the model, which includes their own contribution.
  `additionalCovs` still works, with a deprecation warning.
* **PMXFrem now requires PMXForest v1.3.0 or later.**

## Bug fixes

A careful code review surfaced a number of edge cases in which
`getExplainedVar()` did not behave as intended. The same review found the
single-covariate and underscore problems below.

* **`getExplainedVar()` returned wrong numbers, silently, in five cases:** a
  missing covariate blanked others whose names contain it (`WT` removed
  `LBWT`); type 1 paired phi etas with subjects by row position rather than by
  ID; type 3 passed the sample index into the parameter function;
  `availCov = "RACEL"` was dropped instead of expanded; a function returning
  nothing for a covariate row shifted later values onto the wrong parameter.
* **`getExplainedVar()` rejected calls it should have accepted:** extra
  arguments meant for the parameter function, a single function given instead
  of a list of functions, parameter names given without their number, and a
  `dfCovs` row holding only non-FREM covariates.
* **A single-covariate `dfCovs`** reported no explained variability at all, and
  two internal calls passed a too-short eta vector.
* **An underscore in a covariate's own name** (`BL_BILI`) was read as a
  binarized level, leaving the covariate out.
* **Parallel runs on Windows could use another installed PMXFrem.** With
  `ncores > 1`, `getExplainedVar()`, `getForestDFFREM()` and `createFFEMdata()`
  start fresh R sessions on Windows, and these loaded the first PMXFrem on
  `.libPaths()` rather than the one the session uses - for example one loaded
  from a versioned library. They now load the session's copy, and stop with
  both versions named when they cannot. macOS and Linux were not affected.

## Under the hood

* `addFREMcovariates()` binarises through `PMXForest::oneHotEncode()`, so the
  `<cov>_<level>` convention has one implementation across the two packages.
* `getForestDFFREM()` builds its result once instead of growing it in a loop,
  which shortens run times.

## Two numbers you have seen before change

* **RSE and CI are reproducible.** `seed` defaults to `1` rather than `NULL`,
  so the sampled uncertainty no longer depends on the random number state the
  caller happens to arrive with.
* **A negative shrinkage is reported as in NONMEM.** By default a negative
  shrinkage is reported as `1.0000e-10`. Setting `rawShrinkage = TRUE` will
  report the shrinkage as it is calculated, even if negative.

# PMXFrem 2.0.0

## Build a FREM model without PsN

`createFREMmodel()` builds the FREM model and its data set from a base model and
a data file, so an analysis no longer has to start by running PsN's `frem`
command.
`keepDoseOnlySubjects` (default `FALSE`) retains subjects that have no PK
observations.

## Parameter tables with uncertainty and shrinkage

`fremParameterTable()` draws base parameters and covariate coefficients from the
same sample space. `uncertainty` reports `"RSE"` or `"CI"`; `includeShrinkage`
adds shrinkage, with `shrinkageType`, `shkDigs` and `rawShrinkage` deciding what
is shown.

## Covariate coefficient tables

`fremParameterTable()` also returns `coefficientTable_long` for programmatic use
and `coefficientTable_wide` for reports.

## Diagnostic plots for ETAs and covariates

`plotEtasCov()` plots FREM ETAs, ETA_PRIMs and FFEM EBEs against the covariates
in facets; `plotCovDist()` plots the distributions of the estimated covariates.
Both group the data by whether the covariate was observed.

## Forest plot labels built from the covariate table

`generateCovNames()` builds them from the covariate table, rather than having
them typed out and kept in step by hand.

## Vignettes

A quick start and a walk-through, plus deep dives for `createFREMmodel()`,
diagnostics, Forest plots, explained variability and `updateFREMmodel()`.

## Changes to existing behaviour

* **Output data sets are sorted stably**, by `ORIG_ROW_IDX` and `FREMTYPE`, so
  the record order within a subject survives. `updateFREMmodel()`'s
  `cstrSortCols` was deprecated with it.
* **A dichotomous covariate coded `1`/`2` is an error**, since FREM expects
  `0`/`1`. `allowNon01 = TRUE` or `bRecodeDichotomous = TRUE` restores the PsN
  behaviour.

## Bug fixes

* **Covariates with overlapping names overwrote each other** - `AGE` blanked
  `PAGE`, dropping valid data and pushing `TOTCOVVAR` below `COVVAR`.
* **`getExplainedVar()` failed on Windows** with `ncores > 1`, and left its
  cluster running if the calculation errored.
* **`fremParameterTable()` transformed to the SD scale after computing the CI /
  RSE**, so the uncertainties did not match the scale they were reported on.

# PMXFrem 1.2.12

## Bug Fixes
* **`getExplainedVar()`**: Fixed a logical error in dataset subsetting (`!duplicated()`) where longitudinal datasets bypassed the ETA mismatch check and silently calculated incorrect variabilities.
* **`getExplainedVar()`**: Added `drop = FALSE` to prevent 1D vector collapse when evaluating models that contain exactly one covariate.
* **`getExplainedVar()`**: Upgraded a silent warning to a strict `stop()` when a categorical model covariate is missing from the provided dataset, preventing downstream `logical(0)` evaluation crashes.

# PMXFrem 1.2.11

* Fixed a unit test failure.

# PMXFrem 1.2.10

Defined the license to be GPL (>= 3)


# PMXFrem 1.2.9

* **`calcEtas()`**: Refactored for improved usability. The function can now optionally create the `FFEMdata` object internally when supplied with `dataFile`, `parNames`, etc., removing the need for a separate `createFFEMdata()` call. Also corrected internal argument handling to prevent `unused argument` errors when `...` is used (e.g., for `availCov`).
* **`traceplot()`**: Added a new feature to display a shaded chi-squared acceptance region on the OFV plot to help visualize convergence stability. This is controlled by the new arguments `includeShapedOFV`, `pvalue`, `df`, and `meanShapeLastIter`. Also fixed a bug where validation for these new arguments incorrectly used `error()` instead of the correct `stop()` function.

# PMXFrem 1.2.8

## BUG FIXES & QUALITY IMPROVEMENTS

* Greatly improved test coverage across the package, with most core functions now exceeding 90% coverage.
* Fixed numerous bugs and edge cases in `updateFREMmodel()`, `createFREMData()`, and `calcFFEM()` that were discovered through the expanded test suite.
* Refactored tests to run in a self-contained manner, eliminating side effects such as writing files to the project directory.
* Resolved test inconsistencies across different R versions by updating and stabilizing test snapshots.
* devtools::check() pass without errors.

# PMXFrem 1.2.7

* Made it possible to use type=0 in `getExplainedVar()` together with a function that returns multiple values.

# PMXFrem 1.2.6

* Made it possible to use availCov to specify the covariates to be used for the derivation of TOTCOVVAR.
* Changed the default in plotExplainedVar so tha the main effects ordering is based on the mean instead of the median.
* Added the argument reordFun to specify the reordering function for the main effects ordering.
    
# PMXFrem 1.2.5

* Added traceplot() and fixed a bug in createFFEMdata().

# PMXFrem 1.2.4

* Fixed the situation when you have more etas than base thetas, which may occur if you have skipped omegas for etas not associated with thetas.

# PMXFrem 1.2.3

* Made it possible to omit sigma in fremParameterTable by setting sigmaNum and sigmaLabel to NULL.
* Made it possible to not have ffem OMEGAS in fremParameterTable

# PMXFrem 1.2.2

Removed the import of an non-public package.

# PMXFrem 1.2.1

Fixed bug in addFremCovariates.

# PMXFrem 1.2.0

This release prepares PMXFrem for public release. Some feature additions. bug
fixes and much improved documentation (not the least that a majority of the
examples in the help files are now executable).

## New or revised functionality
* Added setupdfCovs() fuction that facilitates the creation of the dfCovs for getExplainedVar().
* Moved getForestDFREM() from PMXForest to PMXFrem.
* Added a parameter table function (fremParTable())
* Made parNames mandatory for createFFEMmodel()
* Some harmonization of arguments across functions.
* Added a ':' between the parameter name and the FFEM expression in the output from calcFFEM.

## Bug fixes and error handling and prevention
* Added an input check to getExplainedVar() so that dataI and etas must have the
same number of rows if type=1
* Fixed the potential issue with misalignment between panels and facet labels in 
plotExplainedVar().
* Updated unit tests for many functions.

## Documentation
* Extensive updates to the help file documentation.
* Made many examples in the help page documentation directly executable.
* Updated some of the vignettes.
* Linting and other cleaning of source code
* Cleaned up repository directory
* Various other editorial changes.
