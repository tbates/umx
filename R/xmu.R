#   Copyright 2007-2022 Timothy C. Bates
#
#   Licensed under the Apache License, Version 2.0 (the "License");
#   you may not use this file except in compliance with the License.
#   You may obtain a copy of the License at
# 
#        https://www.apache.org/licenses/LICENSE-2.0
# 
#   Unless required by applicable law or agreed to in writing, software
#   distributed under the License is distributed on an "AS IS" BASIS,
#   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
#   See the License for the specific language governing permissions and
#   limitations under the License.

# ==================================================================================
# = FNS NOT USED DIRECTLY BY USERS SUBJECT TO ARBITRARY CHANGE AND DEPRECATION !!  =
# ==================================================================================

#' Data helper function to swap blocks of data from one set of columns to another.
#'
#' Swap a block of rows of a dataset between two sets of variables (typically twin 1 and twin 2)
#'
#' @param theData A data frame to swap within.
#' @param rowSelector Rows to swap between first and second set of columns.
#' @param T1Names The first set of columns.
#' @param T2Names The second set of columns.
#' @return - dataframe
#' @family xmu internal not for end user
#' @export
#' @seealso - [subset()]
#' @examples
#' test = data.frame(
#' a = paste0("a", 1:10),
#' b = paste0("b", 1:10),
#' c = paste0("c", 1:10),
#' d = paste0("d", 1:10), stringsAsFactors = FALSE)
#' xmu_data_swap_a_block(test, rowSelector = c(1,2,3,6), T1Names = "b", T2Names = "c")
#' xmu_data_swap_a_block(test, rowSelector = c(1,2,3,6), T1Names = c("a","c"), T2Names = c("b","d"))
#'
xmu_data_swap_a_block <- function(theData, rowSelector, T1Names, T2Names) {
	theRows = theData[rowSelector,]
	old_BlockTwo = theRows[,T2Names]
	theRows[,T1Names] -> theRows[, T2Names]
	theRows[,T1Names] = old_BlockTwo
	theData[rowSelector,] = theRows
	return(theData)
}

#' Convert a dataframe into a cov mxData object
#'
#' `xmu_DF_to_mxData_TypeCov` converts a dataframe into [OpenMx::mxData()] with `type="cov"` and `nrow = numObs`
#' and optionally adding means.
#'
#' @param df the dataframe to covert to an mxData type cov object.
#' @param columns = Which columns to keep (default is all).
#' @param use = Default is "complete.obs".
#' @return - [OpenMx::mxData()] of type = cov
#' @export
#' @family xmu internal not for end user
#' @references <https://github.com/tbates/umx>, <https://tbates.github.io>
#' @examples
#' xmu_DF_to_mxData_TypeCov(mtcars, c("mpg", "hp"))
xmu_DF_to_mxData_TypeCov <- function(df, columns = NA, use = c("complete.obs", "everything", "all.obs", "na.or.complete", "pairwise.complete.obs")) {
	use = match.arg(use)
	if(anyNA(columns)){
		columns = names(df)
	}
	df = df[,columns]
	if(use == "complete.obs"){
		df = df[complete.cases(df), ]
	} else {
		if(anyNA(df)){
			message("numObs was set to nrow, but if as the data contain NAs, this is too liberal!")
		}
	}
	numObs = nrow(df)
	umx_check_names(columns, df)
	return(mxData(cov(df[, columns], use = use), type = "cov", numObs = numObs))
}

#' Get one or more columns from mzData or regular data.frame
#'
#' @description
#' same effect as `df[, col]` but works for [OpenMx::mxData()] and check the names are present
#'
#' @param data mxData or data.frame
#' @param col the name(s) of the column(s) to extract
#' @param drop whether to drop the structure of the data.frame when extracting one column
#' @return - column of data
#' @export
#' @family xmu internal not for end user
#' @examples
#' xmu_extract_column(mtcars, "wt")
#' xmu_extract_column(mxData(mtcars, type = "raw"), "wt")
#' xmu_extract_column(mxData(mtcars, type = "raw"), "wt", drop=TRUE)
#' xmu_extract_column(mxData(mtcars, type = "raw"), c("wt", "mpg"))
xmu_extract_column <- function(data, col, drop= FALSE) {
	umx_check_names(col, data)
	if(umx_is_MxData(data)){
		return(data$observed[ , col, drop = drop])
	}else{
		return(data[ , col, drop = drop])
	}
}

#' Not for user: pull variable names from a twin model
#'
#' @description
#' Barely useful, but justified perhaps by centralizing trimming the "_T1" off, and returning just twin 1.
#'
#' @param model A model to get the variables from
#' @param source Whether to access the dimnames of the "expCovMZ" or the names of the "observed" data (will include covariates) 
#' @param trim Whether to trim the suffix (TRUE)
#' @param twinOneOnly Whether to return on the names for twin 1 (i.e., unique names)
#' @return - variable names from twin model
#' @export
#' @family xmu internal not for end user
#' @examples
#' \dontrun{
#' data(twinData) # ?twinData from Australian twins.
#' twinData[, c("ht1", "ht2")] = twinData[, c("ht1", "ht2")] * 10
#' mzData = twinData[twinData$zygosity %in% "MZFF", ]
#' dzData = twinData[twinData$zygosity %in% "DZFF", ]
#' m1 = umxACE(selDVs= "ht", sep= "", dzData= dzData, mzData= mzData, autoRun= FALSE)
#' selVars = xmu_twin_get_var_names(m1, source = "expCovMZ", trim = TRUE, twinOneOnly = TRUE) # "ht"
#' umx_check(selVars == "ht")
#' xmu_twin_get_var_names(m1, source= "expCovMZ", trim= FALSE, twinOneOnly= FALSE) # "ht1" "ht2"
#' selVars = xmu_twin_get_var_names(m1, source= "observed", trim= TRUE, twinOneOnly= TRUE)# "ht"
#' nVar = length(selVars)
#' umx_check(nVar == 1)
#' }
#' 
xmu_twin_get_var_names <- function(model, source = c("expCovMZ", "observed"), trim = TRUE, twinOneOnly = TRUE) {
	# TODO if a model has covariates, we should exclude these from the list: they will be included in observed
	source = match.arg(source)
	if(source == "observed"){
		selDVs = dimnames(model$MZ$data$observed)[[2]]
	} else {
		# expCovMZ used in umxSummaryACE and also umxSummaryACEcov
		# It will exclude covariates (data.vars appearing only in the means model)
		# Note however, matrix often lacks dimnames...
		selDVs = dimnames(model$top$expCovMZ)[[1]]
	}
	if(trim){
		selDVs = sub("(_T)?[0-9]$", "", selDVs) # trim "_Tn" from end
	}
	if(twinOneOnly){
		selDVs = unique(selDVs)
	}
	return(selDVs)
}

# ==========================
# = RUN AND REPORT HELPERS =
# ==========================

#' Upgrade selDVs to selVars
#'
#' @description
#' Just a helper to go from "wt" to "wt_T1" contingent on sep not being null
#'
#' @param selDVs with wt or wt_T1
#' @param sep either "" etc., or NULL
#' @param nSib  wideness of data
#' @return list of wt_T1 wt_T2 etc.
#' @export
#' @family xmu internal not for end user
#' @seealso - [umx]
#' @examples
#' xmu_twin_upgrade_selDvs2SelVars("wt", NULL, 2)
#'
xmu_twin_upgrade_selDvs2SelVars <- function(selDVs, sep, nSib) {
	if(is.null(sep)){
		selVars = selDVs
	}else{
		selVars = tvars(selDVs, sep = sep, suffixes = 1:nSib)
	}
	return(selVars)
}


#' Show model logLik of model or print comparison table
#'
#' @description
#' Just a helper to show the fit of a model or print a comparison table. 
#'
#' @param model an [OpenMx::mxModel()] to report on
#' @param comparison If not NULL, used as comparison model
#' @param digits (default = 2)
#' @return None
#' @export
#' @family xmu internal not for end user
#' @seealso - [umxSummary()]
#' @examples
#' \dontrun{
#' xmu_show_fit_or_comparison(model, comparison, digits=3)
#' }
#'
xmu_show_fit_or_comparison <- function(model, comparison = NULL, digits = 2) {
	if(is.null(comparison)){
		mSum = summary(model)
		minus2LL = mSum$Minus2LogLikelihood
		if (is.null(minus2LL) || is.na(minus2LL)) {
			minus2LL = -2 * as.numeric(logLik(model))
		}
		df  = mSum$degreesOfFreedom
		ep  = mSum$estimatedParameters
		aic = mSum$AIC.submodels
		bic = mSum$BIC.submodels
		if (is.null(aic) || is.na(aic)) {
			if (!is.null(minus2LL) && !is.null(ep)) {
				aic = minus2LL + 2 * ep
			}
		}
		if (is.null(bic) || is.na(bic)) {
			if (!is.null(minus2LL) && !is.null(ep) && !is.null(mSum$numObs)) {
				bic = minus2LL + log(mSum$numObs) * ep
			}
		}
		fitTable = data.frame(
			Model = model$name,
			EP = ifelse(is.null(ep), NA_integer_, ep),
			`-2LL` = ifelse(is.null(minus2LL), NA_real_, round(minus2LL, digits)),
			df = ifelse(is.null(df), NA_integer_, df),
			AIC = ifelse(is.null(aic), NA_real_, round(aic, digits)),
			BIC = ifelse(is.null(bic), NA_real_, round(bic, digits)),
			check.names = FALSE,
			stringsAsFactors = FALSE
		)
		umx_print(fitTable, digits = digits, caption = paste0("Model Fit Summary for '", model$name, "'"))
	} else {
		if(!umx_is_MxModel(comparison)){
			stop("xmu_show_fit_or_comparison: 'comparison' must be a model (or left NULL). You gave me a ", class(comparison)[[1]])
		}
		umxCompare(comparison, model, digits = digits)
	}		
}

#' Test whether a model is a double-entry (censored) model
#'
#' @description
#' `xmu_is_double_entry_model` returns `TRUE` for models carrying double-entry
#' censored data: `MxModelACE_DE`, `MxModelCP_DE`, or `MxModelIP_DE` models, models
#' with a `umxDE` attribute, models whose observed data carry a `umxDoubleEntry`
#' attribute, or models with any double-entry submodel.
#'
#' @param model An [OpenMx::mxModel()] (or submodel) to test.
#' @return Logical scalar: `TRUE` if `model` or any submodel is a double-entry model, otherwise `FALSE`.
#' @export
#' @family xmu internal not for end user
xmu_is_double_entry_model <- function(model) {
	if (!inherits(model, "MxModel")) {
		return(FALSE)
	}
	if (inherits(model, c("MxModelACE_DE", "MxModelCP_DE", "MxModelIP_DE"))) {
		return(TRUE)
	}
	if (!is.null(attr(model, "umxDE"))) {
		return(TRUE)
	}
	obs = tryCatch(model$data$observed, error = function(e) NULL)
	if (!is.null(obs) && !is.null(attr(obs, "umxDoubleEntry"))) {
		return(TRUE)
	}
	subs = tryCatch(model@submodels, error = function(e) NULL)
	if (is.list(subs) && length(subs) > 0L) {
		for (sm in subs) {
			if (xmu_is_double_entry_model(sm)) {
				return(TRUE)
			}
		}
	}
	FALSE
}

xmu_has_unit_refmodels <- function(multigroup = FALSE) {
	ns = asNamespace("OpenMx")
	hasUnit = exists("imxSummaryUnitRefCounts", envir = ns, inherits = FALSE)
	if (isTRUE(multigroup)) {
		hasUnit && exists("generateMultigroupUnitReferenceModels", envir = ns, inherits = FALSE)
	} else {
		hasUnit
	}
}

xmu_require_unit_refmodels <- function(where = "This feature", multigroup = FALSE) {
	if (!xmu_has_unit_refmodels(multigroup = multigroup)) {
		stop(
			"Polite note: ", where,
			" requires the GenomicMx OpenMx build for unit-space reference models and degrees of freedom on double-entry models ",
			"(stock CRAN OpenMx cannot compute accurate reference models or fit indices for double-entry censored data). ",
			"Please update OpenMx by running:\n",
			"  install.OpenMx(\"GenomicMx\")   # binaries from https://github.com/tbates/umx/releases",
			call. = FALSE
		)
	}
	invisible(TRUE)
}

#' Generate reference models safely across OpenMx versions
#'
#' @description
#' `xmu_mxRefModels` wraps [OpenMx::mxRefModels()], conditionally passing `beginMessage`
#' and `silent` parameters only if supported by the installed version of `OpenMx`.
#'
#' @param x An [OpenMx::mxModel()] to generate reference models for.
#' @param run Logical. Whether to run the reference models (default = FALSE).
#' @param ... Extra arguments passed to modern [OpenMx::mxRefModels()].
#' @param beginMessage Logical. Whether to show `Running Saturated...` messages (default = FALSE).
#' @param silent Logical. Whether to run reference models silently (default = FALSE).
#' @param distribution passed along
#' @param equateThresholds passed along
#' @return - Reference models list
#' @importFrom methods formalArgs
#' @export
#' @family xmu internal not for end user
xmu_mxRefModels <- function(x, run = FALSE, ..., beginMessage = FALSE, silent = FALSE, distribution = "default", equateThresholds = TRUE){
	if (xmu_is_double_entry_model(x)) {
		isMulti = inherits(x$fitfunction, "MxFitFunctionMultigroup")
		xmu_require_unit_refmodels("Reference models for double-entry models", multigroup = isMulti)
	}
	if ("beginMessage" %in% methods::formalArgs(OpenMx::mxRefModels)) {
		mxRefModels(x, run = run, beginMessage = beginMessage, silent = silent, distribution = distribution, equateThresholds = equateThresholds, ...)
	} else {
		mxRefModels(x, run = run, distribution = distribution, equateThresholds = equateThresholds)
	}
}

#' Safely run and summarize a model
#'
#' @description
#' The main benefit is that it returns the model, even if it can't be run.
#' 
#' The function will run the model if requested, wrapped in [tryCatch()] to avoid throwing an error.
#' If summary = TRUE then [umxSummary()] is requested (again, wrapped in try).
#' 
#' *note*: If `autoRun` is logical, then it over-rides `summary` to match `autoRun`. This is useful for easy use [umxRAM()] and twin models.
#'
#' @param model1 The model to attempt to run and summarize.
#' @param model2 Optional second model to compare with model1.
#' @param autoRun Whether to run or not (default = TRUE) Options are FALSE and "if needed".
#' @param tryHard Default ('no') uses normal mxRun. "yes" uses mxTryHard. Other options: "ordinal", "search"
#' @param summary Whether to print model summary (default = autoRun).
#' @param std What to print in summary. "default" = the object's summary default. FALSE = raw, TRUE = standardize, NULL = omit parameter table.
#' @param comparison Toggle to allow not making comparison, even if second model is provided (more flexible in programming).
#' @param digits Rounding precision in tables and plots
#' @param returning What to return (default, the run model)
#' @param intervals whether to run intervals or not (default FALSE)
#' @param refModels whether to run refModels or not (default NULL)
#' @return - [OpenMx::mxModel()]
#' @export
#' @family xmu internal not for end user
#' @seealso - [OpenMx::mxTryHard()]
#' @examples
#' \dontrun{
#' tmp = mtcars
#' tmp$disp = tmp$disp/100
#' m1 = umxRAM("tim", data = tmp,
#' 	umxPath(c("wt", "disp"), to = "mpg"),
#' 	umxPath("wt", with = "disp"),
#' 	umxPath(v.m. = c("wt", "disp", "mpg"))
#' )
#' m2 = umxModify(m1, "wt_to_mpg")
#'
#' # Summary ignored if run is false
#' xmu_safe_run_summary(m1, autoRun = FALSE, summary = TRUE)
#' # Run, no summary
#' xmu_safe_run_summary(m1, autoRun = TRUE, summary = FALSE)
#' # Default summary is just fit string
#' xmu_safe_run_summary(m1, autoRun = TRUE, summary = TRUE)
#' # Show std parameters
#' xmu_safe_run_summary(m1, autoRun = TRUE, summary = TRUE, std = TRUE)
#' # Run + Summary + comparison
#' xmu_safe_run_summary(m1, m2, autoRun = TRUE, summary = TRUE, intervals = TRUE)
#' # Run + Summary + no comparison
#' xmu_safe_run_summary(m1, m2, autoRun = TRUE, summary = TRUE, std = TRUE, comparison= FALSE)
#' }
#'
xmu_safe_run_summary <- function(model1, model2 = NULL, autoRun = TRUE, tryHard = c("no", "yes", "ordinal", "search", "auto"), summary = !umx_set_silent(silent=TRUE), std = "default", comparison = TRUE, digits = 3, intervals = FALSE, returning = c("model", "summary"), refModels = NULL) {
	tryHard   = match.arg(tryHard)
	returning = match.arg(returning)
	theSummary = NA

	autoRequested = (tryHard == "auto")
	autoMessage = NULL
	if(autoRequested){
		hasOrd = tryCatch(imxHasThresholds(model1, submodels = TRUE), error = function(e) FALSE)
		hasDef = tryCatch(imxHasDefinitionVariable(model1), error = function(e) FALSE)
		tryHard = if(isTRUE(hasOrd)) "ordinal" else if(isTRUE(hasDef)) "yes" else "no"
		autoRunner = c(ordinal = "mxTryHardOrdinal", yes = "mxTryHard", no = "mxRun")[tryHard]
		autoWhy = if(isTRUE(hasOrd)) "thresholds" else if(isTRUE(hasDef)) "definition variables" else "continuous, no definition variables"
		autoMessage = paste0("tryHard = \"auto\" (", autoWhy, "): running ", autoRunner)
	}

	if(tryHard == "yes"){
		tryHard = "mxTryHard"
	}else if(tryHard == "ordinal"){
		tryHard = "mxTryHardOrdinal"
	}else if(tryHard == "search"){
		tryHard = "mxTryHardWideSearch"
	}
	if(!is.logical(autoRun)){
		if(autoRun == "if needed" && !umx_has_been_run(model1)){
			autoRun = FALSE
		}else{
			autoRun = TRUE
		}
	}
	if(!autoRun){
		summary = FALSE
	}
	if(autoRun){
		if(autoRequested && summary){
			message(autoMessage)
		}
		model1 = omxAssignFirstParameters(model1)
		
		tryCatch({
			if(tryHard == "no"){
				model1 = mxRun(model1, beginMessage = FALSE, silent = umx_set_silent(silent = TRUE), intervals = intervals)
			} else if (tryHard == "mxTryHard"){
				model1 = mxTryHard(model1, intervals = intervals)
			} else if (tryHard == "mxTryHardOrdinal"){
				model1 = mxTryHardOrdinal(model1, intervals = intervals)
			} else if (tryHard == "mxTryHardWideSearch"){
				model1 = mxTryHardWideSearch(model1, intervals = intervals)
			}
		}, error = function(e){
			if(tryHard == "no"){
				message("Error incurred trying to run model: model = mxTryHard(model) might help?")
			} else {
				message("Error incurred trying to run model")
			}
			# n.b.: message(e) would re-signal the error condition itself (aborting inside any tryCatch/try/knitr/testthat)
			message(conditionMessage(e))
		})
		if(autoRequested){
			model1 = xmu_retry_if_status6(model1, function(m) mxTryHardOrdinal(m, intervals = intervals))
		}
	}

	if(!umx_has_been_run(model1)){
		# Not run, so don't summarise (will error)
		theSummary = NA
	} else if(summary){
		# A failing summary must not lose the fitted model: report and carry on
		theSummary = tryCatch({
			if(is.null(std)) {
				umxSummary(model1, std = NULL, digits = digits, refModels = refModels, showNote = FALSE)
			} else if(std == "default"){
				umxSummary(model1, digits = digits, refModels = refModels, showNote = FALSE)
			} else {
				umxSummary(model1, std = std, digits = digits, refModels = refModels, showNote = FALSE)
			}
		}, error = function(e) {
			message("Error incurred trying to run umxSummary")
			message(conditionMessage(e))
			NA
		})

		tryCatch({
			if(!is.null(model2) && comparison){
				if(length(coef(model2)) > length(coef(model1))){
					umxCompare(model2, model1, digits = digits)
				} else {
					umxCompare(model1, model2, digits = digits)
				}
			}
		}, error = function(e) {
			message("Error incurred trying to run umxCompare")
			message(conditionMessage(e))
		})

	}
	if(returning == "model"){
		invisible(model1)
	} else {
		invisible(theSummary)
	}
}

#' Retry a status-6 model once with a harder runner
#'
#' `xmu_retry_if_status6` checks a run model's OpenMx status code. Status 6 means the optimizer stopped with a non-zero gradient. In that case the model is run once more with `runFun` (the caller passes `mxTryHardOrdinal`); otherwise the model is returned unchanged. Models with no usable output are returned unchanged.
#'
#' @param model An [OpenMx::mxModel()] that has been run.
#' @param runFun A function of one argument (the model) returning a run model, used for the single retry.
#' @return - The input model, or the retry result when the input status was 6.
xmu_retry_if_status6 <- function(model, runFun) {
	statusCode = tryCatch(model$output$status$code, error = function(e) NULL)
	if(isTRUE(!is.na(statusCode)) && statusCode == 6L){
		message("Status code 6 (non-zero gradient): retrying once with mxTryHardOrdinal")
		model = runFun(model)
	}
	return(model)
}

# xmu_twin_print_means(model, digits = digits, report = report)
xmu_twin_print_means <- function(model, digits = 3, report = c("markdown", "html")){
	report = match.arg(report)
	# get intercept, e.g. mean T1, T2
	interceptVals = model$top$intercept$values
	meanVals = interceptVals
	if(!is.null(interceptVals)){
		# means and betas
		caption = "Means and (raw) betas from model$top$intercept and model$top$meansBetas"
		b = model$top$meansBetas$values
		# e.g.
		# m1$top$meansBetas$values
		#                   ht
		# age    -0.0005409507
		# cohort -0.0045778153

		bNtraits = dim(b)[[2]]
		# force this to become a dataframe
		bVals = b[ ,1:bNtraits, drop = FALSE]
		nSib = dim(interceptVals)[[2]]/bNtraits
		if(nSib==2){
			widebVals = cbind(bVals, bVals)
		} else if(nSib==3){
			widebVals = cbind(bVals, bVals, bVals)
		}else{
			umx_msg("Polite note: email package maintainer as this number of means not expected")
		}
		meanVals = rbind(interceptVals, widebVals)
		# row.names(meanVals) = c("intercept", paste0("beta", 1:bNtraits))
		row.names(meanVals)[1] = "intercept"
	} else {
		meanVals = model$top$expMean$values
		if(!is.null(meanVals)){
			# expMeans
			caption = "Means (from model$top$expMean)"
			row.names(meanVals) = "intercept"
		} else if(!is.null(model$top$expMeanGm)){
			# SexLim: male and female means (DZO shares these by label; twin-2 cols repeat twin-1)
			selDVs = dimnames(model$top$Vm)[[1]]
			nVar = length(selDVs)
			meanVals = rbind(model$top$expMeanGm$values[1, 1:nVar], model$top$expMeanGf$values[1, 1:nVar])
			dimnames(meanVals) = list(c("male", "female"), selDVs)
			caption = "Means (model$top$expMeanGm and expMeanGf; DZO shares these means)"
		}else{
			# no means
		}
	}

	if(!is.null(meanVals)){
		umx_print(meanVals, digits = digits, caption = caption, report=report, append = TRUE, sortableDF = TRUE)
	}		
}


#' Print algebras from a umx model
#'
#' @description
#' `xmu_print_algebras` adds the results of algebras to a summary
#'
#' @details Non-user function called by [umxSummary()]
#'
#' @param model A umx model from which to print algebras.
#' @param digits rounding (default = 3)
#' @param verbose tell user if no algebras found
#' @return - nothing
#' @export
#' @family xmu internal not for end user
#' @seealso - [umxSummary()]
#' @examples
#' \dontrun{
#' library(mlbench)
#' data(BostonHousing2)
#' BostonHousing2$log_crim = log2(BostonHousing2$crim)
#' BostonHousing2$nox      = BostonHousing2$nox*100
#' m2 = umxRAM(data = BostonHousing2, "#crime_model
#' 	cmedv ~ log_crim + b1*nox; 
#' 	nox   ~ a1*rad + a2*log_crim
#'	i_1 := a1*b1
#'	i_2 := a2*b1"
#' )
#' m3 = mxRun(mxModel(m1, mxAlgebra(name= "rtwo", rbind(i_1, i_2))))
#' m3 = mxRun(mxModel(m3, mxAlgebra(name= "ctwo", cbind(i_1, i_2))))
#' xmu_print_algebras(m3)
#' }
xmu_print_algebras <- function(model, digits = 3, verbose = FALSE){
	# OpenMx algebras are just matrices of values, so just print what we find as a table if more than 1 cell?
	# umx_check_model(model)
	commaSep = paste0(umx_set_separator(silent = TRUE), " ")
	if (length(model@algebras) > 0){
		algNames = names(model@algebras)
		for(thisAlg in algNames){
			if (thisAlg == "impCov_sel_vech") {
				next # internal unique-elements extractor: no information beyond impCov_sel
			}
			# Pre-run algebras are 0x0 (dimnamed ones error on lookup): note honestly.
			b = tryCatch(mxEvalByName(thisAlg, model), error = function(e) NULL)
			if (thisAlg == "impCov_sel") {
				algHead = "Model-implied population covariance of the selection set (model$impCov_sel)"
			} else if (thisAlg == "popVar_sel") {
				algHead = "Model-implied population variance of the selection variable (model$popVar_sel)"
			} else {
				algHead = paste0("Algebra", omxQuotes(thisAlg))
			}
			if (is.null(b) || nrow(b) == 0 || ncol(b) == 0) {
				cat(algHead, ": not yet evaluated (run the model first)\n", sep = "")
			} else if(dim(b)[1] == 1 && dim(b)[2] == 1){
				# 1*1 algebra
				SE = tryCatch({
					mxSE(thisAlg, model, silent = TRUE, forceName = TRUE)
				}, error = function(e) {
					NA_real_
				})
				if (is.na(SE)) {
					cat(algHead, " = ", round(b, digits), "\n", sep = "")
				} else {
					p  = 2 * pnorm(abs(b/SE), lower.tail = FALSE)
					SEstring = paste0(round(b, digits), ", CI95[", round(b - (1.96 * SE), digits), commaSep, round(b + (1.96 * SE), digits), "]")
					cat(algHead, " = ", SEstring, ". p-value ", umx_APA_pval(p, addComparison = TRUE), "\n", sep = "")
				}
			}else{
				cat(algHead, ":\n", sep = "")
				umx_print(umx_round(b, 3))
			}
		}
	} else {
		if(verbose){
			message("No algebras")
		}
	}
}


# ===================================
# = DATA AND MODEL CHECKING HELPERS =
# ===================================

#' Check data to see if model needs means.
#'
#' @description
#' Check data to see if model needs means.
#'
#' @param data [OpenMx::mxData()] to check.
#' @param type of the data requested by the model.
#' @param allContinuousMethod How data will be processed if used for WLS.
#' @return - T/F
#' @export
#' @family xmu internal not for end user
#' @seealso - [xmu_make_mxData()]
#' @examples
#' xmu_check_needs_means(mtcars, type = "Auto")
#' xmu_check_needs_means(mtcars, type = "FIML")
#' # xmu_check_needs_means(mtcars, type = "cov")
#' # xmu_check_needs_means(mtcars, type = "cor")
#'
#' # TRUE - marginals means means
#' xmu_check_needs_means(mtcars, type = "WLS", allContinuousMethod= "marginals")
#' xmu_check_needs_means(mtcars, type = "ULS", allContinuousMethod= "marginals")
#' xmu_check_needs_means(mtcars, type = "DWLS", allContinuousMethod= "marginals")
#'
#' # ================================
#' # = Provided as an mxData object =
#' # ================================
#' tmp = mxData(mtcars, type="raw")
#' xmu_check_needs_means(tmp, type = "FIML") # TRUE
#' xmu_check_needs_means(tmp, type = "ULS", allContinuousMethod= "cumulants") #FALSE
#' # TRUE - means with marginals
#' xmu_check_needs_means(tmp, type = "WLS", allContinuousMethod= "marginals")
#' tmp = mxData(cov(mtcars), type="cov", numObs= 100)
#' # Should catch this can't be type FIML
#' xmu_check_needs_means(tmp) # FALSE
#' tmp = mxData(cov(mtcars), means = umx_means(mtcars), type="cov", numObs= 100)
#' xmu_check_needs_means(tmp) # TRUE
#'
#' # =======================
#' # = One var is a factor =
#' # =======================
#' tmp = mtcars
#' tmp$cyl = factor(tmp$cyl)
#' xmu_check_needs_means(tmp, allContinuousMethod= "cumulants") # TRUE
#' xmu_check_needs_means(tmp, allContinuousMethod= "marginals") # TRUE - always has means
xmu_check_needs_means <- function(data, type = c("Auto", "FIML", "cov", "cor", "WLS", "DWLS", "ULS"), allContinuousMethod = c("cumulants", "marginals")) {
	# Add means if data are raw and means not requested by user
	type = match.arg(type)
	allContinuousMethod = match.arg(allContinuousMethod)
	# data must be mxData
	
	if(inherits(data, "data.frame")){
		if(type %in% c("WLS", "DWLS", "ULS")){
			tmp =xmu_describe_data_WLS(data, allContinuousMethod = allContinuousMethod)
			return(tmp$hasMeans)
		}else if(type %in% c("cov", "cor")){
			warning("You passed in raw data, but requested type cov or cor. I can't tell yet if you will need means... make data into mxData first")
			return(FALSE)
		}else{
			# raw data needs means (can't tell if this would become cov with no means...)
			return(TRUE)
		}
	}else if(umx_is_MxData(data)){
		if(type %in% c('Auto', 'FIML') && (data$type == "raw")){
			return(TRUE)
			# Note, auto will be FIML not WLS
		}else if(type %in% c("WLS", "DWLS", "ULS")){
			if (xmu_is_legacy_acov_data(data)) {
				xmu_stop_legacy_acov("xmu_check_needs_means")
			}
			# Modern summary WLS via observedStats (type = "summary")
			if (!is.null(data$observedStats$useWeight) || !is.null(data$observedStats$asymCov) || !is.null(data$observedStats$cov)) {
				hasMeansSlot = !is.null(data$means) && length(data$means) > 0 && !all(is.na(data$means))
				hasMeansOs = !is.null(data$observedStats$means) && !all(is.na(data$observedStats$means))
				return(isTRUE(hasMeansSlot || hasMeansOs))
			}
			tmp = xmu_describe_data_WLS(data, allContinuousMethod = allContinuousMethod)
			return(tmp$hasMeans)
		}else if(is.na(data$means[[1]])){
			# cov data no means
			return(FALSE)		
		}else{
			# cov data with means
			return(TRUE)
		}
	}else if(is.character(data)){
		return(FALSE)		
	}else{
		stop("I don't know what to do with data of type ", omxQuotes(class(data)))
	}
}

#' Check the minimum variance in data frame
#'
#' @description
#' Check that each variable exceeds a minimum variance and all are on compatible scales. Let the user know what to do if not.
#' @param data the data frame to check
#' @param minVar Minimum allowed variance in variables before warning user variances differ too much.
#' @param maxVarRatio Maximum allowed ratio of variance in data before warning user variances differ too much.
#' @return None 
#' @export
#' @family xmu internal not for end user
#' @examples
#' data(twinData)
#' xmu_check_variance(twinData[, c("wt1", "ht1", "wt2", "ht2")])
#' twinData[,c("ht1", "ht2")]= twinData[,c("ht1", "ht2")] * 100
#' xmu_check_variance(twinData[, c("wt1", "ht1", "wt2", "ht2")])
xmu_check_variance <- function(data, minVar = umx_set_data_variance_check(silent=TRUE)$minVar, maxVarRatio = umx_set_data_variance_check(silent=TRUE)$maxVarRatio){
	# data = twinData[, c("wt1","ht1", "wt2", "ht2")]; minVar = .1
	varList = umx_var(data, format = "diag")
	varList = varList[!is.na(varList) & varList > 0]
	if(length(varList) < 1){
		return(invisible())
	}

	alreadyWarned = getOption("umx_last_variance_warnings")

	if(any(varList < minVar)){
		minMsg = paste0("Polite note: Variance of variable(s) ", omxQuotes(names(which(varList < minVar))), " is < ", minVar, ".\n",
			"You might want to express the variable in smaller units, e.g. multiply to use cm instead of metres.\n",
			"Alternatively umx_scale() for data already in long-format, or umx_scale_wide_twin_data for wide data might be useful.")
		if(!(minMsg %in% alreadyWarned)){
			options(umx_last_variance_warnings = c(alreadyWarned, minMsg))
			message(minMsg)
		}
	}

	if(length(varList) >= 2 && (max(varList)/min(varList) > maxVarRatio)){
		# At least 1 big difference in variance
		highVars = names(varList[varList > min(varList) * maxVarRatio])
		lowVars  = names(varList[varList < max(varList) / maxVarRatio])

		pairs = c()
		usedLow = c()
		for(h in highVars){
			hSuffix = sub("^.*([0-9]|_T[0-9])$", "\\1", h)
			matchedLow = NULL
			for(l in lowVars){
				if(!(l %in% usedLow)){
					lSuffix = sub("^.*([0-9]|_T[0-9])$", "\\1", l)
					if(hSuffix != h && lSuffix != l && hSuffix == lSuffix){
						matchedLow = l
						break
					}
				}
			}
			if(is.null(matchedLow)){
				unused = setdiff(lowVars, usedLow)
				if(length(unused) > 0){
					matchedLow = unused[1]
				} else {
					matchedLow = names(which.min(varList))
				}
			}
			usedLow = c(usedLow, matchedLow)
			pairs = c(pairs, paste0("'", h, "' var > ", maxVarRatio, " times that of '", matchedLow, "'"))
		}

		pairStr = paste(pairs, collapse = ", ")
		ratioMsg = paste0("Polite note: Variance of variables differ by more than ", maxVarRatio, "x:\n(",
			pairStr, ").\n",
			"Model fitting is easier when variables are on similar scales. For data already in long-format umx_scale(), or umx_scale_wide_twin_data for wide data might be useful.")

		currentWarned = getOption("umx_last_variance_warnings")
		if(!(ratioMsg %in% currentWarned)){
			options(umx_last_variance_warnings = c(currentWarned, ratioMsg))
			message(ratioMsg)
		}
	}
}




#' Drop rows with missing definition variables
#'
#' @description
#' Definition variables can't be missing. This function helps with that.
#'
#' @param data The dataframe to check for missing variables
#' @param selVars The variables to check for missingness
#' @param sep A sep if this is twin data and selVars are baseNames (default NULL)
#' @param dropMissingDef Whether to drop the rows, or just stop (TRUE)
#' @param hint info for message to user ("data")
#' @return - data with missing rows dropped
#' @export
#' @family xmu internal not for end user
#' @seealso - [complete.cases()]
#' @examples
#' tmp = mtcars; 
#' tmp[1,]; tmp[1, "wt"] = NA
#' tmp = xmu_data_missing(tmp, selVars = "wt", sep= NULL, dropMissingDef= TRUE, hint= "mtcars")
#' dim(mtcars)
#' dim(tmp)
#' 
#' \dontrun{
#' tmp = xmu_data_missing(tmp, selVars = "wt", sep= NULL, dropMissingDef= FALSE, hint= "mtcars")
#' }
xmu_data_missing <- function(data, selVars, sep= NULL, dropMissingDef = TRUE, hint= "data") {
	if(!is.null(sep)){
		selVars = tvars(selVars, sep)
	}
	umx_check_names(selVars, data)
	OK = complete.cases(data[, selVars])
	if(sum(!OK) == 0){
		return(data)
	}else{
		if(dropMissingDef){
			message(sum(!OK), " row(s) dropped from ", omxQuotes(hint), " due to missing definition variable(s)")
			return(data[OK, ])
		} else {
			stop(sum(!OK), " rows of ", omxQuotes(hint), " have NA definition variables. Set dropMissingDef = TRUE, or remove these yourself with
", hint, "[complete.cases(", hint, "[,selVars]),]")
		}
	}
}



# OpenMx residual dimnames for WLS V (same order as omxNameWLS_V / xmu_gsem_vech_names).
xmu_openmx_residual_names <- function(traitNames) {
	xmu_gsem_vech_names(traitNames)
}

# Wrapper for OpenMx omxNameWLS_V when exported (GenomicMx); else local fallback.
# Generates native OpenMx WLS compliant names (var_X, poly_Y_X) instead of legacy GenomicSEM pair names.
xmu_gsem_vech_names <- function(traitNames) {
	nameWlsV = get0("omxNameWLS_V", envir = asNamespace("OpenMx"), inherits = FALSE, ifnotfound = NULL)
	if (is.function(nameWlsV)) {
		return(nameWlsV(traitNames))
	}
	# Fallback for pre-genomicSEM OpenMx
	k <- length(traitNames)
	pairs <- character(0)
	if (k >= 1) {
		for (j in seq_len(k)) {
			for (i in j:k) {
				if (i == j) pairs <- c(pairs, paste0("var_", traitNames[i]))
				else pairs <- c(pairs, paste0("poly_", traitNames[i], "_", traitNames[j]))
			}
		}
	}
	pairs
}


# Hard refusal of OpenMx legacy WLS data API (removed forever; modern route only).
xmu_stop_legacy_acov <- function(where = "umx") {
	stop(
		where, " does not support the removed OpenMx WLS data interface ",
		"(type='acov' / type='none' / MxDataLegacyWLS / observedStats$acov|$fullWeight).\n",
		"  That interface historically swapped names (acov meant useWeight; fullWeight meant asymCov).\n",
		"  Use either:\n",
		"    (1) raw data + type = 'WLS'|'DWLS'|'ULS' in umxRAM / twin models, or\n",
		"    (2) mxData(numObs = N, type = 'summary',\n",
		"              observedStats = list(cov = S, useWeight = W, asymCov = V))\n",
		"  For genomic SEM see ?umxGSEM. For OpenMx summary WLS see ?mxData / ?mxFitFunctionWLS.",
		call. = FALSE
	)
}

xmu_is_legacy_acov_data <- function(data) {
	if (is.null(data)) {
		return(FALSE)
	}
	# Detect even if umx_is_MxData() no longer treats LegacyWLS as supported mxData
	if (inherits(data, "MxDataLegacyWLS")) {
		return(TRUE)
	}
	tp = tryCatch({
		if (isS4(data) && .hasSlot(data, "type")) data@type else data$type
	}, error = function(e) NULL)
	if (identical(tp, "acov") || identical(tp, "none")) {
		return(TRUE)
	}
	os = tryCatch({
		if (isS4(data) && .hasSlot(data, "observedStats")) data@observedStats else data$observedStats
	}, error = function(e) NULL)
	if (!is.null(os) && (!is.null(os$acov) || !is.null(os$fullWeight))) {
		return(TRUE)
	}
	FALSE
}

# Subset modern observedStats cov / useWeight / asymCov to selected manifests

#' Upgrade a dataframe to an mxData type.
#'
#' @description
#' `xmu_make_mxData` is an internal function to upgrade a dataframe to `mxData`. It can also drop variables and rows
#' from the dataframe.
#' The most common use will be to give it a dataframe, and get back an `mxData` object of type raw, cov, cor (WLS is just raw).
#'
#' @param data A [data.frame()] or [OpenMx::mxData()]
#' @param type What data type is wanted out c("Auto", "FIML", "cov", "cor", 'WLS', 'DWLS', 'ULS')
#' @param manifests If set, only these variables will be retained.
#' @param weight Passes weight values to mxData
#' @param numObs Only needed if you pass in a cov/cor matrix wanting this to be upgraded to mxData
#' @param fullCovs Covariate names if any (NULL = none) These are checked by `dropMissingDef`
#' @param dropMissingDef Whether to automatically drop missing def var rows for the user (default = TRUE). You get a polite note.
#' @param verbose If verbose, report on columns kept and dropped (default FALSE)
#' @param use When type = cov or cor, should this drop NAs? (use = "pairwise.complete.obs" by default, with a polite note)
#' @return - [OpenMx::mxData()]
#' @export
#' @family xmu internal not for end user
#' @examples
#' # =========================
#' # = Continuous ML example =
#' # =========================
#' data(mtcars)
#' tmp = xmu_make_mxData(data= mtcars, type = "Auto"); # class(tmp); # "MxDataStatic"
#' # names(tmp$observed) # "mpg"  "cyl"  "disp"
#' manVars = c("mpg", "cyl", "disp")
#' tmp = xmu_make_mxData(data= mtcars, type = "Auto", manifests = manVars); 
#' tmp$type == "raw" # TRUE
#'
#' # ==============================
#' # = All continuous WLS example =
#' # ==============================
#' tmp = xmu_make_mxData(data= mtcars, type = "WLS" , manifests = manVars, verbose= TRUE)
#' tmp$type == "raw" # TRUE (WLS is triggered by the fit function, not the data type)
#'
#' # ============================
#' # = Missing data WLS example =
#' # ============================
#' tmp = mtcars; tmp[1, "mpg"] = NA # add NA
#' tmp = xmu_make_mxData(data= tmp, type = "WLS", manifests = manVars, verbose= TRUE)
#'
#' \dontrun{
#' # ==========================
#' # = already mxData example =
#' # ==========================
#' m1 = umxRAM("auto", data = mxData(mtcars, type = "raw"),
#'	umxPath(var= "wt"),
#'	umxPath(mean=  "wt")
#' )
#' 
#' }
#'
#' # ========================
#' # = Cov and cor examples =
#' # ========================
#' tmp = xmu_make_mxData(data= mtcars, type = "cov", manifests = c("mpg", "cyl"))
#' tmp = xmu_make_mxData(data= mtcars, type = "cor", manifests = c("mpg", "cyl"))
#' tmp = xmu_make_mxData(data= cov(mtcars[, c("mpg", "cyl")]), 
#'         type = "cov", manifests = c("mpg", "cyl"), numObs=200)
#' 
#' # mxData input examples
#' tmp = mxData(cov(mtcars[, c("mpg", "cyl")]), type = "cov", numObs= 100)
#' xmu_make_mxData(data= tmp, type = "cor", manifests = c("mpg", "cyl")) # consume mxData
#' xmu_make_mxData(data= tmp, type = "cor", manifests = c("mpg"))        # trim existing mxData
#' xmu_make_mxData(data= tmp, type = "cor") # no manifests specified (use all)
#' xmu_make_mxData(data= tmp, manifests = c("mpg", "cyl")) # auto
#'
#' # =======================
#' # = Pass string through =
#' # =======================
#' xmu_make_mxData(data= c("a", "b", "c"), type = "Auto")
#' 
xmu_make_mxData <- function(data= NULL, type = c("Auto", "FIML", "cov", "cor", 'WLS', 'DWLS', 'ULS'), manifests = NULL, numObs = NULL, weight = NULL, fullCovs = NULL, dropMissingDef = TRUE, verbose = FALSE, use = "pairwise.complete.obs") {
	type = match.arg(type)
	if(is.null(data)){
		message("You must set data: either data = data.frame or data = mxData(yourData, type = 'raw|cov)', ...) or at least a list of variable names if using umxRAM in sketch mode)")
		stop("Did you perhaps just include the data among other functions instead of via data = ?")
	}else if(class(data)[[1]] == "character"){
		# Pass strings through
		return(data)
	}
	# Refuse removed OpenMx WLS data API before any name/column helpers touch it
	if (xmu_is_legacy_acov_data(data)) {
		xmu_stop_legacy_acov("xmu_make_mxData")
	}
	# Modern summary WLS needs fork OpenMx; fail early with install hint (not type='none' fallback)
	dataTypeEarly = tryCatch({
		if (isS4(data) && .hasSlot(data, "type")) data@type else data$type
	}, error = function(e) NULL)
	if (identical(dataTypeEarly, "summary")) {
		xmu_require_summary_mxData("xmu_make_mxData (type = 'summary')")
	}

	if(is.null(manifests)){
		# Manifests not specified: retain all except illegal variables
		manifests = umx_names(data)
		if("one" %in% manifests){
			warning("You have a data column called 'one' which is illegal (it's the code used for setting means). I'll drop it!")
			manifests = manifests[!manifests %in% c("one")]
			unusedManifests = "one"
			dropColumns = TRUE
		}else{
			unusedManifests = c()
			dropColumns = FALSE
		}
		namesNeeded = manifests
	}else{
		# Manifests specified: mark all others as un-used
		# remove duplicates (e.g. caused by var in manifests and definition vars lists
		namesNeeded = unique(c(manifests, fullCovs))
		umx_check_names(namesNeeded= namesNeeded, data= data)
		unusedManifests = setdiff(umx_names(data), namesNeeded)
		dropColumns = TRUE
	}

	if (inherits(data, "data.frame")) {
		# check variance, excluding covariates
		xmu_check_variance(data[, setdiff(namesNeeded, fullCovs), drop = FALSE])

		if(dropColumns){
			# Trim down the data to include only the requested columns 
     if (!is.null(weight)) namesNeeded = append(namesNeeded, weight)
      data = data[, namesNeeded, drop = FALSE]
 
		}
		if(!is.null(fullCovs)){
			# drop rows with missing def vars or stop
			data = xmu_data_missing(data, selVars = fullCovs, dropMissingDef = dropMissingDef)
		}
		
		# Upgrade data.frame to mxData of desired type
		if(type %in% c("Auto", "FIML")){
      if (!is.null(weight)) {
        data = mxData(observed = data, type = "raw", weight = weight)
      } else {
        data = mxData(observed = data, type = "raw")
      }
		}else if(type == "cov"){
			# TODO xmu_make_mxData: could refuse to do this, as we don't know how to handle missingness...
			if(use %in% c("everything", "all.obs") && anyNA(data)){
				message("Polite note: there were some NAs in your data: these rows dropped in making cov matrix")
			}
			data = mxData(observed = cov(data, use = use), type = type, numObs = nrow(data))
		}else if(type == "cor"){
			# TODO xmu_make_mxData: could refuse to do this, as we don't know how to handle missingness...
			if(use %in% c("everything", "all.obs") && anyNA(data)){
				message("Polite note: there were some NAs in your data: these rows dropped in making cor matrix")
			}
			data = mxData(observed = umxHetCor(data, use = use), type = type, numObs = nrow(data))
		} else if(type %in% c('WLS', 'DWLS', 'ULS')){
			if(any(umx_is_ordered(data))){
				# At least one non-continuous variable
			} else if(anyNA(data)){
				# All continuous and, some NA
				# message("Polite note from xmu_make_mxData: Missing data can't be handled in continuous-variable WLS.\n You might want to remove rows with missing values")
				# oldRows = nrow(data)
				# data = na.omit(data)
				# message("polite note from xmu_make_mxData: Missing data can't be handled in continuous-variable WLS.\n You might want to remove ", (nrow(data) - oldRows), " rows with missing values")
			}
			data = mxData(observed = data, type = "raw")
		}else{
			stop("I don't know how to create data of type ", omxQuotes(type))
		}
	}else if(xmu_is_legacy_acov_data(data)){
		xmu_stop_legacy_acov("xmu_make_mxData")
	}else if(umx_is_MxData(data)){
		# Already a supported mxData (raw/cov/cor/modern observedStats)
		if(dropColumns){
			if(data$type %in% c("cov", "cor")){
				# Trim down the data to include only the requested columns				
				data$observed = umx_reorder(data$observed, namesNeeded)
			} else if (data$type == "raw"){
				xmu_check_variance(data$observed[, setdiff(namesNeeded, fullCovs), drop = FALSE])
				# Trim down the data to include only the requested columns 
				data$observed = data$observed[, namesNeeded, drop = FALSE]
			} else if (identical(data$type, "summary") || (!is.null(data$observedStats) && length(data$observedStats) > 0)) {
				# Modern summary WLS: observedStats list(cov, useWeight, asymCov)
				xmu_require_summary_mxData("xmu_make_mxData (summary observedStats)")
				data = xmu_subset_modern_wls_observedStats(data, namesNeeded)
			}
			if(!is.null(fullCovs)){
				# drop rows with missing def vars or stop
				data$observed = xmu_data_missing(data$observed, selVars = fullCovs, dropMissingDef = dropMissingDef)
			}
		}
	}else if(class(data)[[1]] == "matrix"){
		if(is.null(numObs)){
			stop("You gave me a cov matrix. umx needs the numObs for this.\nNote easiest and least error-prone method is
for you to pass in raw data, or an mxData, e.g.:\ndata = mxData(yourCov, type= 'cov', numObs= 100) # (or whatever your N is)")
		} else {
			umx_check(is.null(fullCovs), "stop", "covariates make no sense for summary data")
			# Drop unused variables from matrix
			data = mxData(umx_reorder(data, manifests), type= type, numObs= numObs)
		}
	}else{
		stop("I was expecting a data.frame, mxData or cov matrix.\nYou gave me a ", omxQuotes(class(data)))	
	}
	if(verbose){
		msg_str = ""
		if(length(unusedManifests) > 0){
			if(length(unusedManifests) > 10){
				varList = paste0("First 10 were: ", paste(unusedManifests[1:10], collapse = ", "))
				msg_str = paste0(length(unusedManifests), " unused variables (", varList)
			} else if(length(unusedManifests) > 1){
				varList = paste(unusedManifests, collapse = ", ")
				msg_str = paste0(length(unusedManifests), " unused variables (", varList)
			} else {
				varList = unusedManifests
				msg_str = paste0(length(unusedManifests), " unused variable (", varList)
			}
		}
		
		message("ManifestVars set to: ", paste(manifests, collapse = ", "), ". ", msg_str)
	}
	return(data)
}

# ==========================
# = Model building helpers =
# ==========================

#' Find name for model
#'
#' @description
#' Use name if provided. If first line contains a #, uses this line as name. Else use default.
#'
#' @param lavaanString A model string, possibly with # model name on line 1.
#' @param name A desired model name (optional).
#' @param default A default name if nothing else found.
#' @return - A name string
#' @export
#' @family xmu internal not for end user
#' @seealso - [umxRAM()]
#' @references <https://github.com/tbates/umx>, <https://tbates.github.io>
#' @examples
#' "m1" == xmu_name_from_lavaan_str("x~~x")
#' "bob" == xmu_name_from_lavaan_str(name = "bob")
#' "my_model" == xmu_name_from_lavaan_str("# my model")
#'
xmu_name_from_lavaan_str <- function(lavaanString = NULL, name = NA, default = "m1") {
	# Assume `name` should be used if !is.null(name)
	if(is.na(name)){
		# If first line begins with '#', assume user wants it to be a name for the model
		line1 = strsplit(lavaanString, split="\\n", perl = TRUE)[[1]][1]
		if(grepl(x = line1, pattern = "#")){
			# line1 = "## my model ##"
			pat = "\\h*#+\\h*([^\\n#;]+).*" # remove leading #, trim
			name = gsub(x = line1, pattern = pat, replacement = "\\1", perl = TRUE);
			name = trimws(name)
			# Replace white space with  "_"
			name = gsub("(\\h+)", "_", name, perl = TRUE)
			# Delete illegal characters
			name = as.character(mxMakeNames(name))
		}else{
			# No name given in name or comment: use a default name
			name = default
		}
	}else{
		name = name
	}
	return(name)
}

#' Just a helper to cope with deprecated suffix lying around.
#'
#' @description
#' Returns either suffix or sep, with a deprecation warning if suffix is set.
#'
#' @param sep The separator (if suffix != 'deprecated', then this is returned).
#' @param suffix The suffix, defaults to 'deprecated'.
#' @return - sep
#' @export
#' @family xmu internal not for end user
#' @examples
#' xmu_set_sep_from_suffix(sep = "_T", suffix = "deprecated")
xmu_set_sep_from_suffix <- function(sep, suffix) {
	if (suffix != "deprecated"){
		warning("Just a message, but please use 'sep = ' instead of 'suffix = '. suffix will stop working in 2019")
		return(suffix)
	}else{
		return(sep)		
	}
}

#' Check basic aspects of input for twin models.
#'
#' @description
#' Check that DVs are in the data, that the data have rows, set the optimizer if requested.
#'
#' @param selDVs Variables used in the data.
#' @param dzData The DZ twin data.
#' @param mzData The MZ twin data.
#' @param sep Separator between base-name and numeric suffix when creating variable names, e.g. "_T"
#' @param nSib How many people per family? (Default = 2).
#' @param numObsMZ set if data are not raw.
#' @param numObsDZ set if data are not raw.
#' @param enforceSep Whether to require sep to be set, or just warn if it is not (Default = TRUE: enforce).
#' @param optimizer Set by name (if you want to change it).
#' @return None
#' @export
#' @family xmu internal not for end user
#' @references <https://github.com/tbates/umx>, <https://tbates.github.io>
#' @examples
#' library(umx)
#' data(twinData)
#' mzData = subset(twinData, zygosity == "MZFF")
#' dzData = subset(twinData, zygosity == "MZFF")
#' xmu_twin_check(selDVs = c("wt", "ht"), dzData = dzData, mzData = mzData, 
#' 	sep = "", enforceSep = TRUE)
#' xmu_twin_check(selDVs = c("wt", "ht"), dzData = dzData, mzData = mzData, 
#' 	sep = "", enforceSep = FALSE)
#' xmu_twin_check(selDVs = c("wt", "ht"), dzData = dzData, mzData = mzData, 
#' 	sep = "", enforceSep = TRUE, nSib = 2, optimizer = NULL)
#' 
#' \dontrun{
#' # TODO xmu_twin_check: move to a test file:
#' # 1. stop on no rows
#' xmu_twin_check("Generativity", twinData[NULL,], twinData[NULL,], sep="_T")
#' # Error in xmu_twin_check("Generativity", twinData[NULL, ], twinData[NULL,  : 
#' #   Your DZ dataset has no rows!
#' 
#' # 2. Stop on a NULL sep  = NULL IFF enforceSep = TRUE
#' xmu_twin_check(selDVs = c("wt", "ht"), dzData = dzData, mzData = mzData, enforceSep = TRUE)
#' # 3. stop on a factor with sep = NULL
#' }
xmu_twin_check <- function(selDVs, dzData = dzData, mzData = mzData, sep = NULL, enforceSep = TRUE, nSib = 2, numObsMZ = NULL, numObsDZ = NULL, optimizer = NULL) {
	if(umx_is_MxData(mzData)){
		mzData = mzData$observed
		dzData = dzData$observed
	}
	# 1. Check data has rows
	if(nrow(dzData) == 0){ stop("Your DZ dataset has no rows!") }
	if(nrow(mzData) == 0){ stop("Your MZ dataset has no rows!") }
	
	# 2. handle sep
	if(is.null(sep)){
		if(enforceSep){
			message("Please use sep. e.g. sep = '_T'. Set `selDVs` to the base variable names, and I will create the full variable names from that.")
			# compute a guess as to what would be needed
			# Strip the numbers off the ends of names
			namez(selDVs, "(_.)[0-9]$", replacement = "")
			nodigits = namez(selDVs, "[0-9]$", replacement = "")
			nodigits = unique(nodigits)
			if(length(namez(selDVs, "(_.)[0-9]$")) == 0){
				# no _ probably empty sep
				stop("In your case (I'm guessing) say: selDVs = c(", omxQuotes(nodigits), "), sep = '' ")
			} else {
				sepGuess = unique(namez(selDVs, ".*(_.*)[0-9]$", replacement="\\1"))
				stop("In your case (I'm guessing) say: selDVs = c(", omxQuotes(nodigits), "), sep = ", omxQuotes(sepGuess), " ")
			}
		} else {
			selVars = selDVs
			# Assume names are already expanded
		}
	} else if(length(sep) != 1){
		stop("sep should be just one word, like '_T'. I will add 1 and 2 afterwards... \n",
		"i.e., set selDVs to 'obese', sep to '_T' and I look for 'obese_T1' and 'obese_T2' in the data...\n",
		"PS: variables have to end in 1 or 2, i.e  'example_T1' and 'example_T2'")
	}else{
		# 3. expand variable names
		selVars = umx_paste_names(selDVs, sep = sep, suffixes = 1:nSib)
	}

	# 4. Check all names in the data
	umx_check_names(selVars, mzData)
	umx_check_names(selVars, dzData)

	# 6. Look for name conflicts
	badNames = umx_grep(selVars, grepString = "^[ACDEacde][0-9]*$")
	if(!identical(character(0), badNames)){
		stop("The data contain variables that look like parts of the a, c, e model, i.e., a1 is illegal.\n",
		"BadNames included: ", omxQuotes(badNames) )
	}
	dataType = umx_is_cov(dzData, boolean = FALSE)
	if(dataType == "raw"){
		if(!all(is.null(c(numObsMZ, numObsDZ)))){
			stop("You should not be setting numObsMZ or numObsDZ with ", omxQuotes(dataType), " data...")
		}
	# 5. Check data are legal
		if(!umx_is_class(mzData[, selVars], classes = c("integer", "double", "numeric", "factor", "ordered"), all = TRUE)) {
			bad = selVars[!umx_is_class(mzData[, selVars], classes = c("integer", "double", "numeric","factor", "ordered"), all = FALSE)]

			message("Variables must be integer, numeric or (usually ordered) factor. The following are not: ", omxQuotes(bad))
			message("First bad class found was: ", omxQuotes(class(mzData[, bad[1] ])) )
			stop()
			
		}
		# Drop unused columns from mzData and dzData
		mzData = mzData[, selVars]
		dzData = dzData[, selVars]
		isFactor = umx_is_ordered(mzData[, selVars])                      # T/F list of factor columns
		isOrd    = umx_is_ordered(mzData[, selVars], ordinal.only = TRUE) # T/F list of ordinal (excluding binary)
		isBin    = umx_is_ordered(mzData[, selVars], binary.only  = TRUE) # T/F list of binary columns
		nFactors = sum(isFactor)
		nOrdVars = sum(isOrd) # total number of ordinal columns
		nBinVars = sum(isBin) # total number of binary columns

		factorVarNames = names(mzData)[isFactor]
		ordVarNames    = names(mzData)[isOrd]
		binVarNames    = names(mzData)[isBin]
		contVarNames   = names(mzData)[!isFactor]
	} else {
		# Summary data
		isFactor = isOrd    = isBin    = c()
		nFactors = nOrdVars = nBinVars = 0
		factorVarNames = ordVarNames = binVarNames = contVarNames = c()
	}
	
	if(nFactors > 0 & is.null(sep)){
		stop("Please set 'sep'. e.g.: sep = '_T' \n",
		"Why: Your data include ordinal or binary variables.\n
		Building this model, I need to know which variables are for twin 1 and which for twin2.\n",
		"The way I do this is enforcing some naming rules. For example, if you have 2 variables:\n",
		" obesity and depression called: 'obesity_T1', 'dep_T1', 'obesity_T2' and 'dep_T2', you should call umxACE with:\n",
		"selDVs = c('obesity','dep'), sep = '_T' \n",
		"sep is just one word, appearing in all variables (e.g. '_T').\n",
		"This is assumed to be followed by '1' '2' etc...")
	}
	
	# Finally, set optimizer if we get to here
	if(!is.null(optimizer)){
		umx_set_optimizer(optimizer)
	}
}

#' xmu_check_levels_identical
#'
#' Just checks that the factor levels for twins 1 and 2 are the same
#'
#' @param df data.frame containing the data
#' @param selDVs base names of variables (without suffixes)
#' @param sep text-constant separating base variable names the twin index (1:2)
#' @param action if unequal levels found:  c("stop", "ignore")
#' @return None 
#' @export
#' @family xmu internal not for end user
#' @examples
#' require(umx)
#' data(twinData)
#' baseNames = c("bmi")
#' selDVs = umx_paste_names(baseNames, "", 1:2)
#' tmp = twinData[, selDVs]
#' tmp$bmi1[tmp$bmi1 <= 22] = 22
#' tmp$bmi2[tmp$bmi2 <= 22] = 22
#' xmu_check_levels_identical(umxFactor(tmp, sep = ""), selDVs = baseNames, sep = "")
#' \dontrun{
#' xmu_check_levels_identical(umxFactor(tmp), selDVs = baseNames, sep = "")
#' }
xmu_check_levels_identical <- function(df, selDVs, sep, action = c("stop", "ignore")){
	n = umx_explode_twin_names(df, sep)
	baseNames   = n$baseNames
	sep         = n$sep
	twinIndexes = n$twinIndexes
	selVars     = umx_paste_names(selDVs, sep = sep, suffixes = twinIndexes)
	umx_check_names(selVars, data = df, die = TRUE)
	nSib = length(twinIndexes)
	if(nSib != 2){
		stop("Sorry, Ask tim to implement handling more than two sibs")
	}
	allIdentical = TRUE
	for (thisVar in selDVs) {
		a = levels(df[,paste0(thisVar, sep, twinIndexes[1])])
		b = levels(df[,paste0(thisVar, sep, twinIndexes[2])])
		if(!identical(a, b)){
			if(action =="stop"){
				allIdentical = FALSE
				stop("levels of ", thisVar, " not identical for twin 1 and twin 2")
			} else {
				# alt.expr
			}
		}
	}
	return(allIdentical)
}



#' xmuLabel_MATRIX_Model (not a user function)
#'
#' This function will label all the free parameters in a (non-RAM) OpenMx [OpenMx::mxModel()]
#' nb: We don't assume what each matrix is for. Instead, the function just sticks labels like "a_r1c1" into each cell
#' i.e., matrix-name + _ + r + rowNumber + c + colNumber
#' 
#' Model developers should just call [xmuLabel()]
#' 
#'
#' @param model a matrix-style mxModel to label
#' @param suffix a string to append to each label
#' @param verbose how much feedback to give
#' @return - The labeled [OpenMx::mxModel()]
#' @family xmu internal not for end user
#' @export
#' @examples
#' require(umx)
#' data(demoOneFactor)
#' m2 <- mxModel("label_ex",
#' 	mxMatrix("Full", 5, 1, values = 0.2, free = TRUE, name = "A"), 
#' 	mxMatrix("Symm", 1, 1, values = 1.0, free = FALSE, name = "L"), 
#' 	mxMatrix("Diag", 5, 5, values = 1.0, free = TRUE, name = "U"), 
#' 	mxAlgebra(A %*% L %*% t(A) + U, name = "R"), 
#' 	mxExpectationNormal("R", dimnames = names(demoOneFactor)),
#' 	mxFitFunctionML(),
#' 	mxData(cov(demoOneFactor), type = "cov", numObs=500)
#' )
#' m3 = umx:::xmuLabel_MATRIX_Model(m2)
#' m4 = umx:::xmuLabel_MATRIX_Model(m2, suffix = "male")
#' # explore these with omxGetParameters(m4)
xmuLabel_MATRIX_Model <- function(model, suffix = "", verbose = TRUE) {
	if(!umx_is_MxModel(model) ){
		stop("xmuLabel_MATRIX_Model needs model as input")
	}
	if (umx_is_RAM(model)) {
		stop("xmuLabel_MATRIX_Model shouldn't be seeing RAM Models")
	}
	model = xmuPropagateLabels(model, suffix = "", verbose = verbose)
	return(model)
}

#' xmuLabel_RAM_Model (not a user function)
#'
#' This function will label all the free parameters in a RAM [OpenMx::mxModel()]
#' 
#' Model developers should just call [xmuLabel()]
#'
#' @param model a RAM mxModel to label
#' @param suffix a string to append to each label
#' @param labelFixedCells Whether to labelFixedCells (Default TRUE)
#' @param overRideExisting Whether to overRideExisting (Default FALSE)
#' @param verbose how much feedback to give
#' @param name Add optional name parameter to rename returned model (default = leave it along)
#' @return - The labeled [OpenMx::mxModel()]
#' @family xmu internal not for end user
#' @export
#' @examples
#' require(umx); data(demoOneFactor)
#' # raw but no means
#' m1 <- mxModel("label_ex", mxData(demoOneFactor, type = "raw"), type="RAM",
#' 	manifestVars = "x1", latentVars= "G",
#' 	umxPath("G", to = "x1"),
#' 	umxPath(var = "x1"),
#' 	umxPath(var = "G", fixedAt = 1)
#' )
#' xmuLabel_RAM_Model(m1)
#'
xmuLabel_RAM_Model <- function(model, suffix = "", labelFixedCells = TRUE, overRideExisting = FALSE, verbose = FALSE, name = NULL) {
	if (!umx_is_RAM(model) || length(model$submodels) > 0) {
		stop("'model' must be an OpenMx RAM Model")
	}
	freeA  = model$A$free
	namesA = dimnames(freeA)[[1]]

	freeS  = model$S$free
	namesS = dimnames(freeS)[[1]]

	# =========================
	# = Add asymmetric labels =
	# =========================
	theseNames = namesA
	for(fromCol in seq_along(theseNames)) {
		for(toRow in seq_along(theseNames)) {
			if(labelFixedCells | freeA[toRow, fromCol]){
			   thisLabel = paste0(theseNames[fromCol], "_to_", theseNames[toRow], suffix)			 	
			   if(model@matrices$A@.condenseSlots){
				   if(overRideExisting | is.na(model$A$labels[toRow,fromCol])){
					   model$A$labels[toRow,fromCol] = thisLabel
				   }
			   } else {
				   # safe to hammer it direct
				   if(overRideExisting | is.na(model@matrices$A@labels[toRow,fromCol])){
					   model@matrices$A@labels[toRow,fromCol] = thisLabel
				   }
			   }
		   }
	   }
	}

	# =========================
	# = Add Symmetric labels =
	# =========================
	# Bivariate names are sorted alphabetically, makes it unambiguous...
	theseNames = namesS
	for(fromCol in seq_along(theseNames)) {
		for(toRow in seq_along(theseNames)) {
			if(labelFixedCells | freeS[toRow, fromCol]) {
				orderedNames = sort(c(theseNames[fromCol], theseNames[toRow]))
				thisLabel = paste0(orderedNames[1], "_with_", orderedNames[2], suffix)
				if(model@matrices$S@.condenseSlots){
					if(overRideExisting | is.na(model$S$labels[toRow,fromCol])){
						model$S$labels[toRow,fromCol] = thisLabel
					}
				} else {
					# safe to hammer it direct
					if(overRideExisting | is.na(model@matrices$S@labels[toRow,fromCol])){
						model@matrices$S@labels[toRow,fromCol] = thisLabel
					}
			   }
			}
		}
	}
	if(model@matrices$S@.condenseSlots){
		model$S$labels[lower.tri(model$S$labels)] = t(model$S$labels[upper.tri(t(model$S$labels))])
		toGet = model$S$labels
		transpose_toGet = t(toGet)
		model$S$labels[lower.tri(toGet)] = transpose_toGet[lower.tri(transpose_toGet)]
	}else{
		model@matrices$S@labels[lower.tri(model@matrices$S@labels)] = t(model@matrices$S@labels[upper.tri(t(model@matrices$S@labels))])		
		toGet = model@matrices$S@labels
		transpose_toGet = t(toGet)
		model@matrices$S@labels[lower.tri(toGet)] = transpose_toGet[lower.tri(transpose_toGet)]
	}

	# ==================================
	# = Add selection labels if needed =
	# ==================================
	# Selection (arrows=0) params live in selectionVector, outside A/S/M.
	# Label sel_<var> (self-pair, matches umxRAM selection=) or
	# sel_<A>_<B> (cross-pair, alphabetical like S labels). Same pair in
	# more than one step gets _s<step> so steps never silently equate.
	if (!is.null(model$selectionVector) && !is.null(model$expectation$selectionPlan) && nrow(model$expectation$selectionPlan) > 0) {
		selPlan = model$expectation$selectionPlan
		pairDup = duplicated(selPlan[, c("from", "to")]) | duplicated(selPlan[, c("from", "to")], fromLast = TRUE)
		newLabels = character(nrow(selPlan))
		for (rx in seq_len(nrow(selPlan))) {
			orderedNames = sort(c(selPlan$from[rx], selPlan$to[rx]))
			if (orderedNames[1] == orderedNames[2]) {
				thisLabel = paste0("sel_", orderedNames[1])
			} else {
				thisLabel = paste0("sel_", orderedNames[1], "_", orderedNames[2])
			}
			if (pairDup[rx]) {
				thisLabel = paste0(thisLabel, "_s", selPlan$step[rx])
			}
			newLabels[rx] = paste0(thisLabel, suffix)
		}
		curLabels = model$selectionVector$labels[, 1]
		doLabel = labelFixedCells | model$selectionVector$free[, 1]
		update = doLabel & (overRideExisting | is.na(curLabels))
		curLabels[update] = newLabels[update]
		model$selectionVector$labels[, 1] = curLabels
	}

	# ==============================
	# = Add means labels if needed =
	# ==============================

	if(!is.null(model$M)){
		if(model@matrices$M@.condenseSlots){
			meanLabels = paste0("one_to_", colnames(model$M$values), suffix)
			if(overRideExisting){
				model$M$labels[] = meanLabels
		 	}else{
				model$M$labels[is.na(model$M$labels)] = meanLabels[is.na(model$M$labels)]
		 	}
		}else{
			meanLabels = paste0("one_to_", colnames(model@matrices$M@values), suffix)
			if(overRideExisting){
				model@matrices$M@labels[] = meanLabels
		 	}else{
				model@matrices$M@labels[is.na(model@matrices$M@labels)] = meanLabels[is.na(model@matrices$M@labels)]
		 	}
		}
	}
	if(!is.null(name)){
		model = mxModel(model, name= name)
	}
	return(model)
}

#' Internal function to help building simplex models
#'
#' @description
#' internal function to help building simplex models is a function which 
# Sets the bottom corner free in a matrix, e.g. labels:
# FALSE, FALSE, FALSE, FALSE,
# TRUE , FALSE, FALSE, FALSE,
# FALSE, TRUE , FALSE, FALSE,
# FALSE, FALSE, TRUE , FALSE
# Values
# 0 , 0, 0, 0,
# .9, 0, 0, 0,
# 0 ,.9, 0, 0,
# 0 , 0,.9, 0
#'
#' @param x size of matrix, or an [umxMatrix()] of which to free the bottom triangle.
#' @param start a default start value for the freed items.
#' @return - [umxMatrix()]
#' @export
#' @family xmu internal not for end user
#' @seealso - [umxMatrix()]
#' @examples
#' x = umxMatrix('test', 'Full', nrow = 4, ncol = 4)
#' xmu_simplex_corner(x, start = .9)
#' # See how we have a diag free, but offset 1-down?
#' umx_print( xmu_simplex_corner(x, start = .9)$values, zero=".")
xmu_simplex_corner <- function(x, start = .9) {
	if(!umx_is_MxMatrix(x)){
		x = umxMatrix('test', 'Full', nrow = x, ncol = x)
	}
	nVar = dim(x)[1]
	if(length(start)==1){
		start = rep(start, nVar - 1)
	}
	start = c(NA, start)
	nVar_minus1 = nVar-1
	for(thisRow in 2:nVar) {
		x$free[thisRow, (thisRow-1)] = TRUE
		x$values[thisRow, (thisRow-1)] = start[thisRow]
	}
	return(x)
}

#' xmuLabel_Matrix (not a user function)
#'
#' This function will label all the free parameters in an [OpenMx::mxMatrix()]
#' 
#' Model developers should just call [xmuLabel()]
#'
#' Purpose: label the cells of an mxMatrix
#' Detail: Defaults to the handy "name_r1c1" where name is the matrix name, and r1c1 = row 1 col 1.
#' Use case: You should not use this: call xmuLabel
#' umx:::xmuLabel_Matrix(mxMatrix("Lower", 3, 3, values = 1, name = "a", byrow = TRUE), jiggle = .05, boundDiag = NA);
#' umx:::xmuLabel_Matrix(mxMatrix("Full" , 3, 3, values = 1, name = "a", byrow = TRUE));
#' umx:::xmuLabel_Matrix(mxMatrix("Symm" , 3, 3, values = 1, name = "a", byrow = TRUE), jiggle = .05, boundDiag = NA);
#' umx:::xmuLabel_Matrix(mxMatrix("Full" , 1, 1, values = 1, name = "a", labels= "data.a"));
#' umx:::xmuLabel_Matrix(mxMatrix("Full" , 1, 1, values = 1, name = "a", labels= "data.a"), overRideExisting = TRUE);
#' umx:::xmuLabel_Matrix(mxMatrix("Full" , 1, 1, values = 1, name = "a", labels= "test"), overRideExisting = TRUE);
#' See also: fit2 = omxSetParameters(fit1, labels = "a_r1c1", free = FALSE, value = 0, name = "drop_a_row1_c1")
#' 
#' @param mx_matrix an mxMatrix
#' @param baseName A base name for the labels NA
#' @param setfree Whether to set free cells FALSE
#' @param drop What values to drop 0
#' @param jiggle = whether to jiggle start values
#' @param boundDiag set diagonal element lbounds to this numeric value (default = NA = ignore) 
#' @param suffix a string to append to each label
#' @param verbose how much feedback to give
#' @param labelFixedCells = FALSE
#' @param overRideExisting Whether to overRideExisting (Default FALSE)
#' @return - The labeled [OpenMx::mxMatrix()]
#' @family xmu internal not for end user

#' @export
xmuLabel_Matrix <- function(mx_matrix = NA, baseName = NA, setfree = FALSE, drop = 0, jiggle = NA, boundDiag = NA, suffix = "", verbose = TRUE, labelFixedCells = FALSE, overRideExisting = FALSE) {
	if (!is(mx_matrix, "MxMatrix")){ # label a mxMatrix
		stop("I'm sorry Dave... xmuLabel_Matrix works on mxMatrix. You passed an ", class(mx_matrix), ". And why are you calling xmuLabel_Matrix() anyhow? You want xmuLabel()")
	}
	type = class(mx_matrix)[1]; # Diag Full  Lower Stand Sdiag Symm Iden Unit Zero
	nrows = nrow(mx_matrix);
	ncols = ncol(mx_matrix);
	newLabels    = mx_matrix$labels;
	mirrorLabels = newLabels
	if(is.na(baseName)) { 
		baseName = mx_matrix$name
	}
	if(suffix != "") {
		baseName = paste(baseName, suffix, sep = "_")
	}

	if(any(grep("^data\\.", newLabels)) ) {
		if(verbose){
			message("matrix ", mx_matrix$name, " contains definition variables in the labels already... I'm leaving them alone")
		}
	}

	# Make a matrix of labels in the form "baseName_rRcC"	
	for (r in 1:nrows) {
		for (c in 1:ncols) {		
			if(grepl("^data\\.", newLabels[r, c])){
				# definition variable, leave it alone
			} else if (overRideExisting | is.na(newLabels[r, c])){
				newLabels[r, c] = paste0(baseName, "_r", r, "c", c)
				if(nrows == ncols) {
					# Used below if needed.
					# Should include all square forms type == "StandMatrix" | type == "SymmMatrix"
					mirrorLabels[c,r] = paste0(baseName, "_r", r, "c", c)
				}
			}			
		}
	}

	if(type == "DiagMatrix"){
		newLabels[lower.tri(newLabels, diag = FALSE)] = NA
		newLabels[upper.tri(newLabels, diag = FALSE)] = NA
	} else if(type == "FullMatrix"){
		# newLabels = newLabels
	} else if(type == "LowerMatrix"){
		newLabels[upper.tri(newLabels, diag = FALSE)] = NA 
	} else if(type == "SdiagMatrix"){
		newLabels[upper.tri(newLabels, diag = TRUE)] = NA
	} else if(type == "SymmMatrix"){
		newLabels[lower.tri(newLabels, diag = FALSE)] -> lower.labels;
		newLabels[upper.tri(newLabels, diag = FALSE)] <- mirrorLabels[upper.tri(mirrorLabels, diag = FALSE)]
	} else if(type == "StandMatrix") {
		newLabels[lower.tri(newLabels, diag = FALSE)] -> lower.labels;
		newLabels[upper.tri(newLabels, diag = FALSE)] <- mirrorLabels[upper.tri(mirrorLabels, diag = FALSE)]
		diag(newLabels) <- NA
	} else if(type == "IdenMatrix" | type == "UnitMatrix" | type == "ZeroMatrix") {
		# message("xmuLabel Ignored ", type, " matrix ", mx_matrix$name, " - it has no free values!")
		return(mx_matrix)
	} else {
		return(paste0("You tried to set type ", "to ", omxQuotes(type)));
	}
	# Set labels
	mx_matrix$labels <- newLabels;
	if(setfree == FALSE) {
		# return("Matrix Specification not used: leave free as set in mx_matrix") 
	} else {
		newFree = mx_matrix$free
		# return(newFree)
		newFree[mx_matrix$values == drop] = FALSE;
		newFree[mx_matrix$values != drop] = TRUE;
		if(type=="StandMatrix") {
			newLabels[lower.tri(newLabels, diag = FALSE)] -> lower.labels;
			newLabels[upper.tri(newLabels, diag = FALSE)] <- lower.labels;
		} else {
			mx_matrix$free <- newFree
		}
		# newFree[is.na(newLabels)]=NA; # (validated by mxMatrix???)
	}
	if(!is.na(jiggle)){
		mx_matrix$values <- umxJiggle(mx_matrix$values, mean = 0, sd = jiggle, dontTouch = drop) # Expecting sd
	}
	if(!is.na(boundDiag)){
		diag(mx_matrix$lbound) <- boundDiag # bound diagonal to be positive 
	}
	return(mx_matrix)
}

#' Return whether a cell is in a set location of a matrix
#'
#' @description
#' Helper to determine is a cell is in a set location of a matrix or not.
#' Left is useful for, e.g. twin means matrices.
#' @param r which row the cell is on.
#' @param c which column the cell is in.
#' @param where the location (any, diag, lower or upper (or _inc) or left).
#' @param mat (optionally) provide matrix to check dimensions against r and c.
#' @return - [OpenMx::mxModel()]
#' @export
#' @family xmu internal not for end user
#' @seealso - [xmuLabel()]
#' @references <https://github.com/tbates/umx>, <https://tbates.github.io>
#' @examples
#' xmu_cell_is_on(r = 3, c = 3, "lower")
#' xmu_cell_is_on(r = 3, c = 3, "lower_inc")
#' xmu_cell_is_on(r = 3, c = 3, "upper")
#' xmu_cell_is_on(r = 3, c = 3, "upper_inc")
#' xmu_cell_is_on(r = 3, c = 3, "diag")
#' xmu_cell_is_on(r = 2, c = 3, "diag")
#' xmu_cell_is_on(r = 3, c = 3, "any")
#' a_cp = umxMatrix("a_cp", "Lower", 3, 3, free = TRUE, values = 1:6)
#' xmu_cell_is_on(r = 3, c = 3, "left", mat = a_cp)
xmu_cell_is_on <- function(r, c, where=c("diag", "lower", "lower_inc", "upper", "upper_inc", "any", "left"), mat= NULL) {
	where = match.arg(where)
	if(!is.null(mat)){
		# check r and c in bounds.
		if(r > dim(mat)[1]){
			stop("r is greater than size of matrix: ", dim(mat)[1])
		}
		if(c > dim(mat)[2]){
			stop("c is greater than size of matrix: ", dim(mat)[2])
		}
	}
	if(where =="any"){
		valid = TRUE
	} else if(where =="left"){
		if(is.null(mat)){
			stop("matrix must be offered up to check for begin on the left")
		}
		if(c <= dim(mat)[2]/2){
			valid = TRUE
		} else {
			valid = FALSE
		}
	} else if(where =="diag"){
		if(r == c){
			valid = TRUE
		} else {
			valid = FALSE
		}
	} else if(where =="lower"){
		if(r > c){
			valid = TRUE
		} else {
			valid = FALSE
		}
	} else if(where =="lower_inc"){
		if(r >= c){
			valid = TRUE
		} else {
			valid = FALSE
		}
	} else if(where =="upper"){
		if(c > r){
			valid = TRUE
		} else {
			valid = FALSE
		}
	} else if(where =="upper_inc"){
		if(c >= r){
			valid = TRUE
		} else {
			valid = FALSE
		}
	}else{
		stop("Where must be one of all, diag, lower, or upper. You gave me:", omxQuotes(where))
	}
	return(valid)
}


#' Make start values
#'
#' Purpose: Create startvalues for OpenMx paths
#' use cases
#' umx:::xmuStart_value_list(1)
#' xmuValues(1) # 1 value, varying around 1, with sd of .1
#' xmuValues(1, n=letters) # length(letters) start values, with mean 1 and sd .1
#' xmuValues(100, 15)  # 1 start, with mean 100 and sd 15
#'
#' @param mean the mean start value
#' @param sd the sd of values
#' @param n how many to generate
#' @return - start value list
#' @export
#' @family xmu internal not for end user

xmu_start_value_list <- function(mean = 1, sd = NA, n = 1) {
	# nb: bivariate length = n-1 recursive 1=0, 2=1, 3=3, 4=7 i.e., 
	if(is.na(sd)){
		sd = mean/6.6
	}
	if(length(n) > 1){
		n = length(n)
	}
	return(rnorm(n = n, mean = mean, sd = sd))
}

#' xmuPropagateLabels (not a user function)
#'
#' You should be calling [xmuLabel()].
#' This function is called by xmuLabel_MATRIX_Model
#'
#' @param model a model to label
#' @param suffix a string to append to each label
#' @param verbose whether to say what is being done
#' @return - [OpenMx::mxModel()]
#' @export
#' @family xmu internal not for end user
#' @examples
#' require(umx)
#' data(demoOneFactor)
#' latents  = c("G")
#' manifests = names(demoOneFactor)
#' m1 = mxModel("propage_example", type = "RAM", 
#' 	manifestVars = manifests, latentVars = latents, 
#' 	mxPath(from = latents  , to = manifests),
#' 	mxPath(from = manifests, arrows = 2),
#' 	mxPath(from = latents  , arrows = 2, free = FALSE, values = 1.0),
#' 	mxData(cov(demoOneFactor), type = "cov", numObs=500)
#' )
#'
#' m1 = umx:::xmuPropagateLabels(m1, suffix = "MZ")
xmuPropagateLabels <- function(model, suffix = "", verbose = TRUE) {
	model@matrices  <- lapply(model$matrices , xmuLabel_Matrix   , suffix = suffix, verbose = verbose)
	model@submodels <- lapply(model$submodels, xmuPropagateLabels, suffix = suffix, verbose = verbose)
	return(model)
}

#' xmuMI (not for end users)
#'
#' A function to compute and report modifications which would improve fit.
#' You will probably use [umxMI()] instead
#'
#' @param model an [OpenMx::mxModel()] to derive modification indices for
#' @param vector = Whether to report the results as a vector default = TRUE
#' @family xmu internal not for end user
#' @export

xmuMI <- function(model, vector = TRUE) {
	# modification indices
	# v0.9: written Michael Culbertson
	# v0.91: up on github; added progress bar, Bates
	# https://openmx.ssri.psu.edu/thread/831
	# https://openmx.ssri.psu.edu/thread/1019
	# https://openmx.ssri.psu.edu/sites/default/files/mi-new.r
	steps <- 5
	bar <- txtProgressBar (min=0, max=steps, style=3)
    utils::setTxtProgressBar(bar, 1)
	accumulate <- function(A, B, C, D, d) {
		res <- matrix(0, d^2, d^2)    
		for (ii in 1:(d^2)){
			for (jj in ii:(d^2)){
				g <- 1 + (ii - 1) %% d
				h <- 1 + (ii - 1) %/% d
				i <- 1 + (jj - 1) %% d
				j <- 1 + (jj - 1) %/% d
				res[ii, jj] <- res[jj, ii] <- A[g, i] * B[h, j] + C[g, j] * D[h, i]
			}
		}
		res
	}
	accumulate.asym <- function(A, B, C, D, d) {
		res <- matrix(0, d^2, d^2)    
		for (ii in 1:(d^2)){
			for (jj in 1:(d^2)){
				g <- 1 + (ii - 1) %% d
				h <- 1 + (ii - 1) %/% d
				i <- 1 + (jj - 1) %% d
				j <- 1 + (jj - 1) %/% d
				res[ii, jj] <- A[g, i] * B[h, j] + C[g, j] * D[h, i]
			}
		}
		res
	}
	A <- model$A$values
	P <- model$S$values
	S <- model$data$observed
	J <- model$F$values
	m <- dim(A)[1]
	which.free <- c(model$A$free, model$S$free & upper.tri(diag(m), diag= TRUE))
	vars       <- colnames(A)
	parNames   <- c(model$A$labels, model$S$labels)
	parNames[is.na(parNames)] <- c(outer(vars, vars, paste, sep=' <- '),
	outer(vars, vars, paste, sep=' <-> '))[is.na(parNames)]
	NM     <- model$data$numObs - 1
	I.Ainv <- solve(diag(m) - A) 
	C      <- J %*% I.Ainv %*% P %*% t(I.Ainv) %*% t(J)
	Cinv   <- solve(C)    
	AA     <- t(I.Ainv) %*% t(J)
	BB     <- J %*% I.Ainv %*% P %*% t(I.Ainv)
	correct <- matrix(2, m, m)
	diag(correct) <- 1
	grad.P <- correct * AA %*% Cinv %*% (C - S) %*% Cinv %*% t(AA)
	grad.A <- correct * AA %*% Cinv %*% (C - S) %*% Cinv %*% BB 
	grad   <- c(grad.A, grad.P) * NM
	names(grad) <- parNames
	dF.dBdB <- accumulate(AA %*% Cinv %*% t(AA), t(BB) %*% Cinv %*% BB, AA %*% Cinv %*% BB, t(BB) %*% Cinv %*% t(AA), m)
    utils::setTxtProgressBar(bar, 2)
	dF.dPdP <- accumulate(AA %*% Cinv %*% t(AA), AA %*% Cinv %*% t(AA), AA %*% Cinv %*% t(AA), AA %*% Cinv %*% t(AA), m)
    utils::setTxtProgressBar(bar, 3)
	dF.dBdP <- accumulate.asym(AA %*% Cinv %*% t(AA), t(BB) %*% Cinv %*% t(AA), AA %*% Cinv %*% t(AA), t(BB) %*% Cinv %*% t(AA), m)
    utils::setTxtProgressBar(bar, 4)
	correct.BB <- correct.PP <- correct.BP <- matrix(1, m^2, m^2)
	correct.BB[diag(m)==0, diag(m)==0] <- 2
	correct.PP[diag(m)==1, diag(m)==1] <- 0.5
	correct.PP[diag(m)==0, diag(m)==0] <- 2
	correct.BP[diag(m)==0, diag(m)==0] <- 2
	Hessian <- NM*rbind(cbind(dF.dBdB * correct.BB,    dF.dBdP * correct.BP),
	cbind(t(dF.dBdP * correct.BP), dF.dPdP * correct.PP))
	rownames(Hessian) <- parNames
	colnames(Hessian) <- parNames
	# list(gradient=grad[which.free], Hessian[which.free, which.free])

	hessian <- Hessian[which.free, which.free]
	E.inv <- solve(hessian)
	par.change <- mod.indices <- rep(0, 2*(m^2))                
	for (i in 1:(2*(m^2))) {
		k <- Hessian[i, i]
		d <- Hessian[i, which.free]
		par.change[i]  <- (-grad[i] / (k - d %*% E.inv %*% d))
		mod.indices[i] <- (-0.5 * grad[i] * par.change[i])
	}
	names(mod.indices) <- parNames
	names(par.change)  <- parNames
	if (vector) {
		which.ret <- c(!model$A$free & !diag(m), !model$S$free) # & upper.tri(diag(m), diag= TRUE))
		sel <- order(mod.indices[which.ret], decreasing= TRUE)
		ret <- list(mi=mod.indices[which.ret][sel], par.change=par.change[which.ret][sel])
	} else {
		mod.A <- matrix(mod.indices[1:(m^2)]   , m, m)
		mod.P <- matrix(mod.indices[-(1:(m^2))], m, m)
		par.A <- matrix(par.change[1:(m^2)]    , m, m)
		par.P <- matrix(par.change[-(1:(m^2))] , m, m)
		rownames(mod.A) <- colnames(mod.A) <- vars
		rownames(mod.P) <- colnames(mod.P) <- vars
		rownames(par.A) <- colnames(par.A) <- vars
		rownames(par.P) <- colnames(par.P) <- vars
		mod.A[model$A$free] <- NA
		par.A[model$A$free] <- NA
		diag(mod.A) <- NA
		diag(par.A) <- NA
		mod.P[model$S$free] <- NA
		par.P[model$S$free] <- NA
		ret <- list(mod.A=mod.A, par.A=par.A, mod.S=mod.P, par.S=par.P)
	}
    utils::setTxtProgressBar(bar, 5)
	close(bar)
	return(ret)
}

#' xmuHasSquareBrackets
#'
#' Tests if an input has square brackets
#'
#' @param input an input to test
#' @return - TRUE/FALSE
#' @export
#' @family xmu internal not for end user
#' @examples
#' xmuHasSquareBrackets("A[1,2]")
xmuHasSquareBrackets <- function (input) {
    match1 <- grep("[", input, fixed = TRUE)
    match2 <- grep("]", input, fixed = TRUE)
    return(length(match1) > 0 && length(match2) > 0)
}

# ===================================
# = ORDINAL/THRESHOLD MODEL HELPERS =
# ===================================

#' xmuMaxLevels
#'
#' Get the max levels from df
#'
#' @param df Dataframe to search through
#' @param what Either "value" or "name" ( of the max-level column)
#' @return - max number of levels in frame
#' @export
#' @family xmu internal not for end user
#' @examples
#' xmuMaxLevels(mtcars) # NA = no ordinal vars
#' xmuMaxLevels(umxFactor(mtcars))
#' xmuMaxLevels(umxFactor(mtcars), what = "name")
xmuMaxLevels <- function(df, what = c("value", "name")) {
	what = match.arg(what)
	isOrd = umx_is_ordered(df)
	if(any(isOrd)){
		vars = names(df)[isOrd]
		nLevels = rep(NA, length(vars))
		j = 1
		for (i in vars) {
			nLevels[j] = length(levels(df[,i]))
			j = j + 1
		}	
		if(what == "value"){
			return(max(nLevels))
		} else {
			return(names(df)[which.max(nLevels)])
		}
	} else {
		return(NA)
	}
}

#' xmuMinLevels
#'
#' Get the min levels from df
#'
#' @param df Dataframe to search through
#' @param what Either "value" or "name" (of the min-level column)
#' @return - min number of levels in frame
#' @export
#' @family xmu internal not for end user
#' @examples
#' xmuMinLevels(mtcars) # NA = no ordinal vars
#' xmuMinLevels(umxFactor(mtcars))
#' xmuMinLevels(umxFactor(mtcars), what = "name")
xmuMinLevels <- function(df, what = c("value", "name")) {
	what = match.arg(what)
	isOrd = umx_is_ordered(df)
	if(any(isOrd)){
		vars = names(df)[isOrd]
		nLevels = rep(NA, length(vars))
		j = 1
		for (i in vars) {
			nLevels[j] = length(levels(df[,i]))
			j = j + 1
		}
		if(what == "value"){
			return(min(nLevels))
		} else {
			return(names(df)[which.min(nLevels)])
		}
	} else {
		return(NA)
	}
}

# ===============
# = RAM HELPERS =
# ===============

#' Order and group the parameters in a RAM summary
#'
#' @description
#' Makes understanding complex model output easier by grouping parameters are type: residuals, latent variance, factor loading etc.
#'
#' @param model the model containing the parameters.
#' @param paramTable The parameter table. Unlabeled rows are classified from their own matrix/row/col address when those columns are present.
#' @param means Whether to show the means (FALSE)
#' @param residuals Whether to show the residuals (FALSE)
#' @return - Sorted parameter table
#' @export
#' @family xmu internal not for end user
#' @seealso - [umxSummary()]
#' @examples
#' \dontrun{
#' data(demoOneFactor)
#' manifests = names(demoOneFactor)
#' m1 = umxRAM("One Factor", data = demoOneFactor,
#' 	umxPath("G", to = manifests),
#' 	umxPath(v.m. = manifests),
#' 	umxPath(v1m0 = "G")
#' )
#' tmp = umxSummary(m1, means=FALSE, residuals = FALSE)
#' xmu_summary_RAM_group_parameters(m1, paramTable = tmp,  means= FALSE, residuals= FALSE)
#' }
#'
xmu_summary_RAM_group_parameters <- function(model, paramTable,  means= FALSE, residuals= FALSE) {
	# https://github.com/tbates/umx/issues/66
	umx_is_RAM(model)
	umx_check("name" %in% namez(paramTable), message="Couldn't find name column in parameterTable")
	# TODO: Use F to identify labels that involve latents

	paramTable$type = "custom"
	for (i in 1:dim(paramTable)[1]) {
		thisName  = paramTable[i, "name"]
		if ((length(thisName) != 1L || is.na(thisName)) && all(c("matrix", "row", "col") %in% names(paramTable))) {
			# Unlabeled: locate() would match the first unlabeled cell anywhere
			# (arbitrary type), so classify from the row's own address instead.
			mx = paramTable[i, "matrix"]
			from = paramTable[i, "col"]
			to = paramTable[i, "row"]
			if (!is.na(mx) && !is.na(from) && !is.na(to)) {
				latents = unique(c(umxGetLatents(model), unlist(lapply(model@submodels, function(s) s$latentVars))))
				manifests = unique(c(umxGetManifests(model), unlist(lapply(model@submodels, function(s) s$manifestVars))))
				if (mx == "M") {
					paramTable[i, "type"] = "Mean"
				} else if (mx == "S") {
					if (from %in% latents) {
						if (to %in% latents) {
							if (from == to) {
								paramTable[i, "type"] = "Factor Variance"
							} else {
								paramTable[i, "type"] = "Factor Cov"
							}
						} else {
							paramTable[i, "type"] = "Latent-Manifest Cov"
						}
					} else {
						if (to %in% manifests) {
							if (from == to) {
								paramTable[i, "type"] = "Residual"
							} else {
								paramTable[i, "type"] = "Manifest Cov"
							}
						} else {
							paramTable[i, "type"] = "Latent-Manifest Cov"
						}
					}
				} else if (mx == "A") {
					if (from %in% latents) {
						if (to %in% latents) {
							paramTable[i, "type"] = "Factor to factor"
						} else {
							paramTable[i, "type"] = "Factor loading"
						}
					} else {
						paramTable[i, "type"] = "Manifest path"
					}
				}
			}
			next
		}
		location  = omxLocateParameters(model, labels = thisName, free = NA)[1,]
		thisModel = umxGetModel(model, targetModel = location$model)
		latents   = umxGetLatents(thisModel)
		manifests = umxGetManifests(thisModel)
		Anames    = dimnames(thisModel$A)[[1]]
		Snames    = dimnames(thisModel$S)[[1]]

		# Set the type for this path
		if(location$matrix == "M"){
			paramTable[i, "type"] = "Mean"
		} else if(location$matrix == "S"){ # 2 headed symmetric
			from = Anames[location$col]
			to   = Anames[location$row]
			if(from  %in% latents){
				if(to  %in% latents){
					if(from == to){
						paramTable[i, "type"] = "Factor Variance"
					}else{
						paramTable[i, "type"] = "Factor Cov"
					}
				}else{
					paramTable[i, "type"] = "Latent-Manifest Cov"
				}
			} else { # from %in% manifests
				if(to %in% manifests){
					if(from == to){
						paramTable[i, "type"] = "Residual"
					}else{
						paramTable[i, "type"] = "Manifest Cov"						
					}
				}else{
					paramTable[i, "type"] = "Latent-Manifest Cov"
				}
			}
		} else if(location$matrix == "A"){
			from = Anames[location$col]
			to   = Anames[location$row]
			if(from %in% latents){
				if(to %in% latents){
					paramTable[i, "type"] = "Factor to factor"
				}else{
					paramTable[i, "type"] = "Factor loading"					
				}
			} else {
				paramTable[i, "type"] = "Manifest path"
			}
		}else{
			# this was a label that didn't match an expected pattern... shouldn't happen
		}
	}
	
	# sort by our newly filled-in type column
	paramTable = paramTable[order(paramTable$type), ]	
	# filter
	if(!means){
		paramTable = paramTable[!(paramTable$type == "Mean"), ]	
	}
	if(!residuals){
		paramTable = paramTable[!(paramTable$type == "Residual"), ]	
	}
	return(paramTable)
}

#' Remove illegal characters from labels
#'
#' @description
#' Replaces . with _ in labels - e.g. from lavaan where . is common.
#'
#' @param label A label to clean.
#' @param replace character to replace . with (default = _)
#' @return - legal label string
#' @export
#' @family xmu internal not for end user
#' @seealso - [xmuLabel()]
#' @examples
#' xmu_clean_label("data.var", replace = "_")
#' xmu_clean_label("my.var.lab", replace = "_")
xmu_clean_label <- function(label, replace = "_") {
	if(length(namez(label, pattern = "^data\\.")) > 0){
		return(label) # defn var
	} else {
		res = namez(label, pattern = "\\.", replacement = replace, global = TRUE)
		res = sub("^[_.]+", "", res)
		return(res)
	}
}


#' xmuMakeTwoHeadedPathsFromPathList
#'
#' Make two-headed paths
#'
#' @param pathList A list of paths
#' @return - added items
#' @export
#' @family xmu internal not for end user

xmuMakeTwoHeadedPathsFromPathList <- function(pathList) {
	a       = combn(pathList, 2)
	nVar    = dim(a)[2]
	toAdd   = rep(NA, nVar)
	n       = 1
	for (i in 1:nVar) {
		from = a[1,i]
		to   = a[2,i]
		if(match(to, pathList) > match(from, pathList)){
			labelString = paste0(to, "_with_", from)
		} else {
			labelString = paste0(from, "_with_", to)
		}
		toAdd[n] = labelString
		n = n+1
	}
	return(toAdd)
}

#' xmuMakeOneHeadedPathsFromPathList
#'
#' Make one-headed paths
#'
#' @param sourceList A sourceList
#' @param destinationList A destinationList
#' @return - added items
#' @export
#' @family xmu internal not for end user

xmuMakeOneHeadedPathsFromPathList <- function(sourceList, destinationList) {
	toAdd   = rep(NA, length(sourceList) * length(destinationList))
	n       = 1
	for (from in sourceList) {
		for (to in destinationList) {
			labelString = paste0(from, "_to_", to)
			toAdd[n] = labelString
			n = n + 1
		}
	}
	return(toAdd)
}


# ====================
# = GRAPHVIZ HELPERS =
# ====================

#' Helper to make the list of vars and their shapes for a graphviz string
#'
#' @description
#' Helper to make a graphviz rank string defining the latent, manifest, and means and their shapes
#'
#' @param latents list of latent variables (including "one")
#' @param manifests list of manifest variables
#' @param preOut existing output string (pasted in front of this: "" by default).
#' @return string
#' @export
#' @family Graphviz
#' @seealso - [xmu_dot_rank()]
#' @examples
#' xmu_dot_define_shapes(c("as1"), c("E", "N"))
xmu_dot_define_shapes <- function(latents, manifests, preOut= "") {
	latents   = unique(latents)
	manifests = unique(manifests)
	preOut    = paste0(preOut, "\n# Latents\n")
	for(var in latents) {
		if(var == "one"){
			preOut = paste0(preOut, "\t", var, " [shape = triangle];\n")
		} else {
			preOut = paste0(preOut, "\t", var, " [shape = circle];\n")
		}
	}
	preOut = paste0(preOut, "\n# Manifests\n")
	for(thisManifest in manifests) {
	   preOut = paste0(preOut, "\t", thisManifest, " [shape = square];\n")
	}
	return(preOut)
}

#' Helper to make a graphviz rank string
#'
#' Given a list of names, this filters the list, and returns a graphviz string to force them into the given rank.
#' e.g. `"{rank=same; as1};"`
#'
#' @param vars a list of strings
#' @param pattern regular expression to filter vars
#' @param rank "same", "max", "min"
#' @return string
#' @export
#' @family Graphviz
#' @seealso - [xmu_dot_define_shapes()]
#' @examples
#' xmu_dot_rank(c("as1"), "^[ace]s[0-9]+$", "same")
xmu_dot_rank <- function(vars, pattern, rank) {
	formatted = paste(namez(vars, pattern), collapse = "; ")
	ranks = paste0("{rank=", rank, "; ", formatted, "};\n")
	return(ranks)
}

#' Return dot code for paths in a matrix
#'
#' @description
#' Return dot code for paths in a matrix is a function which walks the rows and cols of a matrix.
#' At each free cell, it creates a dot-string specifying the relevant path, e.g.:
#'
#' \code{ai1 -> var1 [label=".35"]}
#'
#' Its main use is to correctly generate paths (and their sources and sink objects) 
#' without depending on the label of the parameter.
#' 
#' It is highly customizable:
#' 
#' 1. You can specify which cells to inspect, e.g. "lower".
#' 2. You can choose how to interpret path direction, from = "cols".
#' 3. You can choose the label for the from to ends of the path (by default, the matrix name is used).
#' 4. Offer up a list of from and toLabel which will be indexed into for source and sink
#' 5. You can set the number of arrows on a path (e.g. both).
#' 6. If `type` is set, then sources and sinks added manifests and/or latents output (p)
#' 
#' Finally, you can pass in previous output and new paths will be concatenated to these.
#' 
#' @param x a [umxMatrix()] to make paths from.
#' @param from one of "rows", "columns"
#' @param cells which cells to process: "any" (default), "diag", "lower", "upper". "left" is the left half (e.g. in a twin means matrix)
#' @param arrows "forward" "both" or "back"
#' @param fromLabel = NULL. NULL = use matrix name (default). If one, if suffixed with index, length() > 1, index into list. "one" is special.
#' @param toLabel = NULL. NULL = use matrix name (default). If one, if suffixed with index, length() > 1, index into list.
#' @param showFixed = FALSE.
#' @param digits to round values to (default = 2).
#' @param fromType one of "latent" or "manifest" NULL (default) = don't accumulate new names.
#' @param toType one of "latent" or "manifest" NULL (default) = don't accumulate new names.
#' @param model If you want to get CIs, you can pass in the model (default = NULL).
#' @param SEstyle If TRUE, CIs shown as "b(SE)" ("b \[l,h\]" if FALSE (default)). Ignored if model NULL.
#' @param p input to build on. list(str = "", latents = c(), manifests = c())
#' @param showCIs Whether to show confidence intervals (default = TRUE)
#' @return - list(str = "", latents = c(), manifests = c())
#' @export
#' @family Graphviz
#' @seealso - [plot()]
#' @examples
#'
#' # test with a 1 * 1
#' a_cp = umxMatrix("a_cp", "Lower", 1, 1, free = TRUE, values = pi)
#' out = xmu_dot_mat2dot(a_cp, cells = "lower_inc", from = "cols", arrows = "both")
#' cat(out$str) # a_cp -> a_cp [dir = both label="2"];
#' out = xmu_dot_mat2dot(a_cp, cells = "lower_inc", from = "cols", arrows = "forward",
#' 	fromLabel = "fromMe", toLabel = "toYou", 
#' 	fromType  = "latent", toType  = "manifest", digits = 3, SEstyle = TRUE
#' 	)
#' cat(out$str) # fromMe -> toYou [dir = forward label="3.142"];
#' cat(out$latent) # fromMe
#' cat(out$manifest) # toYou
#' 
#' # Make a lower 3 * 3 value= 1:6 (1, 4, 6 on the diag)
#' a_cp = umxMatrix("a_cp", "Lower", 3, 3, free = TRUE, values = 1:6)
#'
#' # Get dot strings for lower triangle (default from and to based on row and column number)
#' out = xmu_dot_mat2dot(a_cp, cells = "lower", from = "cols", arrows = "both")
#' cat(out$str) # a_cp1 -> a_cp2 [dir = both label="2"];
#'
#' # one arrow (the default = "forward")
#' out = xmu_dot_mat2dot(a_cp, cells = "lower", from = "cols")
#' cat(out$str) # a_cp1 -> a_cp2 [dir = forward label="2"];
#'
#' # label to (rows) using var names
#'
#' out = xmu_dot_mat2dot(a_cp, toLabel= paste0("v", 1:3), cells = "lower", from = "cols")
#' umx_msg(out$str) # a_cp1 -> v2 [dir = forward label="2"] ...
#' 
#' # First call also inits the plot struct
#' out = xmu_dot_mat2dot(a_cp, from = "rows", cells = "lower", arrows = "both", fromType = "latent")
#' out = xmu_dot_mat2dot(a_cp, from = "rows", cells = "diag", 
#' 		toLabel= "common", toType = "manifest", p = out)
#' umx_msg(out$str); umx_msg(out$manifests); umx_msg(out$latents)
#' 
#' # ================================
#' # = Add found sinks to manifests =
#' # ================================
#' out = xmu_dot_mat2dot(a_cp, from= "rows", cells= "diag", 
#' 		toLabel= c('a','b','c'), toType= "manifest");
#' umx_msg(out$manifests)
#'
#' # ================================
#' # = Add found sources to latents =
#' # ================================
#' out = xmu_dot_mat2dot(a_cp, from= "rows", cells= "diag", 
#' 		toLabel= c('a','b','c'), fromType= "latent");
#' umx_msg(out$latents)
#' 
#' 
#' # ========================
#' # = Label a means matrix =
#' # ========================
#' 
#' tmp = umxMatrix("expMean", "Full", 1, 4, free = TRUE, values = 1:4)
#' out = xmu_dot_mat2dot(tmp, cells = "left", from = "rows",
#' 	fromLabel= "one", toLabel= c("v1", "v2")
#' )
#' cat(out$str)
#'
#' \dontrun{
#' # ==============================================
#' # = Get a string which includes CI information =
#' # ==============================================
#' data(demoOneFactor)
#' latents = c("g"); manifests = names(demoOneFactor)
#' m1 = umxRAM("xmu_dot", data = demoOneFactor, type = "cov",
#' 	umxPath(latents, to = manifests),
#' 	umxPath(var = manifests),
#' 	umxPath(var = latents, fixedAt = 1.0)
#' )
#' m1 = umxCI(m1, run= "yes")
#' out = xmu_dot_mat2dot(m1$A, from = "cols", cells = "any", 
#'       toLabel= paste0("x", 1:5), fromType = "latent", model= m1);
#' umx_msg(out$str); umx_msg(out$latents)
#' 
#' }
#'
xmu_dot_mat2dot <- function(x, cells = c("diag", "lower", "lower_inc", "upper", "upper_inc", "any", "left"), from = c("rows", "cols"), fromLabel = NULL, toLabel = NULL, showFixed = FALSE, arrows = c("forward", "both", "back"), fromType = NULL, toType = NULL, digits = 2, model = NULL, SEstyle = FALSE, p = list(str = "", latents = c(), manifests = c()), showCIs = TRUE) {
	from   = match.arg(from)
	cells  = match.arg(cells)
	arrows = match.arg(arrows)
	# Get default from and to labels if custom not set
	if(is.null(fromLabel)){ fromLabel = x$name }
	if(is.null(toLabel))  { toLabel   = x$name }

	if(inherits(x, "MxAlgebra")){
		# convert to a matrix
		tmp = x$result
		x   = umxMatrix(x$name, "Full", dim(tmp)[1], dim(tmp)[2], free = TRUE, values = tmp)
	}

	nRows = nrow(x)
	nCols = ncol(x)
 
	# Get parameter value and make the plot string
	# Convert address to [] address and look for a CI: not perfect, as CI might be label based?
	# Also fails to understand not using _std?

	for (r in 1:nRows) {
		for (c in 1:nCols) {
			if(xmu_cell_is_on(r= r, c = c, where = cells, mat = x)){				
				# cell is in the target zone
				if(!is.null(model) && showCIs){
					# Model available - look for CIs by label...
					CIstr = xmu_get_CI(model, label = x$labels[r,c], SEstyle = SEstyle, digits = digits)
					if(is.na(CIstr)){
						# failed: fall back to parameter value from the matrix
						value = umx_round(x$values[r,c], digits)
					}else{
						value = CIstr
					}
				} else {
					# Model note available do not look for CIs: just return parameter from matrix
					if(is.numeric(x$values[r,c])){
						value = umx_round(x$values[r,c], digits)
					} else {
						value = x$values[r,c]
					}
				}

				if(from == "rows"){
					sourceIndex = r; sinkIndex = c; fromWidth = nRows; toWidth = nCols
				} else { # from cols
					sourceIndex = c; sinkIndex = r; fromWidth = nCols; toWidth = nRows
				}

				if(length(fromLabel) == 1){
					if(fromLabel == "one"){
						thisFrom = "one"
					} else if(fromWidth > 1){
						thisFrom = paste0(fromLabel, sourceIndex)
					}else{
						thisFrom = fromLabel[sourceIndex]						
					}
				} else {
					thisFrom = fromLabel[sourceIndex]
				}

				if(length(toLabel) == 1){
					if(toLabel == "one"){
						thisTo = "one"
					} else if(toWidth > 1){
						thisTo = paste0(toLabel, sinkIndex)
					}else{
						thisTo = toLabel[sinkIndex]						
					}
				} else {
					thisTo = toLabel[sinkIndex]
				}

				# Show fixed cells if non-0
				if(x$free[r,c] || (showFixed && x$values[r,c] != 0)){
					p$str = paste0(p$str, "\n", thisFrom, " -> ", thisTo, " [dir = ", arrows, " label=\"", value, "\"];")
					if(!is.null(fromType)){
						if(fromType == "latent"){
							p$latents = c(p$latents, thisFrom)
						} else if(fromType == "manifest"){
							p$manifests = c(p$manifests, thisFrom)
						}else{
							stop("not sure what to do for fromType = ", fromType, ". Legal is latent or manifest")
						}
					}
					if(!is.null(toType)){
						if(toType == "latent"){
							p$latents   = c(p$latents, thisTo)
						} else if(toType == "manifest"){
							p$manifests = c(p$manifests, thisTo)
						}else{
							stop("not sure what to do for fromType = ", toType, ". Legal is latent or manifest")
						}
					}
				}
			} else {
				# fixed cell
			}
		}
	}
	p$latents   = unique(p$latents)
	p$manifests = unique(p$manifests)	
	return(p)
}

#' Internal umx function to help plotting graphviz
#'
#' @description
#' Helper to print a digraph to file and open it.
#' Safe with `options(umx_auto_plot = FALSE)` / `TRUE`: logical and `NULL` `file`
#' values are coerced before any `cat(..., file = )` or DiagrammeR call.
#'
#' @param model An [OpenMx::mxModel()] to get the name from
#' @param file Plot destination: `"name"` (temp/model name), a path string, `NA`/`NULL` (print digraph only, no file), or logical (`TRUE` -> `"name"`, `FALSE` -> off). Often passed as `getOption("umx_auto_plot")`.
#' @param digraph Graphviz code for a model
#' @param strip_zero Whether to remove the leading "0." in digits in the diagram
#' @return - optionally returns the digraph text.
#' @family xmu internal not for end user
#' @family Graphviz
xmu_dot_maker <- function(model, file, digraph, strip_zero= TRUE){
	# Coerce logical / NULL from options(umx_auto_plot = FALSE) etc. before cat(file=) or grViz
	if (is.null(file)) {
		file = NA
	} else if (is.logical(file) && length(file) == 1L && !is.na(file)) {
		if (isTRUE(file)) {
			file = "name"
		} else {
			file = NA
		}
	}
	# Route native OmniGraffle output before legacy dot-dropping strip_zero regex
	if (!is.na(file) && identical(umx_set_plot_format(silent = TRUE), "graffle")) {
		res = xmu_graffle_maker(model = model, file = file, digraph = digraph, strip_zero = strip_zero)
		return(invisible(res$file))
	}
	if(strip_zero){
		# strip leading "0." (pad "@0.5" to "@50")
		# a1 -> ht1 [label = "@-0.92"];

		# \\1 = "label = @-"
		# umx_names('a1 -> ht1 [label = "0.92"];', '(label ?= ?\\"@?-?)(0\\.)([0-9])\\"', replacement = "\\1\\30\"", global = TRUE)

		# look for (optionally @ or negative) number with only 1 digit after the decimal
		digraph = umx_names(digraph, '(label ?= ?\\"@?-?)(0\\.)([0-9])\\"', replacement = "\\1\\30\"", global = TRUE)
		# look for (optionally @ or negative) number, with 1 or more digits after the decimal
		digraph = umx_names(digraph, '(label ?= ?\\"@?-?)(0\\.)([0-9]+)\\"', replacement = "\\1\\3\"", global = TRUE)
	}
	if(!is.na(file)){
		if(file == "name"){
			if (umx_set_plot_format(silent = TRUE) %in% c("DiagrammeR", "pdf", "png")){
				# tempfile
				file = tempfile(fileext = paste0(".", umx_set_plot_file_suffix(silent = TRUE)) )
			} else {
				# leave in the users current directory for graphviz
				file = paste0(model$name, ".", umx_set_plot_file_suffix(silent = TRUE))
			}
		}
		cat(digraph, file = file) # write dot file
		if(umx_set_plot_format(silent=TRUE) == "DiagrammeR"){
			# opts_chunk$get()$fig.path # "../graphs/"
			# opts_chunk$get()$fig.width
			# opts_chunk$get()$fig.height
			# opts_chunk$get()$dpi
			grViz(diagram = file, engine = "dot", allow_subst = TRUE, options = NULL, width = NULL, height = NULL)
			# print(DiagrammeR(diagram = file, type = "grViz")) # 2021-08-09 issue https://github.com/tbates/umx/issues/149
		}else if(umx_set_plot_format(silent=TRUE) %in%  c("pdf", "svg", "png")){
			tmp = DiagrammeRsvg::export_svg(grViz(file)) #export as SVG
			raw = charToRaw(tmp) # flatten
			if(umx_set_plot_format(silent=TRUE) == "pdf"){
				fileName = paste0(model$name, ".pdf")
				rsvg::rsvg_pdf(raw, fileName) # save as pdf
			} else if(umx_set_plot_format(silent=TRUE) == "png"){
				fileName = paste0(model$name, ".png")
				rsvg::rsvg_png(raw, fileName) # save as png in current working directory
			} else if(umx_set_plot_format(silent=TRUE) == "svg"){
				fileName = paste0(model$name, ".svg")
				cat(tmp, file = fileName)
			}
			umx_open(fileName)
		} else {
			# graphviz
			if(umx_check_OS("OSX")){
				umx_open(file);
			} else if(umx_check_OS("Windows")){
				shell(paste0("dot -Tpdf -O ", shQuote(file)), "cmd.exe");
				umx_open(paste0(file, ".pdf"))
			} else {
				system(paste0("dot -Tpdf -O ", shQuote(file)));
				umx_open(paste0(file, ".pdf"))
			}
			# dot -Tpdf -O yourFilename.gv
			# creates "yourFilename.gv.pdf"
		}
	} else {
		cat(digraph)
		return(invisible(digraph))
	}
}

#' Check if this version of OpenMx supports modern WLS (mxData of type = "summary")
#'
#' @description
#' Probe whether the installed OpenMx build accepts modern summary WLS data
#' (`mxData(..., type = "summary", observedStats = list(cov=, useWeight=, asymCov=))`).
#' CRAN OpenMx historically did not; the GenomicMx OpenMx build does
#' (`install.OpenMx("GenomicMx")`, binaries from umx GitHub Releases).
#' Result is cached in `options("umx.xmu_has_summary_mxData")` after the first probe.
#'
#' @param force If TRUE, re-probe and refresh the cache (default FALSE).
#' @return Logical.
#' @export
#' @family xmu internal not for end user
#' @seealso [xmu_require_summary_mxData()], [xmu_mxData_summary()]
xmu_has_summary_mxData <- function(force = FALSE) {
	if (!isTRUE(force)) {
		cached = getOption("umx.xmu_has_summary_mxData", default = NULL)
		if (!is.null(cached)) {
			return(isTRUE(cached))
		}
	}
	res = tryCatch({
		OpenMx::mxData(type = "summary", observedStats = list(cov = matrix(1, 1, 1)), numObs = 1)
		TRUE
	}, error = function(e) {
		FALSE
	})
	options("umx.xmu_has_summary_mxData" = res)
	return(res)
}

#' Require OpenMx support for type = "summary" mxData
#'
#' @description
#' Stops with a polite install hint if [xmu_has_summary_mxData()] is FALSE.
#' Call at the entry of any feature that builds modern summary WLS data.
#' Do **not** fall back to legacy `type = "none"` / `"acov"` - that API is refused forever in umx.
#'
#' @param where Short label for the call site (default `"This feature"`).
#' @return Invisibly `TRUE` when supported.
#' @export
#' @family xmu internal not for end user
#' @seealso [xmu_has_summary_mxData()], [xmu_mxData_summary()]
xmu_require_summary_mxData <- function(where = "This feature") {
	if (!xmu_has_summary_mxData()) {
		stop(
			where,
			" requires the GenomicMx OpenMx build for modern summary WLS data (type = 'summary'). ",
			"CRAN OpenMx does not provide this API, and umx no longer supports the removed legacy WLS ",
			"interfaces (type = 'none' / 'acov'). Please update OpenMx by running:\n",
			"  install.OpenMx(\"GenomicMx\")   # binaries from https://github.com/tbates/umx/releases",
			call. = FALSE
		)
	}
	invisible(TRUE)
}

#' Create mxData(type = "summary") with an OpenMx capability guard
#'
#' @description
#' Wrapper around `OpenMx::mxData(..., type = "summary", observedStats = ...)` that
#' calls [xmu_require_summary_mxData()] first so CRAN OpenMx fails with a clear message
#' instead of a low-level OpenMx error.
#'
#' @param numObs Number of observations.
#' @param observedStats Named list, typically `list(cov = S, useWeight = W, asymCov = V)`.
#' @param ... Reserved for future `mxData` arguments (currently unused).
#' @return An [OpenMx::mxData()] object.
#' @export
#' @family xmu internal not for end user
xmu_mxData_summary <- function(numObs, observedStats, ...) {
	xmu_require_summary_mxData("mxData(type = 'summary')")
	OpenMx::mxData(numObs = numObs, type = "summary", observedStats = observedStats, ...)
}


#' xmu_dot_move_ranks (not for end users)
#'
#' Variables will be moved from any existing rank to the new one. Setting a rank to "" will clear it.
#' @param min vars to group at top of plot
#' @param same vars to group at the same level
#' @param max vars to group at bottom of plot
#' @param old_min vars to group at top of plot
#' @param old_same vars to group at the same level
#' @param old_max vars to group at bottom of plot
#' @return - list(min=min, same=same, max=max)
#' @export
#' @family xmu internal not for end user
#' @examples
#' old_min = c("min1", "min2")
#' old_same = c("s1", "s2")
#' old_max = paste0("x", 1:3)
#'
#' # Add L1 to min
#' xmu_dot_move_ranks(min = "L1", old_min= old_min, old_same= old_same, old_max= old_max)
#'
#' # Move min1 to max
#' xmu_dot_move_ranks(max = "min1", old_min= old_min, old_same= old_same, old_max= old_max)
#'
#' # Clear min
#' xmu_dot_move_ranks(min = "", old_min= old_min, old_same= old_same, old_max= old_max)
xmu_dot_move_ranks <- function(min = NULL, same = NULL, max = NULL, old_min, old_same, old_max) {
	# clear rank if set to ""
	if(identical(min , "")){ old_min  = c(); min  = c() }
	if(identical(same, "")){ old_same = c(); same = c() }
	if(identical(max , "")){ old_max  = c(); max  = c() }

	# Remove items in user's "max" from other lists...
	old_min  = setdiff(old_min,  max)
	old_max  = setdiff(old_max,  max)
	old_same = setdiff(old_same, max)
	# Remove items in user's "min" from other lists...
	old_min  = setdiff(old_min,  min)
	old_max  = setdiff(old_max,  min)
	old_same = setdiff(old_same, min)

	# Remove items in user's "same" from other lists...
	old_min  = setdiff(old_min,  same)
	old_max  = setdiff(old_max,  same)
	old_same = setdiff(old_same, same)

	# Append user to existing
	max  = c(old_max, max)
	min  = c(old_min, min)
	same = c(old_same, same)
	return(list(min=min, same=same, max=max))
}

#' xmu_dot_rank_str (not for end users)
#'
#'
#' @param min vars to group at top of plot
#' @param same vars to group at the same level
#' @param max vars to group at bottom of plot
#' @return - GraphViz rank string
#' @export
#' @family xmu internal not for end user
#' @examples
#' xmu_dot_rank_str(min = "L1", same = c("x1", "x2"), max = paste0("e", 1:3))
#' 
xmu_dot_rank_str <- function(min = NULL, same = NULL, max = NULL) {
	rankVariables = paste0("\t{rank=min; ", paste(min, collapse = "; "), "};\n")
	rankVariables = paste0(rankVariables, "\t{rank=same; ", paste(same, collapse = " "), "};\n")
	if(length(max) > 0){
		rankVariables = paste0(rankVariables, "\t{rank=max; ", paste(max, collapse = " "), "};\n")
	}
	return(rankVariables)
}


#' xmu_dot_make_residuals (not for end users)
#'
#'
#' @param mxMat An A or S mxMatrix 
#' @param latents Optional list of latents to alter location of circles (defaults to NULL)
#' @param fixed Whether to show fixed values or not
#' @param digits How many digits to report
#' @param resid How to show residuals and variances default is "circle". Other option is "line"
#' @param pt Parameter table for lookup of estimates and SEs/CIs (defaults to NULL)
#' @param std Whether values should be standardized (defaults to FALSE)
#' @param uncertainty Type of uncertainty to display (defaults to "none"). A computed profile interval on a raw free parameter is drawn in any mode except "SE" and "MLR". It is not drawn when `std` is TRUE.
#' @param cis Matrix of confidence intervals (defaults to NULL)
#' @return - list of variance names and variances
#' @export
#' @family xmu internal not for end user
#' @family Graphviz
xmu_dot_make_residuals <- function(mxMat, latents = NULL, fixed = TRUE, digits = 2, resid = c("circle", "line"), pt = NULL, std = FALSE, uncertainty = c("none", "SE", "MLR", "CI"), cis = NULL) {
	mxMat_vals   = mxMat$values
	mxMat_free   = mxMat$free
	mxMat_labels = mxMat$labels
	mxMat_rows = dimnames(mxMat_free)[[1]]
	mxMat_cols = dimnames(mxMat_free)[[2]]
	uncertainty = match.arg(uncertainty)
	matName = mxMat$name
	commaSep = paste0(umx_set_separator(silent = TRUE), " ")

	variances = c()
	varianceNames = c()
	for(to in mxMat_rows ) { # rows
		lowerVars  = mxMat_rows[1:match(to, mxMat_rows)]
		for(from in lowerVars) { # columns
			thisPathLabel = mxMat_labels[to, from]
			thisPathFree  = mxMat_free[to, from]
			thisPathVal   = round(mxMat_vals[to, from], digits)

			if(thisPathFree){ prefix = "" } else { prefix = "@" }
			if (isTRUE(thisPathFree || (fixed && (!is.na(thisPathVal) && thisPathVal != 0)))) {
				if((to == from)) {
					# Find matching row in pt
					rowMatch = FALSE
					if (!is.null(pt)) {
						matchIdx = which(pt$matrix == matName & pt$row == to & pt$col == from)
						if (length(matchIdx) == 1) {
							rowMatch = TRUE
							estVal = ifelse(std, pt[matchIdx, "Std.Estimate"], pt[matchIdx, "Estimate"])
							seVal  = suppressWarnings(as.numeric(ifelse(std, pt[matchIdx, "Std.SE"], pt[matchIdx, "SE"])))
						}
					}
					
					# A computed profile interval belongs to the raw free parameter. It is drawn even when uncertainty is "none". It is not drawn on a standardized path.
					valStr = prefix
					profileLabel = thisPathLabel
					if (rowMatch) {
						pLabelName = pt[matchIdx, "name"]
						if (length(pLabelName) == 1 && !is.na(pLabelName)) {
							profileLabel = pLabelName
						}
					}
					profileHit = FALSE
					if (!isTRUE(std) && length(profileLabel) == 1 && !is.na(profileLabel) && !is.null(cis) && profileLabel %in% rownames(cis)) {
						lbound = as.numeric(cis[profileLabel, "lbound"])[1]
						ubound = as.numeric(cis[profileLabel, "ubound"])[1]
						if (is.finite(lbound) && is.finite(ubound)) {
							ciEst = as.numeric(cis[profileLabel, "estimate"])[1]
							shown = if (is.finite(ciEst)) round(ciEst, digits) else thisPathVal
							valStr = paste0(valStr, shown, " [", round(lbound, digits), commaSep, round(ubound, digits), "]")
							profileHit = TRUE
						}
					}
					if (!profileHit) {
						if (rowMatch) {
							estVal = round(estVal, digits)
							if (uncertainty %in% c("SE", "MLR")) {
								if (!is.na(seVal)) {
									valStr = paste0(valStr, estVal, " (", round(seVal, digits), ")")
								} else {
									valStr = paste0(valStr, estVal)
								}
							} else {
								# "none", and "CI" without a stored interval, show the bare estimate
								valStr = paste0(valStr, estVal)
							}
						} else {
							valStr = paste0(valStr, thisPathVal)
						}
					}

					if(resid =="circle"){
						if(from %in% latents){
							circleString = paste0(from, ' -> ', from, '[label="', valStr, '", dir=both, headport=n, tailport=n]')
						} else {
							circleString = paste0(from, ' -> ', from, '[label="', valStr, '", dir=both, headport=s, tailport=s]')
						}
						variances = append(variances, circleString)
					} else if(resid =="line"){
						varianceNames = append(varianceNames, paste0(from, '_var'))
						variances = append(variances, paste0(from, '_var [label="', valStr, '", shape = plaintext]'))
					}					
				}
			}
		}
	}
	return(list(varianceNames = varianceNames, variances = variances))
}

#' xmu_dot_make_paths (not for end users)
#'
#' Makes graphviz paths
#'
#' @param mxMat An mxMatrix
#' @param stringIn Input string
#' @param heads 1 or 2 arrows (default NULL - you must set this)
#' @param fixed Whether show fixed values or not (defaults to TRUE)
#' @param comment A comment to include
#' @param showResiduals Whether to show residuals
#' @param labels show labels on the path? ("none", "labels", "both")
#' @param digits how many digits to report
#' @param pt Parameter table for lookup of estimates and SEs/CIs (defaults to NULL)
#' @param std Whether values should be standardized (defaults to FALSE)
#' @param uncertainty Type of uncertainty to display (defaults to "none"). A computed profile interval on a raw free parameter is drawn in any mode except "SE" and "MLR". It is not drawn when `std` is TRUE.
#' @param cis Matrix of confidence intervals (defaults to NULL)
#' @return - string
#' @export
#' @family xmu internal not for end user
#' @family Graphviz
xmu_dot_make_paths <- function(mxMat, stringIn, heads = NULL, fixed = TRUE, comment = "More paths", showResiduals = TRUE, labels = "labels", digits = 2, pt = NULL, std = FALSE, uncertainty = c("none", "SE", "MLR", "CI"), cis = NULL) {
	if(is.null(heads)){
		stop("You must set 'heads' to 1 or 2 (was NULL)")
	}
	if(!heads %in% 1:2){
		stop("You must set 'heads' to 1 or 2: was ", heads)
	}
	mxMat_vals   = mxMat$values
	mxMat_free   = mxMat$free
	mxMat_labels = mxMat$labels
	mxMat_rows   = dimnames(mxMat_free)[[1]]
	mxMat_cols   = dimnames(mxMat_free)[[2]]
	uncertainty = match.arg(uncertainty)
	matName = mxMat$name
	commaSep = paste0(umx_set_separator(silent = TRUE), " ")

	if(!is.null(comment)){
		stringIn = paste0(stringIn, "\n\t# ", comment, "\n")
	}
	if(heads == 1){
		for(target in mxMat_rows ) {
			for(source in mxMat_cols) {
				thisPathLabel = mxMat_labels[target, source]
				thisPathFree  = mxMat_free[target, source]
				thisPathVal   = round(mxMat_vals[target, source], digits)
				labelStub     = ' [label="'
				prefix        = ifelse(thisPathFree, "", "@")

				if (isTRUE(thisPathFree || (fixed && (!is.na(thisPathVal) && thisPathVal != 0)))) {
					# Find matching row in pt
					rowMatch = FALSE
					if (!is.null(pt)) {
						matchIdx = which(pt$matrix == matName & pt$row == target & pt$col == source)
						if (length(matchIdx) == 1) {
							rowMatch = TRUE
							estVal = ifelse(std, pt[matchIdx, "Std.Estimate"], pt[matchIdx, "Estimate"])
							seVal  = suppressWarnings(as.numeric(ifelse(std, pt[matchIdx, "Std.SE"], pt[matchIdx, "SE"])))
						}
					}
					
					# A computed profile interval belongs to the raw free parameter. It is drawn even when uncertainty is "none". It is not drawn on a standardized path.
					valStr = prefix
					profileLabel = thisPathLabel
					if (rowMatch) {
						pLabelName = pt[matchIdx, "name"]
						if (length(pLabelName) == 1 && !is.na(pLabelName)) {
							profileLabel = pLabelName
						}
					}
					profileHit = FALSE
					if (!isTRUE(std) && length(profileLabel) == 1 && !is.na(profileLabel) && !is.null(cis) && profileLabel %in% rownames(cis)) {
						lbound = as.numeric(cis[profileLabel, "lbound"])[1]
						ubound = as.numeric(cis[profileLabel, "ubound"])[1]
						if (is.finite(lbound) && is.finite(ubound)) {
							ciEst = as.numeric(cis[profileLabel, "estimate"])[1]
							shown = if (is.finite(ciEst)) round(ciEst, digits) else thisPathVal
							valStr = paste0(valStr, shown, " [", round(lbound, digits), commaSep, round(ubound, digits), "]")
							profileHit = TRUE
						}
					}
					if (!profileHit) {
						if (rowMatch) {
							estVal = round(estVal, digits)
							if (uncertainty %in% c("SE", "MLR")) {
								if (!is.na(seVal)) {
									valStr = paste0(valStr, estVal, " (", round(seVal, digits), ")")
								} else {
									valStr = paste0(valStr, estVal)
								}
							} else {
								# "none", and "CI" without a stored interval, show the bare estimate
								valStr = paste0(valStr, estVal)
							}
						} else {
							valStr = paste0(valStr, thisPathVal)
						}
					}

					if(labels == "both"){
						stringIn = paste0(stringIn, "\t", source, " -> ", target, labelStub, thisPathLabel, "=", valStr, "\"];\n")
					} else if(labels == "labels"){
						stringIn = paste0(stringIn, "\t", source, " -> ", target, labelStub, thisPathLabel, "\"];\n")
					}else {
						# labels = "none"
						stringIn = paste0(stringIn, "\t", source, " -> ", target, labelStub, valStr, "\"];\n")
					}
					
				}
			}
		}
	} else {
		# heads = 2
		for(target in mxMat_rows ) { # rows
			lowerVars  = mxMat_rows[1:match(target, mxMat_rows)]
			for(source in lowerVars) { # columns
				thisPathLabel = mxMat_labels[target, source]
				thisPathFree  = mxMat_free[target, source]
				thisPathVal   = round(mxMat_vals[target, source], digits)

				if(thisPathFree){ prefix = "" } else { prefix = "@" }

				if (isTRUE(thisPathFree || (fixed && (!is.na(thisPathVal) && thisPathVal != 0)))) {
					if(target == source) {
						if(showResiduals){
							stringIn = paste0(stringIn, "\t", source, "_var -> ", target, ";\n")
						}
					} else {
						# Find matching row in pt
						rowMatch = FALSE
						if (!is.null(pt)) {
							matchIdx = which(pt$matrix == matName & pt$row == target & pt$col == source)
							if (length(matchIdx) == 1) {
								rowMatch = TRUE
								estVal = ifelse(std, pt[matchIdx, "Std.Estimate"], pt[matchIdx, "Estimate"])
								seVal  = suppressWarnings(as.numeric(ifelse(std, pt[matchIdx, "Std.SE"], pt[matchIdx, "SE"])))
							}
						}
						
						# A computed profile interval belongs to the raw free parameter. It is drawn even when uncertainty is "none". It is not drawn on a standardized path.
						valStr = prefix
						profileLabel = thisPathLabel
						if (rowMatch) {
							pLabelName = pt[matchIdx, "name"]
							if (length(pLabelName) == 1 && !is.na(pLabelName)) {
								profileLabel = pLabelName
							}
						}
						profileHit = FALSE
						if (!isTRUE(std) && length(profileLabel) == 1 && !is.na(profileLabel) && !is.null(cis) && profileLabel %in% rownames(cis)) {
							lbound = as.numeric(cis[profileLabel, "lbound"])[1]
							ubound = as.numeric(cis[profileLabel, "ubound"])[1]
							if (is.finite(lbound) && is.finite(ubound)) {
								ciEst = as.numeric(cis[profileLabel, "estimate"])[1]
								shown = if (is.finite(ciEst)) round(ciEst, digits) else thisPathVal
								valStr = paste0(valStr, shown, " [", round(lbound, digits), commaSep, round(ubound, digits), "]")
								profileHit = TRUE
							}
						}
						if (!profileHit) {
							if (rowMatch) {
								estVal = round(estVal, digits)
								if (uncertainty %in% c("SE", "MLR")) {
									if (!is.na(seVal)) {
										valStr = paste0(valStr, estVal, " (", round(seVal, digits), ")")
									} else {
										valStr = paste0(valStr, estVal)
									}
								} else {
									# "none", and "CI" without a stored interval, show the bare estimate
									valStr = paste0(valStr, estVal)
								}
							} else {
								valStr = paste0(valStr, thisPathVal)
							}
						}

						if(labels == "both"){
							stringIn = paste0(stringIn, "\t", source, " -> ", target, ' [dir=both, label="', thisPathLabel, "=", valStr, "\"];\n")
						} else if(labels == "labels"){
							stringIn = paste0(stringIn, "\t", source, " -> ", target, ' [dir=both, label="', thisPathLabel, "\"];\n")
						}else {
							# labels = "none"
							stringIn = paste0(stringIn, "\t", source, " -> ", target, ' [dir=both, label="', valStr, "\"];\n")
						}
					}
				}
			}
		}
	}
	return(stringIn)
}

# handle sem-style strings

xmu_string2path <- function(from) {
	# TODO implement sem strings to umxPaths
	if(!is.null(from)){
		if(length(from) > 1){
			isSEMstyle = grepl("[<>]", x = from[1])	
		} else {
			isSEMstyle = grepl("[<>]", x = from)				
		}
		if(isSEMstyle){
			message("sem-style string syntax not yet implemented. In the mean time, try other features, such as fixedAt = , with, var, means = , fixFirst = ")
			# A with B; A to B
			if("from contains an arrow"){
				# parse into paths
			} else {
				if(!is.null(with)){
					to      = with
					arrows  = 2
					connect = "single"
				} else {
					to      = to
					arrows  = 1
					connect = "single"
				}
			}	
			a = "A ->B;A<-B; A>B; A --> B
			A<->B"
			# remove newlines, replacing with ;
			allOneLine = gsub("\n+", ";", a, ignore.case = TRUE)
			# regularizedArrows = gsub("[ \t]?^<-?>[ \t]?", "->", allOneLine, ignore.case = TRUE)
			# regularizedArrows = gsub("[ \t]?-?>[ \t]?", "<-", regularizedArrows, ignore.case = TRUE)
			pathList = umx_explode(";", allOneLine)
			for (aPath in pathList) {
				if(length(umx_explode("<->", aPath))==3){
					# bivariate
					parts = umx_explode("<->", aPath)
					# not finished, obviously...
					mxPath(from = umx_trim(parts[1]))
				} else if(length(umx_explode("->", aPath))==3){
					# from to
				} else if(length(umx_explode("<-", aPath))==3){
					# to from
				}else{
					# bad line
				}
			}
			umx_explode("", a)
		}
	}
}


#' Convert an "A_r1c1"-style label to a bracket address.
#'
#' Takes a label like "A_r1c1" and returns "A\[1,1\]"
#'
#' @param label A umx style row col label
#' @param dotprefix Dot address prefix for label (e.g., "ai"
#' @param suffix e.g. "_std" default = "")
#' @return - label e.g. "ai\[1,1\]"
#' @export
#' @family xmu internal not for end user
#' @references <https://tbates.github.io>, <https://github.com/tbates/umx>
#' @examples
#' xmu_rclabel_2_bracket_address(label = "A_r1c1") #A[1,1]
#' xmu_rclabel_2_bracket_address(label = "A_r10c1")
#' xmu_rclabel_2_bracket_address(label = "A_r1c1", dotprefix = "model.top")
#' xmu_rclabel_2_bracket_address("A_r1c1", suffix= "_std")
#' xmu_rclabel_2_bracket_address("A_r1c1", dotprefix="myModel", suffix="_std")
#'
xmu_rclabel_2_bracket_address <- function(label, dotprefix = "", suffix = "") {
	grepStr = '^(.*)_r([0-9]+)c([0-9]+)$' # 1 = matrix names, 2 = row, 3 = column
	if(!dotprefix == ""){
		dotprefix = paste0(dotprefix, ".")
	}
	mat = sub(x = label, pattern = grepStr, replacement = '\\1', perl = TRUE);
	row = sub(x = label, pattern = grepStr, replacement = '\\2', perl = TRUE);
	col = sub(x = label, pattern = grepStr, replacement = '\\3', perl = TRUE);
	# prefix = "top."
	label = paste0(dotprefix, mat, suffix, "[", row, ",", col, "]")
	return(label)
}

#' Convert a bracket address into an A_rXcX-style label.
#'
#' Takes a label like A\[1,1\] and returns "A_r1c1".
#'
#' @param label A bracket label
#' @param keepPrefix Keep any prefix found e.g. "model.top"
#' @return - label e.g. "ai_r1c1"
#' @export
#' @family xmu internal not for end user
#' @references <https://tbates.github.io>, <https://github.com/tbates/umx>
#' @examples
#' xmu_bracket_address2rclabel(label = "A[1,1]")
#' xmu_bracket_address2rclabel(label = "top.A[1,1]")
#' xmu_bracket_address2rclabel(label = "A_std[1,1]")
#'
xmu_bracket_address2rclabel <- function(label, keepPrefix = TRUE) {
	grepStr = "^(.*\\.)?(.+)\\[([0-9]+),([0-9]+)\\]" # 1 = matrix names, 2 = row, 3 = column
	prefix  = sub(x = label, pattern = grepStr, replacement = '\\1', perl = TRUE);
	mat     = sub(x = label, pattern = grepStr, replacement = '\\2', perl = TRUE);
	row     = sub(x = label, pattern = grepStr, replacement = '\\3', perl = TRUE);
	col     = sub(x = label, pattern = grepStr, replacement = '\\4', perl = TRUE);
	# prefix = "top."
	if(keepPrefix){
		label = paste0(prefix, mat, "[", row, ",", col, "]")
	} else {
		label = paste0(mat, "[", row, ",", col, "]")
	}
	return(label)
}

#' Look up and report CIs for free parameters
#'
#' Look up CIs for free parameters in a model, and return as APA-formatted text string.
#' If std are available, then these are reported.
#'
#' @param model an [OpenMx::mxModel()] to get CIs from
#' @param label the label of the cell to interrogate for a CI, e.g. "ai_r1c1"
#' @param prefix The submodel to look in (default = "top.")
#' @param suffix The suffix for algebras when standardized (default = "_std")
#' @param SEstyle If TRUE, report "b(se)" instead of b CI95\[l,u\] (default = FALSE) If "mxSE" compute these.
#' @param digits Rounding digits.
#' @param verbose = FALSE
#' @return - the CI string, e.g. ".73\[-.20, .98\]" or .73(.10)
#' @export
#' @family xmu internal not for end user
#' @references <https://tbates.github.io>, <https://github.com/tbates/umx>
#' @examples
#' \dontrun{
#' require(umx); data(demoOneFactor)
#' manifests = names(demoOneFactor)
#'
#' tmp = umxRAM("get_CI_example", data = demoOneFactor, type = "cov",
#' 	umxPath("G", to = manifests),
#' 	umxPath(var = manifests),
#' 	umxPath(var = "G", fixedAt = 1)
#' )
#' tmp = umxCI(tmp, run= "yes")
#' 
#' # Get CI by parameter label
#' xmu_get_CI(model= tmp, "x1_with_x1")
#' xmu_get_CI(model= tmp, "x1_with_x1", SEstyle = TRUE, digits = 3)
#' 
#' # prefix (submodel) and suffix (e.g. std) are ignored if not needed
#' xmu_get_CI(model= tmp, "x1_with_x1", prefix = "top.", suffix = "_std")
#' 
#' xmu_get_CI(fit_IP, label = "ai_r1c1", prefix = "top.", suffix = "_std")
#' xmu_get_CI(fit_IP, label = "ai_r1c1", prefix = "top.", SEstyle = TRUE, suffix = "_std")
#' }
#'
xmu_get_CI <- function(model, label, prefix = "top.", suffix = "_std", digits = 2, SEstyle = FALSE, verbose= FALSE){
	# TODO xmu_get_CI: Add choice of separator for CI (stash as preference) (easy)
	if(!umx_has_CIs(model) && SEstyle != "mxSE"){
		if(verbose){ message("no CIs") }
		return(NA)
	} else {
		# We want "top.ai_std[1,1]" from "ai_r1c1"
		result = tryCatch({
			if(SEstyle == "mxSE"){
				if (grepl("^(.+)_r([0-9]+)c([0-9]+)$", label)) {
					mat_name = sub("^(.+)_r([0-9]+)c([0-9]+)$", "\\1", label)
					row_num  = as.numeric(sub("^(.+)_r([0-9]+)c([0-9]+)$", "\\2", label))
					col_num  = as.numeric(sub("^(.+)_r([0-9]+)c([0-9]+)$", "\\3", label))
					
					candidates = c(
						paste0(prefix, mat_name, suffix, "[", row_num, ",", col_num, "]"),
						paste0(prefix, mat_name, "[", row_num, ",", col_num, "]"),
						paste0(mat_name, suffix, "[", row_num, ",", col_num, "]"),
						paste0(mat_name, "[", row_num, ",", col_num, "]")
					)
				} else {
					candidates = c(paste0(prefix, label), label)
				}
				
				se  = NA
				est = NA
				for (candidate in candidates) {
					se_val = tryCatch({
						mxSE(candidate, model, silent = TRUE)[1, 1]
					}, error = function(e) { NA })
					
					if (!is.na(se_val)) {
						se = se_val
						if (grepl("^(.+)\\[([0-9]+),([0-9]+)\\]$", candidate)) {
							cand_mat = sub("^(.+)\\[([0-9]+),([0-9]+)\\]$", "\\1", candidate)
							cand_row = as.numeric(sub("^(.+)\\[([0-9]+),([0-9]+)\\]$", "\\2", candidate))
							cand_col = as.numeric(sub("^(.+)\\[([0-9]+),([0-9]+)\\]$", "\\3", candidate))
							est = tryCatch({
								mxEvalByName(cand_mat, model)[cand_row, cand_col]
							}, error = function(e) { NA })
						} else {
							est = tryCatch({
								mxEvalByName(candidate, model)[1, 1]
							}, error = function(e) { NA })
						}
						break
					}
				}
				
				if (is.na(se) || is.na(est)) {
					return(NA)
				}
				
				APAstr = paste0(round(est, digits), "\n(", round(se, digits), ")")
				return(APAstr)
			} else {
				CIlist = model$output$confidenceIntervals
				intervalNames = dimnames(CIlist)[[1]]
				if(label %in% intervalNames){
					# Easy case - the actual cell label was given, and will have been used by OpenMx to label the CI
					check = label
				} else if (grepl("^(.+)_r([0-9]+)c([0-9]+)$", label)) {
					# Convert e.g. "as_r1c1" to bracket addresses like "top.as_std[1,1]" or "top.as[1,1]"
					mat_name = sub("^(.+)_r([0-9]+)c([0-9]+)$", "\\1", label)
					row_num  = sub("^(.+)_r([0-9]+)c([0-9]+)$", "\\2", label)
					col_num  = sub("^(.+)_r([0-9]+)c([0-9]+)$", "\\3", label)
					
					candidates = c(
						paste0(prefix, mat_name, suffix, "[", row_num, ",", col_num, "]"),
						paste0(prefix, mat_name, "[", row_num, ",", col_num, "]"),
						paste0(mat_name, suffix, "[", row_num, ",", col_num, "]"),
						paste0(mat_name, "[", row_num, ",", col_num, "]")
					)
					
					match_idx = which(candidates %in% intervalNames)
					if (length(match_idx) > 0) {
						check = candidates[match_idx[1]]
					} else {
						check = label
					}
				}else{
					# Probably an auto-bracket-labelled CI e.g. "top.A_std[1,3]", in which case label would be "A_r1c3"
					# TODO this needs fixing.. what are we looking for?
					dimIndex    = xmu_bracket_address2rclabel(label, keepPrefix = TRUE)
					dimNoSuffix = xmu_bracket_address2rclabel(label, keepPrefix = FALSE)

					if(dimIndex %in% intervalNames){
						check = dimIndex
					} else {
						check = dimNoSuffix
					}
				}
				if (is.na(CIlist[check, "lbound"]) && is.na(CIlist[check, "ubound"])) {
					return(NA)
				}
				if(SEstyle){
					est = CIlist[check, "estimate"]
					if(is.na(CIlist[check, "lbound"])){
						# no lbound found: use ubound to form SE (SE not defined if ubound also NA :-(
						DIFF = (CIlist[check, "ubound"] - est)
					} else if (is.na(CIlist[check, "ubound"])){
						# lbound, but no ubound: use lbound to form SE
						DIFF = (est - CIlist[check, "lbound"])
					}else{
						# Both bounds present: average to get an SE
						DIFF = mean(c( (CIlist[check, "ubound"] - est), (est - CIlist[check, "lbound"]) ))
					}
				   # DIFF is a half-width, so divide by 1.96 (not 3.92) to recover the SE
			   APAstr = paste0(round(est, digits), "\n(", round(DIFF/1.96, digits), ")")
				} else {
				   APAstr = paste0(
						umx_APA_pval(CIlist[check, "estimate"], min = -1, digits = digits), "\n[",
						umx_APA_pval(CIlist[check, "lbound"]  , min = -1, digits = digits)  , ", ",
						umx_APA_pval(CIlist[check, "ubound"]  , min = -1, digits = digits)  , "]"
				   )
				}
			   return(APAstr)
			}
		}, warning = function(cond) {
			if(verbose){
				message(paste0("warning ", cond, " for CI ", omxQuotes(label)))
			}
		    return(NA) 
		}, error = function(cond) {
			if(verbose){
				message(paste0("error: ", cond, " for CI ", omxQuotes(label), "\n",
				"dimIndex = ", dimIndex))
				print(intervalNames)
			}
		    return(NA) 
		}, finally = {
		    # cleanup-code
		})
		return(result)
	}
	# if estimate differs...
}

# =================
# = TABLE HELPERS =
# =================
xmu_style_kable <- function(tb, style, html_font = NULL, bootstrap_options=bootstrap_options, lightable_options = lightable_options, full_width = FALSE) {
	if(is.null(html_font)){
		if(style == "classic"){
			tb = kable_classic(tb, full_width = full_width, bootstrap_options=bootstrap_options, lightable_options = lightable_options)
		} else if(style == "classic_2"){
			tb = kable_classic_2(tb, full_width = full_width, bootstrap_options=bootstrap_options, lightable_options = lightable_options)
		} else if(style == "minimal"){
			tb = kable_minimal(tb, full_width = full_width, bootstrap_options=bootstrap_options, lightable_options = lightable_options)
		} else if(style == "material"){
			tb = kable_material(tb, full_width = full_width, bootstrap_options=bootstrap_options, lightable_options = lightable_options)
		} else if(style == "material_dark"){
			tb = kable_material_dark(tb, full_width = full_width, bootstrap_options=bootstrap_options, lightable_options = lightable_options)
		} else if(style == "paper"){
			tb = kable_paper(tb, full_width = full_width, bootstrap_options=bootstrap_options, lightable_options = lightable_options)
		}
	}else{
		if(style == "classic"){
			tb = kable_classic(tb, full_width = full_width, html_font = html_font, bootstrap_options=bootstrap_options, lightable_options = lightable_options)
		} else if(style == "classic_2"){
			tb = kable_classic_2(tb, full_width = full_width, html_font = html_font, bootstrap_options=bootstrap_options, lightable_options = lightable_options)
		} else if(style == "minimal"){
			tb = kable_minimal(tb, full_width = full_width, html_font = html_font, bootstrap_options=bootstrap_options, lightable_options = lightable_options)
		} else if(style == "material"){
			tb = kable_material(tb, full_width = full_width, html_font = html_font, bootstrap_options=bootstrap_options, lightable_options = lightable_options)
		} else if(style == "material_dark"){
			tb = kable_material_dark(tb, full_width = full_width, html_font = html_font, bootstrap_options=bootstrap_options, lightable_options = lightable_options)
		} else if(style == "paper"){
			tb = kable_paper(tb, full_width = full_width, html_font = html_font, bootstrap_options=bootstrap_options, lightable_options = lightable_options)
		}
	}
}


#' xmu_robust_ML_fit
#'
#' Computes Satorra-Bentler (1994) robust scaling corrections and Brosseau-Liard & Savalei (2012)
#' robust fit indices (CFI, TLI, RMSEA) for Maximum Likelihood models with raw continuous complete or incomplete (FIML) data.
#'
#' The robust scaling correction factor \eqn{c} is computed using the difference between the trace of the saturated model
#' and the trace of the fitted model, scaled by the degrees of freedom:
#' \deqn{c = \frac{\mathrm{tr}(J_{\mathrm{saturated}}^{-1} B_{\mathrm{saturated}}) - \mathrm{tr}(J_{\mathrm{model}}^{-1} B_{\mathrm{model}})}{d}}{c = (tr(J_saturated^-1 B_saturated) - tr(J_model^-1 B_model)) / d}
#' where \eqn{J = H/2} is the observed information matrix (reconciled from the Hessian \eqn{H} of \eqn{-2\ln L}) and \eqn{B = G^T G} is the
#' outer product of the individual log-likelihood row gradients. Because OpenMx optimizes \eqn{-2\ln L} and \eqn{G} contains the row gradients
#' of \eqn{-2\ln L_i} (which is 2 times the score \eqn{s_i}), the matrix product \eqn{(H/2)^{-1} B} scales to \eqn{4 J^{-1} K}. Thus, dividing by
#' \eqn{4 \times d} scales the difference of these traces back to the Satorra-Bentler / Yuan-Bentler expectation scale.
#'
#' Robust RMSEA is computed using Equation (5) of Brosseau-Liard, Savalei, and Li (2012):
#' \deqn{\mathrm{RMSEA}_{\mathrm{robust}} = \sqrt{\max\left(0, \frac{\chi^2_{\mathrm{raw}} / N}{df} - \frac{c_{\mathrm{model}}}{N}\right)}}{RMSEA_robust = sqrt(max(0, (chi^2_raw / N) / df - c_model / N))}
#'
#' @param model An [OpenMx::mxModel()] fitted with ML.
#' @param refModels Reference models (Independence and Saturated models) to calculate incremental fit indices.
#' @return A list containing scaling factors and adjusted robust fit statistics, or NULL if robust adjustments are not supported.
#' @export
#' @family xmu internal not for end user
xmu_robust_ML_fit <- function(model, refModels = NULL) {
	# 1. Guard check: Only raw data supported
	if (is.null(model$data) || model$data$type != "raw") {
		return(NULL)
	}

	observedData = model$data$observed
	if (is.null(observedData)) {
		return(NULL)
	}

	if (any(sapply(observedData, is.ordered))) {
		warning("Robust ML (MLR) fit scaling is not statistically defined for ordinal FIML models. You should rely on the standard SEs (umx ordinal FIML is powerful), or perhaps explore bootstrapping or DWLS if appropriate.")
		return(NULL)
	}

	manifests = model$manifestVars
	if (is.null(manifests) || length(manifests) == 0) {
		manifests = colnames(observedData)
	}

	modelData = observedData[, manifests, drop = FALSE]


	# 2. Extract reference models (Saturated and Independence)
	mSat = NULL
	mInd = NULL
	if (!is.null(refModels) && !is.logical(refModels)) {
		satName = grep("Saturated", names(refModels), value = TRUE)
		if (length(satName) > 0) mSat = refModels[[satName]]
		indName = grep("Independence", names(refModels), value = TRUE)
		if (length(indName) > 0) mInd = refModels[[indName]]
	} else if (!identical(refModels, FALSE)) {
		refModelsGenerated = tryCatch(xmu_mxRefModels(model, run = TRUE, beginMessage = FALSE), error = function(e) NULL)
		if(!is.null(refModelsGenerated)){
			satName = grep("Saturated", names(refModelsGenerated), value = TRUE)
			if (length(satName) > 0) mSat = refModelsGenerated[[satName]]
			indName = grep("Independence", names(refModelsGenerated), value = TRUE)
			if (length(indName) > 0) mInd = refModelsGenerated[[indName]]
		}
	}

	summaryModel = summary(model)
	
	# Calculate SEM dfVal if mSat is available, otherwise fall back to raw df
	dfVal = summaryModel$degreesOfFreedom
	if (!is.null(mSat)) {
		dfVal = summary(model)$degreesOfFreedom - summary(mSat)$degreesOfFreedom
	}
	if (is.null(dfVal) || is.na(dfVal) || dfVal < 0) {
		dfVal = 0
	}

	# Extract raw chi-square
	chiRaw = summaryModel$Chi
	if (!is.null(mSat) && !is.null(mSat@output)) {
		chiRaw = model@output$fit - mSat@output$fit
	}
	if (is.null(chiRaw) || is.na(chiRaw) || chiRaw < 0) {
		chiRaw = 0
	}

	N = model$data$numObs
	if (is.null(N) || length(N) == 0) {
		N = nrow(observedData)
	}

	# 3. Check for imxRowGradients and extract row-wise gradients G
	if (!exists("imxRowGradients", envir = asNamespace("OpenMx"))) {
		return(NULL)
	}

	hasUseCpp = "useCpp" %in% names(formals(OpenMx::imxRowGradients))
	G = tryCatch({
		if (hasUseCpp) {
			OpenMx::imxRowGradients(model, useCpp = TRUE)
		} else {
			OpenMx::imxRowGradients(model)
		}
	}, error = function(e) {
		NULL
	})

	if (is.null(G)) {
		return(NULL)
	}

	# 4. Extract Hessian matrix H
	H = model@output$hessian
	if (is.null(H) || any(is.na(H)) || nrow(H) == 0) {
		return(NULL)
	}

	# 5. Information matrix inverse (Bread): Solve for H_inv
	HInv = tryCatch(solve(H / 2), error = function(e) NULL)
	if (is.null(HInv)) {
		return(NULL)
	}

	# 6. Meat matrix: B = G^T * G
	B = t(G) %*% G

	# 7. Compute Saturated model trace for Yuan-Bentler MLR scaling
	traceSat = NA
	if (!is.null(mSat)) {
		mSat = OpenMx::mxModel(mSat)
		mSat@options[["Calculate Hessian"]] = "Yes"
		mSat@options[["Standard Errors"]] = "Yes"
		mSat = tryCatch(mxRun(mSat, silent = TRUE), error = function(e) NULL)
		
		if (!is.null(mSat) && !is.null(mSat@output)) {
			GSat = tryCatch({
				if (hasUseCpp) {
					OpenMx::imxRowGradients(mSat, useCpp = TRUE)
				} else {
					OpenMx::imxRowGradients(mSat)
				}
			}, error = function(e) NULL)

			HSat = mSat@output$hessian
			if (!is.null(GSat) && !is.null(HSat) && !any(is.na(HSat)) && nrow(HSat) > 0) {
				HSatInv = tryCatch(solve(HSat / 2), error = function(e) NULL)
				if (!is.null(HSatInv)) {
					BSat = t(GSat) %*% GSat
					traceSat = tryCatch(sum(diag(HSatInv %*% BSat)), error = function(e) NULL)
					traceSat = as.numeric(traceSat)
				}
			}
		}
	}

	# 8. Compute target scaling factor cFactor
	traceModel = sum(diag(HInv %*% B))
	cFactor = 1
	if (!is.na(traceSat) && !is.null(traceSat) && dfVal > 0) {
		cFactor = (traceSat - traceModel) / (4 * dfVal)
		cFactor = as.numeric(cFactor)
	} else if (dfVal > 0) {
		# Fallback to simple parameter-space scaling if saturated model is not run
		cFactor = traceModel / (4 * dfVal)
		cFactor = as.numeric(cFactor)
	}
	if (length(cFactor) == 0 || is.na(cFactor) || is.nan(cFactor) || cFactor <= 0) {
		return(NULL)
	}

	# 9. Compute baseline (Independence) model scaling factor cNull
	cNull = 1
	chiNull = NA
	dfNull = NA

	if (!is.null(mInd)) {
		# Reconstruct mInd to ensure it is S4
		mInd = OpenMx::mxModel(mInd)
		mInd@options[["Calculate Hessian"]] = "Yes"
		mInd@options[["Standard Errors"]] = "Yes"
		mInd = tryCatch(mxRun(mInd, silent = TRUE), error = function(e) NULL)
		
		if (!is.null(mInd) && !is.null(mInd@output)) {
			if (!is.null(mSat) && !is.null(mSat@output)) {
				chiNull = mInd@output$fit - mSat@output$fit
				dfNull = summary(mInd)$degreesOfFreedom - summary(mSat)$degreesOfFreedom
			}
			if (is.null(chiNull) || is.na(chiNull) || chiNull < 0) {
				chiNull = 0
			}
			if (is.null(dfNull) || is.na(dfNull) || dfNull < 0) {
				dfNull = 0
			}

			GNull = tryCatch({
				if (hasUseCpp) {
					OpenMx::imxRowGradients(mInd, useCpp = TRUE)
				} else {
					OpenMx::imxRowGradients(mInd)
				}
			}, error = function(e) NULL)

			HNull = mInd@output$hessian
			if (!is.null(GNull) && !is.null(HNull) && !any(is.na(HNull)) && nrow(HNull) > 0) {
				HNullInv = tryCatch(solve(HNull / 2), error = function(e) NULL)
				if (!is.null(HNullInv)) {
					BNull = t(GNull) %*% GNull
					traceNull = tryCatch(sum(diag(HNullInv %*% BNull)), error = function(e) NULL)
					traceNull = as.numeric(traceNull)
					
					if (!is.na(traceSat) && !is.null(traceSat) && dfNull > 0) {
						cNull = (traceSat - traceNull) / (4 * dfNull)
						cNull = as.numeric(cNull)
					} else if (dfNull > 0) {
						cNull = traceNull / (4 * dfNull)
						cNull = as.numeric(cNull)
					}
				}
			}
		}
	}

	# 9. Brosseau-Liard & Savalei (2012) noncentrality robust adjustments
	chiScaled = chiRaw / cFactor
	chiNullScaled = chiNull / cNull

	lambdaModel = max(chiRaw - cFactor * dfVal, 0)
	
	cfiRobust = NA
	tliRobust = NA
	if (!is.na(chiNull) && !is.na(dfNull)) {
		lambdaNull = max(chiNull - cNull * dfNull, 0)
		if (lambdaNull > 0) {
			cfiRobust = 1 - (lambdaModel / lambdaNull)
			cfiRobust = max(0, min(1, cfiRobust))
			
			if (dfVal > 0) {
				tliRobust = 1 - ((lambdaModel / dfVal) / (lambdaNull / dfNull))
			}
		}
	}

	rmseaRobust = 0
	if (dfVal > 0) {
		rmseaRobust = sqrt(max(0, (chiRaw / N) / dfVal - cFactor / N))
	}

	res = list(
		scalingFactor = cFactor,
		scalingFactorNull = cNull,
		Chi = chiScaled,
		ChiDoF = dfVal,
		p = pchisq(chiScaled, dfVal, lower.tail = FALSE),
		CFI = cfiRobust,
		TLI = tliRobust,
		RMSEA = rmseaRobust
	)
	attr(res, "c_model") = cFactor
	attr(res, "c_null") = cNull
	return(res)
}


#' xmu_compare_robust_ML
#'
#' Computes Satorra-Bentler scaled difference tests (Satorra & Bentler 2001, 2010)
#' for nested ML models.
#'
#' @param model1 First [OpenMx::mxModel()].
#' @param model2 Second [OpenMx::mxModel()].
#' @return A list containing the robust difference fit statistic (diffFit), change in df (diffdf), p-value (p), and comparison scaling factor (scalingFactor).
#' @export
#' @family xmu internal not for end user
xmu_compare_robust_ML <- function(model1, model2) {
	# Get the saturated model to compute SEM degrees of freedom
	refModels = tryCatch(xmu_mxRefModels(model1, run = TRUE, beginMessage = FALSE), error = function(e) NULL)
	mSat = NULL
	if (!is.null(refModels)) {
		satName = grep("Saturated", names(refModels), value = TRUE)
		if (length(satName) > 0) mSat = refModels[[satName]]
	}

	# Compute SEM degrees of freedom
	df1 = summary(model1)$degreesOfFreedom
	df2 = summary(model2)$degreesOfFreedom
	if (!is.null(mSat)) {
		df1 = summary(model1)$degreesOfFreedom - summary(mSat)$degreesOfFreedom
		df2 = summary(model2)$degreesOfFreedom - summary(mSat)$degreesOfFreedom
	}

	if (df1 == df2) {
		return(NULL)
	}

	if (df1 < df2) {
		mBase = model1
		mNested = model2
		dfBase = df1
		dfNested = df2
	} else {
		mBase = model2
		mNested = model1
		dfBase = df2
		dfNested = df1
	}

	deltaDf = dfNested - dfBase
	
	# Compute raw difference chi-square directly using likelihood fit values
	chiBase = mBase@output$fit
	chiNested = mNested@output$fit
	deltaChiRaw = chiNested - chiBase

	# Compute scaling factors for base and nested models using xmu_robust_ML_fit
	resBase = xmu_robust_ML_fit(mBase)
	resNested = xmu_robust_ML_fit(mNested)

	if (is.null(resBase) || is.null(resNested)) {
		return(NULL)
	}

	cBase = resBase$scalingFactor
	cNested = resNested$scalingFactor

	# Satorra-Bentler (2001) scaled difference formula
	cD = (dfNested * cNested - dfBase * cBase) / deltaDf

	cD = as.numeric(cD)
	if (length(cD) == 0 || is.na(cD) || is.nan(cD) || cD <= 0) {
		cD = 1
	}

	diffFitRobust = deltaChiRaw / cD
	pValueRobust = pchisq(diffFitRobust, deltaDf, lower.tail = FALSE)

	res = list(
		diffFit = diffFitRobust,
		diffdf = deltaDf,
		p = pValueRobust,
		scalingFactor = cD
	)
	attr(res, "c_d") = cD
	return(res)
}

#' Topologically sort a graph based on from and to paths
#'
#' @description
#' Performs a topological sort on a set of nodes based on directional paths.
#' In structural equation modeling, processing sources (exogenous variables) first and
#' sinks (endogenous variables) last often ensures the `A` matrix is strictly lower
#' triangular (Recursive (acyclic) models are those whose path matrix can be arranged lower triangular).
#' This both speeds optimization (a triangular `A` inverts as a finite series (Bollen, 1989; Kahn, 1962; Neale et al., 2016).
#' OpenMx detects when `A` is strictly lower-triangular and uses a finite series to invert `(I - A)`
#' rather than (slower) general inversion.
#'
#' However, it also improves discovery: small but real path weights (such as we encounter in [umxGSEM()]) get clean gradient signal
#' instead of stalling at local minima in the dense coupled inverse. umx implements this rearrangement in [umxRAM()] and [umxRAM_DE()].
#' @param from Character vector of source nodes.
#' @param to Character vector of destination nodes.
#' @param nodes Character vector of all nodes to sort.
#' @return A character vector of the nodes sorted topologically. Nodes not involved in paths are appended.
#' @references
#' * Bollen, K. A. (1989). *Structural Equations with Latent Variables*. Wiley.
#' * Kahn, A. B. (1962). Topological sorting of large networks. *Communications of the ACM*, **5**, 558-562. \doi{10.1145/368996.369025}
#' * Neale, M. C., Hunter, M. D., Pritikin, J. N., Zahery, M., Brick, T. R., Kirkpatrick, R. M., Estabrook, R.,
#' Bates, T. C., Maes, H. H., & Boker, S. M. (2016). OpenMx 2.0: Extended structural equation and statistical modeling.
#' *Psychometrika*. \doi{10.1007/s11336-014-9435-8}.
#' @export
#' @family xmu internal not for end user
xmu_topo_sort <- function(from, to, nodes) {
	adj <- list()
	in_degree <- stats::setNames(rep(0, length(nodes)), nodes)
	for (n in nodes) adj[[n]] <- character(0)
	
	for (i in seq_along(from)) {
		u <- from[i]
		v <- to[i]
		if (u %in% nodes && v %in% nodes) {
			adj[[u]] <- c(adj[[u]], v)
			in_degree[v] <- in_degree[v] + 1
		}
	}
	
	Q <- names(in_degree)[in_degree == 0]
	sorted <- character(0)
	
	while(length(Q) > 0) {
		u <- Q[1]
		Q <- Q[-1]
		sorted <- c(sorted, u)
		
		for (v in adj[[u]]) {
			in_degree[v] <- in_degree[v] - 1
			if (in_degree[v] == 0) {
				Q <- c(Q, v)
			}
		}
	}
	
	leftovers <- names(in_degree)[in_degree > 0]
	
	# Reverse the sort so that sinks come first and sources come last.
	# Because OpenMx appends latent variables at the end, latent -> manifest paths
	# are inherently upper-triangular (from > to). Reversing the topological sort
	# guarantees manifest -> manifest paths are also upper-triangular, making
	# the entire A matrix strictly upper-triangular for smooth optimization!
	rev(c(sorted, leftovers))
}

