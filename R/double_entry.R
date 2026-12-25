#   Copyright 2016-2026 Timothy C. Bates
#
#   Licensed under the Apache License, Version 2.0 (the "License");
#   you may not use this file except in compliance with the License.
#   You may obtain a copy of the License at
#
#        http://www.apache.org/licenses/LICENSE-2.0
#
#   Unless required by applicable law or agreed to in writing, software
#   distributed under the License is distributed on an "AS IS" BASIS,
#   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
#   See the License for the specific language governing permissions and
#   limitations under the License.

#' Build a Double-Entry Censored Data ACE twin model
#'
#' @description
#' `umxACE_DE` implements a twin model for handling censored/floor-effect variables
#' using a "double-entry" strategy. Each censored variable is represented by a pair of columns:
#' one continuous (holding non-censored values) and one binary/ordinal (holding the censored indicator).
#' The path coefficients (A, C, E) are constrained to be equal across the two paired columns.
#'
#' Fully continuous variables may be mixed with double-entry pairs in `selDVs`
#' (e.g. `c("ht", "wt_cont", "wt_cens")`). Prepare the censored traits with
#' [umx_make_double_entry_data()]. At least one contiguous `_cont`/`_cens` pair is required;
#' for all-continuous models use [umxACE()].
#' 
#' **"Trust the Science" note**
#'
#' If you know the censoring value, keep fixCensorThresholds = "yes" / "auto" to lock that in.
#' Estimated-free threshold can "wander" wildly. Reserve it only for unknown cut, and even then treat 
#' estimated thresholds with suspicion. Free threshold will "run" but it is **not great** at 
#' recovering the true floor/threshold.
#'
#' @details
#' Double-entry modeling represents a floor- or ceiling-censored trait using an adjacent pair of manifest columns:
#' one continuous (`_cont`) and one binary/ordinal factor (`_cens`).
#'
#' *Likelihood Evaluation & Missingness Structure:*
#' Each individual contributes exactly one non-missing likelihood element for the censored trait:
#' 
#'  * **Non-censored cases** (\eqn{x > cut}{x > cut}): `_cont` contains the observed numeric value evaluated via the continuous normal density \eqn{f(x)}{f(x)}, while `_cens` is set to `NA`.
#'  * **Censored cases** (\eqn{x \le cut}{x <= cut}): `_cont` is set to `NA`, while `_cens` contains the ordinal factor level evaluated via the cumulative threshold probability \eqn{P(Y \le \tau)}{P(Y <= tau)}.
#'
#' Leaving `_cens` non-missing for observed continuous rows would double-count the tail density (evaluating both \eqn{f(x)}{f(x)} and \eqn{P(Y > \tau)}{P(Y > tau)} for the same individual), introducing artificial covariance dependencies and inflating density estimates.
#'
#' @param name The name of the model (defaults to "ACE").
#' @param selDVs Base names of variables to model. Include fully observed continuous traits by base name (e.g. `"ht"`). Include each censored trait as an adjacent pair of prepped names (e.g. `"wt_cont", "wt_cens"`). Prep censored data with [umx_make_double_entry_data()] first.
#' @param selCovs (optional) covariates to include from the data (do not include sep in names)
#' @param sep The separator in twin variable names, often "_T", e.g. "dep_T1".
#' @param dzData The DZ dataframe.
#' @param mzData The MZ dataframe.
#' @param fixCensorThresholds One of `"yes"` (default), `"auto"`, or `"no"`.
#'  `"yes"`: fix every double-entry pair from `censorCuts` and/or prep attribute `umxDoubleEntry`. `"auto"`: fix only pairs with a finite known cut in `censorCuts` or the prep attribute.  `"no"`: free binary thresholds.
#' @param censorCuts Optional named numeric vector (1-sided cuts, e.g. `c(wt = 0)`) or named list
#'   of length-1 or strictly increasing length-2 numeric vectors (two-sided floor + ceiling, e.g.
#'   `list(wt = c(lower = 7, upper = 13))`) on the **analysis scale** (after any scaling). Names may
#'   be trait base (`"wt"`), continuous base (`"wt_cont"`), or censored base (`"wt_cens"`). When
#'   non-`NULL`, `fixCensorThresholds` must be `"yes"` or `"auto"`; only the named pairs are fixed
#'   (partial `censorCuts` is allowed).
#' @param doubleEntrySuffix Suffixes for the continuous and censored variables (default = c("_cont", "_cens")).
#' @param type Analysis method one of c("Auto", "FIML", "cov", "cor", "WLS", "DWLS", "ULS")
#' @param data If provided, dzData and mzData are treated as levels of zyg to select() MZ and DZ data sets (default = NULL)
#' @param zyg If data provided, this column is used to select rows by zygosity (Default = "zygosity")
#' @param allContinuousMethod "cumulants" or "marginals". Used in all-continuous WLS data to determine if a means model needed.
#' @param autoRun Whether to run the model (default), or just to create it and return without running.
#' @param intervals Whether to run mxCI confidence intervals (default = FALSE)
#' @param tryHard Default ('no') uses normal mxRun. "yes" uses mxTryHard. Other options: "ordinal", "search", "auto" (picks to suit the model)
#' @param optimizer Optionally set the optimizer (default NULL does nothing).
#' @param nSib Number of siblings in a family (default = 2).
#' @param dzAr The DZ genetic correlation (defaults to .5, vary to examine assortative mating).
#' @param dzCr The DZ "C" correlation (defaults to 1: set to .25 to make an ADE model).
#' @param numObsDZ Number of DZ twins: Set this if you input covariance data.
#' @param numObsMZ Number of MZ twins: Set this if you input covariance data.
#' @param weightVar If provided, a vector objective will be used to weight the data. (default = NULL).
#' @param equateMeans Whether to equate the means across twins (defaults to TRUE).
#' @param boundDiag Numeric lbound for diagonal of the a, c, and e matrices. Defaults to 0.
#' @param addStd Whether to add the algebras to compute a std model (defaults to TRUE).
#' @param addCI Whether to add intervals to compute CIs (defaults to TRUE).
#' @return - [OpenMx::mxModel()] of subclass mxModel.ACE
#' @export
#' @family Twin Modeling Functions
#' @seealso - [umx_make_double_entry_data()], [umxACE()], [plot()], [umxSummary()], [umxModify()], [umxCompare()]
#' @examples
#' require(umx)
#'
#' ##################################
#' # Toy example 1: Threshold known #
#' ##################################
#'
#' # Weighing scales lowest value is 60kg, with lower values registering as 60kg.
#'
#' # NOTE: We first put height on a scale comparable to weight to ease estimation
#' data(twinData)
#' twinData[, c("ht1", "ht2")] = twinData[, c("ht1", "ht2")] *100 # metre->cm
#' 
#' clinic = twinData
#' clinic$wt1[!is.na(twinData$wt1) & (twinData$wt1 <= 60)] = 60
#' clinic$wt2[!is.na(twinData$wt2) & (twinData$wt2 <= 60)] = 60
#'
#' # Double-entry prep for weight (floor at 0) Creates "wt_cont*" and "wt_cens*"
#' prep = umx_make_double_entry_data(clinic, cols = list(wt = "<= 60"), sep = "")
#' 
#' mzData = prep[prep$zygosity %in% "MZFF", ]
#' dzData = prep[prep$zygosity %in% "DZFF", ]
#'
#' \donttest{
#' # 1. Correct mixed model: continuous height + double-entry censored weight
#' # Default: free thresholds. For known LOD, use fixCensorThresholds = "auto" or "yes"
#' # with censorCuts = c(wt = 0) (cut on analysis scale; means cont=cens equated).
#' 
#' mDE = umxACE_DE(name = "htWtDE", mzData = mzData, dzData = dzData, sep = "",
#' 	selDVs = c("ht", "wt_cont", "wt_cens"), tryHard = "yes")
#'
#' # Table: Model Fit Summary for 'htWtDE'
#' # 
#' # |Model  | EP|  -2LL|   df|   AIC|      BIC|
#' # |:------|--:|-----:|----:|-----:|--------:|
#' # |htWtDE | 11| 37082| 7781| 37104| 37165.51|
#'
#'
#' # Table: Standardized parameter estimates from a 2-trait double-entry Cholesky ACE model.
#' # A: additive genetic; C: common environment; E: unique environment.
#' # 
#' # |        |    a1|a2    |    c1|c2    |     e1|e2    |
#' # |:-------|-----:|:-----|-----:|:-----|------:|:-----|
#' # |ht      | 0.874|      | 0.373|      |  0.312|      |
#' # |wt_cens | 0.437|0.381 | 0.079|0.301 | -0.148|0.738 |
#' # Double-entry thresholds fixed: wt_cens @ 60 (means equated to wt_cont).
#'
#'
#' # Table: Means (from model$top$expMean)
#' # 
#' # |          |     ht1| wt_cont1| wt_cens1|     ht2| wt_cont2| wt_cens2|
#' # |:---------|-------:|--------:|--------:|-------:|--------:|--------:|
#' # |intercept | 162.499|   56.961|   56.961| 162.499|   56.961|   56.961|
#'
#'
#' ####################################
#' # Toy example 2: Threshold unknown #
#' ####################################
#'
#' # GP only gets paid to record weight for higher-BMI people (~BMI 22 here).
#' # Others are coded "0").
#' # NOTE: We don't know what threshold 0 mapped to, so we *estimate* the threshold.
#' # NOTE: This example is contrived, and creates a nasty collider with height.
#' 
#' # Height fully observed; Weighing scales lowest value is 60kg, with all
#' # values beneath this registering as 60kg.
#'
#' # NOTE: First we get the height data on a comparable scale to weight to ease model estimation
#' data(twinData)
#' twinData[, c("ht1", "ht2")] = twinData[, c("ht1", "ht2")] * 100 # metres -> cms
#'
#' bmiCut = 22 # about the 80th percentile in this sample.
#' 
#' clinic = twinData
#' clinic$wt1[!is.na(twinData$wt1) & (twinData$bmi1 <= 22)] = 0
#' clinic$wt2[!is.na(twinData$wt2) & (twinData$bmi2 <= 22)] = 0
#'
#' # Double-entry prep for weight (floor at 0) Creates "wt_cont*" and "wt_cens*"
#' prep = umx_make_double_entry_data(data = clinic, cols = list(wt = 0), sep = "")
#' 
#' mzData = prep[prep$zygosity %in% "MZFF", ]
#' dzData = prep[prep$zygosity %in% "DZFF", ]
#'
#' # 1. Correct mixed model: continuous height + double-entry censored weight
#' # Default: free thresholds. For known LOD, use fixCensorThresholds = "auto" or "yes"
#' # with censorCuts = c(wt = 0) (cut on analysis scale; means cont=cens equated).
#' 
#' # Note how we set fixCensorThresholds = "no"
#'
#' mDE = umxACE_DE(name = "htWtDE", mzData = mzData, dzData = dzData, sep = "",
#' 	selDVs = c("ht", "wt_cont", "wt_cens"), fixCensorThresholds="no", tryHard = "yes")
#'
#' # Table: Model Fit Summary for 'htWtDE'
#' # 
#' # |Model  | EP|     -2LL|   df|      AIC|      BIC|
#' # |:------|--:|--------:|----:|--------:|--------:|
#' # |htWtDE | 12| 32406.96| 7780| 32430.96| 32498.06|
#' # 
#' # 
#' # Table: Standardized parameter estimates from a 2-trait double-entry Cholesky ACE model. 
#' #   A: additive genetic; C: common environment; E: unique environment.
#' # 
#' # |        |    a1|a2    |    c1|c2    |    e1|e2    |
#' # |:-------|-----:|:-----|-----:|:-----|-----:|:-----|
#' # |ht      | 0.883|      | 0.268|      | 0.385|      |
#' # |wt_cens | 0.228|0.105 | 0.628|0.235 | 0.180|0.675 |
#' # 
#' # 
#' # Table: Means (from model$top$expMean)
#' # 
#' # |          |     ht1| wt_cont1|wt_cens1 |     ht2| wt_cont2|wt_cens2 |
#' # |:---------|-------:|--------:|:--------|-------:|--------:|:--------|
#' # |intercept | 162.918|   68.623|0        | 162.918|   68.623|0        |
#' 
#' umxSummary(mDE, std = TRUE)
#'
#' # 2. Gold standard: uncensored bivariate ACE on true height and weight
#' mzTrue = twinData[twinData$zygosity %in% "MZFF", ]
#' dzTrue = twinData[twinData$zygosity %in% "DZFF", ]
#' mTrue  = umxACE("htWtTrue", selDVs = c("ht", "wt"), 
#'            mzData = mzTrue, dzData = dzTrue, sep = "", tryHard = "yes")
#' 
#' # Table: Standardized parameter estimates from 2-factor Cholesky ACE
#' #   A: additive genetic; C: common environment; E: unique environment.
#' # |   |    a1|a2    |     c1|c2 |    e1|e2    |
#' # |:--|-----:|:-----|------:|:--|-----:|:-----|
#' # |ht | 0.899|      |  0.252|   | 0.357|      |
#' # |wt | 0.419|0.766 | -0.049|.  | 0.074|0.479 |
#'
#' umxSummary(mTrue, std = TRUE)
#'
#' # 3. Mistaken analysis: treat 0 (not weighed) as a real continuous weight
#' mzNaive = clinic[clinic$zygosity %in% "MZFF", ]
#' dzNaive = clinic[clinic$zygosity %in% "DZFF", ]
#' mNaive = umxACE("htWtNaive0", selDVs= c("ht", "wt"), 
#'             mzData= mzNaive, dzData= dzNaive, sep ="",tryHard = "yes")
#' umxSummary(mNaive, std = TRUE)
#' 
#' # Naive mean(wt) pulled toward 0, covariance obscured; prefer mDE when zeros mean censored.
#' #
#' # Table: Standardized parameter estimates from a 2-factor Cholesky ACE model.
#' #   A: additive genetic; C: common environment; E: unique environment.
#' #
#' # |   |    a1|a2    |     c1|c2 |     e1|e2    |
#' # |:--|-----:|:-----|------:|:--|------:|:-----|
#' # |ht | 0.899|      |  0.252|   |  0.357|      |
#' # |wt | 0.057|0.717 | -0.238|.  | -0.072|0.649 |
#' #
#' #
#' # Table: Means (from model$top$expMean)
#' # 
#' # |          |     ht1|    wt1|     ht2|    wt2|
#' # |:---------|-------:|------:|-------:|------:|
#' # |intercept | 162.515| 20.984| 162.515| 20.984|
#' }
umxACE_DE <- function(name = "ACE_DE", selDVs, selCovs = NULL, dzData = NULL, mzData = NULL, sep = "_T", data = NULL, zyg = "zygosity", fixCensorThresholds = c("yes", "auto", "no"), censorCuts = NULL, doubleEntrySuffix = c("_cont", "_cens"), type = c("Auto", "FIML", "cov", "cor", "WLS", "DWLS", "ULS"), numObsDZ = NULL, numObsMZ = NULL, boundDiag = 0, allContinuousMethod = c("cumulants", "marginals"), autoRun = getOption("umx_auto_run"), intervals = FALSE, tryHard = c("no", "yes", "ordinal", "search", "auto"), optimizer = NULL, nSib = 2, dzAr = .5, dzCr = 1, weightVar = NULL, equateMeans = TRUE, addStd = TRUE, addCI = TRUE) {
	tryHard = match.arg(tryHard)
	type    = match.arg(type)
	allContinuousMethod = match.arg(allContinuousMethod)
	fixCensorThresholds = match.arg(fixCensorThresholds)

	if(dzCr == .25 & (name == "ACE_DE")){ name = "ADE_DE" }

	# if data provided create twin files 
	if(!is.null(data)){
		if(is.null(sep)){ sep = "_T" }
		# Avoid ingesting tibbles
		if("tbl" %in% class(data)){
			data = as.data.frame(data)
		}
		if (is.null(mzData)) { mzData = "MZ" }
		if (is.null(dzData)) { dzData = "DZ" }
		mzData = data[data[,zyg] %in% mzData, ]
		dzData = data[data[,zyg] %in% dzData, ]
	}else{
		# avoid ingesting tibbles
		if("tbl" %in% class(mzData)){
			mzData = as.data.frame(mzData)
			dzData = as.data.frame(dzData)
		}
	}

	# Find available columns in the datasets
	dataCols = NULL
	if (!is.null(data)) {
		dataCols = colnames(data)
	} else if (!is.null(mzData)) {
		dataCols = colnames(mzData)
	}

	# Parse selDVs: pure continuous base names and/or adjacent double-entry pairs
	s1 = doubleEntrySuffix[1]
	s2 = doubleEntrySuffix[2]
	doubleEntryPairs = list()
	i = 1
	while (i <= length(selDVs)) {
		v1 = selDVs[i]
		if (endsWith(v1, s1)) {
			# Continuous half of a double-entry pair: next name must be matching _cens
			if (i >= length(selDVs)) {
				stop("Polite note: Double-entry variable '", v1, "' needs an adjacent '", s2, "' partner (e.g. c(\"wt_cont\", \"wt_cens\")). Prep with umx_make_double_entry_data().")
			}
			v2 = selDVs[i + 1]
			if (!endsWith(v2, s2)) {
				stop("Polite note: '", v1, "' must be followed immediately by its '", s2, "' partner (got '", v2, "'). Prep with umx_make_double_entry_data().")
			}
			prefix1 = substr(v1, 1, nchar(v1) - nchar(s1))
			prefix2 = substr(v2, 1, nchar(v2) - nchar(s2))
			if (prefix1 != prefix2) {
				stop("Polite note: Double-entry pair prefixes must match: '", v1, "' and '", v2, "'. Prep with umx_make_double_entry_data().")
			}
			doubleEntryPairs[[length(doubleEntryPairs) + 1]] = c(v1, v2)
			i = i + 2
		} else if (endsWith(v1, s2)) {
			stop("Polite note: '", v1, "' must be preceded immediately by its '", s1, "' partner (e.g. c(\"wt_cont\", \"wt_cens\")). Prep with umx_make_double_entry_data().")
		} else {
			# Fully observed continuous trait (base name expanded via sep)
			i = i + 1
		}
	}
	if (length(doubleEntryPairs) < 1) {
		stop("Polite note: umxACE_DE requires at least one double-entry pair (e.g. c(\"wt_cont\", \"wt_cens\")). Prep censored traits with umx_make_double_entry_data(). For all-continuous ACE models use umxACE().")
	}

	oldOptimizer = NULL
	oldOptimizer = umx_set_optimizer(silent = TRUE)
	xmu_twin_check(selDVs= selDVs, sep = sep, dzData = dzData, mzData = mzData, enforceSep = FALSE, nSib = nSib, optimizer = optimizer)
	on.exit(umx_set_optimizer(oldOptimizer, silent = TRUE), add = TRUE)

	censorMeta = xmu_de_parse_censor_meta(
		mzData = mzData,
		dzData = dzData,
		doubleEntryPairs = doubleEntryPairs,
		fixCensorThresholds = fixCensorThresholds,
		censorCuts = censorCuts,
		doubleEntrySuffix = doubleEntrySuffix
	)
	if (length(censorMeta$fixedCuts) > 0 && !is.null(selCovs)) {
		stop("Polite note: Fixed double-entry censor thresholds (fixCensorThresholds / censorCuts) are not supported with selCovs in this version. Fit without covariates, or leave thresholds free (fixCensorThresholds = \"no\").")
	}
		
	# New-style build-block: Expand var names if necessary and make the basic components of a twin model
	selVars = xmu_twin_upgrade_selDvs2SelVars(selDVs = selDVs, sep = sep, nSib= nSib)

	model = xmu_make_TwinSuperModel(name=name, mzData = mzData, dzData = dzData, selDVs = selDVs, selCovs= selCovs, sep = sep, type = type, allContinuousMethod = allContinuousMethod, numObsMZ = numObsMZ, numObsDZ = numObsDZ, nSib= nSib, equateMeans = equateMeans, weightVar = weightVar, bVector = FALSE, verbose= FALSE)
	tmp   = xmu_starts(mzData, dzData, selVars = selDVs, sep = sep, nSib = nSib, varForm = "Cholesky", equateMeans= equateMeans, SD= TRUE, divideBy = 3)
	nVar  = length(selVars)/nSib; # Number of dependent variables per **INDIVIDUAL**

	if(nSib==2){
		expCovMZ = mxAlgebra(name = "expCovMZ", rbind(cbind(ACE,  AC), cbind( AC, ACE)), dimnames = list(selVars, selVars))
		expCovDZ = mxAlgebra(name = "expCovDZ", rbind(cbind(ACE, hAC), cbind(hAC, ACE)), dimnames = list(selVars, selVars))
	} else if (nSib==3) {
		expCovMZ = mxAlgebra(name="expCovMZ", dimnames = list(selVars, selVars), rbind(
			cbind(ACE,  AC, hAC),
			cbind(AC , ACE, hAC),
			cbind(hAC, hAC, ACE))
		)
		expCovDZ = mxAlgebra(name= "expCovDZ", dimnames = list(selVars, selVars), rbind(
			cbind(ACE, hAC, hAC),
			cbind(hAC, ACE, hAC),
			cbind(hAC, hAC, ACE))
		)
	}else{
		stop("3 sibs is experimental, but ", nSib, "? ... Maybe come back in 2030, best tim :-)")
	}
	
	top = mxModel(model$top,
		# Additive, Common, and Unique environmental paths				
		umxMatrix("a", type = "Lower", nrow = nVar, ncol = nVar, free = TRUE, values = tmp$varStarts, byrow = TRUE),
		umxMatrix("c", type = "Lower", nrow = nVar, ncol = nVar, free = TRUE, values = tmp$varStarts, byrow = TRUE),
		umxMatrix("e", type = "Lower", nrow = nVar, ncol = nVar, free = TRUE, values = tmp$varStarts, byrow = TRUE), 

		umxMatrix("dzAr", "Full", 1, 1, free = FALSE, values = dzAr),
		umxMatrix("dzCr", "Full", 1, 1, free = FALSE, values = dzCr),
		mxAlgebra(name = "A", a %*% t(a)), # Additive genetic variance
		mxAlgebra(name = "C", c %*% t(c)), # Common environmental variance
		mxAlgebra(name = "E", e %*% t(e)), # Unique environmental variance
		mxAlgebra(name = "ACE", A+C+E),
		mxAlgebra(name = "AC" , A+C  ),
		mxAlgebra(name = "hAC", (dzAr %x% A) + (dzCr %x% C)),
		expCovMZ, expCovDZ
	)

	# Apply equality constraints for double-entry pairs in top model.
	# Contiguous pair (cont, cens): same loadings; no residual on cens; entire "cens"
	# factor column fixed at 0 (otherwise multi-DE leaves phantom free columns).
	for (pair in doubleEntryPairs) {
		v1 = pair[1]
		v2 = pair[2]
		idx1 = which(selDVs == v1)
		idx2 = which(selDVs == v2)
		if (length(idx1) == 0 || length(idx2) == 0) next
		
		if (idx2 != idx1 + 1) {
			stop("Double entry variables in pair must be adjacent in selDVs: ", v1, " and ", v2)
		}
		
		for (matName in c("a", "c", "e")) {
			mat = top[[matName]]
			# Equate cens row to cont row for free loadings into this pair
			for (c in 1:idx1) {
				mat$labels[idx2, c] = mat$labels[idx1, c]
				mat$free[idx2, c]   = mat$free[idx1, c]
				mat$values[idx2, c] = mat$values[idx1, c]
			}
			# Zero entire lower-triangular column idx2 (phantom factor for multi-DE)
			for (r in idx2:nVar) {
				mat$free[r, idx2] = FALSE
				mat$values[r, idx2] = 0
				mat$labels[r, idx2] = as.character(NA)
				mat$lbound[r, idx2] = as.numeric(NA)
				mat$ubound[r, idx2] = as.numeric(NA)
			}
			top[[matName]] = mat
		}
	}

	model = mxModel(model, top) 

	if(!is.null(boundDiag)){
		if(!is.numeric(boundDiag)){
			stop("boundDiag must be NULL, a value or a vector of values. You gave me a ", class(boundDiag))
		} else {				
			newLbound = model$top$matrices$a@lbound
			if(length(boundDiag) > 1 ){
				if(length(boundDiag) != length(diag(newLbound)) ){
					stop("Typically boundDiag is 1 digit: if more, must be size of diag(a)")
				}
			}
			diag(newLbound) = boundDiag; 
			model$top$a$lbound = newLbound
			model$top$c$lbound = newLbound
			model$top$e$lbound = newLbound
			
			# Keep boundDiag off fixed-zero DE cens columns
			for (pair in doubleEntryPairs) {
				idx2 = which(selDVs == pair[2])
				if (length(idx2) > 0) {
					for (r in idx2:nVar) {
						model$top$a$lbound[r, idx2] = as.numeric(NA)
						model$top$c$lbound[r, idx2] = as.numeric(NA)
						model$top$e$lbound[r, idx2] = as.numeric(NA)
					}
				}
			}
		}
	}
	if(addStd){
		newTop = mxModel(model$top,
			umxMatrix("I", "Iden", nVar, nVar), # nVar Identity matrix
			mxAlgebra(name = "Vtot" , A + C+ E), # Total variance
			mxAlgebra(name = "SD"   , solve(sqrt(I * Vtot))), # total variance --> 1/SD
			mxAlgebra(name = "a_std", SD %*% a), # standardized a
			mxAlgebra(name = "c_std", SD %*% c), # standardized c
			mxAlgebra(name = "e_std", SD %*% e), # standardized e

			mxAlgebra(name = "A_std", SD %&% A), # standardized A
			mxAlgebra(name = "C_std", SD %&% C), # standardized C
			mxAlgebra(name = "E_std", SD %&% E)  # standardized E
		)
		model = mxModel(model, newTop)
	}
	if(addCI){
		if(addStd){
			model = mxModel(model, mxCI(c('top.a_std', 'top.c_std', 'top.e_std')))
		}else{
			model = mxModel(model, mxCI(c('top.a', 'top.c', 'top.e')))
		}
	}
	# --- DE identification (post-supermodel; do not edit xmuTwinSuper_SomeBinary) ---
	# Stock binary packaging forces mean@0 and Vtot ==1 on _cens; path equating then
	# forces continuous partner variance to 1 (wrong for kg/cm). For every DE pair:
	#   - release Vtot==1 so trait variance is free
	#   - free shared mean cont=cens (one location in data units)
	#   - if known cut: fix threshold at c; else leave threshold free (estimate cut in data units)
	# Map every DE pair cont/cens bases for mean equate + V release
	allContByCens = character(0)
	allCensBases = character(0)
	for (pair in doubleEntryPairs) {
		allContByCens[pair[2]] = pair[1]
		allCensBases = c(allCensBases, pair[2])
	}
	# Fixed cuts only for named pairs; free tau for other DE pairs
	fixedCuts = censorMeta$fixedCuts
	# Optional free-tau starts from prep cuts (even when not fixing)
	freeTauStarts = list()
	attrList = attr(mzData, "umxDoubleEntry")
	if (is.null(attrList)) attrList = attr(dzData, "umxDoubleEntry")
	if (!is.null(attrList$pairs)) {
		for (p in attrList$pairs) {
			pCuts = if (!is.null(p$cuts) && length(p$cuts) > 0L) as.numeric(p$cuts) else if (!is.null(p$cut) && is.finite(p$cut)) as.numeric(p$cut) else numeric(0)
			if (isTRUE(p$fixable) && length(pCuts) > 0L && all(is.finite(pCuts)) && p$cens %in% names(allContByCens)) {
				freeTauStarts[[p$cens]] = pCuts
			}
		}
	}
	model = xmu_de_apply_censor_thresholds(
		model = model,
		fixedCuts = fixedCuts,
		contByCens = allContByCens,
		selDVs = selDVs,
		sep = sep,
		nSib = nSib,
		equateMeansWithCont = TRUE,
		freeVariance = TRUE,
		equateMeansForAllPairs = TRUE,
		freeTauStarts = freeTauStarts
	)
	for (censBase in names(fixedCuts)) {
		message("umx note: fixed double-entry threshold for ", censBase, " at ", xmu_de_format_cut(fixedCuts[[censBase]]), " (means cont=cens; trait variance free).")
	}
	freeThreshPairs = setdiff(allCensBases, names(fixedCuts))
	if (length(freeThreshPairs) > 0) {
		message("umx note: free double-entry threshold(s) for ", paste(freeThreshPairs, collapse = ", "), " (means cont=cens; trait variance free -- not binary V=1).")
	}

	# Trundle through and make sure values with the same label have the same start value... means for instance.
	model = omxAssignFirstParameters(model)
	model = as(model, "MxModelACE_DE") # set class so that S3 plot() and umxSummary dispatch
	# as() strips custom attributes -- set umxDE metadata only after cast
	attr(model, "umxDE") = list(
		fixedCensorThresholds = length(fixedCuts) > 0,
		fixedCuts = fixedCuts,
		contByCens = allContByCens,
		equateMeansWithCont = TRUE,
		freeVariance = TRUE,
		sideByCens = censorMeta$sideByCens,
		freeThresholdPairs = freeThreshPairs
	)
	xmu_threshold_id_twin_check(model, fullVars = selVars, verbose = TRUE)
	model = xmu_safe_run_summary(model, autoRun = autoRun, tryHard = tryHard, std = TRUE, intervals = intervals)
	# Re-attach metadata if run replaced the object without attrs (mxRun usually preserves)
	if (is.null(attr(model, "umxDE"))) {
		attr(model, "umxDE") = list(
			fixedCensorThresholds = length(fixedCuts) > 0,
			fixedCuts = fixedCuts,
			contByCens = allContByCens,
			equateMeansWithCont = TRUE,
			freeVariance = TRUE,
			sideByCens = censorMeta$sideByCens,
			freeThresholdPairs = freeThreshPairs
		)
	}
	return(model)
}

#' Build a Double-Entry Censored Data Common Pathway twin model
#'
#' @description
#' `umxCP_DE` fits a Common Pathway (CP) twin model to data containing
#' double-entry censored traits, as prepared by [umx_make_double_entry_data()].
#' The model core is [umxCP()]: traits load on one or more common factors
#' (`cp_loadings`) with trait-specific A, C, and E paths (`as`, `cs`, `es`).
#' Each censored trait enters `selDVs` as an adjacent `_cont`/`_cens` pair;
#' common loadings and specific paths are equated across the pair, the
#' phantom censored factor column is fixed at zero, and the censor threshold
#' is fixed at the known cut (or estimated when the cut is unknown).
#'
#' Fully continuous variables may be mixed with double-entry pairs in `selDVs`
#' (e.g. `c("ht", "wt_cont", "wt_cens")`). At least one contiguous
#' `_cont`/`_cens` pair is required; for all-continuous models use [umxCP()].
#'
#' @details
#' Threshold fixing, mean equating (`_cens` means equated to `_cont`), and
#' releasing the binary total-variance constraint work exactly as in
#' [umxACE_DE()]; see that function's documentation for the likelihood
#' rationale. This version supports two siblings only and does not offer
#' the experimental `correlatedACE` path of [umxCP()].
#'
#' @param name The name of the model (default = "CP_DE"; the factor count is appended when the default is kept, e.g. "CP1fac_DE").
#' @param selDVs Base names of variables to model. Include fully observed continuous traits by base name (e.g. `"ht"`). Include each censored trait as an adjacent pair of prepped names (e.g. `"wt_cont", "wt_cens"`). Prep censored data with [umx_make_double_entry_data()] first.
#' @param selCovs (optional) covariates to include from the data (do not include sep in names). Fixed censor thresholds are not supported with covariates: fit without covariates, or leave thresholds free.
#' @param sep The separator in twin variable names, often "_T", e.g. "dep_T1".
#' @param nFac How many common factors (default = 1).
#' @param dzData The DZ dataframe.
#' @param mzData The MZ dataframe.
#' @param fixCensorThresholds One of `"yes"` (default), `"auto"`, or `"no"`.
#'  `"yes"`: fix every double-entry pair from `censorCuts` and/or prep attribute `umxDoubleEntry`. `"auto"`: fix only pairs with a finite known cut in `censorCuts` or the prep attribute.  `"no"`: free binary thresholds.
#' @param censorCuts Optional named numeric vector (1-sided cuts, e.g. `c(wt = 0)`) or named list
#'   of length-1 or strictly increasing length-2 numeric vectors (two-sided floor + ceiling, e.g.
#'   `list(wt = c(lower = 7, upper = 13))`) on the **analysis scale** (after any scaling). Names may
#'   be trait base (`"wt"`), continuous base (`"wt_cont"`), or censored base (`"wt_cens"`). When
#'   non-`NULL`, `fixCensorThresholds` must be `"yes"` or `"auto"`; only the named pairs are fixed
#'   (partial `censorCuts` is allowed).
#' @param doubleEntrySuffix Suffixes for the continuous and censored variables (default = c("_cont", "_cens")).
#' @param type Analysis method one of c("Auto", "FIML", "cov", "cor", "WLS", "DWLS", "ULS")
#' @param data If provided, dzData and mzData are treated as levels of zyg to select() MZ and DZ data sets (default = NULL)
#' @param zyg If data provided, this column is used to select rows by zygosity (Default = "zygosity")
#' @param allContinuousMethod "cumulants" or "marginals". Used in all-continuous WLS data to determine if a means model needed.
#' @param autoRun Whether to run the model (default), or just to create it and return without running.
#' @param intervals Whether to run mxCI confidence intervals (default = FALSE)
#' @param tryHard Default ('no') uses normal mxRun. "yes" uses mxTryHard. Other options: "ordinal", "search", "auto" (picks to suit the model)
#' @param optimizer Optionally set the optimizer (default NULL does nothing).
#' @param dzAr The DZ genetic correlation (defaults to .5, vary to examine assortative mating).
#' @param dzCr The DZ "C" correlation (defaults to 1: set to .25 to make an ADE model).
#' @param numObsDZ Number of DZ twins: Set this if you input covariance data.
#' @param numObsMZ Number of MZ twins: Set this if you input covariance data.
#' @param weightVar If provided, a vector objective will be used to weight the data. (default = NULL).
#' @param equateMeans Whether to equate the means across twins (defaults to TRUE).
#' @param boundDiag Numeric lbound for diagonal of the a_cp, c_cp, e_cp and as, cs, es matrices. Defaults to 0. Kept off fixed-zero double-entry columns.
#' @param addStd Whether to add the algebras to compute a std model (defaults to TRUE).
#' @param addCI Whether to add intervals to compute CIs (defaults to TRUE). CIs are added only when `addStd` is also `TRUE`.
#' @param freeLowerA Whether to free the lower triangle of the as specific matrix (default = FALSE).
#' @param freeLowerC Whether to free the lower triangle of the cs specific matrix (default = FALSE).
#' @param freeLowerE Whether to free the lower triangle of the es specific matrix (default = FALSE).
#' @return - [OpenMx::mxModel()] of subclass MxModelCP_DE
#' @export
#' @family Twin Modeling Functions
#' @seealso - [umx_make_double_entry_data()], [umxCP()], [umxACE_DE()], [umxIP_DE()], [plot()], [umxSummary()], [umxModify()], [umxCompare()]
#' @examples
#' \dontrun{
#' data(twinData)
#' twinData = umx_scale_wide_twin_data(data = twinData, varsToScale = "wt", sep = "")
#' cuts = quantile(twinData$wt1, probs = 0.2, na.rm = TRUE)
#' prep = umx_make_double_entry_data(twinData, cols = list(wt = cuts), sep = "")
#' mzData = prep[prep$zygosity %in% "MZFF", ]
#' dzData = prep[prep$zygosity %in% "DZFF", ]
#' m1 = umxCP_DE(selDVs = c("wt_cont", "wt_cens"), sep = "",
#' 	dzData = dzData, mzData = mzData)
#' umxSummary(m1)
#' plot(m1)
#' }
umxCP_DE <- function(name = "CP_DE", selDVs, selCovs = NULL, dzData = NULL, mzData = NULL, sep = "_T", nFac = 1, data = NULL, zyg = "zygosity", fixCensorThresholds = c("yes", "auto", "no"), censorCuts = NULL, doubleEntrySuffix = c("_cont", "_cens"), type = c("Auto", "FIML", "cov", "cor", "WLS", "DWLS", "ULS"), numObsDZ = NULL, numObsMZ = NULL, boundDiag = 0, allContinuousMethod = c("cumulants", "marginals"), autoRun = getOption("umx_auto_run"), intervals = FALSE, tryHard = c("no", "yes", "ordinal", "search", "auto"), optimizer = NULL, dzAr = .5, dzCr = 1, weightVar = NULL, equateMeans = TRUE, addStd = TRUE, addCI = TRUE, freeLowerA = FALSE, freeLowerC = FALSE, freeLowerE = FALSE) {
	tryHard = match.arg(tryHard)
	type    = match.arg(type)
	allContinuousMethod = match.arg(allContinuousMethod)
	fixCensorThresholds = match.arg(fixCensorThresholds)
	nSib    = 2 # Number of siblings in a twin pair (CP_DE supports two only, as umxCP).

	if(name == "CP_DE"){ name = paste0("CP", nFac, "fac_DE") }

	# if data provided create twin files 
	if(!is.null(data)){
		if(is.null(sep)){ sep = "_T" }
		# Avoid ingesting tibbles
		if("tbl" %in% class(data)){
			data = as.data.frame(data)
		}
		if (is.null(mzData)) { mzData = "MZ" }
		if (is.null(dzData)) { dzData = "DZ" }
		mzData = data[data[,zyg] %in% mzData, ]
		dzData = data[data[,zyg] %in% dzData, ]
	}else{
		# avoid ingesting tibbles
		if("tbl" %in% class(mzData)){
			mzData = as.data.frame(mzData)
			dzData = as.data.frame(dzData)
		}
	}

	# Parse selDVs: pure continuous base names and/or adjacent double-entry pairs
	s1 = doubleEntrySuffix[1]
	s2 = doubleEntrySuffix[2]
	doubleEntryPairs = list()
	i = 1
	while (i <= length(selDVs)) {
		v1 = selDVs[i]
		if (endsWith(v1, s1)) {
			# Continuous half of a double-entry pair: next name must be matching _cens
			if (i >= length(selDVs)) {
				stop("Polite note: Double-entry variable '", v1, "' needs an adjacent '", s2, "' partner (e.g. c(\"wt_cont\", \"wt_cens\")). Prep with umx_make_double_entry_data().")
			}
			v2 = selDVs[i + 1]
			if (!endsWith(v2, s2)) {
				stop("Polite note: '", v1, "' must be followed immediately by its '", s2, "' partner (got '", v2, "'). Prep with umx_make_double_entry_data().")
			}
			prefix1 = substr(v1, 1, nchar(v1) - nchar(s1))
			prefix2 = substr(v2, 1, nchar(v2) - nchar(s2))
			if (prefix1 != prefix2) {
				stop("Polite note: Double-entry pair prefixes must match: '", v1, "' and '", v2, "'. Prep with umx_make_double_entry_data().")
			}
			doubleEntryPairs[[length(doubleEntryPairs) + 1]] = c(v1, v2)
			i = i + 2
		} else if (endsWith(v1, s2)) {
			stop("Polite note: '", v1, "' must be preceded immediately by its '", s1, "' partner (e.g. c(\"wt_cont\", \"wt_cens\")). Prep with umx_make_double_entry_data().")
		} else {
			# Fully observed continuous trait (base name expanded via sep)
			i = i + 1
		}
	}
	if (length(doubleEntryPairs) < 1) {
		stop("Polite note: umxCP_DE requires at least one double-entry pair (e.g. c(\"wt_cont\", \"wt_cens\")). Prep censored traits with umx_make_double_entry_data(). For all-continuous CP models use umxCP().")
	}

	oldOptimizer = NULL
	oldOptimizer = umx_set_optimizer(silent = TRUE)
	xmu_twin_check(selDVs= selDVs, sep = sep, dzData = dzData, mzData = mzData, enforceSep = FALSE, nSib = nSib, optimizer = optimizer)
	on.exit(umx_set_optimizer(oldOptimizer, silent = TRUE), add = TRUE)

	censorMeta = xmu_de_parse_censor_meta(
		mzData = mzData,
		dzData = dzData,
		doubleEntryPairs = doubleEntryPairs,
		fixCensorThresholds = fixCensorThresholds,
		censorCuts = censorCuts,
		doubleEntrySuffix = doubleEntrySuffix
	)
	if (length(censorMeta$fixedCuts) > 0 && !is.null(selCovs)) {
		stop("Polite note: Fixed double-entry censor thresholds (fixCensorThresholds / censorCuts) are not supported with selCovs in this version. Fit without covariates, or leave thresholds free (fixCensorThresholds = \"no\").")
	}

	# New-style build-block: Expand var names if necessary and make the basic components of a twin model
	selVars = xmu_twin_upgrade_selDvs2SelVars(selDVs = selDVs, sep = sep, nSib= nSib)
	model   = xmu_make_TwinSuperModel(name=name, mzData = mzData, dzData = dzData, selDVs = selDVs, selCovs= selCovs, sep = sep, type = type, allContinuousMethod = allContinuousMethod, numObsMZ = numObsMZ, numObsDZ = numObsDZ, nSib= nSib, equateMeans = equateMeans, weightVar = weightVar, bVector = FALSE, verbose= FALSE)
	nVar    = length(selVars)/nSib; # Number of dependent variables per **INDIVIDUAL**

	# Common Pathway core (as umxCP without the experimental correlatedACE path)
	a_cp_matrix = umxMatrix("a_cp", "Diag" , nFac, nFac, free = TRUE, values = .7)
	c_cp_matrix = umxMatrix("c_cp", "Diag" , nFac, nFac, free = TRUE, values = .0)
	e_cp_matrix = umxMatrix("e_cp", "Diag" , nFac, nFac, free = TRUE, values = .7)

	top = mxModel(model$top,
		umxMatrix("dzAr"        , "Full", 1, 1, free = FALSE, values = dzAr),
		umxMatrix("dzCr"        , "Full", 1, 1, free = FALSE, values = dzCr),
		umxMatrix("nFac_UnitCol", "Unit" , nrow = nFac, ncol = 1),
		umxMatrix("nFac_Iden"   , "Iden" , nrow = nFac, ncol = nFac),
		umxMatrix("nFac_Lower1s", "Lower", nrow = nFac, ncol = nFac, values= 1),
		# Latent common factor genetic paths
		a_cp_matrix, c_cp_matrix, e_cp_matrix,
		# Constrain variance of latent phenotype factor to 1.0
		mxAlgebra(name = "A_cp", a_cp %*% t(a_cp)  ), # A_cp variance
		mxAlgebra(name = "C_cp", c_cp %*% t(c_cp)  ), # C_cp variance
		mxAlgebra(name = "E_cp", e_cp %*% t(e_cp)  ), # E_cp variance
		mxAlgebra(name = "L"   , A_cp + C_cp + E_cp), # total common factor covariance (a+c+e)

		mxAlgebra(name = "diagL", diag2vec(L)),
		mxConstraint(name = "fix_CP_variances_to_1", diagL == nFac_UnitCol),

		umxMatrix("as", "Lower", nVar, nVar, free = TRUE, values = .5), # Additive gen path
		umxMatrix("cs", "Lower", nVar, nVar, free = TRUE, values = .1), # Common env path
		umxMatrix("es", "Lower", nVar, nVar, free = TRUE, values = .5), # Unique env path
		umxMatrix("cp_loadings", "Full", nVar, nFac, free = TRUE, values = .5), # loadings on latent phenotype

		# Quadratic multiplication to add cp_loading effects
		mxAlgebra(name = "A"  , cp_loadings %&% (A_cp * nFac_Iden) + as %*% t(as)), # Additive genetic variance
		mxAlgebra(name = "C"  , cp_loadings %&% (C_cp * nFac_Iden) + cs %*% t(cs)), # Common environmental variance
		mxAlgebra(name = "E"  , cp_loadings %&% (E_cp * nFac_Iden) + es %*% t(es)), # Unique environmental variance
		mxAlgebra(name = "ACE", A + C + E),
		mxAlgebra(name = "AC" , A + C),
		mxAlgebra(name = "hAC", (dzAr %x% A) + (dzCr %x% C)),
		mxAlgebra(name= "expCovMZ", dimnames = list(selVars, selVars),
					rbind( cbind(ACE, AC),
				                   cbind(AC , ACE))
		),
		mxAlgebra(name= "expCovDZ", dimnames = list(selVars, selVars),
					rbind( cbind(ACE, hAC),
				                   cbind(hAC, ACE))
		)
	)

	# Apply equality constraints for double-entry pairs in top model.
	# Contiguous pair (cont, cens): same common loadings and specific paths;
	# entire "cens" specific factor column fixed at 0 (otherwise multi-DE
	# leaves phantom free columns).
	for (pair in doubleEntryPairs) {
		v1 = pair[1]
		v2 = pair[2]
		idx1 = which(selDVs == v1)
		idx2 = which(selDVs == v2)
		if (length(idx1) == 0 || length(idx2) == 0) next

		if (idx2 != idx1 + 1) {
			stop("Double entry variables in pair must be adjacent in selDVs: ", v1, " and ", v2)
		}

		# Common loadings (Full): equate censored row to continuous row
		mat = top$cp_loadings
		for (c in 1:nFac) {
			mat$labels[idx2, c] = mat$labels[idx1, c]
			mat$free[idx2, c]   = mat$free[idx1, c]
			mat$values[idx2, c] = mat$values[idx1, c]
		}
		top$cp_loadings = mat

		for (matName in c("as", "cs", "es")) {
			mat = top[[matName]]
			# Equate cens row to cont row for free loadings into this pair
			for (c in 1:idx1) {
				mat$labels[idx2, c] = mat$labels[idx1, c]
				mat$free[idx2, c]   = mat$free[idx1, c]
				mat$values[idx2, c] = mat$values[idx1, c]
			}
			# Zero entire lower-triangular column idx2 (phantom factor for multi-DE)
			for (r in idx2:nVar) {
				mat$free[r, idx2] = FALSE
				mat$values[r, idx2] = 0
				mat$labels[r, idx2] = as.character(NA)
				mat$lbound[r, idx2] = as.numeric(NA)
				mat$ubound[r, idx2] = as.numeric(NA)
			}
			top[[matName]] = mat
		}
	}

	model = mxModel(model, top)

	if(!freeLowerA){
		toset  = model$top$matrices$as$labels[lower.tri(model$top$matrices$as$labels)]
		toset  = toset[!is.na(toset)]
		if(length(toset) > 0){
			model = omxSetParameters(model, labels = toset, free = FALSE, values = 0)
		}
	}
	if(!freeLowerC){
		toset  = model$top$matrices$cs$labels[lower.tri(model$top$matrices$cs$labels)]
		toset  = toset[!is.na(toset)]
		if(length(toset) > 0){
			model = omxSetParameters(model, labels = toset, free = FALSE, values = 0)
		}
	}
	if(!freeLowerE){
		toset  = model$top$matrices$es$labels[lower.tri(model$top$matrices$es$labels)]
		toset  = toset[!is.na(toset)]
		if(length(toset) > 0){
			model = omxSetParameters(model, labels = toset, free = FALSE, values = 0)
		}
	}
	if(addStd){
		newTop = mxModel(model$top,
			# nVar Identity matrix
			mxMatrix(name = "I", "Iden", nVar, nVar),
			# inverse of standard deviation diagonal  (same as "(\sqrt(I.Vtot))~"
			mxAlgebra(name = "SD", solve(sqrt(I * ACE))),
			# Standard specific path coefficients
			mxAlgebra(name = "as_std", SD %*% as), # standardized a
			mxAlgebra(name = "cs_std", SD %*% cs), # standardized c
			mxAlgebra(name = "es_std", SD %*% es), # standardized e
			# Standardize loadings on Common factors
			mxAlgebra(name = "cp_loadings_std", SD %*% cp_loadings) # Standardized path coefficients (general factor(s))
		)
		model = mxModel(model, newTop)
		if(addCI){
			model = mxModel(model, mxCI(c('top.a_cp', 'top.c_cp', 'top.e_cp', 'top.as_std', 'top.cs_std', 'top.es_std', 'top.cp_loadings_std')))
		}
	}
	if(!is.null(boundDiag)){
		if(!is.numeric(boundDiag)){
			stop("boundDiag must be a digit or vector of numbers. You gave me a ", class(boundDiag))
		} else {
			if(length(boundDiag) > 1 ){
				if(length(boundDiag) != length(diag(model$top$matrices$a_cp@lbound)) ){
					stop("Typically boundDiag is 1 digit: if more, must be size of diag(a_cp)")
				}
			}
			newCPLbound = model$top$matrices$a_cp@lbound
			diag(newCPLbound) = boundDiag;
			model$top$a_cp$lbound = newCPLbound
			model$top$c_cp$lbound = newCPLbound
			model$top$e_cp$lbound = newCPLbound
			newSpecLbound = model$top$matrices$as@lbound
			diag(newSpecLbound) = boundDiag;
			model$top$as$lbound = newSpecLbound
			model$top$cs$lbound = newSpecLbound
			model$top$es$lbound = newSpecLbound

			# Keep boundDiag off fixed-zero DE cens columns
			for (pair in doubleEntryPairs) {
				idx2 = which(selDVs == pair[2])
				if (length(idx2) > 0) {
					for (r in idx2:nVar) {
						model$top$as$lbound[r, idx2] = as.numeric(NA)
						model$top$cs$lbound[r, idx2] = as.numeric(NA)
						model$top$es$lbound[r, idx2] = as.numeric(NA)
					}
				}
			}
		}
	}
	# --- DE identification (post-supermodel; do not edit xmuTwinSuper_SomeBinary) ---
	# Stock binary packaging forces mean@0 and Vtot ==1 on _cens; path equating then
	# forces continuous partner variance to 1 (wrong for kg/cm). For every DE pair:
	#   - release Vtot==1 so trait variance is free
	#   - free shared mean cont=cens (one location in data units)
	#   - if known cut: fix threshold at c; else leave threshold free (estimate cut in data units)
	# Map every DE pair cont/cens bases for mean equate + V release
	allContByCens = character(0)
	allCensBases = character(0)
	for (pair in doubleEntryPairs) {
		allContByCens[pair[2]] = pair[1]
		allCensBases = c(allCensBases, pair[2])
	}
	# Fixed cuts only for named pairs; free tau for other DE pairs
	fixedCuts = censorMeta$fixedCuts
	# Optional free-tau starts from prep cuts (even when not fixing)
	freeTauStarts = list()
	attrList = attr(mzData, "umxDoubleEntry")
	if (is.null(attrList)) attrList = attr(dzData, "umxDoubleEntry")
	if (!is.null(attrList$pairs)) {
		for (p in attrList$pairs) {
			pCuts = if (!is.null(p$cuts) && length(p$cuts) > 0L) as.numeric(p$cuts) else if (!is.null(p$cut) && is.finite(p$cut)) as.numeric(p$cut) else numeric(0)
			if (isTRUE(p$fixable) && length(pCuts) > 0L && all(is.finite(pCuts)) && p$cens %in% names(allContByCens)) {
				freeTauStarts[[p$cens]] = pCuts
			}
		}
	}
	model = xmu_de_apply_censor_thresholds(
		model = model,
		fixedCuts = fixedCuts,
		contByCens = allContByCens,
		selDVs = selDVs,
		sep = sep,
		nSib = nSib,
		equateMeansWithCont = TRUE,
		freeVariance = TRUE,
		equateMeansForAllPairs = TRUE,
		freeTauStarts = freeTauStarts
	)
	for (censBase in names(fixedCuts)) {
		message("umx note: fixed double-entry threshold for ", censBase, " at ", xmu_de_format_cut(fixedCuts[[censBase]]), " (means cont=cens; trait variance free).")
	}
	freeThreshPairs = setdiff(allCensBases, names(fixedCuts))
	if (length(freeThreshPairs) > 0) {
		message("umx note: free double-entry threshold(s) for ", paste(freeThreshPairs, collapse = ", "), " (means cont=cens; trait variance free -- not binary V=1).")
	}

	# Trundle through and make sure values with the same label have the same start value... means for instance.
	model = omxAssignFirstParameters(model)
	model = as(model, "MxModelCP_DE") # set class so that S3 plot() and umxSummary dispatch
	# as() strips custom attributes -- set umxDE metadata only after cast
	attr(model, "umxDE") = list(
		fixedCensorThresholds = length(fixedCuts) > 0,
		fixedCuts = fixedCuts,
		contByCens = allContByCens,
		equateMeansWithCont = TRUE,
		freeVariance = TRUE,
		sideByCens = censorMeta$sideByCens,
		freeThresholdPairs = freeThreshPairs
	)
	xmu_threshold_id_twin_check(model, fullVars = selVars, verbose = TRUE)
	model = xmu_safe_run_summary(model, autoRun = autoRun, tryHard = tryHard, std = TRUE, intervals = intervals)
	# Re-attach metadata if run replaced the object without attrs (mxRun usually preserves)
	if (is.null(attr(model, "umxDE"))) {
		attr(model, "umxDE") = list(
			fixedCensorThresholds = length(fixedCuts) > 0,
			fixedCuts = fixedCuts,
			contByCens = allContByCens,
			equateMeansWithCont = TRUE,
			freeVariance = TRUE,
			sideByCens = censorMeta$sideByCens,
			freeThresholdPairs = freeThreshPairs
		)
	}
	return(model)
}

#' Build a Double-Entry Censored Data Independent Pathway twin model
#'
#' @description
#' `umxIP_DE` fits an Independent Pathway (IP) twin model to data containing
#' double-entry censored traits, as prepared by [umx_make_double_entry_data()].
#' The model core is [umxIP()]: traits load on independent A, C, and E common
#' factors (`ai`, `ci`, `ei`) with trait-specific A, C, and E paths
#' (`as`, `cs`, `es`). Each censored trait enters `selDVs` as an adjacent
#' `_cont`/`_cens` pair; common loadings and specific paths are equated across
#' the pair, the phantom censored factor column is fixed at zero, and the
#' censor threshold is fixed at the known cut (or estimated when unknown).
#'
#' Fully continuous variables may be mixed with double-entry pairs in `selDVs`
#' (e.g. `c("ht", "wt_cont", "wt_cens")`). At least one contiguous
#' `_cont`/`_cens` pair is required; for all-continuous models use [umxIP()].
#'
#' @details
#' Threshold fixing, mean equating (`_cens` means equated to `_cont`), and
#' releasing the binary total-variance constraint work exactly as in
#' [umxACE_DE()]; see that function's documentation for the likelihood
#' rationale. This version supports two siblings only.
#'
#' @param name The name of the model (default = "IP_DE"; the factor count is appended when the default is kept, e.g. "IP1fac_DE").
#' @param selDVs Base names of variables to model. Include fully observed continuous traits by base name (e.g. `"ht"`). Include each censored trait as an adjacent pair of prepped names (e.g. `"wt_cont", "wt_cens"`). Prep censored data with [umx_make_double_entry_data()] first.
#' @param selCovs (optional) covariates to include from the data (do not include sep in names). Fixed censor thresholds are not supported with covariates: fit without covariates, or leave thresholds free.
#' @param sep The separator in twin variable names, often "_T", e.g. "dep_T1".
#' @param nFac How many common factors for a, c, and e. If one number is given, applies to all three (default = c(a = 1, c = 1, e = 1)).
#' @param dzData The DZ dataframe.
#' @param mzData The MZ dataframe.
#' @param fixCensorThresholds One of `"yes"` (default), `"auto"`, or `"no"`.
#'  `"yes"`: fix every double-entry pair from `censorCuts` and/or prep attribute `umxDoubleEntry`. `"auto"`: fix only pairs with a finite known cut in `censorCuts` or the prep attribute.  `"no"`: free binary thresholds.
#' @param censorCuts Optional named numeric vector (1-sided cuts, e.g. `c(wt = 0)`) or named list
#'   of length-1 or strictly increasing length-2 numeric vectors (two-sided floor + ceiling, e.g.
#'   `list(wt = c(lower = 7, upper = 13))`) on the **analysis scale** (after any scaling). Names may
#'   be trait base (`"wt"`), continuous base (`"wt_cont"`), or censored base (`"wt_cens"`). When
#'   non-`NULL`, `fixCensorThresholds` must be `"yes"` or `"auto"`; only the named pairs are fixed
#'   (partial `censorCuts` is allowed).
#' @param doubleEntrySuffix Suffixes for the continuous and censored variables (default = c("_cont", "_cens")).
#' @param type Analysis method one of c("Auto", "FIML", "cov", "cor", "WLS", "DWLS", "ULS")
#' @param data If provided, dzData and mzData are treated as levels of zyg to select() MZ and DZ data sets (default = NULL)
#' @param zyg If data provided, this column is used to select rows by zygosity (Default = "zygosity")
#' @param allContinuousMethod "cumulants" or "marginals". Used in all-continuous WLS data to determine if a means model needed.
#' @param autoRun Whether to run the model (default), or just to create it and return without running.
#' @param intervals Whether to run mxCI confidence intervals (default = FALSE)
#' @param tryHard Default ('no') uses normal mxRun. "yes" uses mxTryHard. Other options: "ordinal", "search", "auto" (picks to suit the model)
#' @param optimizer Optionally set the optimizer (default NULL does nothing).
#' @param dzAr The DZ genetic correlation (defaults to .5, vary to examine assortative mating).
#' @param dzCr The DZ "C" correlation (defaults to 1: set to .25 to make an ADE model).
#' @param numObsDZ Number of DZ twins: Set this if you input covariance data.
#' @param numObsMZ Number of MZ twins: Set this if you input covariance data.
#' @param weightVar If provided, a vector objective will be used to weight the data. (default = NULL).
#' @param equateMeans Whether to equate the means across twins (defaults to TRUE).
#' @param addStd Whether to add the algebras to compute a std model (defaults to TRUE).
#' @param addCI Whether to add intervals to compute CIs (defaults to TRUE). CIs are added only when `addStd` is also `TRUE`.
#' @param freeLowerA Whether to free the lower triangle of the as specific matrix (default = FALSE).
#' @param freeLowerC Whether to free the lower triangle of the cs specific matrix (default = FALSE).
#' @param freeLowerE Whether to free the lower triangle of the es specific matrix (default = FALSE).
#' @return - [OpenMx::mxModel()] of subclass MxModelIP_DE
#' @export
#' @family Twin Modeling Functions
#' @seealso - [umx_make_double_entry_data()], [umxIP()], [umxACE_DE()], [umxCP_DE()], [plot()], [umxSummary()], [umxModify()], [umxCompare()]
#' @examples
#' \dontrun{
#' data(twinData)
#' twinData = umx_scale_wide_twin_data(data = twinData, varsToScale = "wt", sep = "")
#' cuts = quantile(twinData$wt1, probs = 0.2, na.rm = TRUE)
#' prep = umx_make_double_entry_data(twinData, cols = list(wt = cuts), sep = "")
#' mzData = prep[prep$zygosity %in% "MZFF", ]
#' dzData = prep[prep$zygosity %in% "DZFF", ]
#' m1 = umxIP_DE(selDVs = c("wt_cont", "wt_cens"), sep = "",
#' 	dzData = dzData, mzData = mzData)
#' umxSummary(m1)
#' plot(m1)
#' }
umxIP_DE <- function(name = "IP_DE", selDVs, selCovs = NULL, dzData = NULL, mzData = NULL, sep = "_T", nFac = c(a = 1, c = 1, e = 1), data = NULL, zyg = "zygosity", fixCensorThresholds = c("yes", "auto", "no"), censorCuts = NULL, doubleEntrySuffix = c("_cont", "_cens"), type = c("Auto", "FIML", "cov", "cor", "WLS", "DWLS", "ULS"), numObsDZ = NULL, numObsMZ = NULL, allContinuousMethod = c("cumulants", "marginals"), autoRun = getOption("umx_auto_run"), intervals = FALSE, tryHard = c("no", "yes", "ordinal", "search", "auto"), optimizer = NULL, dzAr = .5, dzCr = 1, weightVar = NULL, equateMeans = TRUE, addStd = TRUE, addCI = TRUE, freeLowerA = FALSE, freeLowerC = FALSE, freeLowerE = FALSE) {
	tryHard = match.arg(tryHard)
	type    = match.arg(type)
	allContinuousMethod = match.arg(allContinuousMethod)
	fixCensorThresholds = match.arg(fixCensorThresholds)
	nSib    = 2 # Number of siblings in a twin pair (IP_DE supports two only, as umxIP).

	# if data provided create twin files 
	if(!is.null(data)){
		if(is.null(sep)){ sep = "_T" }
		# Avoid ingesting tibbles
		if("tbl" %in% class(data)){
			data = as.data.frame(data)
		}
		if (is.null(mzData)) { mzData = "MZ" }
		if (is.null(dzData)) { dzData = "DZ" }
		mzData = data[data[,zyg] %in% mzData, ]
		dzData = data[data[,zyg] %in% dzData, ]
	}else{
		# avoid ingesting tibbles
		if("tbl" %in% class(mzData)){
			mzData = as.data.frame(mzData)
			dzData = as.data.frame(dzData)
		}
	}

	# Parse selDVs: pure continuous base names and/or adjacent double-entry pairs
	s1 = doubleEntrySuffix[1]
	s2 = doubleEntrySuffix[2]
	doubleEntryPairs = list()
	i = 1
	while (i <= length(selDVs)) {
		v1 = selDVs[i]
		if (endsWith(v1, s1)) {
			# Continuous half of a double-entry pair: next name must be matching _cens
			if (i >= length(selDVs)) {
				stop("Polite note: Double-entry variable '", v1, "' needs an adjacent '", s2, "' partner (e.g. c(\"wt_cont\", \"wt_cens\")). Prep with umx_make_double_entry_data().")
			}
			v2 = selDVs[i + 1]
			if (!endsWith(v2, s2)) {
				stop("Polite note: '", v1, "' must be followed immediately by its '", s2, "' partner (got '", v2, "'). Prep with umx_make_double_entry_data().")
			}
			prefix1 = substr(v1, 1, nchar(v1) - nchar(s1))
			prefix2 = substr(v2, 1, nchar(v2) - nchar(s2))
			if (prefix1 != prefix2) {
				stop("Polite note: Double-entry pair prefixes must match: '", v1, "' and '", v2, "'. Prep with umx_make_double_entry_data().")
			}
			doubleEntryPairs[[length(doubleEntryPairs) + 1]] = c(v1, v2)
			i = i + 2
		} else if (endsWith(v1, s2)) {
			stop("Polite note: '", v1, "' must be preceded immediately by its '", s1, "' partner (e.g. c(\"wt_cont\", \"wt_cens\")). Prep with umx_make_double_entry_data().")
		} else {
			# Fully observed continuous trait (base name expanded via sep)
			i = i + 1
		}
	}
	if (length(doubleEntryPairs) < 1) {
		stop("Polite note: umxIP_DE requires at least one double-entry pair (e.g. c(\"wt_cont\", \"wt_cens\")). Prep censored traits with umx_make_double_entry_data(). For all-continuous IP models use umxIP().")
	}

	oldOptimizer = NULL
	oldOptimizer = umx_set_optimizer(silent = TRUE)
	xmu_twin_check(selDVs= selDVs, sep = sep, dzData = dzData, mzData = mzData, enforceSep = FALSE, nSib = nSib, optimizer = optimizer)
	on.exit(umx_set_optimizer(oldOptimizer, silent = TRUE), add = TRUE)

	# Add nFac to base name if no user-set name provided.
	stem = NULL
	if(dzCr == .25 & (name == "IP_DE")){
		stem = "IP_ADE"
	}else if(name == "IP_DE"){
		stem = "IP"
	}
	if(!is.null(stem)){
		if (length(nFac) == 1){
			name = paste0(stem, nFac, "fac_DE")
		}else{
			name = paste0(stem, paste0(c("a", "c", "e"), nFac, collapse = ""), "_DE")
		}
	}

	if(length(nFac) == 1){
		nFac = c(a = nFac, c = nFac, e = nFac)
	} else if (length(nFac) == 3){
		if(is.null(names(nFac))){
			names(nFac)=c("a","c","e")
		}
		if(!all(names(nFac)==c("a","c","e"))){
			stop("nFac must be named a=, c=, and e=")
		}
	}else{
		stop("nFac must be either 1 number or 3. You gave me ", length(nFac))
	}

	censorMeta = xmu_de_parse_censor_meta(
		mzData = mzData,
		dzData = dzData,
		doubleEntryPairs = doubleEntryPairs,
		fixCensorThresholds = fixCensorThresholds,
		censorCuts = censorCuts,
		doubleEntrySuffix = doubleEntrySuffix
	)
	if (length(censorMeta$fixedCuts) > 0 && !is.null(selCovs)) {
		stop("Polite note: Fixed double-entry censor thresholds (fixCensorThresholds / censorCuts) are not supported with selCovs in this version. Fit without covariates, or leave thresholds free (fixCensorThresholds = \"no\").")
	}

	# New-style build-block: Expand var names if necessary and make the basic components of a twin model
	selVars = tvars(selDVs, sep = sep, suffixes = 1:nSib)
	nVar    = length(selVars)/nSib; # Number of dependent variables per **INDIVIDUAL**
	model   = xmu_make_TwinSuperModel(name=name, mzData = mzData, dzData = dzData, selDVs = selDVs, selCovs= selCovs, sep = sep, type = type, allContinuousMethod = allContinuousMethod, numObsMZ = numObsMZ, numObsDZ = numObsDZ, nSib= nSib, equateMeans = equateMeans, weightVar = weightVar, verbose= FALSE)

	# Independent Pathway core (as umxIP)
	top = mxModel(model$top,
		# "top" defines the algebra of the twin model, which MZ and DZ slave off of
		# NB: top already has the means model and thresholds matrix added if necessary  - see above
		# Additive, Common, and Unique environmental paths
		# Matrices ai, ci, and ei, to store a, c, and e path coefficients for independent general factors
		umxMatrix("ai", "Full", nVar, nFac['a'], free = TRUE, values = .6, jiggle = .05), # latent common factor Additive genetic path
		umxMatrix("ci", "Full", nVar, nFac['c'], free = TRUE, values = .0, jiggle = .05), # latent common factor Common environmental path coefficient
		umxMatrix("ei", "Full", nVar, nFac['e'], free = TRUE, values = .6, jiggle = .05), # latent common factor Unique environmental path coefficient
		# Matrices as, cs, and es, to store a, c, and e path coefficients for specific factors
		umxMatrix("as", "Lower", nVar, nVar, free = TRUE, values = .6, jiggle = .05), # Additive genetic path
		umxMatrix("cs", "Lower", nVar, nVar, free = TRUE, values = .0, jiggle = .05), # Common environmental path
		umxMatrix("es", "Lower", nVar, nVar, free = TRUE, values = .6, jiggle = .05), # Unique environmental path.

		umxMatrix("dzAr", "Full", 1, 1, free = FALSE, values = dzAr),
		umxMatrix("dzCr", "Full", 1, 1, free = FALSE, values = dzCr),

		# Multiply by each path coefficient by its inverse to get variance component
		# Sum the squared independent and specific paths to get total variance in each component
		mxAlgebra(name = "A", ai%*%t(ai) + as%*%t(as) ), # Additive genetic variance
		mxAlgebra(name = "C", ci%*%t(ci) + cs%*%t(cs) ), # Common environmental variance
		mxAlgebra(name = "E", ei%*%t(ei) + es%*%t(es) ), # Unique environmental variance

		mxAlgebra(name = "ACE", A+C+E),
		mxAlgebra(name = "AC" , A+C  ),
		mxAlgebra(name = "hAC", (dzAr %x% A) + (dzCr %x% C)),
		mxAlgebra(rbind (cbind(ACE, AC),
		                 cbind(AC , ACE)), dimnames = list(selVars, selVars), name = "expCovMZ"),
		mxAlgebra(rbind (cbind(ACE, hAC),
		                 cbind(hAC, ACE)), dimnames = list(selVars, selVars), name = "expCovDZ"),

		# Algebra to compute total variances and standard deviations (diagonal only)
		mxMatrix("I", nrow = nVar, name = "I"),
		mxAlgebra(solve(sqrt(I * ACE)), name = "iSD")
	)

	# Apply equality constraints for double-entry pairs in top model.
	# Contiguous pair (cont, cens): same independent loadings and specific paths;
	# entire "cens" specific factor column fixed at 0 (otherwise multi-DE
	# leaves phantom free columns).
	for (pair in doubleEntryPairs) {
		v1 = pair[1]
		v2 = pair[2]
		idx1 = which(selDVs == v1)
		idx2 = which(selDVs == v2)
		if (length(idx1) == 0 || length(idx2) == 0) next

		if (idx2 != idx1 + 1) {
			stop("Double entry variables in pair must be adjacent in selDVs: ", v1, " and ", v2)
		}

		# Independent loadings (Full): equate censored row to continuous row
		for (matName in c("ai", "ci", "ei")) {
			nf = nFac[substr(matName, 1, 1)]
			mat = top[[matName]]
			for (c in 1:nf) {
				mat$labels[idx2, c] = mat$labels[idx1, c]
				mat$free[idx2, c]   = mat$free[idx1, c]
				mat$values[idx2, c] = mat$values[idx1, c]
			}
			top[[matName]] = mat
		}

		for (matName in c("as", "cs", "es")) {
			mat = top[[matName]]
			# Equate cens row to cont row for free loadings into this pair
			for (c in 1:idx1) {
				mat$labels[idx2, c] = mat$labels[idx1, c]
				mat$free[idx2, c]   = mat$free[idx1, c]
				mat$values[idx2, c] = mat$values[idx1, c]
			}
			# Zero entire lower-triangular column idx2 (phantom factor for multi-DE)
			for (r in idx2:nVar) {
				mat$free[r, idx2] = FALSE
				mat$values[r, idx2] = 0
				mat$labels[r, idx2] = as.character(NA)
				mat$lbound[r, idx2] = as.numeric(NA)
				mat$ubound[r, idx2] = as.numeric(NA)
			}
			top[[matName]] = mat
		}
	}

	model = mxModel(model, top)

	if(!freeLowerA){
		toset  = model$top$matrices$as$labels[lower.tri(model$top$matrices$as$labels)]
		toset  = toset[!is.na(toset)]
		if(length(toset) > 0){
			model = omxSetParameters(model, labels = toset, free = FALSE, values = 0)
		}
	}

	if(!freeLowerC){
		toset  = model$top$matrices$cs$labels[lower.tri(model$top$matrices$cs$labels)]
		toset  = toset[!is.na(toset)]
		if(length(toset) > 0){
			model = omxSetParameters(model, labels = toset, free = FALSE, values = 0)
		}
	}

	if(!freeLowerE){
		toset  = model$top$matrices$es$labels[lower.tri(model$top$matrices$es$labels)]
		toset  = toset[!is.na(toset)]
		if(length(toset) > 0){
			model = omxSetParameters(model, labels = toset, free = FALSE, values = 0)
		}
	} else {
		# set the first column off, bar r1
		model = omxSetParameters(model, labels = "es_r[^1]0-9?c1", free = FALSE, values = 0)
	}

	if(addStd){
		newTop = mxModel(model$top,
			# nVar Identity matrix
			mxMatrix("I", nrow = nVar, name = "I"),
			# inverse of standard deviation diagonal  (same as "(\sqrt(I.Vtot))~"
			mxAlgebra(solve(sqrt(I * ACE)), name = "SD"),
			# Standard general path coefficients
			mxAlgebra(SD %*% ai, name = "ai_std"), # standardized ai
			mxAlgebra(SD %*% ci, name = "ci_std"), # standardized ci
			mxAlgebra(SD %*% ei, name = "ei_std"), # standardized ei
			# Standardize specific path coefficients
			mxAlgebra(SD %*% as, name = "as_std"), # standardized as
			mxAlgebra(SD %*% cs, name = "cs_std"), # standardized cs
			mxAlgebra(SD %*% es, name = "es_std")  # standardized es
		)
		model = mxModel(model, newTop)
		if(addCI){
			model = mxModel(model, mxCI(c('top.ai_std', 'top.ci_std', 'top.ei_std', 'top.as_std', 'top.cs_std', 'top.es_std')))
		}
	}
	# --- DE identification (post-supermodel; do not edit xmuTwinSuper_SomeBinary) ---
	# Stock binary packaging forces mean@0 and Vtot ==1 on _cens; path equating then
	# forces continuous partner variance to 1 (wrong for kg/cm). For every DE pair:
	#   - release Vtot==1 so trait variance is free
	#   - free shared mean cont=cens (one location in data units)
	#   - if known cut: fix threshold at c; else leave threshold free (estimate cut in data units)
	# Map every DE pair cont/cens bases for mean equate + V release
	allContByCens = character(0)
	allCensBases = character(0)
	for (pair in doubleEntryPairs) {
		allContByCens[pair[2]] = pair[1]
		allCensBases = c(allCensBases, pair[2])
	}
	# Fixed cuts only for named pairs; free tau for other DE pairs
	fixedCuts = censorMeta$fixedCuts
	# Optional free-tau starts from prep cuts (even when not fixing)
	freeTauStarts = list()
	attrList = attr(mzData, "umxDoubleEntry")
	if (is.null(attrList)) attrList = attr(dzData, "umxDoubleEntry")
	if (!is.null(attrList$pairs)) {
		for (p in attrList$pairs) {
			pCuts = if (!is.null(p$cuts) && length(p$cuts) > 0L) as.numeric(p$cuts) else if (!is.null(p$cut) && is.finite(p$cut)) as.numeric(p$cut) else numeric(0)
			if (isTRUE(p$fixable) && length(pCuts) > 0L && all(is.finite(pCuts)) && p$cens %in% names(allContByCens)) {
				freeTauStarts[[p$cens]] = pCuts
			}
		}
	}
	model = xmu_de_apply_censor_thresholds(
		model = model,
		fixedCuts = fixedCuts,
		contByCens = allContByCens,
		selDVs = selDVs,
		sep = sep,
		nSib = nSib,
		equateMeansWithCont = TRUE,
		freeVariance = TRUE,
		equateMeansForAllPairs = TRUE,
		freeTauStarts = freeTauStarts
	)
	for (censBase in names(fixedCuts)) {
		message("umx note: fixed double-entry threshold for ", censBase, " at ", xmu_de_format_cut(fixedCuts[[censBase]]), " (means cont=cens; trait variance free).")
	}
	freeThreshPairs = setdiff(allCensBases, names(fixedCuts))
	if (length(freeThreshPairs) > 0) {
		message("umx note: free double-entry threshold(s) for ", paste(freeThreshPairs, collapse = ", "), " (means cont=cens; trait variance free -- not binary V=1).")
	}

	model  = omxAssignFirstParameters(model) # ensure parameters with the same label have the same start value... means, for instance.
	model = as(model, "MxModelIP_DE") # set class so that S3 plot() and umxSummary dispatch
	# as() strips custom attributes -- set umxDE metadata only after cast
	attr(model, "umxDE") = list(
		fixedCensorThresholds = length(fixedCuts) > 0,
		fixedCuts = fixedCuts,
		contByCens = allContByCens,
		equateMeansWithCont = TRUE,
		freeVariance = TRUE,
		sideByCens = censorMeta$sideByCens,
		freeThresholdPairs = freeThreshPairs
	)
	xmu_threshold_id_twin_check(model, fullVars = selVars, verbose = TRUE)
	model = xmu_safe_run_summary(model, autoRun = autoRun, tryHard = tryHard, std = TRUE, intervals = intervals)
	# Re-attach metadata if run replaced the object without attrs (mxRun usually preserves)
	if (is.null(attr(model, "umxDE"))) {
		attr(model, "umxDE") = list(
			fixedCensorThresholds = length(fixedCuts) > 0,
			fixedCuts = fixedCuts,
			contByCens = allContByCens,
			equateMeansWithCont = TRUE,
			freeVariance = TRUE,
			sideByCens = censorMeta$sideByCens,
			freeThresholdPairs = freeThreshPairs
		)
	}
	return(model)
}

#' Prepare data for Double-Entry Censored Twin Models
#'
#' @description
#' Helper to split one or more variables in a twin dataset into a paired
#' continuous column (holding non-censored values) and an ordered factor column
#' (indicating censoring status), ready for \code{umxACE_DE}.
#' 
#' The function has flexible rules for censoring. You give a `list()` of columns, with the censoring rule for each, and the function creates new matching `var_cens` and `var_cont` columns. A rule can be a simple numeric value to cut at, e.g., `list(wt=0)`) for cut column `wt` at zero. More complex expressions should be in quotes `list(wt="<= cut")`.
#' **Mutual-NA invariant enforced**: Each row contributes exactly *one* non-missing element per DE trait - continuous density \eqn{f(x)}{f(x)} or threshold CDF \eqn{P(Y \le \tau)}{P(Y <= tau)} - preventing double-counting.
#' On non-censored rows, the function sets the var_cont to the observed value and the var_cens value to NA. On censored rows, the continuous column is set to NA, and the correct value of an ordered factor `c("censored","observed")` is set in var_cens (integer 1). Right-censor `>=cut` flips levels to `c("observed","censored")` so censored = integer 2 (upper tail). `NA` in raw propagates to `NA` in both.
#'
#' @details
#' Double-entry data preparation creates paired continuous (`_cont`) and ordinal factor (`_cens`) columns for censored traits.
#'
#' To prevent likelihood double-counting during FIML estimation:
#'
#' * Non-censored observations retain their numeric continuous score in `_cont`, while `_cens` is set to `NA`.
#' * One-sided censored observations have `_cont` set to `NA`, while `_cens` records `"censored"` in a 2-level ordered factor (`c("censored", "observed")` for floor/left censoring, `c("observed", "censored")` for ceiling/right censoring).
#' * Simultaneous floor-and-ceiling (two-sided) censoring uses the same 2 columns with a 3-level ordered factor `c("low", "mid", "high")`: floor rows get `"low"` (evaluating \eqn{P(Y \le L)}{P(Y <= L)}), ceiling rows get `"high"` (evaluating \eqn{P(Y > U)}{P(Y > U)}), and uncensored rows stay in `_cont` with `_cens = NA` (so `"mid"` has 0 observed entries).
#'
#' Row subsetting on the returned `umx_double_entry_data` frame (e.g., `prep[prep$zygosity == "MZFF", ]`)
#' preserves the `umxDoubleEntry` attribute via `[.umx_double_entry_data`.
#'
#' @param data The dataframe to process.
#' @param cols A named list of variables and their censoring rules. A numeric scalar is left-censoring at that floor;
#'   unnamed length-2 numeric is interval censoring (`x >= a & x <= b`); named length-2 numeric
#'   `c(lower = L, upper = U)` or compound character string `"<= L | >= U"` (or `"< L | > U"`,
#'   optional `x`, either tail order) specifies simultaneous floor-and-ceiling censoring (`side = "both"`);
#'   single character comparisons (e.g. `"<= 0"`, `">= 40"`) or a function are also allowed.
#'   Known finite bounds are stored in attribute `umxDoubleEntry` for optional use by [umxACE_DE()],
#'   [umxCP_DE()], [umxIP_DE()], [umxRAM_DE()], and [umxNLCFA()] with
#'   `fixCensorThresholds = "auto"` or `"yes"`.
#' @param doubleEntrySuffix Suffixes for the continuous and censored columns (default = c("_cont", "_cens")).
#' @param sep Suffix/separator for twin indices (default = "_T").
#' @param nSib Number of siblings/twins (default = 2).
#' @param levels Ordered factor levels for the censored column. `NULL` (default) chooses by censor side:
#'   left/interval/unknown use `c("censored", "observed")`; right uses `c("observed", "censored")`;
#'   two-sided (`side = "both"`) uses `c("low", "mid", "high")`.
#'   If supplied for one-sided rules, must include the level name `"censored"`. If supplied for
#'   two-sided rules, must be 3 distinct level names (ordered floor, middle, ceiling).
#' @return The modified dataframe of class `c("umx_double_entry_data", "data.frame")` with expanded
#'   double-entry pairs and attribute `umxDoubleEntry` listing per-trait `cut`, `cuts`, `side`,
#'   and whether the cut(s) are fixable in a model.
#' @export
#' @family Twin Modeling Functions
#' @seealso - [umxACE_DE()], [umxCP_DE()], [umxIP_DE()], [umxRAM_DE()], [plot()], [umxSummary()], [umxModify()], [umxCompare()]
#' @examples
#' \dontrun{
#' data(twinData)
#' prep = umx_make_double_entry_data(twinData, cols = list(wt = 0), sep = "")
#' # attr(prep, "umxDoubleEntry")$pairs[[1]]$cut  # 0
#'
#' # Two-sided floor + ceiling censoring in 2 columns:
#' prepBoth = umx_make_double_entry_data(
#' 	twinData, cols = list(wt = c(lower = 50, upper = 80)), sep = ""
#' )
#'
#' # Then
#' selDVs = c("ht", "wt_cont", "wt_cens")
#' # Known LOD
#' umxACE_DE(data = prep, selDVs = selDVs, sep = "")
#' # Un-known LOD
#' umxACE_DE(data = prep, selDVs = selDVs, sep = "", fixCensorThresholds = "no")
#' # Mix with continuous traits:
#' umxACE_DE(data = prep, selDVs = c("ht", "wt_cont", "wt_cens"))
#' }
umx_make_double_entry_data <- function(data, cols = NULL, doubleEntrySuffix = c("_cont", "_cens"), sep = "_T", nSib = 2, levels = NULL) {
	if (is.null(cols)) {
		return(data)
	}
	# Avoid ingesting tibbles
	if ("tbl" %in% class(data)) {
		data = as.data.frame(data)
	}

	userLevels = levels
	pairMeta = list()
	
	for (varName in names(cols)) {
		rule = cols[[varName]]
		parsed = xmu_de_parse_censor_rule(rule)
		side = parsed$side

		if (is.null(userLevels)) {
			if (identical(side, "both")) {
				levelVec = c("low", "mid", "high")
			} else if (identical(side, "right")) {
				levelVec = c("observed", "censored")
			} else {
				# left, interval, unknown: censored as lower category for left-censor Tobit
				levelVec = c("censored", "observed")
			}
		} else {
			levelVec = as.character(userLevels)
			if (identical(side, "both")) {
				if (length(levelVec) != 3L || anyNA(levelVec) || any(!nzchar(levelVec)) || length(unique(levelVec)) != 3L) {
					stop("Polite note: two-sided censoring requires 3 distinct level names, e.g. c(\"low\", \"mid\", \"high\") (got: ", paste(levelVec, collapse = ", "), ").")
				}
			} else if (!("censored" %in% levelVec)) {
				stop("Polite note: levels must include the name \"censored\" (got: ", paste(levelVec, collapse = ", "), ").")
			}
		}
		
		# Find if twin columns exist (e.g. v1_T1, v1_T2)
		twinColsFound = FALSE
		targetCols = character(0)
		suffixes = character(0)
		
		for (s in 1:nSib) {
			colName = paste0(varName, sep, s)
			if (colName %in% colnames(data)) {
				twinColsFound = TRUE
				targetCols = c(targetCols, colName)
				suffixes = c(suffixes, paste0(sep, s))
			}
		}
		
		# If no twin columns, fall back to single column (non-twin data)
		if (!twinColsFound && varName %in% colnames(data)) {
			targetCols = varName
			suffixes = ""
		}
		
		for (idx in seq_along(targetCols)) {
			colName = targetCols[idx]
			sSuffix = suffixes[idx]
			
			x = data[[colName]]
			
			# Generate continuous and censored column names
			if (sSuffix == "") {
				contCol = paste0(varName, doubleEntrySuffix[1])
				censCol = paste0(varName, doubleEntrySuffix[2])
			} else {
				# E.g. wt_cont_T1 and wt_cens_T1
				contCol = paste0(varName, doubleEntrySuffix[1], sSuffix)
				censCol = paste0(varName, doubleEntrySuffix[2], sSuffix)
			}

			if (identical(side, "both")) {
				lowCut = parsed$cuts[["lower"]]
				upCut  = parsed$cuts[["upper"]]
				lowMask = if (identical(parsed$lowerOp, "<")) (!is.na(x) & (x < lowCut)) else (!is.na(x) & (x <= lowCut))
				highMask = if (identical(parsed$upperOp, ">")) (!is.na(x) & (x > upCut)) else (!is.na(x) & (x >= upCut))
				censMask = lowMask | highMask

				data[[contCol]] = ifelse(is.na(x) | censMask, NA_real_, x)
				censFactor = rep(NA_character_, length(x))
				censFactor[lowMask] = levelVec[1L]
				censFactor[highMask] = levelVec[3L]
				data[[censCol]] = factor(censFactor, levels = levelVec, ordered = TRUE)
			} else {
				cens = rep(FALSE, length(x))
				
				if (is.function(rule)) {
					cens = rule(x)
				} else if (is.numeric(rule)) {
					if (length(rule) == 1) {
						cens = (!is.na(x) & (x <= rule))
					} else if (length(rule) == 2) {
						cens = (!is.na(x) & (x >= rule[1] & x <= rule[2]))
					}
				} else if (is.character(rule)) {
					cleanRule = trimws(rule)
					if (grepl("\\bx\\b", cleanRule)) {
						cens = eval(parse(text = cleanRule))
					} else {
						cens = eval(parse(text = paste0("x ", cleanRule)))
					}
				}
				
				# Ensure NA values are preserved
				cens[is.na(x)] = NA
				
				# Create continuous column (NA if censored or missing)
				data[[contCol]] = ifelse(is.na(cens) | cens, NA_real_, x)
				
				# Censored column: assign censored state by level name (not levels[2])
				censFactor = ifelse(is.na(cens) | !cens, NA_character_, "censored")
				data[[censCol]] = factor(censFactor, levels = levelVec, ordered = TRUE)
			}
		}

		pairMeta[[length(pairMeta) + 1]] = list(
			base = varName,
			cont = paste0(varName, doubleEntrySuffix[1]),
			cens = paste0(varName, doubleEntrySuffix[2]),
			cut = parsed$cut,
			cuts = parsed$cuts,
			side = parsed$side,
			ruleRepr = parsed$ruleRepr,
			fixable = parsed$fixable
		)
	}

	attr(data, "umxDoubleEntry") = list(
		version = 1L,
		doubleEntrySuffix = doubleEntrySuffix,
		sep = sep,
		nSib = nSib,
		pairs = pairMeta
	)
	class(data) = c("umx_double_entry_data", "data.frame")	
	return(data)
}

#' Format one- or two-sided censoring cut values for messages
#'
#' @param cutVec Numeric vector of length 1 or 2.
#' @return Character scalar such as `"0"` or `"[7, 13]"`.
#' @keywords internal
xmu_de_format_cut <- function(cutVec) {
	cutVec = as.numeric(cutVec)
	if (length(cutVec) == 0L || all(!is.finite(cutVec))) {
		return("NA")
	}
	if (length(cutVec) == 1L) {
		return(as.character(cutVec[1L]))
	}
	paste0("[", paste(cutVec, collapse = ", "), "]")
}

#' Parse a double-entry censoring rule into cut(s), side, and fixable flag
#'
#' Character cuts use a strict regex grammar (no `eval`). Indicator evaluation for
#' arbitrary expressions remains in [umx_make_double_entry_data()].
#'
#' @param rule Numeric scalar/length-2 (unnamed interval or named `c(lower = L, upper = U)`),
#'   character comparison (one-sided or two-sided `"<= L | >= U"`), or function.
#' @return list with `side`, `cut`, `cuts`, `fixable`, `ruleRepr` (plus `lowerOp`/`upperOp` when `side == "both"`).
#' @family xmu internal not for end user
xmu_de_parse_censor_rule <- function(rule) {
	ruleRepr = if (is.function(rule)) {
		"<function>"
	} else if (is.character(rule)) {
		paste(rule, collapse = " ")
	} else {
		paste(deparse(rule, width.cutoff = 500L), collapse = " ")
	}

	parseOneClause = function(clauseStr) {
		cl = trimws(clauseStr)
		reLeft = "^\\s*(x\\s*)?(<=|>=|<|>)\\s*([-+]?[0-9]*\\.?[0-9]+(?:[eE][-+]?[0-9]+)?)\\s*$"
		reRight = "^\\s*([-+]?[0-9]*\\.?[0-9]+(?:[eE][-+]?[0-9]+)?)\\s*(<=|>=|<|>)\\s*(x)?\\s*$"
		m1 = regexec(reLeft, cl, perl = TRUE)
		rm1 = regmatches(cl, m1)[[1]]
		if (length(rm1) >= 4L) {
			op = rm1[3]
			num = as.numeric(rm1[4])
			side = if (op %in% c("<", "<=")) "left" else "right"
			return(list(side = side, op = op, cut = num, fixable = is.finite(num)))
		}
		m2 = regexec(reRight, cl, perl = TRUE)
		rm2 = regmatches(cl, m2)[[1]]
		if (length(rm2) >= 3L) {
			num = as.numeric(rm2[2])
			opRaw = rm2[3]
			# "0 >= x" means x <= 0 (left); "0 <= x" means x >= 0 (right)
			if (identical(opRaw, ">=")) {
				return(list(side = "left", op = "<=", cut = num, fixable = is.finite(num)))
			} else if (identical(opRaw, ">")) {
				return(list(side = "left", op = "<", cut = num, fixable = is.finite(num)))
			} else if (identical(opRaw, "<=")) {
				return(list(side = "right", op = ">=", cut = num, fixable = is.finite(num)))
			} else if (identical(opRaw, "<")) {
				return(list(side = "right", op = ">", cut = num, fixable = is.finite(num)))
			}
		}
		NULL
	}

	if (is.function(rule)) {
		return(list(side = "unknown", cut = NA_real_, cuts = numeric(0), fixable = FALSE, ruleRepr = ruleRepr))
	}
	if (is.numeric(rule)) {
		if (length(rule) == 1L) {
			cutVal = as.numeric(rule)
			return(list(side = "left", cut = cutVal, cuts = if (is.finite(cutVal)) cutVal else numeric(0), fixable = is.finite(cutVal), ruleRepr = ruleRepr))
		}
		if (length(rule) == 2L) {
			rNames = names(rule)
			if (!is.null(rNames) && setequal(rNames, c("lower", "upper"))) {
				lowVal = as.numeric(rule[["lower"]])
				upVal = as.numeric(rule[["upper"]])
				if (!is.finite(lowVal) || !is.finite(upVal) || !(lowVal < upVal)) {
					stop("Polite note: two-sided censoring rule c(lower = ..., upper = ...) requires finite lower < upper (got lower = ", lowVal, ", upper = ", upVal, ").")
				}
				return(list(
					side = "both",
					cut = NA_real_,
					cuts = c(lower = lowVal, upper = upVal),
					lowerOp = "<=",
					upperOp = ">=",
					fixable = TRUE,
					ruleRepr = ruleRepr
				))
			}
			return(list(side = "interval", cut = NA_real_, cuts = numeric(0), fixable = FALSE, ruleRepr = ruleRepr))
		}
		return(list(side = "unknown", cut = NA_real_, cuts = numeric(0), fixable = FALSE, ruleRepr = ruleRepr))
	}
	if (is.character(rule) && length(rule) == 1L) {
		cleanRule = trimws(rule)
		if (grepl("|", cleanRule, fixed = TRUE) && !grepl("||", cleanRule, fixed = TRUE)) {
			parts = strsplit(cleanRule, "\\|")[[1L]]
			if (length(parts) == 2L) {
				p1 = parseOneClause(parts[1L])
				p2 = parseOneClause(parts[2L])
				if (!is.null(p1) && !is.null(p2) && setequal(c(p1$side, p2$side), c("left", "right"))) {
					lowClause = if (identical(p1$side, "left")) p1 else p2
					upClause  = if (identical(p1$side, "right")) p1 else p2
					if (!is.finite(lowClause$cut) || !is.finite(upClause$cut) || !(lowClause$cut < upClause$cut)) {
						stop("Polite note: two-sided censoring rule '", cleanRule, "' requires finite lower < upper (got lower = ", lowClause$cut, ", upper = ", upClause$cut, ").")
					}
					return(list(
						side = "both",
						cut = NA_real_,
						cuts = c(lower = lowClause$cut, upper = upClause$cut),
						lowerOp = lowClause$op,
						upperOp = upClause$op,
						fixable = TRUE,
						ruleRepr = ruleRepr
					))
				}
			}
		}
		one = parseOneClause(cleanRule)
		if (!is.null(one)) {
			return(list(
				side = one$side,
				cut = one$cut,
				cuts = if (is.finite(one$cut)) one$cut else numeric(0),
				fixable = one$fixable,
				ruleRepr = ruleRepr
			))
		}
		return(list(side = "unknown", cut = NA_real_, cuts = numeric(0), fixable = FALSE, ruleRepr = ruleRepr))
	}
	return(list(side = "unknown", cut = NA_real_, cuts = numeric(0), fixable = FALSE, ruleRepr = ruleRepr))
}

#' Resolve which double-entry pairs get fixed censor thresholds
#'
#' Combines [umxACE_DE()] arguments with the \code{umxDoubleEntry} data-frame attribute.
#'
#' @param mzData MZ data frame (may carry \code{umxDoubleEntry}).
#' @param dzData DZ data frame.
#' @param doubleEntryPairs list of character length-2 vectors \code{c(contBase, censBase)}.
#' @param fixCensorThresholds \code{"no"}, \code{"yes"}, or \code{"auto"}.
#' @param censorCuts named numeric cuts or NULL.
#' @param doubleEntrySuffix c("_cont","_cens").
#' @return list with \code{fixedCuts} (named by cens base), \code{contByCens}, \code{sideByCens}.
#' @family xmu internal not for end user
xmu_de_parse_censor_meta <- function(mzData, dzData, doubleEntryPairs, fixCensorThresholds, censorCuts = NULL, doubleEntrySuffix = c("_cont", "_cens")) {
	fixedCutsList = list()
	contByCens = character(0)
	sideByCens = character(0)

	if (!is.null(censorCuts) && identical(fixCensorThresholds, "no")) {
		stop("Polite note: censorCuts is set but fixCensorThresholds = \"no\". Set fixCensorThresholds to \"yes\" or \"auto\", or omit censorCuts.")
	}
	if (identical(fixCensorThresholds, "no") && is.null(censorCuts)) {
		return(list(fixedCuts = numeric(0), contByCens = contByCens, sideByCens = sideByCens))
	}

	# Map each DE pair
	pairInfo = list()
	for (pair in doubleEntryPairs) {
		contBase = pair[1]
		censBase = pair[2]
		traitBase = sub(paste0(doubleEntrySuffix[1], "$"), "", contBase)
		pairInfo[[censBase]] = list(cont = contBase, cens = censBase, trait = traitBase)
		contByCens[censBase] = contBase
	}

	attrList = attr(mzData, "umxDoubleEntry")
	if (is.null(attrList)) {
		attrList = attr(dzData, "umxDoubleEntry")
	}
	attrByCens = list()
	if (!is.null(attrList$pairs)) {
		for (p in attrList$pairs) {
			attrByCens[[p$cens]] = p
			# also allow match by trait base
			attrByCens[[p$base]] = p
			attrByCens[[p$cont]] = p
		}
	}

	resolveCutName = function(nm) {
		# return censBase for a name in censorCuts or attr keys
		for (censBase in names(pairInfo)) {
			info = pairInfo[[censBase]]
			if (nm %in% c(censBase, info$cont, info$trait)) {
				return(censBase)
			}
		}
		return(NA_character_)
	}

	finalizeCuts = function(cutsList) {
		if (length(cutsList) == 0L) {
			return(numeric(0))
		}
		allLenOne = TRUE
		for (k in seq_along(cutsList)) {
			if (length(cutsList[[k]]) != 1L) {
				allLenOne = FALSE
				break
			}
		}
		if (allLenOne) {
			outVec = numeric(length(cutsList))
			names(outVec) = names(cutsList)
			for (k in seq_along(cutsList)) {
				outVec[k] = as.numeric(cutsList[[k]][1L])
			}
			return(outVec)
		}
		cutsList
	}

	if (!is.null(censorCuts)) {
		if (is.null(names(censorCuts)) || any(names(censorCuts) == "")) {
			stop("Polite note: censorCuts must be a named numeric vector (e.g. c(wt = 0)) or named list (e.g. list(wt = c(lower = 7, upper = 13))).")
		}
		for (nm in names(censorCuts)) {
			rawCut = censorCuts[[nm]]
			if (!is.numeric(rawCut) || !(length(rawCut) %in% c(1L, 2L)) || any(!is.finite(rawCut))) {
				stop("Polite note: censorCuts[\"", nm, "\"] must be 1 or 2 finite numeric values.")
			}
			if (length(rawCut) == 2L) {
				rNames = names(rawCut)
				if (!is.null(rNames) && setequal(rNames, c("lower", "upper"))) {
					cutVal = c(lower = as.numeric(rawCut[["lower"]]), upper = as.numeric(rawCut[["upper"]]))
				} else {
					cutVal = c(lower = as.numeric(rawCut[1L]), upper = as.numeric(rawCut[2L]))
				}
				if (!(cutVal[1L] < cutVal[2L])) {
					stop("Polite note: two-sided censorCuts[\"", nm, "\"] must satisfy lower < upper.")
				}
			} else {
				cutVal = as.numeric(rawCut[1L])
			}
			censBase = resolveCutName(nm)
			if (is.na(censBase)) {
				warning("umx note: censorCuts name \"", nm, "\" matches no double-entry pair in selDVs; ignored.", call. = FALSE)
				next
			}
			fixedCutsList[[censBase]] = cutVal
			p = attrByCens[[censBase]]
			sideByCens[censBase] = if (length(cutVal) == 2L) "both" else if (!is.null(p$side)) p$side else "left"
		}
		fixedCuts = finalizeCuts(fixedCutsList)
		# Partial censorCuts: only named pairs fixed; do not require remaining pairs
		return(list(fixedCuts = fixedCuts, contByCens = contByCens[names(fixedCuts)], sideByCens = sideByCens))
	}

	# No censorCuts: use attr for "yes" or "auto"
	missingFixable = character(0)
	for (censBase in names(pairInfo)) {
		p = attrByCens[[censBase]]
		if (is.null(p)) {
			if (identical(fixCensorThresholds, "yes")) {
				missingFixable = c(missingFixable, censBase)
			}
			next
		}
		pCuts = if (!is.null(p$cuts) && length(p$cuts) > 0L) as.numeric(p$cuts) else if (!is.null(p$cut) && is.finite(p$cut)) as.numeric(p$cut) else numeric(0)
		if (isTRUE(p$fixable) && length(pCuts) > 0L && all(is.finite(pCuts))) {
			if (length(pCuts) == 2L && !is.null(names(p$cuts)) && setequal(names(p$cuts), c("lower", "upper"))) {
				pCuts = c(lower = as.numeric(p$cuts[["lower"]]), upper = as.numeric(p$cuts[["upper"]]))
			}
			fixedCutsList[[censBase]] = pCuts
			sideByCens[censBase] = p$side
		} else if (identical(fixCensorThresholds, "yes")) {
			missingFixable = c(missingFixable, censBase)
		}
	}
	if (length(missingFixable) > 0) {
		stop("Polite note: fixCensorThresholds = \"yes\" but no finite cut for: ", paste(missingFixable, collapse = ", "), ". Provide censorCuts or prep with umx_make_double_entry_data() using a known numeric bound.")
	}
	fixedCuts = finalizeCuts(fixedCutsList)
	list(fixedCuts = fixedCuts, contByCens = contByCens[names(fixedCuts)], sideByCens = sideByCens)
}

#' Apply double-entry mean/variance/threshold identification (post-supermodel)
#'
#' For every DE pair in \code{contByCens}: release binary \code{Vtot==1} (continuous
#' variance must not be forced to 1), and equate free means cont=cens.
#' For names in \code{fixedCuts}, fix the twin-shared threshold at the known cut;
#' other DE pairs keep a free threshold (cut estimated in data units).
#'
#' @param model Twin ACE model with \code{top$deviations_for_thresh} and \code{top$expMean}.
#' @param fixedCuts named numeric cuts (may be empty \code{numeric(0)}).
#' @param contByCens named character, cens base -> cont base (all DE pairs).
#' @param selDVs base names per individual (Cholesky / \code{Vtot} row order).
#' @param sep twin separator.
#' @param nSib number of sibs.
#' @param equateMeansWithCont free and label-equate means for pairs in \code{fixedCuts}.
#' @param freeVariance drop DE cens traits from \code{constrain_Bin_var_to_1}.
#' @param equateMeansForAllPairs if TRUE, mean-equate every pair in \code{contByCens} (not only fixed cuts).
#' @param freeTauStarts optional named numeric starts for free thresholds (data units); default continuous mean.
#' @return modified model.
#' @family xmu internal not for end user
xmu_de_apply_censor_thresholds <- function(model, fixedCuts, contByCens, selDVs, sep, nSib = 2, equateMeansWithCont = TRUE, freeVariance = TRUE, equateMeansForAllPairs = TRUE, freeTauStarts = NULL) {
	dev = model$top$deviations_for_thresh
	if (is.null(dev)) {
		stop("Polite note: no deviations_for_thresh; cannot set double-entry thresholds.")
	}
	if ((equateMeansWithCont || equateMeansForAllPairs) && is.null(model$top$expMean)) {
		stop("Polite note: top$expMean missing; cannot equate cont/cens means (covariates not supported with DE ID fixes in this version).")
	}
	if (is.null(fixedCuts)) {
		fixedCuts = numeric(0)
	}

	vtotIdxToRelease = integer(0)
	pairsToMeanEquate = if (isTRUE(equateMeansForAllPairs)) names(contByCens) else names(fixedCuts)

	# 1) Thresholds: fix at known cut(s), or set free-tau start(s) in data units (not 0.1)
	#    Handles both 1-sided (2-level) and 2-sided (3-level) _cens columns.
	for (censBase in names(contByCens)) {
		dev = model$top$deviations_for_thresh
		devCols = colnames(dev$labels)
		matchCols = devCols[devCols == censBase | startsWith(devCols, paste0(censBase, sep)) | grepl(paste0("^", censBase, "[0-9]+$"), devCols)]
		if (length(matchCols) < 1) {
			stop("Polite note: could not find threshold columns for \"", censBase, "\" in deviations_for_thresh.")
		}
		# Determine threshold count from observed factor levels (fallback to non-NA label rows)
		nThreshPair = NA_integer_
		for (grpName in c("MZ", "DZ")) {
			if (!is.null(model[[grpName]]) && !is.null(model[[grpName]]$data) && !is.null(model[[grpName]]$data$observed)) {
				obsDf = model[[grpName]]$data$observed
				if (matchCols[1L] %in% colnames(obsDf) && is.factor(obsDf[[matchCols[1L]]])) {
					nThreshPair = as.integer(nlevels(obsDf[[matchCols[1L]]]) - 1L)
					break
				}
			}
		}
		if (is.na(nThreshPair) || nThreshPair < 1L) {
			nThreshPair = as.integer(sum(!is.na(dev$labels[, matchCols[1L]])))
		}
		if (!(nThreshPair %in% c(1L, 2L))) {
			stop("Polite note: double-entry column '", censBase, "' must have 2 or 3 ordered levels (got ", nThreshPair + 1L, ").")
		}
		if (nThreshPair > nrow(dev$values)) {
			stop("Polite note: deviations_for_thresh has fewer rows than needed for '", censBase, "'.")
		}
		labs1 = unique(na.omit(as.character(dev$labels[1L, matchCols])))
		if (length(labs1) != 1L) {
			stop("Polite note: expected one twin-equated threshold label for ", censBase, "; got: ", paste(labs1, collapse = ", "))
		}
		if (censBase %in% names(fixedCuts)) {
			cutVec = as.numeric(fixedCuts[[censBase]])
			if (length(cutVec) != nThreshPair || any(!is.finite(cutVec))) {
				stop("Polite note: fixed cut count for '", censBase, "' (", length(cutVec), ") does not match its threshold count (", nThreshPair, ").")
			}
			if (nThreshPair == 1L) {
				dev$free[1L, matchCols] = FALSE
				dev$values[1L, matchCols] = cutVec[1L]
				dev$lbound[1L, matchCols] = NA_real_
				dev$ubound[1L, matchCols] = NA_real_
			} else {
				if (!(cutVec[1L] < cutVec[2L])) {
					stop("Polite note: two-sided fixed cuts for '", censBase, "' must satisfy lower < upper.")
				}
				dev$free[1L, matchCols] = FALSE
				dev$values[1L, matchCols] = cutVec[1L]
				dev$lbound[1L, matchCols] = NA_real_
				dev$ubound[1L, matchCols] = NA_real_
				dev$free[2L, matchCols] = FALSE
				dev$values[2L, matchCols] = cutVec[2L] - cutVec[1L]
				dev$lbound[2L, matchCols] = NA_real_
				dev$ubound[2L, matchCols] = NA_real_
			}
			model$top$deviations_for_thresh = dev
		} else {
			# Free threshold(s) in data units: start at prep cut(s) if known, else continuous partner data scale
			contBase = contByCens[[censBase]]
			contMean = NA_real_
			em = model$top$expMean
			meanCols = colnames(em$values)
			for (s in 1:nSib) {
				contCol = paste0(contBase, sep, s)
				if (!(contCol %in% meanCols)) contCol = paste0(contBase, s)
				if (contCol %in% meanCols) {
					contMean = as.numeric(em$values[1L, contCol])
					break
				}
			}
			if (!is.finite(contMean)) contMean = 0

			if (nThreshPair == 1L) {
				startTau = NA_real_
				if (!is.null(freeTauStarts) && (censBase %in% names(freeTauStarts))) {
					sVec = as.numeric(freeTauStarts[[censBase]])
					if (length(sVec) >= 1L && is.finite(sVec[1L])) {
						startTau = sVec[1L]
					}
				}
				if (!is.finite(startTau)) startTau = contMean
				dev$free[1L, matchCols] = TRUE
				dev$values[1L, matchCols] = startTau
				dev$lbound[1L, matchCols] = NA_real_
				dev$ubound[1L, matchCols] = NA_real_
			} else {
				startL = NA_real_
				startU = NA_real_
				if (!is.null(freeTauStarts) && (censBase %in% names(freeTauStarts))) {
					sVec = as.numeric(freeTauStarts[[censBase]])
					if (length(sVec) == 2L && all(is.finite(sVec)) && sVec[1L] < sVec[2L]) {
						startL = sVec[1L]
						startU = sVec[2L]
					}
				}
				if (!is.finite(startL) || !is.finite(startU)) {
					contVals = numeric(0)
					for (grpName in c("MZ", "DZ")) {
						if (!is.null(model[[grpName]]) && !is.null(model[[grpName]]$data) && !is.null(model[[grpName]]$data$observed)) {
							obsDf = model[[grpName]]$data$observed
							for (s in 1:nSib) {
								cCol = paste0(contBase, sep, s)
								if (!(cCol %in% colnames(obsDf))) cCol = paste0(contBase, s)
								if (cCol %in% colnames(obsDf)) {
									vObs = as.numeric(obsDf[[cCol]])
									contVals = c(contVals, vObs[is.finite(vObs)])
								}
							}
						}
					}
					if (length(contVals) >= 2L && min(contVals) < max(contVals)) {
						startL = min(contVals)
						startU = max(contVals)
					} else {
						startL = contMean - 1
						startU = contMean + 1
					}
				}
				# Ensure row 2 has a twin-equated label and override Mehta's fixed free[1:2] = FALSE
				labs2 = unique(na.omit(as.character(dev$labels[2L, matchCols])))
				if (length(labs2) != 1L) {
					dev$labels[2L, matchCols] = paste0(censBase, "_thresh2")
				}
				dev$free[1L, matchCols] = TRUE
				dev$values[1L, matchCols] = startL
				dev$lbound[1L, matchCols] = NA_real_
				dev$ubound[1L, matchCols] = NA_real_
				dev$free[2L, matchCols] = TRUE
				dev$values[2L, matchCols] = max(startU - startL, 0.1)
				dev$lbound[2L, matchCols] = 1e-4
				dev$ubound[2L, matchCols] = NA_real_
			}
			model$top$deviations_for_thresh = dev
		}
	}

	# 2) Release V=1 and mean-equate for every DE pair (variance of weight/height is not 1)
	for (censBase in names(contByCens)) {
		idx = match(censBase, selDVs)
		if (is.na(idx)) {
			stop("Polite note: censored base \"", censBase, "\" not found in selDVs.")
		}
		vtotIdxToRelease = c(vtotIdxToRelease, as.integer(idx))

		if (censBase %in% pairsToMeanEquate) {
			contBase = contByCens[[censBase]]
			if (is.null(contBase) || !nzchar(contBase)) {
				stop("Polite note: missing continuous partner base for ", censBase)
			}
			em = model$top$expMean
			meanCols = colnames(em$labels)
			for (s in 1:nSib) {
				censCol = paste0(censBase, sep, s)
				contCol = paste0(contBase, sep, s)
				if (!(censCol %in% meanCols)) {
					censCol = paste0(censBase, s)
					contCol = paste0(contBase, s)
				}
				if (!(censCol %in% meanCols) || !(contCol %in% meanCols)) {
					stop("Polite note: could not find expMean columns for ", censBase, " / ", contBase, " twin ", s)
				}
				contLab = em$labels[1, contCol]
				contVal = em$values[1, contCol]
				em$free[1, censCol] = TRUE
				em$labels[1, censCol] = contLab
				em$values[1, censCol] = contVal
			}
			model$top$expMean = em
		}
	}

	if (isTRUE(freeVariance) && length(vtotIdxToRelease) > 0) {
		model = xmu_de_release_binary_v1(model, vtotIndices = unique(vtotIdxToRelease))
	}
	return(model)
}

#' Drop selected traits from binary Vtot==1 constraint (DE known-cut ID)
#'
#' Post-hoc edit of supermodel \code{binLabels} / \code{constrain_Bin_var_to_1} only.
#' Does not change \code{xmuTwinSuper_SomeBinary}.
#'
#' @param model Twin model with \code{top$binLabels} (optional if already absent).
#' @param vtotIndices Integer diagonal indices into \code{Vtot} to stop constraining at 1.
#' @return modified model.
#' @family xmu internal not for end user
xmu_de_release_binary_v1 <- function(model, vtotIndices) {
	if (length(vtotIndices) < 1) {
		return(model)
	}
	bl = model$top$binLabels
	if (is.null(bl)) {
		return(model)
	}
	oldLabs = as.character(bl$labels[, 1])
	releaseSet = paste0("Vtot[", vtotIndices, ",", vtotIndices, "]")
	keep = !(oldLabs %in% releaseSet)
	nKeep = sum(keep)

	# Remove old constraint and unit/bin label matrices, then rebuild if needed
	top = model$top
	top = mxModel(top, remove = TRUE, "constrain_Bin_var_to_1")
	top = mxModel(top, remove = TRUE, "binLabels")
	top = mxModel(top, remove = TRUE, "Unit_nBinx1")

	if (nKeep > 0) {
		newLabs = oldLabs[keep]
		top = mxModel(top,
			umxMatrix("binLabels", "Full", nrow = nKeep, ncol = 1, labels = newLabs),
			umxMatrix("Unit_nBinx1", "Unit", nrow = nKeep, ncol = 1),
			mxConstraint(name = "constrain_Bin_var_to_1", binLabels == Unit_nBinx1)
		)
	}
	model = mxModel(model, top)
	return(model)
}

#' Plot a double-entry censored twin model (umxACE_DE)
#'
#' `umxPlotACE_DE` renders a GraphViz diagram for a [umxACE_DE()] model.
#' It automatically filters out the redundant continuous partner (`_cont`) of each double-entry pair,
#' plotting only the censored trait (`_cens`) and any unpaired continuous variables.
#'
#' @param x An [OpenMx::mxModel()] of class `MxModelACE_DE` to plot.
#' @param file The name of the dot file to write: NA = none; "name" = use the name of the model.
#' @param digits How many decimals to include in path loadings (default is 2).
#' @param means Whether to show means paths (default is FALSE).
#' @param std Whether to standardize the model (default is TRUE).
#' @param strip_zero Whether to strip the leading "0" and decimal point from parameter estimates (default = TRUE).
#' @param showFixed Whether to draw fixed parameters (default = FALSE).
#' @param format Output format: "current" (default), "graphviz", "DiagrammeR", or "graffle".
#' @param ... Additional (optional) parameters passed to `xmu_dot_maker()`.
#' @return - optionally returns the dot code string.
#' @export
#' @family Plotting functions
#' @seealso - [plot()], [umxSummary()], [umxACE_DE()]
#' @references <https://github.com/tbates/umx>
umxPlotACE_DE <- function(x = NA, file = "name", digits = 2, means = FALSE, std = TRUE, strip_zero = TRUE, showFixed = FALSE, format = c("current", "graphviz", "DiagrammeR", "graffle"), ...) {
	format = match.arg(format)
	model = x
	if(std){ model = xmu_standardize_ACE(model) }

	selDVs = dimnames(model$MZ$data$observed)[[2]]
	nVar   = dim(model$top$a$values)[[1]]
	allDVs = sub("(_T)?[0-9]$", "", selDVs[1:(nVar)])

	# Rows: drop _cont (plot cens + pure continuous). Cols: factor columns = pure + _cont (not cens phantoms).
	contIdx = grep("_cont$", allDVs)
	censIdx = grep("_cens$", allDVs)
	pureIdx = setdiff(1:nVar, c(contIdx, censIdx))
	keepIdx = sort(c(pureIdx, censIdx))
	keepColIdx = sort(c(pureIdx, contIdx))
	if (length(keepIdx) < 1) {
		keepIdx = 1:nVar
		keepColIdx = 1:nVar
	}
	if (length(keepColIdx) != length(keepIdx)) {
		# Fallback: square on keepIdx if counts mismatch
		keepColIdx = keepIdx
	}
	keepDVs = allDVs[keepIdx]
	nKeep = length(keepIdx)

	aMat = umxMatrix("a", type = "Lower", nrow = nKeep, ncol = nKeep,
		free   = model$top$a$free[keepIdx, keepColIdx, drop = FALSE],
		values = model$top$a$values[keepIdx, keepColIdx, drop = FALSE],
		labels = model$top$a$labels[keepIdx, keepColIdx, drop = FALSE]
	)
	cMat = umxMatrix("c", type = "Lower", nrow = nKeep, ncol = nKeep,
		free   = model$top$c$free[keepIdx, keepColIdx, drop = FALSE],
		values = model$top$c$values[keepIdx, keepColIdx, drop = FALSE],
		labels = model$top$c$labels[keepIdx, keepColIdx, drop = FALSE]
	)
	eMat = umxMatrix("e", type = "Lower", nrow = nKeep, ncol = nKeep,
		free   = model$top$e$free[keepIdx, keepColIdx, drop = FALSE],
		values = model$top$e$values[keepIdx, keepColIdx, drop = FALSE],
		labels = model$top$e$labels[keepIdx, keepColIdx, drop = FALSE]
	)

	out = list(str = "", latents = c(), manifests = c())

	out = xmu_dot_mat2dot(aMat, cells = "lower_inc", from = "cols", toLabel = keepDVs, fromType = "latent", toType = "manifest", arrows = "forward", showFixed = showFixed, p = out)
	out = xmu_dot_mat2dot(cMat, cells = "lower_inc", from = "cols", toLabel = keepDVs, fromType = "latent", toType = "manifest", arrows = "forward", showFixed = showFixed, p = out)
	out = xmu_dot_mat2dot(eMat, cells = "lower_inc", from = "cols", toLabel = keepDVs, fromType = "latent", toType = "manifest", arrows = "forward", showFixed = showFixed, p = out)

	if(means){
		if(!is.null(model$top$intercept)){
			interceptMat = umxMatrix("intercept", type = "Full", nrow = 1, ncol = nKeep,
				free   = model$top$intercept$free[1, keepIdx, drop = FALSE],
				values = model$top$intercept$values[1, keepIdx, drop = FALSE],
				labels = model$top$intercept$labels[1, keepIdx, drop = FALSE]
			)
			out = xmu_dot_mat2dot(interceptMat, cells = "left", toLabel = keepDVs, from = "rows", fromLabel = "one", fromType = "latent", toType = "manifest", showFixed = showFixed, p = out)
		}
	}


	preOut  = xmu_dot_define_shapes(latents = out$latents, manifests = out$manifests)
	same    = xmu_dot_rank(out$manifests, ".", rank = "same")
	top     = xmu_dot_rank(out$latents, "^a", rank = "min")
	bottom  = xmu_dot_rank(out$latents, "^[ce]", rank = "max")

	label   = model$name
	splines = "FALSE"
	digraph = paste0(
		"digraph G {\n\t",
		'label="', label, '";\n\t',
		"splines = \"", splines, "\";\n",
		preOut, out$str, same, top, bottom, "\n}"
	)

	if(format != "current"){
		tmp = umx_set_plot_format(silent=TRUE)
		umx_set_plot_format(format)
		on.exit(umx_set_plot_format(tmp), add = TRUE)
		res = withVisible(xmu_dot_maker(model, file, digraph, strip_zero = strip_zero))
		umx_set_plot_format(tmp)
		if(res$visible) res$value else invisible(res$value)
	}else{
		res = withVisible(xmu_dot_maker(model, file, digraph, strip_zero = strip_zero))
		if(res$visible) res$value else invisible(res$value)
	}
}

#' @rdname umxPlotACE_DE
#' @export
plot.MxModelACE_DE <- umxPlotACE_DE

#' Draw a graphical figure for a double-entry Common Pathway model
#'
#' Plot a double-entry Common Pathway model ([umxCP_DE()]) as a path diagram.
#' Redundant `_cont` rows and fixed-zero phantom factor columns are omitted;
#' each censored trait appears once, under its `_cens` name.
#'
#' Options include digits (rounding), showing means or not, standardization, and which output format is desired.
#'
#' @param x A fitted [umxCP_DE()] model to plot.
#' @param means Whether to show means (default = FALSE).
#' @param std Whether to standardize the model (default = TRUE).
#' @param digits How many decimals to print (default = 2).
#' @param showFixed Whether to draw fixed parameters (default = TRUE).
#' @param file The name of the dot file to write (default = "name").
#' @param format Output format: "current" (default), "graphviz", "DiagrammeR", or "graffle".
#' @param SEstyle Deprecated: use `uncertainty = "SE"` instead.
#' @param strip_zero Whether to strip the leading "0" and decimal point from parameter estimates (default = TRUE).
#' @param showCIs Whether to show confidence intervals (default = TRUE).
#' @param uncertainty What uncertainty to show: "none" (default), "SE", or "CI".
#' @param ... Additional (optional) parameters passed to `xmu_dot_maker()`.
#' @return - optionally returns the dot code string.
#' @export
#' @family Plotting functions
#' @seealso - [plot()], [umxSummary()], [umxCP_DE()]
#' @references <https://github.com/tbates/umx>
umxPlotCP_DE <- function(x = NA, means = FALSE, std = TRUE, digits = 2, showFixed = TRUE, file = "name", format = c("current", "graphviz", "DiagrammeR", "graffle"), SEstyle = FALSE, strip_zero = TRUE, showCIs = TRUE, uncertainty = c("none", "SE", "CI"), ...) {
	format = match.arg(format)
	model  = x # just to emphasise that x has to be a model
	umx_check_model(model, "MxModelCP_DE", callingFn = "umxPlotCP_DE")

	# Handle deprecated SEstyle parameter and map it to uncertainty
	if(missing(uncertainty)){
		if(!missing(SEstyle) && !identical(SEstyle, FALSE)){
			message("Polite note: SEstyle is deprecated. Please use uncertainty = \"SE\" instead.")
			uncertainty = "SE"
		} else {
			uncertainty = "none"
		}
	} else {
		uncertainty = match.arg(uncertainty)
	}

	# Gate stored-interval lookup on std (as umxPlotACE does): standardized intervals
	# must never be pasted onto an unstandardized diagram. Unstandardized diagrams stay bare.
	if(!isTRUE(std)){
		showCIs = FALSE
	}

	if(std){ model = xmu_standardize_CP(model) }

	# SEstyle (deprecated) is consumed above; from here SEstyle is the render flag for xmu_dot_mat2dot.
	if(uncertainty == "SE" && isTRUE(std)){
		# SEs come only from the fresh table: never derive them from stored rows.
		# Fresh comes from x (as in umxSummaryCP), so plot and summary show the same values.
		# Unstandardized diagrams stay bare: fresh intervals are standardized.
		SEstyle = TRUE
		twinInfo = xmu_twin_intervals(x, what = "SE", callingFn = "umxPlotCP_DE")
		if(is.null(twinInfo$fresh)){
			showCIs = FALSE
		} else {
			tmpOut = model@output
			tmpOut$confidenceIntervals = twinInfo$fresh
			model@output = tmpOut
		}
	} else if(uncertainty == "CI" && isTRUE(showCIs)){
		# CI shows whatever is stored (rendered by the path below); tip when nothing is stored.
		twinInfo = xmu_twin_intervals(x, what = "CI", callingFn = "umxPlotCP_DE")
		if(is.null(twinInfo$cis)){
			showCIs = FALSE
		}
	}

	nFac   = dim(model$top$a_cp$labels)[[1]]
	nVar   = dim(model$top$as$values)[[1]]
	selDVs = dimnames(model$MZ$data$observed)[[2]]
	allDVs = sub("(_T)?[0-9]$", "", selDVs[1:(nVar)]) # trim "_Tn" from end

	# Rows: drop _cont (plot cens + pure continuous). Cols: factor columns = pure + _cont (not cens phantoms).
	contIdx = grep("_cont$", allDVs)
	censIdx = grep("_cens$", allDVs)
	pureIdx = setdiff(1:nVar, c(contIdx, censIdx))
	keepIdx = sort(c(pureIdx, censIdx))
	keepColIdx = sort(c(pureIdx, contIdx))
	if (length(keepIdx) < 1) {
		keepIdx = 1:nVar
		keepColIdx = 1:nVar
	}
	if (length(keepColIdx) != length(keepIdx)) {
		# Fallback: square on keepIdx if counts mismatch
		keepColIdx = keepIdx
	}
	keepDVs = allDVs[keepIdx]
	nKeep = length(keepIdx)

	cpLoad = umxMatrix("cp_loadings", type = "Full", nrow = nKeep, ncol = nFac,
		free   = model$top$cp_loadings$free[keepIdx, , drop = FALSE],
		values = model$top$cp_loadings$values[keepIdx, , drop = FALSE],
		labels = model$top$cp_loadings$labels[keepIdx, , drop = FALSE]
	)
	asMat = umxMatrix("as", type = "Lower", nrow = nKeep, ncol = nKeep,
		free   = model$top$as$free[keepIdx, keepColIdx, drop = FALSE],
		values = model$top$as$values[keepIdx, keepColIdx, drop = FALSE],
		labels = model$top$as$labels[keepIdx, keepColIdx, drop = FALSE]
	)
	csMat = umxMatrix("cs", type = "Lower", nrow = nKeep, ncol = nKeep,
		free   = model$top$cs$free[keepIdx, keepColIdx, drop = FALSE],
		values = model$top$cs$values[keepIdx, keepColIdx, drop = FALSE],
		labels = model$top$cs$labels[keepIdx, keepColIdx, drop = FALSE]
	)
	esMat = umxMatrix("es", type = "Lower", nrow = nKeep, ncol = nKeep,
		free   = model$top$es$free[keepIdx, keepColIdx, drop = FALSE],
		values = model$top$es$values[keepIdx, keepColIdx, drop = FALSE],
		labels = model$top$es$labels[keepIdx, keepColIdx, drop = FALSE]
	)

	out = list(str = "", latents = c(), manifests = c())
	out = xmu_dot_mat2dot(model$top$a_cp, cells = "diag", from = "rows", toLabel = "common", fromType = "latent", showFixed = showFixed, p = out, model = model, SEstyle = SEstyle, digits = digits, showCIs = showCIs)
	out = xmu_dot_mat2dot(model$top$c_cp, cells = "diag", from = "rows", toLabel = "common", fromType = "latent", showFixed = showFixed, p = out, model = model, SEstyle = SEstyle, digits = digits, showCIs = showCIs)
	out = xmu_dot_mat2dot(model$top$e_cp, cells = "diag", from = "rows", toLabel = "common", fromType = "latent", showFixed = showFixed, p = out, model = model, SEstyle = SEstyle, digits = digits, showCIs = showCIs)

	# 2. Factor correlations on the lower
	# from = "<name><rowNum>"; target = "<name><colNum>"
	out = xmu_dot_mat2dot(model$top$a_cp, cells = "lower", from = "cols", arrows = "both", showFixed = showFixed, p = out, model = model, SEstyle = SEstyle, digits = digits, showCIs = showCIs)
	out = xmu_dot_mat2dot(model$top$c_cp, cells = "lower", from = "cols", arrows = "both", showFixed = showFixed, p = out, model = model, SEstyle = SEstyle, digits = digits, showCIs = showCIs)
	out = xmu_dot_mat2dot(model$top$e_cp, cells = "lower", from = "cols", arrows = "both", showFixed = showFixed, p = out, model = model, SEstyle = SEstyle, digits = digits, showCIs = showCIs)

	# Process "cp_loadings" nManifests * nFactors matrix: latents into common paths.
	out = xmu_dot_mat2dot(cpLoad, cells= "any", toLabel= keepDVs, from= "cols", fromLabel= "common", fromType= "latent", showFixed = showFixed, p= out, model = model, SEstyle = SEstyle, digits = digits, showCIs = showCIs)

	# Process "as" matrix
	out = xmu_dot_mat2dot(asMat, cells = "any", toLabel = keepDVs, from = "rows", fromType = "latent", showFixed = showFixed, p = out, model = model, SEstyle = SEstyle, digits = digits, showCIs = showCIs)
	out = xmu_dot_mat2dot(csMat, cells = "any", toLabel = keepDVs, from = "rows", fromType = "latent", showFixed = showFixed, p = out, model = model, SEstyle = SEstyle, digits = digits, showCIs = showCIs)
	out = xmu_dot_mat2dot(esMat, cells = "any", toLabel = keepDVs, from = "rows", fromType = "latent", showFixed = showFixed, p = out, model = model, SEstyle = SEstyle, digits = digits, showCIs = showCIs)

	# Process "expMean" 1 * nVar matrix
	if(means){
		if(!is.null(model$top$expMean)){
			meanMat = umxMatrix("expMean", type = "Full", nrow = 1, ncol = nKeep,
				free   = model$top$expMean$free[1, keepIdx, drop = FALSE],
				values = model$top$expMean$values[1, keepIdx, drop = FALSE],
				labels = model$top$expMean$labels[1, keepIdx, drop = FALSE]
			)
			out = xmu_dot_mat2dot(meanMat, cells = "left", toLabel = keepDVs, from = "rows", fromLabel = "one", fromType = "latent", showFixed = showFixed, p = out, model = model, SEstyle = SEstyle, digits = digits, showCIs = showCIs)
		}
	}
	preOut  = xmu_dot_define_shapes(latents = out$latents, manifests = keepDVs[1:nKeep])
	top     = xmu_dot_rank(out$latents, "^[ace]_cp", "min")
	bottom  = xmu_dot_rank(out$latents, "^[ace]s[0-9]+$", "max")

	label = model$name
	splines = "FALSE"
	digraph = paste0(
		"digraph G {\n\t",
		'label="', label, '";\n\t',
		"splines = \"", splines, "\";\n",
		preOut,
		top, bottom,
		out$str, "\n}"
	)

	if(format != "current"){
		tmp = umx_set_plot_format(silent=TRUE)
		umx_set_plot_format(format)
		on.exit(umx_set_plot_format(tmp), add = TRUE)
		res = withVisible(xmu_dot_maker(model, file, digraph, strip_zero = strip_zero))
		umx_set_plot_format(tmp)
		if(res$visible) res$value else invisible(res$value)
	}else{
		res = withVisible(xmu_dot_maker(model, file, digraph, strip_zero = strip_zero))
		if(res$visible) res$value else invisible(res$value)
	}
}

#' @rdname umxPlotCP_DE
#' @export
plot.MxModelCP_DE <- umxPlotCP_DE


#' Draw a graphical figure for a double-entry Independent Pathway model
#'
#' Plot a double-entry Independent Pathway model ([umxIP_DE()]) as a path diagram.
#' Redundant `_cont` rows and fixed-zero phantom factor columns are omitted;
#' each censored trait appears once, under its `_cens` name.
#'
#' Options include digits (rounding), showing means or not, standardization, and which output format is desired.
#'
#' @param x A fitted [umxIP_DE()] model to plot.
#' @param file The name of the dot file to write (default = "name").
#' @param digits How many decimals to print (default = 2).
#' @param means Whether to show means (default = FALSE).
#' @param std Whether to standardize the model (default = TRUE).
#' @param showFixed Whether to draw fixed parameters (default = TRUE).
#' @param format Output format: "current" (default), "graphviz", "DiagrammeR", or "graffle".
#' @param SEstyle Deprecated: use `uncertainty = "SE"` instead.
#' @param strip_zero Whether to strip the leading "0" and decimal point from parameter estimates (default = TRUE).
#' @param showCIs Whether to show confidence intervals (default = TRUE).
#' @param uncertainty What uncertainty to show: "none" (default), "SE", or "CI".
#' @param ... Additional (optional) parameters passed to `xmu_dot_maker()`.
#' @return - optionally returns the dot code string.
#' @export
#' @family Plotting functions
#' @seealso - [plot()], [umxSummary()], [umxIP_DE()]
#' @references <https://github.com/tbates/umx>
umxPlotIP_DE <- function(x = NA, file = "name", digits = 2, means = FALSE, std = TRUE, showFixed = TRUE, format = c("current", "graphviz", "DiagrammeR", "graffle"), SEstyle = FALSE, strip_zero = TRUE, showCIs = TRUE, uncertainty = c("none", "SE", "CI"), ...) {
	format = match.arg(format)
	model = x # Just to emphasize that x has to be a model
	umx_check_model(model, "MxModelIP_DE", callingFn = "umxPlotIP_DE")

	# Handle deprecated SEstyle parameter and map it to uncertainty
	if(missing(uncertainty)){
		if(!missing(SEstyle) && !identical(SEstyle, FALSE)){
			message("Polite note: SEstyle is deprecated. Please use uncertainty = \"SE\" instead.")
			uncertainty = "SE"
		} else {
			uncertainty = "none"
		}
	} else {
		uncertainty = match.arg(uncertainty)
	}

	# Gate stored-interval lookup on std (as umxPlotACE does): standardized intervals
	# must never be pasted onto an unstandardized diagram. Unstandardized diagrams stay bare.
	if(!isTRUE(std)){
		showCIs = FALSE
	}

	if(std){
		model = xmu_standardize_IP(model)
	}

	# SEstyle (deprecated) is consumed above; from here SEstyle is the render flag for xmu_dot_mat2dot.
	if(uncertainty == "SE" && isTRUE(std)){
		# SEs come only from the fresh table: never derive them from stored rows.
		# Fresh comes from x (as in umxSummaryIP), so plot and summary show the same values.
		# Unstandardized diagrams stay bare: fresh intervals are standardized.
		SEstyle = TRUE
		twinInfo = xmu_twin_intervals(x, what = "SE", callingFn = "umxPlotIP_DE")
		if(is.null(twinInfo$fresh)){
			showCIs = FALSE
		} else {
			tmpOut = model@output
			tmpOut$confidenceIntervals = twinInfo$fresh
			model@output = tmpOut
		}
	} else if(uncertainty == "CI" && isTRUE(showCIs)){
		# CI shows whatever is stored (rendered by the path below); tip when nothing is stored.
		twinInfo = xmu_twin_intervals(x, what = "CI", callingFn = "umxPlotIP_DE")
		if(is.null(twinInfo$cis)){
			showCIs = FALSE
		}
	}

	# 1. get vars from rows of as matrix
	nVar   = dim(model$top$as$values)[[1]]
	selDVs = dimnames(model$MZ$data$observed)[[2]]
	allDVs = sub("(_T)?[0-9]$", "", selDVs[1:(nVar)]) # trim "_Tn" from end

	# Rows: drop _cont (plot cens + pure continuous). Cols: factor columns = pure + _cont (not cens phantoms).
	contIdx = grep("_cont$", allDVs)
	censIdx = grep("_cens$", allDVs)
	pureIdx = setdiff(1:nVar, c(contIdx, censIdx))
	keepIdx = sort(c(pureIdx, censIdx))
	keepColIdx = sort(c(pureIdx, contIdx))
	if (length(keepIdx) < 1) {
		keepIdx = 1:nVar
		keepColIdx = 1:nVar
	}
	if (length(keepColIdx) != length(keepIdx)) {
		# Fallback: square on keepIdx if counts mismatch
		keepColIdx = keepIdx
	}
	keepDVs = allDVs[keepIdx]
	nKeep = length(keepIdx)

	out = list(str = "", latents = c(), manifests = c())

	# 1. Collect ai (the independent latent factors)
	for (matName in c("ai", "ci", "ei")) {
		nf = dim(model$top[[matName]]$values)[[2]]
		sub = umxMatrix(matName, type = "Full", nrow = nKeep, ncol = nf,
			free   = model$top[[matName]]$free[keepIdx, , drop = FALSE],
			values = model$top[[matName]]$values[keepIdx, , drop = FALSE],
			labels = model$top[[matName]]$labels[keepIdx, , drop = FALSE]
		)
		out = xmu_dot_mat2dot(sub, cells = "any", toLabel = keepDVs, from = "cols", fromType = "latent", showFixed = showFixed, p = out, model = model, SEstyle = SEstyle, digits = digits, showCIs = showCIs)
	}

	# 2 collect as (the specific latent factors)
	for (matName in c("as", "cs", "es")) {
		sub = umxMatrix(matName, type = "Lower", nrow = nKeep, ncol = nKeep,
			free   = model$top[[matName]]$free[keepIdx, keepColIdx, drop = FALSE],
			values = model$top[[matName]]$values[keepIdx, keepColIdx, drop = FALSE],
			labels = model$top[[matName]]$labels[keepIdx, keepColIdx, drop = FALSE]
		)
		out = xmu_dot_mat2dot(sub, cells = "diag", toLabel = keepDVs, from = "rows", fromType = "latent", showFixed = showFixed, p = out, model = model, SEstyle = SEstyle, digits = digits, showCIs = showCIs)
	}

	# Process "expMean" 1 * nVar matrix e.g. "expMean_gff_T1"
	if(means){
		if(!is.null(model$top$expMean)){
			meanMat = umxMatrix("expMean", type = "Full", nrow = 1, ncol = nKeep,
				free   = model$top$expMean$free[1, keepIdx, drop = FALSE],
				values = model$top$expMean$values[1, keepIdx, drop = FALSE],
				labels = model$top$expMean$labels[1, keepIdx, drop = FALSE]
			)
			out = xmu_dot_mat2dot(meanMat, cells = "left", toLabel = keepDVs, from = "rows", fromLabel = "one", fromType = "latent", showFixed = showFixed, p = out, model = model, SEstyle = SEstyle, digits = digits, showCIs = showCIs)
		}
	}

	preOut  = xmu_dot_define_shapes(latents = out$latents, manifests = keepDVs[1:nKeep])
	top     = xmu_dot_rank(out$latents, "^[ace]i", "min")
	bottom  = xmu_dot_rank(out$latents, "^[ace]s", "max")

	label = model$name
	splines = "FALSE"

	digraph = paste0(
		"digraph G {\n\t",
		'label="', label, '";\n\t',
		"splines = \"", splines, "\";\n",
		preOut,
		top,
		bottom,
		out$str, "\n}"
	)

	if(format != "current"){
		tmp = umx_set_plot_format(silent=TRUE)
		umx_set_plot_format(format)
		on.exit(umx_set_plot_format(tmp), add = TRUE)
		res = withVisible(xmu_dot_maker(model, file, digraph, strip_zero = strip_zero))
		umx_set_plot_format(tmp)
		if(res$visible) res$value else invisible(res$value)
	}else{
		res = withVisible(xmu_dot_maker(model, file, digraph, strip_zero = strip_zero))
		if(res$visible) res$value else invisible(res$value)
	}
}

#' @rdname umxPlotIP_DE
#' @export
plot.MxModelIP_DE <- umxPlotIP_DE



#' Present results of a double-entry twin ACE model (umxACE_DE)
#'
#' Summarize a double-entry censored twin ACE model as returned by [umxACE_DE()].
#' Automatically filters out redundant `_cont` rows and fixed-zero factor columns from parameter tables,
#' while displaying all means (`_cont` mean and `_cens` threshold).
#'
#' @param model A fitted [OpenMx::mxModel()] of class `MxModelACE_DE` to summarize.
#' @param digits How many decimals to print (default = 2).
#' @param comparison Optional comparison model (default = NULL).
#' @param std Whether to standardize parameter estimates (default = TRUE).
#' @param showRg Whether to show genetic correlations (default = FALSE).
#' @param CIs Whether to compute and report confidence intervals (default = TRUE).
#' @param report Format to report tables: "markdown" or "html" (default = "markdown").
#' @param file The name of the dot file to write (default = getOption("umx_auto_plot")).
#' @param returnStd Whether to return standardized model (default = FALSE).
#' @param extended Whether to print raw path estimates alongside standardized (default = FALSE).
#' @param zero.print Character to print for zeroes (default = ".").
#' @param ... Additional arguments.
#' @return - optionally returns parameter estimates table dataframe.
#' @export
#' @family Reporting functions
#' @seealso - [umxACE_DE()], [umxPlotACE_DE()], [umxSummary()]
#' @references <https://github.com/tbates/umx>
umxSummaryACE_DE <- function(model, digits = 2, comparison = NULL, std = TRUE, showRg = FALSE, CIs = TRUE, report = c("markdown", "html"), file = NA, returnStd = FALSE, extended = FALSE, zero.print = ".", ...) {
	report = match.arg(report)
	commaSep = paste0(umx_set_separator(silent=TRUE), " ")

	if(typeof(model) == "list"){ # call self recursively
		for(thisFit in model) {
			message("Output for Model: ", thisFit$name)
			umxSummaryACE_DE(thisFit, digits = digits, file = file, showRg = showRg, std = std, comparison = comparison, CIs = CIs, returnStd = returnStd, extended = extended, zero.print = zero.print, report = report)
		}
	} else {
		runOk = umx_has_been_run(model, stop = FALSE)
		m2ll = tryCatch(model$output$Minus2LogLikelihood, error = function(e) NA_real_)
		if (!runOk || is.null(m2ll) || length(m2ll) < 1 || !is.finite(m2ll[1])) {
			stop("Polite note: model has not been run successfully (no usable fit). Cannot summarize. Check optimizer errors / starting values.")
		}
		xmu_show_fit_or_comparison(model, comparison = comparison, digits = digits)
		selDVs = xmu_twin_get_var_names(model, trim= TRUE, twinOneOnly= TRUE)
		nVar   = length(selDVs)

		# Rows: drop _cont. Cols: pure continuous + _cont factor columns (not cens phantom cols).
		contIdx = grep("_cont$", selDVs)
		censIdx = grep("_cens$", selDVs)
		pureIdx = setdiff(1:nVar, c(contIdx, censIdx))
		keepIdx = sort(c(pureIdx, censIdx))
		keepColIdx = sort(c(pureIdx, contIdx))
		if (length(keepIdx) < 1) {
			keepIdx = 1:nVar
			keepColIdx = 1:nVar
		}
		if (length(keepColIdx) != length(keepIdx)) {
			keepColIdx = keepIdx
		}
		nKeep   = length(keepIdx)
		keepDVs = selDVs[keepIdx]

		a = mxEval(top.a, model) # Path coefficients
		c = mxEval(top.c, model)
		e = mxEval(top.e, model)
		A = mxEval(top.A, model) # Variances
		C = mxEval(top.C, model)
		E = mxEval(top.E, model)

		if(std){
			caption = paste0("Standardized parameter estimates from a ", nKeep, "-trait double-entry Cholesky ACE model. ")
			Vtot = A + C + E;            # Total variance
			I    = diag(nVar);           # nVar Identity matrix
			SD   = solve(sqrt(I * Vtot)) # Inverse of diagonal matrix of standard deviations

			a_std  = SD %*% a; # Standardized path coefficients
			c_std  = SD %*% c;
			e_std  = SD %*% e;
			aClean = a_std
			cClean = c_std
			eClean = e_std
		} else {
			caption = paste0("Raw parameter estimates from a ", nKeep, "-trait double-entry Cholesky ACE model. ")
			aClean = a
			cClean = c
			eClean = e
		}

		aClean[upper.tri(aClean)] = NA
		cClean[upper.tri(cClean)] = NA
		eClean[upper.tri(eClean)] = NA

		aSub = aClean[keepIdx, keepColIdx, drop = FALSE]
		cSub = cClean[keepIdx, keepColIdx, drop = FALSE]
		eSub = eClean[keepIdx, keepColIdx, drop = FALSE]

		Estimates = data.frame(cbind(aSub, cSub, eSub), row.names = keepDVs, stringsAsFactors = FALSE);

		if(model$top$dzCr$values == .25){
			colNames = c("a", "d", "e")
			caption = paste0(caption, "A: additive genetic; D: dominance effects; E: unique environment.")
		} else {
			colNames = c("a", "c", "e")
			caption = paste0(caption, "A: additive genetic; C: common environment; E: unique environment.")
		}
		names(Estimates) = paste0(rep(colNames, each = nKeep), rep(1:nKeep));
		umx_print(Estimates, digits = digits, caption = caption, report = report, zero.print = zero.print)
		deMeta = attr(model, "umxDE")
		if (isTRUE(deMeta$fixedCensorThresholds) && length(deMeta$fixedCuts) > 0) {
			parts = character(0)
			for (nm in names(deMeta$fixedCuts)) {
				contNm = deMeta$contByCens[[nm]]
				if (is.null(contNm)) contNm = sub("_cens$", "_cont", nm)
				parts = c(parts, paste0(nm, " @ ", xmu_de_format_cut(deMeta$fixedCuts[[nm]]), " (means equated to ", contNm, "; V free)"))
			}
			message("Double-entry thresholds fixed: ", paste(parts, collapse = "; "), ".")
		}
		# Means: omit _cens (equated to _cont); show pure continuous + _cont only
		meanVals = NULL
		meanCaption = NULL
		if (!is.null(model$top$intercept)) {
			meanVals = model$top$intercept$values
			meanCaption = "Means (intercept; _cens columns omitted -- equated to _cont)"
		} else if (!is.null(model$top$expMean)) {
			meanVals = model$top$expMean$values
			meanCaption = "Means (from model$top$expMean; _cens omitted -- equated to _cont)"
		}
		if (!is.null(meanVals)) {
			cn = colnames(meanVals)
			keepMean = !grepl("_cens", cn)
			if (any(keepMean)) {
				meanVals = meanVals[, keepMean, drop = FALSE]
				row.names(meanVals) = "intercept"
				umx_print(meanVals, digits = digits, caption = meanCaption, report = report, append = TRUE, sortableDF = TRUE)
			}
		}

		if(extended == TRUE) {
			aSubRaw = a[keepIdx, keepColIdx, drop = FALSE]
			cSubRaw = c[keepIdx, keepColIdx, drop = FALSE]
			eSubRaw = e[keepIdx, keepColIdx, drop = FALSE]
			aSubRaw[upper.tri(aSubRaw)] = NA
			cSubRaw[upper.tri(cSubRaw)] = NA
			eSubRaw[upper.tri(eSubRaw)] = NA
			unStandardizedEstimates = data.frame(cbind(aSubRaw, cSubRaw, eSubRaw), row.names = keepDVs);
			names(unStandardizedEstimates) = paste0(rep(colNames, each = nKeep), rep(1:nKeep));
			umx_print(unStandardizedEstimates, caption = "Unstandardized Cholesky ACE model path coefficients", digits = digits, zero.print = zero.print)
		}

		hasCIs = umx_has_CIs(model)
		if(hasCIs & CIs) {
			message("Creating CI-based report!")
			CIlist = data.frame(model$output$confidenceIntervals)
			CIlist = CIlist[(CIlist$lbound != 0 & CIlist$ubound != 0),]
			CIlist = CIlist[!grepl("^NA", row.names(CIlist)), ]
			CIlist$fullName = row.names(CIlist)

			rows = dim(model$top$matrices$a$labels)[1]
			cols = dim(model$top$matrices$a$labels)[2]
			a_CI = c_CI = e_CI = matrix(NA, rows, cols)

			labelList = imxGenerateLabels(model)
			rowCount  = dim(CIlist)[1]
			for(n in 1:rowCount) {
				thisName = row.names(CIlist)[n]
				if(!umx_has_square_brackets(thisName)) {
					nameParts = labelList[which(row.names(labelList) == thisName),]
					CIlist$fullName[n] = paste(nameParts$model, ".", nameParts$matrix, "[", nameParts$row, ",", nameParts$col, "]", sep = "")
				}
				fullName = CIlist$fullName[n]

				thisMatrixName = sub(".*\\.([^\\.]*)\\[.*", replacement = "\\1", x = fullName)
				thisMatrixRow  = as.numeric(sub(".*\\[(.*),(.*)\\]", replacement = "\\1", x = fullName))
				thisMatrixCol  = as.numeric(sub(".*\\[(.*),(.*)\\]", replacement = "\\2", x = fullName))
				CIparts    = round(CIlist[n, c("estimate", "lbound", "ubound")], digits)
				thisString = paste0(CIparts[1], " [",CIparts[2], commaSep, CIparts[3], "]")

				if(grepl("^a", thisMatrixName)) {
					a_CI[thisMatrixRow, thisMatrixCol] = thisString
				} else if(grepl("^c", thisMatrixName)){
					c_CI[thisMatrixRow, thisMatrixCol] = thisString
				} else if(grepl("^e", thisMatrixName)){
					e_CI[thisMatrixRow, thisMatrixCol] = thisString
				}
			}

			a_CISub = a_CI[keepIdx, keepColIdx, drop = FALSE]
			c_CISub = c_CI[keepIdx, keepColIdx, drop = FALSE]
			e_CISub = e_CI[keepIdx, keepColIdx, drop = FALSE]

			Estimates = data.frame(cbind(a_CISub, c_CISub, e_CISub), row.names = keepDVs, stringsAsFactors = FALSE)
			names(Estimates) = paste0(rep(colNames, each = nKeep), rep(1:nKeep));
			umx_print(Estimates, digits = digits, zero.print = zero.print, report=report, file = "tmpCI.html")
			if (!is.null(meanVals)) {
				umx_print(meanVals, digits = digits, caption = meanCaption, report = report, append = TRUE, sortableDF = TRUE)
			}
		}
	}

	if(!is.na(file)) {
		umxPlotACE_DE(model, file = file, std = std)
	}
	if(returnStd) {
		xmu_standardize_ACE(model)
	}else{
		invisible(Estimates)
	}
}

#' @export
umxSummary.MxModelACE_DE <- umxSummaryACE_DE

#' Present results of a double-entry Common Pathway model (umxCP_DE)
#'
#' Summarize a double-entry censored Common Pathway model as returned by [umxCP_DE()].
#' Automatically filters out redundant `_cont` rows and fixed-zero factor columns from parameter tables,
#' while displaying all means (`_cont` mean and `_cens` threshold).
#'
#' @param model A fitted [OpenMx::mxModel()] of class `MxModelCP_DE` to summarize.
#' @param digits How many decimals to print (default = 2).
#' @param std Whether to standardize parameter estimates (default = TRUE).
#' @param CIs Deprecated: use `uncertainty` instead.
#' @param uncertainty What uncertainty to show: "CI" (default), "SE", or "none".
#' @param showRg Whether to show genetic correlations (default = FALSE).
#' @param comparison Optional comparison model (default = NULL).
#' @param report Format to report tables: "markdown" or "html" (default = "markdown").
#' @param file The name of the dot file to write (default = NA: no plot).
#' @param returnStd Whether to return the standardized model (default = FALSE).
#' @param ... Additional arguments.
#' @return - optionally returns the standardized model.
#' @export
#' @family Reporting functions
#' @seealso - [umxCP_DE()], [umxPlotCP_DE()], [umxSummary()]
#' @references <https://github.com/tbates/umx>
umxSummaryCP_DE <- function(model, digits = 2, std = TRUE, CIs = TRUE, uncertainty = c("CI", "SE", "none"), showRg = FALSE, comparison = NULL, report = c("markdown", "html"), file = NA, returnStd = FALSE, ...) {
	report = match.arg(report)

	# Handle deprecated CIs parameter and map it to uncertainty
	if(missing(uncertainty)){
		if(!missing(CIs)){
			if(is.logical(CIs)){
				uncertainty = ifelse(CIs, "CI", "none")
			} else {
				uncertainty = CIs
			}
		} else {
			uncertainty = "CI"
		}
	} else {
		uncertainty = match.arg(uncertainty)
	}

	if(typeof(model) == "list"){ # call self recursively
		for(thisFit in model) {
			message(paste("Output for Model: ", omxQuotes(thisFit$name), "\n"))
			umxSummaryCP_DE(thisFit, digits = digits, file = file, returnStd = returnStd, showRg = showRg, comparison = comparison, std = std, CIs = CIs, uncertainty = uncertainty)
		}
	} else {
		umx_check_model(model, "MxModelCP_DE", beenRun = TRUE, callingFn = "umxSummaryCP_DE")
		xmu_show_fit_or_comparison(model, comparison = comparison, digits = digits)
		selDVs = xmu_twin_get_var_names(model, source = "expCovMZ", trim = TRUE, twinOneOnly = TRUE)
		nVar   = length(selDVs)
		nFac   = dim(model$top$matrices$a_cp)[[1]]

		# Rows: drop _cont (show cens + pure continuous).
		contIdx = grep("_cont$", selDVs)
		censIdx = grep("_cens$", selDVs)
		pureIdx = setdiff(1:nVar, c(contIdx, censIdx))
		keepIdx = sort(c(pureIdx, censIdx))
		if (length(keepIdx) < 1) {
			keepIdx = 1:nVar
		}
		nKeep   = length(keepIdx)
		keepDVs = selDVs[keepIdx]

		commaSep = paste0(umx_set_separator(silent = TRUE), " ")
		twinInfo = NULL
		if(uncertainty != "none"){
			# Fresh intervals come from the fitted model: delta-method SEs are evaluated at the solution.
			twinInfo = xmu_twin_intervals(model, what = uncertainty)
		}
		if(any(c(std, returnStd))) {
			model = xmu_standardize_CP(model) # Make a standardized copy of model
		}

		# 1. Create Tables of Common Factor Paths
		a_cp = model$top$a_cp$values # nFac * nFac matrix of path coefficients flowing into cp_loadings
		c_cp = model$top$c_cp$values
		e_cp = model$top$e_cp$values

		# Common factor ACE inputs are std to 1
		# Bind diag of a_cp, c and e columns into nFac-row matrix
		commonACE = cbind(diag(a_cp), diag(c_cp), diag(e_cp))
		commonACE = data.frame(commonACE, row.names = paste("Common.factor", 1:nFac, sep = "."), stringsAsFactors = FALSE);
		names(commonACE) = c ("A", "C", "E")
		# Common-factor ACE paths stay on the raw a_cp, c_cp, and e_cp algebras. Smart intervals use those addresses.
		cpMats = c("a_cp", "c_cp", "e_cp")
		for(i in 1:nFac){
			for(j in 1:3){
				address = paste0("top.", cpMats[j], "[", i, ",", i, "]")
				commonACE = xmu_paste_intervals(commonACE, i, j, address, twinInfo, digits = digits, commaSep = commaSep, style = uncertainty)
			}
		}
		umx_print(commonACE, digits = digits, zero.print = ".", report = report, caption = "Common Factor Paths")

		if(class(model$top$matrices$a_cp)[1] == "LowerMatrix"){
			message("You used correlated genetic inputs to the common factor. This is the a_cp matrix")
			print(a_cp)
		}

		# 2. Create Table of standardized loadings on Common factors
		cp_loadings = model$top$cp_loadings$values[keepIdx, , drop = FALSE] # nKeep * nFac matrix
		cp_loadings = data.frame(cp_loadings, row.names = keepDVs, stringsAsFactors = FALSE);
		names(cp_loadings) = paste0("CP", 1:length(names(cp_loadings)))
		# Standardized loadings are requested as top.cp_loadings_std. Raw loadings use top.cp_loadings.
		loadSuffix = if(isTRUE(std) && !is.null(model$top$cp_loadings_std)) "_std" else ""
		for(r in 1:nKeep){
			for(c in 1:nFac){
				address = paste0("top.cp_loadings", loadSuffix, "[", keepIdx[r], ",", c, "]")
				cp_loadings = xmu_paste_intervals(cp_loadings, r, c, address, twinInfo, digits = digits, commaSep = commaSep, style = uncertainty)
			}
		}
		umx_print(cp_loadings, digits = digits, zero.print = ".", report =report, caption = "Loadings of each trait on the Common Factors (double-entry _cont rows omitted)")

		# 3. Create Tables of Specific-factor loadings
		# Stack specific path coefficients together
		as = model$top$as$values # Specific factor path coefficients
		cs = model$top$cs$values
		es = model$top$es$values

		specifics = data.frame(row.names = paste0('Specific ', c('a', 'c', 'e')), stringsAsFactors = FALSE,
			rbind(diag(as)[keepIdx],
				  diag(cs)[keepIdx],
				  diag(es)[keepIdx])
		)
		names(specifics) = keepDVs
		specMats = c("as", "cs", "es")
		specSuffix = if(isTRUE(std) && !is.null(model$top$as_std)) "_std" else ""
		for(s in 1:3){
			for(i in 1:nKeep){
				address = paste0("top.", specMats[s], specSuffix, "[", keepIdx[i], ",", keepIdx[i], "]")
				specifics = xmu_paste_intervals(specifics, s, i, address, twinInfo, digits = digits, commaSep = commaSep, style = uncertainty)
			}
		}
		umx_print(specifics, digits = digits, report = report, caption = "Specific-factor loadings (double-entry _cont rows omitted)", zero.print = ".")

		deMeta = attr(model, "umxDE")
		if (isTRUE(deMeta$fixedCensorThresholds) && length(deMeta$fixedCuts) > 0) {
			parts = character(0)
			for (nm in names(deMeta$fixedCuts)) {
				contNm = deMeta$contByCens[[nm]]
				if (is.null(contNm)) contNm = sub("_cens$", "_cont", nm)
				parts = c(parts, paste0(nm, " @ ", xmu_de_format_cut(deMeta$fixedCuts[[nm]]), " (means equated to ", contNm, "; V free)"))
			}
			message("Double-entry thresholds fixed: ", paste(parts, collapse = "; "), ".")
		}
		# Means: omit _cens (equated to _cont); show pure continuous + _cont only
		meanVals = NULL
		meanCaption = NULL
		if (!is.null(model$top$intercept)) {
			meanVals = model$top$intercept$values
			meanCaption = "Means (intercept; _cens columns omitted -- equated to _cont)"
		} else if (!is.null(model$top$expMean)) {
			meanVals = model$top$expMean$values
			meanCaption = "Means (from model$top$expMean; _cens omitted -- equated to _cont)"
		}
		if (!is.null(meanVals)) {
			cn = colnames(meanVals)
			keepMean = !grepl("_cens", cn)
			if (any(keepMean)) {
				meanVals = meanVals[, keepMean, drop = FALSE]
				row.names(meanVals) = "intercept"
				umx_print(meanVals, digits = digits, caption = meanCaption, report = report, append = TRUE, sortableDF = TRUE)
			}
		}

		if(showRg) {
			# Make Table of Genetic Correlations
			# Pre & post multiply covariance matrix by inverse of standard deviations
			A = model$top$A$values # Variances
			C = model$top$C$values
			E = model$top$E$values
			Vtot = A + C + E; # Total variance
			nVarIden = diag(nVar)

			rA = tryCatch(solve(sqrt(nVarIden * A)) %*% A %*% solve(sqrt(nVarIden * A)), error = function(err) return(matrix(NA, nVar, nVar))); # genetic correlations
			rC = tryCatch(solve(sqrt(nVarIden * C)) %*% C %*% solve(sqrt(nVarIden * C)), error = function(err) return(matrix(NA, nVar, nVar))); # C correlations
			rE = tryCatch(solve(sqrt(nVarIden * E)) %*% E %*% solve(sqrt(nVarIden * E)), error = function(err) return(matrix(NA, nVar, nVar))); # E correlations
			genetic_correlations = data.frame(cbind(rA[keepIdx, keepIdx, drop = FALSE], rC[keepIdx, keepIdx, drop = FALSE], rE[keepIdx, keepIdx, drop = FALSE]), row.names = keepDVs);
			# Make a table
			names(genetic_correlations) = paste0(rep(c("rA", "rC", "rE"), each = nKeep), rep(1:nKeep));
			umx_print(genetic_correlations, digits = digits, zero.print = ".", report = report, caption = "Genetic Correlations (double-entry _cont rows omitted)")
		}
		if(!is.na(file)){
			umxPlotCP_DE(model, file = file, digits = digits, std = FALSE, means = FALSE)
		}
		if(returnStd) {
			invisible(model)
		}
	}
}

#' @export
umxSummary.MxModelCP_DE <- umxSummaryCP_DE


#' Present results of a double-entry Independent Pathway model (umxIP_DE)
#'
#' Summarize a double-entry censored Independent Pathway model as returned by [umxIP_DE()].
#' Automatically filters out redundant `_cont` rows and fixed-zero factor columns from parameter tables,
#' while displaying all means (`_cont` mean and `_cens` threshold).
#'
#' @param model A fitted [OpenMx::mxModel()] of class `MxModelIP_DE` to summarize.
#' @param digits How many decimals to print (default = 2).
#' @param file The name of the dot file to write (default = NA: no plot).
#' @param std Whether to standardize parameter estimates (default = TRUE).
#' @param showRg Whether to show genetic correlations (default = FALSE).
#' @param comparison Optional comparison model (default = NULL).
#' @param CIs Deprecated: use `uncertainty` instead.
#' @param uncertainty What uncertainty to show: "CI" (default), "SE", or "none".
#' @param returnStd Whether to return the standardized model (default = FALSE).
#' @param report Format to report tables: "markdown" or "html" (default = "markdown").
#' @param ... Additional arguments.
#' @return - optionally returns the standardized model.
#' @export
#' @family Reporting functions
#' @seealso - [umxIP_DE()], [umxPlotIP_DE()], [umxSummary()]
#' @references <https://github.com/tbates/umx>
umxSummaryIP_DE <- function(model, digits = 2, file = NA, std = TRUE, showRg = FALSE, comparison = NULL, CIs = TRUE, uncertainty = c("CI", "SE", "none"), returnStd = FALSE, report = c("markdown", "html"), ...) {
	umx_check_model(model, "MxModelIP_DE", beenRun = TRUE, callingFn = "umxSummaryIP_DE")

	# Handle deprecated CIs parameter and map it to uncertainty
	if(missing(uncertainty)){
		if(!missing(CIs)){
			if(is.logical(CIs)){
				uncertainty = ifelse(CIs, "CI", "none")
			} else {
				uncertainty = CIs
			}
		} else {
			uncertainty = "CI"
		}
	} else {
		uncertainty = match.arg(uncertainty)
	}
	xmu_show_fit_or_comparison(model, comparison = comparison, digits = digits)

	selDVs = dimnames(model$top.expCovMZ)[[1]]
	stdFit = model; # If we want to output a model with the standardized values (perhaps for drawing a path diagram)
	nVar   = length(selDVs)/2;
	# how to detect how many factors are present?
	# Calculate standardized variance components
	ai = mxEval(top.ai, model); # Column of independent path coefficients (nVar * nFac)
	ci = mxEval(top.ci, model);
	ei = mxEval(top.ei, model);

	as = mxEval(top.as, model); # nVar * nVar matrix of specific path coefficients (Just diagonal, or possibly Cholesky lower for E)
	cs = mxEval(top.cs, model);
	es = mxEval(top.es, model);

	A  = mxEval(top.A , model); # Totaled Variance components (ai + as etc.)
	C  = mxEval(top.C , model);
	E  = mxEval(top.E , model);

	nFac     = c(a = dim(ai)[2], c = dim(ci)[2], e = dim(ei)[2]);

	Vtot     = A+C+E; # total variance
	nVarIden = diag(nVar); # Make up a little nVar Identity matrix using the behavior of diag to make an nVar*nVar Identity matrix
	SD       = solve(sqrt(nVarIden*Vtot)) # inverse of diagonal matrix of standard deviations  (same as "(\sqrt(I.Vtot))~"
	ai_std   = SD %*% ai ; # Standardized path coefficients (independent general factors )
	ci_std   = SD %*% ci ; # Standardized path coefficients (independent general factors )
	ei_std   = SD %*% ei ; # Standardized path coefficients (independent general factors )

	stdFit@submodels$top$ai@values = ai_std
	stdFit@submodels$top$ci@values = ci_std
	stdFit@submodels$top$ei@values = ei_std

	rowNames = sub("(_T)?1$", "", selDVs[1:nVar])

	# Rows: drop _cont (show cens + pure continuous).
	contIdx = grep("_cont$", rowNames)
	censIdx = grep("_cens$", rowNames)
	pureIdx = setdiff(1:nVar, c(contIdx, censIdx))
	keepIdx = sort(c(pureIdx, censIdx))
	if (length(keepIdx) < 1) {
		keepIdx = 1:nVar
	}
	nKeep   = length(keepIdx)
	keepDVs = rowNames[keepIdx]

	std_Estimates = data.frame(cbind(ai_std, ci_std, ei_std)[keepIdx, , drop = FALSE], row.names = keepDVs, stringsAsFactors = FALSE);

	# 1. Make Table of General IP path loadings
	x = sapply(FUN = seq_len, nFac)
	names(std_Estimates) = c(paste0("ai", 1:nFac["a"]), paste0("ci", 1:nFac["c"]), paste0("ei", 1:nFac["e"]))
	commaSep = paste0(umx_set_separator(silent = TRUE), " ")
	twinInfo = NULL
	if(uncertainty != "none"){
		twinInfo = xmu_twin_intervals(model, what = uncertainty)
	}
	# The table above is SD %*% ai, which is what top.ai_std stores. Fall back to the raw address when that algebra is absent.
	stdSuffix = if(is.null(model$top$ai_std)) "" else "_std"
	blockMats = c(rep("ai", nFac["a"]), rep("ci", nFac["c"]), rep("ei", nFac["e"]))
	factorIndex = c(seq_len(nFac["a"]), seq_len(nFac["c"]), seq_len(nFac["e"]))
	for(col in seq_along(blockMats)){
		for(row in 1:nKeep){
			address = paste0("top.", blockMats[col], stdSuffix, "[", keepIdx[row], ",", factorIndex[col], "]")
			std_Estimates = xmu_paste_intervals(std_Estimates, row, col, address, twinInfo, digits = digits, commaSep = commaSep, style = uncertainty)
		}
	}
	umx_print(std_Estimates, digits = digits, zero.print = ".", report = report, caption = "General Independent Pathway path loadings (double-entry _cont rows omitted)")

	# 2. Make Table of Standard specific path coefficients ready to be stacked together
	as_std = SD %*% as; # Standardized path coefficients (nVar specific factors matrices)
	cs_std = SD %*% cs;
	es_std = SD %*% es;
	stdFit@submodels$top$as@values = as_std
	stdFit@submodels$top$cs@values = cs_std
	stdFit@submodels$top$es@values = es_std

	std_Specifics = data.frame(row.names = paste0('Specific ', c('a', 'c', 'e')),
		rbind(
			diag(as_std)[keepIdx],
			diag(cs_std)[keepIdx],
			diag(es_std)[keepIdx]
		)
	)
	names(std_Specifics) = keepDVs;
	specMats = c("as", "cs", "es")
	for(s in 1:3){
		for(i in 1:nKeep){
			address = paste0("top.", specMats[s], stdSuffix, "[", keepIdx[i], ",", keepIdx[i], "]")
			std_Specifics = xmu_paste_intervals(std_Specifics, s, i, address, twinInfo, digits = digits, commaSep = commaSep, style = uncertainty)
		}
	}
	umx_print(std_Specifics, digits = digits, zero.print = ".", report = report, caption = "Specific factor loadings (double-entry _cont rows omitted)")

	deMeta = attr(model, "umxDE")
	if (isTRUE(deMeta$fixedCensorThresholds) && length(deMeta$fixedCuts) > 0) {
		parts = character(0)
		for (nm in names(deMeta$fixedCuts)) {
			contNm = deMeta$contByCens[[nm]]
			if (is.null(contNm)) contNm = sub("_cens$", "_cont", nm)
			parts = c(parts, paste0(nm, " @ ", xmu_de_format_cut(deMeta$fixedCuts[[nm]]), " (means equated to ", contNm, "; V free)"))
		}
		message("Double-entry thresholds fixed: ", paste(parts, collapse = "; "), ".")
	}
	# Means: omit _cens (equated to _cont); show pure continuous + _cont only
	meanVals = NULL
	meanCaption = NULL
	if (!is.null(model$top$intercept)) {
		meanVals = model$top$intercept$values
		meanCaption = "Means (intercept; _cens columns omitted -- equated to _cont)"
	} else if (!is.null(model$top$expMean)) {
		meanVals = model$top$expMean$values
		meanCaption = "Means (from model$top$expMean; _cens omitted -- equated to _cont)"
	}
	if (!is.null(meanVals)) {
		cn = colnames(meanVals)
		keepMean = !grepl("_cens", cn)
		if (any(keepMean)) {
			meanVals = meanVals[, keepMean, drop = FALSE]
			row.names(meanVals) = "intercept"
			umx_print(meanVals, digits = digits, caption = meanCaption, report = report, append = TRUE, sortableDF = TRUE)
		}
	}

	if(showRg) {
		# Pre & post multiply covariance matrix by inverse of standard deviations
		NAmatrix = matrix(NA, nVar, nVar);
		rA = tryCatch(solve(sqrt(nVarIden*A)) %*% A %*% solve(sqrt(nVarIden*A)), error=function(err) return(NAmatrix)); # genetic correlations
		rC = tryCatch(solve(sqrt(nVarIden*C)) %*% C %*% solve(sqrt(nVarIden*C)), error=function(err) return(NAmatrix)); # shared environmental correlations
		rE = tryCatch(solve(sqrt(nVarIden*E)) %*% E %*% solve(sqrt(nVarIden*E)), error=function(err) return(NAmatrix)); # Unique environmental correlations
		genetic_correlations = data.frame(cbind(rA[keepIdx, keepIdx, drop = FALSE], rC[keepIdx, keepIdx, drop = FALSE], rE[keepIdx, keepIdx, drop = FALSE]), row.names = keepDVs);
		# Make a table
		names(genetic_correlations) = paste0(rep(c("rA", "rC", "rE"), each = nKeep), rep(1:nKeep));
		umx_print(genetic_correlations, digits = digits, zero.print = ".", report = report, caption = "Genetic Correlations (double-entry _cont rows omitted)")
	}
	if(!is.na(file)){
		umxPlotIP_DE(x = stdFit, file = file, digits = digits, std = FALSE)
	}
	if(returnStd) {
		return(stdFit)
	}
}

#' @export
umxSummary.MxModelIP_DE <- umxSummaryIP_DE




#' Pretty-print method for double-entry censored datasets
#'
#' @param x A data frame prepared with [umx_make_double_entry_data()].
#' @param n Number of data frame rows to display below summary table (default = 6).
#' @param ... Additional arguments passed to print.
#' @export
umxPrint_double_entry_data <- function(x, n = 6, ...) {
    meta = attr(x, "umxDoubleEntry")
    
    if (is.null(meta) || is.null(meta$pairs)) {
        # Fallback to standard data frame print if metadata missing
        NextMethod("print")
        return(invisible(x))
    }
    
    cat("## Double-Entry Data Summary (umxACE_DE)\n\n")
    cat(sprintf("* Dataset: %d rows x %d columns\n", nrow(x), ncol(x)))
    cat(sprintf("* Twin Structure: nSib = %d, separator = \"%s\"\n", meta$nSib, meta$sep))
    cat(sprintf("* Variable Suffixes: continuous = \"%s\", censored = \"%s\"\n\n", 
                meta$doubleEntrySuffix[1], meta$doubleEntrySuffix[2]))
    
    rows = list()
    for (p in meta$pairs) {
        trait = p$base
        
        # Build candidate column lists: non-twin ("wt_cont") then twin ("wt_cont_T1", "wt_cont_T2")
        contCandidates = c(p$cont, paste0(p$cont, meta$sep, 1:meta$nSib))
        censCandidates = c(p$cens, paste0(p$cens, meta$sep, 1:meta$nSib))
        
        # Find which candidates actually exist in colnames(x)
        foundIndices = which(contCandidates %in% colnames(x) | censCandidates %in% colnames(x))
        
        contCols = character(0)
        censCols = character(0)
        nCensVec = integer(0)
        pctCensVec = character(0)
        
        for (idx in foundIndices) {
            cnCont = contCandidates[idx]
            cnCens = censCandidates[idx]
            
            if (cnCont %in% colnames(x) || cnCens %in% colnames(x)) {
                contCols = c(contCols, cnCont)
                censCols = c(censCols, cnCens)
                
                vCont = if (cnCont %in% colnames(x)) x[[cnCont]] else rep(NA, nrow(x))
                vCens = if (cnCens %in% colnames(x)) x[[cnCens]] else rep(NA, nrow(x))
                
                # Valid cases: non-missing in either continuous or censored column
                validMask = !is.na(vCont) | !is.na(vCens)
                nValid    = sum(validMask)
                
                # Censored cases: any non-NA entry in the ordinal column (1-sided "censored" or 2-sided "low"/"high")
                nCens = sum(!is.na(vCens))
                pct   = if (nValid > 0) sprintf("%.1f%%", 100 * nCens / nValid) else "0.0%"
                
                nCensVec   = c(nCensVec, nCens)
                pctCensVec = c(pctCensVec, pct)
            }
        }
        
        cutLabel = if (!is.null(p$cuts) && length(p$cuts) > 0L) xmu_de_format_cut(p$cuts) else ifelse(is.na(p$cut), "NA", as.character(p$cut))
        rows[[length(rows) + 1]] = data.frame(
            Trait            = trait,
            `Continuous Col` = paste(contCols, collapse = ", "),
            `Censored Col`   = paste(censCols, collapse = ", "),
            `Censor Rule`    = p$ruleRepr,
            Side             = p$side,
            `Cut Value`      = cutLabel,
            `Fixed Cut?`     = ifelse(p$fixable, "Yes", "No"),
            `N Censored`     = paste(nCensVec, collapse = " / "),
            `% Censored`     = paste(pctCensVec, collapse = " / "),
            check.names      = FALSE
        )
    }
    
    summaryTable = do.call(rbind, rows)
    print(knitr::kable(summaryTable, format = "markdown"))
    cat("\n---\n")
    
    # Display head of data frame
    print(head(as.data.frame(x), n = n))
    invisible(x)
}
#' @method print umx_double_entry_data
#' @export
print.umx_double_entry_data <- umxPrint_double_entry_data

#' Subset a double-entry censored dataset while preserving metadata
#'
#' Preserves the `umxDoubleEntry` attribute and `umx_double_entry_data` class
#' across row and column subsetting (e.g., `prep[prep$zygosity == "MZFF", ]`)
#' whenever the result is a `data.frame`.
#'
#' @param x A `umx_double_entry_data` data frame from [umx_make_double_entry_data()].
#' @param ... Arguments passed to [base::Extract].
#' @return Subsetted object, retaining `umxDoubleEntry` metadata if a `data.frame`.
#' @exportS3Method base::"[" umx_double_entry_data
#' @seealso [umx_make_double_entry_data()]
`[.umx_double_entry_data` <- function(x, ...) {
	meta = attr(x, "umxDoubleEntry")
	out = NextMethod("[")
	if (is.data.frame(out) && !is.null(meta)) {
		attr(out, "umxDoubleEntry") = meta
		class(out) = unique(c("umx_double_entry_data", class(out)))
	}
	out
}
