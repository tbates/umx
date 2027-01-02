#' Build and run a simplex twin model
#' 
#' @description
#' The simplex model provides a powerful tool for theory-based decomposition of genetic
#' and environmental differences. `umxSimplex` makes a 2-group simplex twin model. 
#' 
#' 
#' @details
#' 
#' The simplex model decomposes phenotypic variance
#' into Additive genetic, unique environmental (E) and, optionally, either
#' common or shared-environment (C) or non-additive genetic effects (D).
#' 
#' In the simplex model, these influences are modeled as a combination of:
#' 
#' * Innovations at a given time (`ai` `ci` and `ei` matrices).
#' * Influences transmitted from previous time (`at`, `ct`, and `et` matrices).
#' * Influences specific to a single time (`as`, `cs`, `es`).
#' 
#' These combine to explain the causes of variance in the phenotype (see Figure).
#' 
#' **Simplex path diagram**:
#' 
#' \if{html}{\figure{simplex.png}{options: style="width: 50\%;" alt="Figure: simplex.png"}}
#' \if{latex}{\figure{simplex.png}{options: width=7cm}}
#'
#' **Data Input**
#' Currently `umxSimplex` accepts only raw data.
#' 
#' **Ordinal Data**
#' Not supported: indicators must be numeric. Factor or ordinal columns
#' stop with an informative message.
#' 
#' **Additional features**
#' `umxSimplex` supports varying the DZ genetic association (defaulting to .5)
#' to allow exploring assortative mating effects, as well as varying the DZ `C` factor
#' from 1 (the default for modeling family-level effects shared fully by twins in a pair),
#' to .25 to model dominance effects.
#'
#' Variance components (`at`, `ct`, `as`, `cs`, `es` diagonals) are bounded
#' below at 0 and innovation proportions (`ai`, `ci`) to `[-1, 1]`. Innovation
#' starts are proportions (0.5); transmitted and specific starts come from
#' `xmu_starts()` divided by 3.
#'
#' **Matrices and Labels in the simplex model**
#' A good way to see which matrices are used in `umxSummary` is to run an example model and plot it.
#'
#' The loadings specific to each time point are contained on the diagonals of matrices 
#' `as`, `cs`, and `es`. So labels relevant to modifying these are of the form "as_r1c1", "as_r2c2" etc.
#' 
#' All the shared matrices are in the model "top". So to see the 'as' values use:
#' 
#' `m1$top$as$values`
#' 
#' The transmitted loadings are in matrices `at`, `ct`, `et`.
#'
#' The innovations are in the matrix `ai`, `ci`, and `ei`.
#'	
#' Less commonly-modified matrices are the mean matrix `expMean`.
#' This has 1 row, and the columns are laid out for each variable for
#' twin 1, followed by each variable for twin 2.
#' 
#' Thus, in a model where the means for twin 1 and twin 2 are equated 
#' (set = to T1), you could make them independent again with this script:
#'
#' `m1$top$expMean$labels[1,4:6] = c("expMean_r1c4", "expMean_r1c5", "expMean_r1c6")`
#'
#' @param name The name of the model (defaults to "simplex")
#' @param selDVs The BASENAMES of the variables i.e., c(`obese`), not c(`obese_T1`, `obese_T2`)
#' @param dzData The DZ dataframe
#' @param mzData The MZ dataframe
#' @param sep The string preceding the final numeric twin identifier (often "_T")
#' Combined with selDVs to form the full var names, i.e., just "dep" --> c("dep_T1", "dep_T2")
#' @param equateMeans Whether to equate the means across twins (defaults to TRUE).
#' @param dzAr The DZ genetic correlation (default = .5. Vary to examine assortative mating).
#' @param dzCr The DZ "C" correlation (defaults = 1. To make an ADE model, set = .25).
#' @param addCI Whether to request profile-likelihood confidence intervals for the transmitted, innovation, and specific parameters (default = FALSE).
#' @param autoRun Whether to run the model (default), or just to create it and return without running.
#' @param tryHard Default ('no') uses normal mxRun. "yes" uses mxTryHard. Other options: "ordinal", "search", "auto" (picks to suit the model)
#' @param optimizer Optionally set the optimizer (default NULL does nothing).
#' @return - [OpenMx::mxModel()]
#' @export
#' @family Twin Modeling Functions
#' @seealso - [umxACE()] for more examples of twin modeling, [plot()], [umxSummary()] work for IP, CP, GxE, SAT, and ACE models.
#' @references * Eaves, L. J., Long, J., & Heath, A. C. (1986). A theory of developmental change in
#' quantitative phenotypes applied to cognitive development. *Behavior Genetics*, **16**, 143-162. \doi{10.1007/BF01065484}
#' * Boomsma, D. I., & Molenaar, P. C. M. (1987). The genetic analysis of repeated measures. I. Simplex models. *Behavior Genetics*, **17**, 111-123. \doi{10.1007/BF01065991}
#' @examples
#' \dontrun{
#' data(iqdat)
#' mzData = subset(iqdat, zygosity == "MZ")
#' dzData = subset(iqdat, zygosity == "DZ")
#' baseVars = c("IQ_age1", "IQ_age2", "IQ_age3", "IQ_age4")
#' m1= umxSimplex(selDVs= baseVars, dzData= dzData, mzData= mzData, sep= "_T", tryHard= "yes")
#' 
#' umxSummary(m1)
#' parameters(m1, patt = "^s")
#' m2 = umxModify(m1, regex = "as_r1c1", name = "no_as", comp = TRUE)
#' umxCompare(m1, m2)
#' 
#' # =============================
#' # = Test a 3 time-point model =
#' # =============================
#' m1 = umxSimplex(selDVs = paste0("IQ_age", 1:3), 
#'	dzData = dzData, mzData = mzData, tryHard = "yes")
#' }

umxSimplex <- function(name = "simplex", selDVs, dzData, mzData, sep = "_T", equateMeans = TRUE, dzAr = .5, dzCr = 1, addCI = FALSE, autoRun = getOption("umx_auto_run"), tryHard = c("no", "yes", "ordinal", "search", "auto"), optimizer = NULL) {
	tryHard = match.arg(tryHard)
	nSib = 2
	oldOptimizer = NULL
	oldOptimizer = umx_set_optimizer(silent = TRUE)
	xmu_twin_check(selDVs = selDVs, dzData = dzData, mzData = mzData, enforceSep = TRUE, sep = sep, nSib = nSib, optimizer = optimizer)
	on.exit(umx_set_optimizer(oldOptimizer, silent = TRUE), add = TRUE)
	nVar = length(selDVs) # enforce sep means these are known to be base names
	# Expand var names
	selVars = umx_paste_names(selDVs, sep = sep, suffixes = 1:2)

	dataType = umx_is_cov(dzData)
	if(dataType != "raw") {
		stop("Simplex only works with raw data at present. You offered up ", omxQuotes(dataType), " data...")
	}else{
		# Drop any unused columns from mzData and dzData
		umx_check_names(selVars, mzData)
		umx_check_names(selVars, dzData)
		mzData = mzData[, selVars]
		dzData = dzData[, selVars]
		for (vName in selVars) {
			if (!is.numeric(mzData[[vName]])) stop("umxSimplex: column '", vName, "' in mzData must be numeric (ordinal data are not supported).")
			if (!is.numeric(dzData[[vName]])) stop("umxSimplex: column '", vName, "' in dzData must be numeric (ordinal data are not supported).")
		}
	}

	# ==================================
	# = Create start values and labels =
	# ==================================
	# mzData <- subset(iqdat, zygosity == "MZ")[,-1]
	# dzData <- subset(iqdat, zygosity == "DZ")[,-1]
	# nVar = 4
	tmp = xmu_starts(mzData= mzData, dzData= dzData, selVars= selVars, nSib= nSib, varForm= "Cholesky", divideBy = 3, equateMeans = equateMeans)
	varStarts  = tmp$varStarts
	meanStarts = tmp$meanStarts
	meanLabels = tmp$meanLabels
	
	model = mxModel(name,
		# 1. replace hard-coded start values in "[ace][tsi]"
		# 	t -> 0 (except first 1) DONE
		# 	s -> 0 for A and C, es = var*1/3
		#   i -> 0 var*1/3 in each of A,C. ei@0
		mxModel("top",
			# Start transmitted components at zero (except first 1)(strong positive definite solution @mikeneale)
			umxMatrix('at', 'Diag', nrow = nVar, ncol = nVar, free = TRUE, values = varStarts, lbound = 0),
			umxMatrix('ct', 'Diag', nrow = nVar, ncol = nVar, free = TRUE, values = varStarts, lbound = 0),
			umxMatrix('et', 'Diag', nrow = nVar, ncol = nVar, free = FALSE, values = 0.0),

			# Innovations: proportions on the subdiagonal (bounded to [-1, 1])
			xmu_simplex_corner(umxMatrix('ai', 'Full', nrow = nVar, ncol = nVar, lbound = -1, ubound = 1), start = 0.5),
			xmu_simplex_corner(umxMatrix('ci', 'Full', nrow = nVar, ncol = nVar, lbound = -1, ubound = 1), start = 0.5),
			umxMatrix('ei', 'Full', nrow = nVar, ncol = nVar, free = FALSE, values = 0.0),

			# Residuals: all values equated by label, except E
			umxMatrix('as', 'Diag', nrow = nVar, ncol = nVar, free = TRUE, labels = "as_r1c1", values = mean(varStarts), lbound = 0),
			umxMatrix('cs', 'Diag', nrow = nVar, ncol = nVar, free = TRUE, labels = "cs_r1c1", values = mean(varStarts), lbound = 0),
			umxMatrix('es', 'Diag', nrow = nVar, ncol = nVar, free = TRUE, values = varStarts, lbound = 0),

			umxMatrix('I', 'Iden', nrow = nVar, ncol = nVar),
			mxAlgebra(name= 'Iai', solve(I - ai)),
			mxAlgebra(name= 'Ici', solve(I - ci)),
			mxAlgebra(name= 'Iei', solve(I - ei)),
			mxAlgebra(name= 'A'  , Iai %*% at %*% t(Iai) + as),
			mxAlgebra(name= 'C'  , Ici %*% ct %*% t(Ici) + cs),
			mxAlgebra(name= 'E'  , Iei %*% et %*% t(Iei) + es),
			# MZ covariance matrix and mean matrix
			mxAlgebra(name = 'ACE', A + C + E),
			mxAlgebra(name = 'AC' , A + C),
			mxAlgebra(name = 'hAC', dzAr %x% A + dzCr %x% C),
			mxAlgebra(name = 'expCovMZ', cbind(rbind(ACE,  AC), rbind( AC, ACE))),
			mxAlgebra(name = 'expCovDZ', cbind(rbind(ACE, hAC), rbind(hAC, ACE))),
			umxMatrix('dzAr', 'Full', nrow = 1, ncol = 1, free = FALSE, values = dzAr),
			umxMatrix('dzCr', 'Full', nrow = 1, ncol = 1, free = FALSE, values = dzCr),
			umxMatrix('means', 'Full', nrow = 1, ncol = (nVar*2), free = TRUE, labels = meanLabels, values = meanStarts)
		),
		mxModel("MZ",
			mxData(mzData, type = "raw"),
			mxExpectationNormal("top.expCovMZ", means = "top.means", dimnames = selVars),  
			mxFitFunctionML()
		),
		mxModel("DZ",
			mxData(dzData, type = "raw"),
			mxExpectationNormal("top.expCovDZ", means = "top.means", dimnames =selVars),
			mxFitFunctionML()
		),
		mxFitFunctionMultigroup(c("MZ", "DZ"))
	)
	# Run the model
	# Just trundle through and make sure values with the same label have the same start value... means for instance.
	if (addCI) {
		ciLabels = c(paste0("at_r", 1:nVar, "c", 1:nVar), paste0("ct_r", 1:nVar, "c", 1:nVar),
			"as_r1c1", "cs_r1c1", paste0("es_r", 1:nVar, "c", 1:nVar),
			paste0("ai_r", 2:nVar, "c", 1:(nVar - 1)), paste0("ci_r", 2:nVar, "c", 1:(nVar - 1)))
		model = mxModel(model, OpenMx::mxCI(ciLabels))
	}
	model = omxAssignFirstParameters(model) 
	model = as(model, "MxModelSimplex")
	model = xmu_safe_run_summary(model, autoRun = autoRun, tryHard = tryHard)
	return(model)
} # end umxSimplex

#' Shows a compact, publication-style summary of a Simplex twin model
#'
#' Summarize a fitted Simplex model returned by [umxSimplex()]. Can control
#' digits, report comparison model fits, show the genetic/environmental
#' correlations, CIs (when stored in the model), or return the standardized
#' model.
#'
#' @param model - The [umxSimplex()] model to summarize.
#' @param digits - number of decimals to print (defaults to 2)
#' @param file - if not `NA`, name of the plot file to write
#'   (via [umxPlotSimplex()])
#' @param comparison - Optionally, a model to compare.
#' @param std - Whether to show the standardized solution (defaults to TRUE)
#' @param showRg - Whether to show A/C/E correlations (defaults to FALSE)
#' @param CIs - Whether to show confidence intervals if stored in the model
#'   (defaults to TRUE; fit with `addCI = TRUE` in [umxSimplex()] to store them)
#' @param report - Not currently used beyond markdown tables
#' (html writes trans/innov/spec tables to .html files)
#' @param returnStd - Whether to return the standardized model (defaults to FALSE)
#' @param extended - Whether to show the full unstandardized A/C/E component matrices (defaults to FALSE)
#' @param zero.print - how to print zeros (defaults to ".")
#' @param show - Deprecated compatibility switch: "std" (default) shows the
#'   standardized solution when `std = TRUE`; "raw" forces `std = FALSE`.
#' @param ... Additional parameters (unused)
#' @return - Invisibly returns the model (or the standardized model when
#'   `returnStd = TRUE`).
#' @export
#' @seealso - [umxSimplex()]
#' @family Twin Modeling Functions
#' @examples
#' \dontrun{
#' data(iqdat)
#' mzData = subset(iqdat, zygosity == "MZ")
#' dzData = subset(iqdat, zygosity == "DZ")
#' vars = paste0("IQ_age", 1:3)
#' m1 = umxSimplex(selDVs = vars, sep = "_T", dzData = dzData, mzData = mzData, tryHard = "yes")
#' umxSummary(m1)
#' }
umxSummarySimplex <- function(model, digits = 2, file = NA, comparison = NULL, std = TRUE, showRg = FALSE, CIs = TRUE, report = c("markdown", "html"), returnStd = FALSE, extended = FALSE, zero.print = ".", show = c("std", "raw"), ...) {
	show = match.arg(show)
	if (show != "std") {
		std = FALSE
	}
	report = match.arg(report)
	if (typeof(model) == "list") {
		for (thisFit in model) {
			message("Output for Model: ", thisFit$name)
			umxSummarySimplex(thisFit, digits = digits, file = file, showRg = showRg, std = std, comparison = comparison, CIs = CIs, returnStd = returnStd, extended = extended, zero.print = zero.print, report = report)
		}
		return(invisible(model))
	}
	umx_has_been_run(model, stop = TRUE)
	xmu_show_fit_or_comparison(model, comparison = comparison, digits = digits)
	selDVs = model$MZ$expectation$dims
	nVar = length(selDVs) / 2
	showModel = model
	if (std) {
		message("Standardized solution")
		showModel = xmu_standardize_Simplex(model)
	} else {
		message("Raw solution")
	}
	at = diag(showModel$top$at$values)
	ct = diag(showModel$top$ct$values)
	et = diag(showModel$top$et$values)
	as = diag(showModel$top$as$values)
	cs = diag(showModel$top$cs$values)
	es = diag(showModel$top$es$values)
	ai = diag(showModel$top$ai$values[-1, ])
	ci = diag(showModel$top$ci$values[-1, ])
	ei = diag(showModel$top$ei$values[-1, ])
	All_t = data.frame(rbind(at, ct, et), row.names = c("at", "ct", "et")); names(All_t) = selDVs[1:nVar]
	All_s = data.frame(rbind(as, cs, es), row.names = c("as", "cs", "es")); names(All_s) = selDVs[1:nVar]
	All_i = data.frame(rbind(ai, ci, ei), row.names = c("ai", "ci", "ei")); names(All_i) = selDVs[2:nVar]
	if (report == "html") {
		umx_print(All_t, digits = digits, zero.print = zero.print, file = "trans.html")
		message("Table: Transmitted Influences")
		umx_print(All_i, digits = digits, zero.print = zero.print, file = "innov.html")
		message("Table: Innovations")
		umx_print(All_s, digits = digits, zero.print = zero.print, file = "spec.html")
		message("Table: Specific Effects")
	} else {
		umx_print(All_t, digits = digits, zero.print = zero.print)
		message("Table: Transmitted Influences")
		umx_print(All_i, digits = digits, zero.print = zero.print)
		message("Table: Innovations")
		umx_print(All_s, digits = digits, zero.print = zero.print)
		message("Table: Specific Effects")
	}
	if (extended) {
		for (compName in c("A", "C", "E")) {
			compMat = model$top[[compName]]$result
			compTab = as.data.frame(compMat)
			names(compTab) = selDVs[1:nVar]
			rownames(compTab) = selDVs[1:nVar]
			umx_print(compTab, digits = digits, zero.print = zero.print)
			message("Table: ", compName, " component (unstandardized)")
		}
	}
	if (showRg) {
		toCor = function(compMat) {
			d = diag(compMat)
			if (any(!is.finite(d)) || any(d <= 0)) return(matrix(NA_real_, nrow = length(d), ncol = length(d)))
			Dinv = diag(1 / sqrt(d))
			Dinv %*% compMat %*% Dinv
		}
		for (compName in c("A", "C", "E")) {
			corTab = as.data.frame(toCor(model$top[[compName]]$result))
			names(corTab) = selDVs[1:nVar]
			rownames(corTab) = selDVs[1:nVar]
			umx_print(corTab, digits = digits, zero.print = zero.print)
			message("Table: R for ", compName, " component")
		}
	}
	if (CIs) {
		ciTab = model$output$confidenceIntervals
		if (is.null(ciTab) || length(ciTab) == 0L) {
			message("No confidence intervals stored in this model (fit with addCI = TRUE in umxSimplex() to request them).")
		} else {
			ciLabels = c(paste0("at_r", 1:nVar, "c", 1:nVar), paste0("ct_r", 1:nVar, "c", 1:nVar),
				"as_r1c1", "cs_r1c1", paste0("es_r", 1:nVar, "c", 1:nVar),
				paste0("ai_r", 2:nVar, "c", 1:(nVar - 1)), paste0("ci_r", 2:nVar, "c", 1:(nVar - 1)))
			present = intersect(ciLabels, rownames(ciTab))
			if (length(present) > 0L) {
				ciShow = as.data.frame(ciTab[present, , drop = FALSE])
				umx_print(ciShow, digits = digits, zero.print = zero.print)
				message("Table: Confidence intervals")
			}
		}
	}
	if (!is.na(file)) {
		umxPlotSimplex(model, file = file, std = std)
	}
	if (returnStd) {
		return(invisible(xmu_standardize_Simplex(model)))
	}
	return(invisible(model))
}

#' @exportS3Method umxSummary MxModelSimplex
umxSummary.MxModelSimplex <- umxSummarySimplex


#' Draw and display a graphical figure of a simplex twin model
#'
#' Options include digits (rounding), which variance component(s) to draw
#' (`component = "A"` draws only the additive-genetic simplex, the historical
#' default; `"C"`/`"E"` draw that component, `"all"` draws all three), and
#' which output format is desired.
#'
#' @aliases plot.MxModelSimplex
#' @param x The [umxSimplex()] model to display graphically
#' @param file The name of the dot file to write: NA = none; "name" = use the name of the model
#' @param digits How many decimals to include in path loadings (defaults to 2)
#' @param means Whether to show means paths (defaults to FALSE; currently unused: means are not drawn)
#' @param std Whether to standardize the model (defaults to TRUE)
#' @param component Which component(s) to draw: "A" (default), "C", "E", or "all"
#' @param format = c("current", "graphviz", "DiagrammeR", "graffle")
#' @param strip_zero Whether to strip the leading "0" and decimal point from parameter estimates (default = TRUE)
#' @param ... Optional additional parameters
#' @return - Optionally return the dot code
#' @seealso - [plot()], [umxSummary()] work for IP, CP, GxE, SAT, simplex, ACEv, or ACE model.
#' @seealso - [umxSimplex()]
#' @family Plotting functions
#' @examples
#' \dontrun{
#' data(iqdat)
#' mzData = subset(iqdat, zygosity == "MZ")
#' dzData = subset(iqdat, zygosity == "DZ")
#' selDVs = c("IQ_age1", "IQ_age2", "IQ_age3", "IQ_age4")
#' m1 = umxSimplex(selDVs = selDVs, sep = "_T", dzData = dzData, mzData = mzData)
#' # plot(m1)
#' }
#' @export
umxPlotSimplex <- function(x = NA, file = "name", digits = 2, means = FALSE, std = TRUE, component = c("A", "C", "E", "all"), format = c("current", "graphviz", "DiagrammeR", "graffle"), strip_zero = TRUE, ...) {
	# umxPlotSimplex walks across the known matrices to obviate problems with arbitrary names in label based approaches.
	if (!inherits(x, "MxModelSimplex")) {
		stop("The first parameter of umxPlotSimplex must be a umxSimplex model, you gave me a ", class(x))
	}
	format = match.arg(format)
	component = match.arg(component)
	model = x
	if (std) {
		model = xmu_standardize_Simplex(model)
	}
	nVar = dim(model$top$as$values)[[1]]
	allDims = dimnames(model$MZ$data$observed)[[2]]
	firstTwin = allDims[1:nVar]
	secondTwin = allDims[(nVar + 1):(2 * nVar)]
	stem1 = sub(".$", "", firstTwin)
	stem2 = sub(".$", "", secondTwin)
	selDVs = if (identical(stem1, stem2)) stem1 else firstTwin
	manifests = selDVs
	compMats = list(A = c("at", "ai", "as"), C = c("ct", "ci", "cs"), E = c("et", "ei", "es"))
	selComps = if (component == "all") c("A", "C", "E") else component
	latents = character(0)
	for (comp in selComps) {
		latents = c(latents, paste0(compMats[[comp]][1], 1:nVar),
			paste0(compMats[[comp]][2], 2:nVar), paste0(compMats[[comp]][3], 1:nVar))
	}
	pre = "# Latents\n"
	for (var in latents) {
		pre = paste0(pre, "\t", var, " [shape = circle];\n")
	}
	pre = paste0(pre, "\n# Manifests\n")
	for (n in c(1:nVar)) {
		pre = paste0(pre, "\n\t", selDVs[n], " [shape = square];")
	}
	out = ""
	ranks = ""
	for (comp in selComps) {
		tP = compMats[[comp]][1]
		iP = compMats[[comp]][2]
		sP = compMats[[comp]][3]
		val = round(model$top[[tP]]$values[1, 1], digits)
		out = paste0(out, "\n", tP, "1 -> ", tP, "1 [dir=both, label=\"", val, "\"]")
		out = paste0(out, ";\n", tP, "1 -> ", selDVs[1], " [label=\"1\"]")
		val = round(model$top[[sP]]$values[1, 1], digits)
		out = paste0(out, ";\n", sP, "1 -> ", sP, "1 [dir=both, label=\"", val, "\"]")
		out = paste0(out, ";\n", sP, "1 -> ", selDVs[1], " [label=\"1\"]")
		for (i in 2:nVar) {
			out = paste0(out, ";\n", iP, i, " -> ", tP, i, " [label=\"1\"]")
			out = paste0(out, ";\n", tP, i, " -> ", selDVs[i], " [label=\"1\"]")
			out = paste0(out, ";\n", sP, i, " -> ", selDVs[i], " [label=\"1\"]")
			val = round(model$top[[iP]]$values[i, i], digits)
			out = paste0(out, ";\n", iP, i, " -> ", iP, i, " [dir=both, label=\"", val, "\"]")
			val = round(model$top[[sP]]$values[i, i], digits)
			out = paste0(out, ";\n", sP, i, " -> ", sP, i, " [dir=both, label=\"", val, "\"]")
			val = round(model$top[[tP]]$values[i, i], digits)
			out = paste0(out, ";\n", tP, (i - 1), " -> ", tP, i, " [label=\"", val, "\"]")
		}
		ranks = paste0(ranks, "\n{rank=min; ", paste0(iP, 2:nVar, collapse = " "), "};")
		ranks = paste0(ranks, "\n{rank=same; ", paste0(tP, 1:nVar, collapse = " "), "};")
		ranks = paste0(ranks, "\n{rank=max; ", paste0(sP, 1:nVar, collapse = " "), "};")
	}
	ranks = paste0("\n{rank=same; ", paste0(selDVs, collapse = " "), "};", ranks)
	digraph = paste0("digraph G {\nsplines=false;\n", pre, ranks, out, "\n}")
	if (format != "current") {
		tmp = umx_set_plot_format(silent = TRUE)
		umx_set_plot_format(format)
		on.exit(umx_set_plot_format(tmp), add = TRUE)
		xmu_dot_maker(model, file, digraph, strip_zero = strip_zero)
		umx_set_plot_format(tmp)
	} else {
		xmu_dot_maker(model, file, digraph, strip_zero = strip_zero)
	}
}

#' @exportS3Method plot MxModelSimplex
plot.MxModelSimplex <- umxPlotSimplex

#' Standardize a twin simplex model
#'
#' Standardizes a fitted [umxSimplex()] model in place (on a copy): the
#' diagonal variance matrices (`at`, `ct`, `et`, `as`, `cs`, `es`) are scaled
#' to variance shares (`D^-1 X D^-1` with `D` the phenotypic SDs from the
#' fitted `ACE` algebra), and the coefficient matrices (`ai`, `ci`, `ei`)
#' are scaled by phenotypic-SD similarity (`ai_std = D^-1 ai D`), so each
#' standardized component equals `D^-1 A D^-1` (etc.) exactly. After standardisation
#' and re-evaluation, `diag(ACE)` is 1 at every wave.
#'
#' @param model an [umxSimplex()] model to standardize (single model or list)
#' @param ... Other options (unused; present for generic consistency).
#' @return - Standardized model (or list of standardized models)
#' @export
#' @seealso - [umxSimplex()]
#' @family Twin Modeling Functions
#' @examples
#' \dontrun{
#' data(iqdat)
#' mzData = subset(iqdat, zygosity == "MZ")
#' dzData = subset(iqdat, zygosity == "DZ")
#' m1  = umxSimplex(selDVs = paste0("IQ_age", 1:4), sep = "_T",
#'        dzData = dzData, mzData = mzData, tryHard = "yes")
#' mStd = xmu_standardize_Simplex(m1)
#' }
xmu_standardize_Simplex <- function(model, ...) {
	if (typeof(model) == "list") {
		out = list()
		for (i in seq_along(model)) {
			out[[i]] = xmu_standardize_Simplex(model[[i]])
		}
		names(out) = names(model)
		return(out)
	}
	if (!inherits(model, "MxModelSimplex")) {
		stop("xmu_standardize_Simplex: model must be an MxModelSimplex, you gave me a ", class(model)[1])
	}
	ACEresult = model$top$ACE$result
	if (is.null(ACEresult)) {
		stop("xmu_standardize_Simplex: model has no fitted ACE algebra result; run it first.")
	}
	phenVar = diag(ACEresult)
	if (any(!is.finite(phenVar)) || any(phenVar <= 0)) {
		stop("xmu_standardize_Simplex: phenotypic variances must be positive to standardize (got ",
			paste(round(phenVar, 4), collapse = ", "), ").")
	}
	nVar = length(phenVar)
	# Variance matrices: shares of phenotypic variance
	Dinv = diag(1 / sqrt(phenVar))
	for (matName in c("at", "ct", "et", "as", "cs", "es")) {
		model$top[[matName]]$values = Dinv %*% model$top[[matName]]$values %*% Dinv
	}
	# as/cs share one label across waves; per-wave scaling gives distinct
	# values, so give each diagonal entry its own label in the copy.
	for (matName in c("as", "cs")) {
		lab = model$top[[matName]]$labels
		for (i in 1:nVar) lab[i, i] = paste0(matName, "_r", i, "c", i)
		model$top[[matName]]$labels = lab
	}
	# Coefficient matrices: similarity scaling by phenotypic SDs, so
	# solve(I - ai_std) = D^-1 solve(I - ai) D and A_std = D^-1 A D^-1 exactly.
	phenSD = sqrt(phenVar)
	for (coefName in c("ai", "ci", "ei")) {
		model$top[[coefName]]$values = model$top[[coefName]]$values * outer(1 / phenSD, phenSD)
	}
	return(model)
}

#' @export
umx_standardize.MxModelSimplex <- xmu_standardize_Simplex


# ==============================================================================
# Longitudinal quasi-simplex and STARTS models (single-group, RAM-based)
# ==============================================================================

#' Normalise selDVs into a named list of wave-ordered domains
#'
#' @param selDVs Either a character vector of indicator names (single domain,
#'   wave order = vector order) or a named list of character vectors
#'   (multi-domain; names are domain names, waves in vector order).
#' @return A named list of character vectors, one per domain.
#' @keywords internal
#' @family xmu internal not for end user
xmu_simplexQ_domains <- function(selDVs) {
	if (is.character(selDVs)) {
		if (length(selDVs) == 0L) stop("umxSimplexQ/umxSTARTS: selDVs is empty.")
		return(list(D1 = selDVs))
	}
	if (is.list(selDVs)) {
		if (length(selDVs) == 0L) stop("umxSimplexQ/umxSTARTS: selDVs is empty.")
		domainNames = names(selDVs)
		if (is.null(domainNames)) domainNames = paste0("D", seq_along(selDVs))
		out = list()
		for (i in seq_along(selDVs)) {
			if (!is.character(selDVs[[i]]) || length(selDVs[[i]]) == 0L) {
				stop("umxSimplexQ/umxSTARTS: selDVs domain ", i, " must be a non-empty character vector of indicator names.")
			}
			out[[domainNames[i]]] = selDVs[[i]]
		}
		return(out)
	}
	stop("umxSimplexQ/umxSTARTS: selDVs must be a character vector or a named list of character vectors.")
}


#' Validate longitudinal simplex inputs
#'
#' @param selDVsList Named list of wave-ordered indicator vectors (output of
#'   `xmu_simplexQ_domains()`).
#' @param data Data frame holding the indicators.
#' @param traits Logical: `TRUE` for STARTS (minimum 4 waves for trait domains in
#'   `traitDomains`, 3 waves for other domains), `FALSE` for quasi-simplex
#'   (minimum 3 waves/domain).
#' @param g Logical: whether a general factor was requested.
#' @param traitDomains Character vector of domain names receiving a trait
#'   (only relevant when `traits = TRUE`).
#' @return Invisibly returns `TRUE`; stops with an informative message otherwise.
#' @keywords internal
#' @family xmu internal not for end user
xmu_simplexQ_check <- function(selDVsList, data, traits = FALSE, g = FALSE, traitDomains = character(0)) {
	if (!is.data.frame(data)) {
		stop("umxSimplexQ/umxSTARTS: data must be a data.frame of raw scores (covariance input is not supported in v1).")
	}
	allVars = unlist(selDVsList, use.names = FALSE)
	if (anyDuplicated(allVars)) {
		stop("umxSimplexQ/umxSTARTS: indicator names must be unique across domains: ",
			paste(allVars[anyDuplicated(allVars)], collapse = ", "))
	}
	umx_check_names(allVars, data = data, die = TRUE)
	for (vName in allVars) {
		if (!is.numeric(data[[vName]]) || is.factor(data[[vName]])) {
			stop("umxSimplexQ/umxSTARTS: column '", vName, "' must be numeric. ",
				"Ordinal/factor indicators are not supported in v1.")
		}
	}
	for (dName in names(selDVsList)) {
		nWave = length(selDVsList[[dName]])
		hasTrait = isTRUE(traits) && (dName %in% traitDomains)
		minWaves = if (hasTrait) 4L else 3L
		if (nWave < minWaves) {
			stop("umxSimplexQ/umxSTARTS: domain '", dName, "' has ", nWave,
				" wave(s); ", if (hasTrait) "STARTS" else "quasi-simplex",
				" needs at least ", minWaves, " waves per domain.")
		}
	}
	if (g && length(selDVsList) < 2L) {
		stop("umxSimplexQ/umxSTARTS: g = TRUE needs at least 2 domains (with one domain g is indistinguishable from a trait).")
	}
	invisible(TRUE)
}


#' Build RAM paths for a longitudinal quasi-simplex / STARTS model
#'
#' @description
#' Internal builder shared by [umxSimplexQ()] and [umxSTARTS()]. Returns the
#' `umxPath` list and a `spec` list recording every modelling choice made, so
#' fitting, summarising, plotting, and [umxSTARTSDropTraits()] all read from
#' one source of truth.
#'
#' @param selDVsList Named list of wave-ordered indicator vectors.
#' @param data Data frame used only for start values (observed variances).
#' @param g Logical: add a time-invariant general factor `g` (variance 1,
#'   free loading per indicator).
#' @param traits Logical: add a permanent trait per domain in `traitDomains`.
#' @param traitDomains Character vector of domain names receiving a trait
#'   (ignored when `traits = FALSE`).
#' @param error Occasion-error specification: `"constant"` (one error
#'   variance per domain) or `"wiley"` (Wiley-Wiley boundary equalities).
#' @param traitLoading `"equal"` (one free loading per trait domain, shared
#'   across waves, trait variance 1) or `"fixed"` (loadings fixed at 1,
#'   trait variance free).
#' @param arLbound Lower bound for lag-1 AR paths (default 0).
#' @param arUbound Upper bound for lag-1 AR paths (default 0.999).
#' @param traitLbound Lower bound for trait loadings in `"equal"` mode.
#' @param bridges Optional named character vector of directed domain pairs
#'   `c(fromDomain = "toDomain")` adding one lag-1 AR path from the last
#'   latent state of `fromDomain` to the first latent state of `toDomain`
#'   (label `ar_bridge_<from>_to_<to>`, bounds as for within-domain AR
#'   paths). Use to bridge an instrument swap split into two domains
#'   (e.g. `bridges = c(cards_table = "cards_comp")`); unbridged domains
#'   remain independent chains. `NULL` (default) adds no bridges.
#' @return A list with elements `paths` (list of `umxPath` objects) and
#'   `spec` (modelling choices, stored on the fitted model's `spec` slot).
#' @keywords internal
#' @family xmu internal not for end user
xmu_make_simplexQ_paths <- function(selDVsList, data, g = FALSE, traits = FALSE,
		traitDomains = character(0), error = c("constant", "wiley"),
		traitLoading = c("equal", "fixed"), arLbound = 0, arUbound = 0.999, traitLbound = 0,
		bridges = NULL) {
	error = match.arg(error)
	traitLoading = match.arg(traitLoading)
	if (traits) {
		if (length(traitDomains) == 0L) traitDomains = names(selDVsList)
		unknownDomains = setdiff(traitDomains, names(selDVsList))
		if (length(unknownDomains) > 0L) {
			stop("umxSTARTS: traitDomains not in selDVs domains: ", paste(unknownDomains, collapse = ", "))
		}
	} else {
		traitDomains = character(0)
	}
	xmu_simplexQ_check(selDVsList = selDVsList, data = data, traits = traits, g = g, traitDomains = traitDomains)
	if (length(bridges) > 0L) {
		if (!is.character(bridges) || is.null(names(bridges)) || anyNA(names(bridges)) || anyNA(bridges) ||
			any(!nzchar(names(bridges))) || any(!nzchar(bridges))) {
			stop("umxSimplexQ/umxSTARTS: 'bridges' must be a named character vector c(fromDomain = \"toDomain\") naming domains in selDVs.")
		}
		badBridgeDomains = setdiff(c(names(bridges), bridges), names(selDVsList))
		if (length(badBridgeDomains) > 0L) {
			stop("umxSimplexQ/umxSTARTS: 'bridges' names domain(s) not in selDVs: ", paste(badBridgeDomains, collapse = ", "))
		}
		if (any(names(bridges) == bridges)) {
			stop("umxSimplexQ/umxSTARTS: a bridge's from- and to-domains must differ.")
		}
		if (anyDuplicated(paste(names(bridges), bridges)) > 0L) {
			stop("umxSimplexQ/umxSTARTS: duplicate bridge(s) in 'bridges'.")
		}
	}
	if (error == "wiley") {
		for (dName in names(selDVsList)) {
			if (length(selDVsList[[dName]]) == 3L) {
				message("umxSimplexQ/umxSTARTS: Wiley errors with 3 waves collapse to the constant-error model (domain '", dName, "').")
			}
		}
	}
	paths = list()
	var1Latents = character(0)
	if (g) var1Latents = c(var1Latents, "g")
	for (dName in names(selDVsList)) {
		indicators = selDVsList[[dName]]
		nWave = length(indicators)
		stateVars = paste0("s_", indicators)
		obsVars = vapply(indicators, function(v) stats::var(data[[v]], na.rm = TRUE), numeric(1L))
		obsVars[!is.finite(obsVars) | obsVars <= 0] = 1
		meanVar = mean(obsVars)
		stateStart = 0.3 * meanVar
		errorStart = 0.1 * meanVar
		# Latent states: s_t -> y_t fixed at 1
		paths[[length(paths) + 1L]] = umxPath(stateVars, to = indicators, fixedAt = 1)
		# Lag-1 AR(1) state paths
		if (nWave >= 2L) {
			for (t in 2:nWave) {
				paths[[length(paths) + 1L]] = umxPath(stateVars[t - 1L], to = stateVars[t],
					values = 0.7, labels = paste0("ar_", dName, t), lbound = arLbound, ubound = arUbound)
			}
		}
		# State (initial + innovation) variances
		paths[[length(paths) + 1L]] = umxPath(var = stateVars, values = stateStart, lbound = 0.001)
		# Occasion errors
		if (error == "constant") {
			paths[[length(paths) + 1L]] = umxPath(var = indicators, values = errorStart,
				labels = paste0("err_", dName), lbound = 0.001)
		} else {
			errLabels = character(nWave)
			errLabels[1L] = paste0("err_", dName, "_a")
			errLabels[2L] = errLabels[1L]
			if (nWave > 3L) {
				for (t in 3:(nWave - 1L)) errLabels[t] = paste0("err_", dName, "_", t)
				errLabels[nWave] = errLabels[nWave - 1L]
			}
			if (nWave == 3L) errLabels[3L] = errLabels[1L]
			paths[[length(paths) + 1L]] = umxPath(var = indicators, values = errorStart,
				labels = errLabels, lbound = 0.001)
		}
		# General factor loadings (free per indicator, variance 1 below)
		if (g) {
			paths[[length(paths) + 1L]] = umxPath("g", to = indicators,
				values = 0.6 * sqrt(obsVars))
		}
		# Permanent domain trait (STARTS)
		if (dName %in% traitDomains) {
			traitName = paste0("trait_", dName)
			var1Latents = c(var1Latents, traitName)
			if (traitLoading == "equal") {
				paths[[length(paths) + 1L]] = umxPath(traitName, to = indicators,
					values = 0.2 * sqrt(meanVar), labels = paste0("lam_", traitName),
					lbound = traitLbound)
			} else {
				paths[[length(paths) + 1L]] = umxPath(traitName, to = indicators, fixedAt = 1)
				paths[[length(paths) + 1L]] = umxPath(var = traitName, values = 0.09 * meanVar)
				var1Latents = setdiff(var1Latents, traitName)
			}
		}
	}
	# Directed cross-domain bridges (e.g. instrument swap split into two domains)
	for (bIdx in seq_along(bridges)) {
		fromDomain = names(bridges)[bIdx]
		toDomain = unname(bridges[bIdx])
		fromIndicators = selDVsList[[fromDomain]]
		toIndicators = selDVsList[[toDomain]]
		fromState = paste0("s_", fromIndicators[length(fromIndicators)])
		toState = paste0("s_", toIndicators[1L])
		paths[[length(paths) + 1L]] = umxPath(fromState, to = toState,
			values = 0.7, labels = paste0("ar_bridge_", fromDomain, "_to_", toDomain),
			lbound = arLbound, ubound = arUbound)
	}
	if (length(var1Latents) > 0L) {
		paths[[length(paths) + 1L]] = umxPath(v1m0 = var1Latents)
	}
	allIndicators = unlist(selDVsList, use.names = FALSE)
	allStates = paste0("s_", allIndicators)
	paths[[length(paths) + 1L]] = umxPath(means = allStates, fixedAt = 0)
	paths[[length(paths) + 1L]] = umxPath(means = allIndicators)
	spec = list(selDVs = selDVsList, g = g, traits = traits, traitDomains = traitDomains,
		error = error, traitLoading = traitLoading,
		arLbound = arLbound, arUbound = arUbound, traitLbound = traitLbound, bridges = bridges)
	list(paths = paths, spec = spec)
}


#' Longitudinal quasi-simplex model with measurement-error separation
#'
#' @description
#' Fits a single- or multi-domain quasi-simplex model: each observed score is
#' a latent state plus occasion-specific measurement error, and the latent
#' state follows a lag-1 autoregressive process,
#'
#' \deqn{y_{d,t} = s_{d,t} + e_{d,t}}
#' \deqn{s_{d,t} = \beta_{d,t} s_{d,t-1} + \zeta_{d,t}}
#'
#' Separating `s` from `e` disattenuates the lag-1 paths: the reported
#' `\eqn{\beta}` values (`umxSummary`) are standardized with respect to latent
#' state variances, so they are not shrunk by measurement error the way raw
#' observed-score autoregressions are. An optional time-invariant general
#' factor `g` can be added across domains.
#'
#' @details
#' **Identification.** The loading `s -> y` is fixed at 1 at every wave. The
#' first state variance and each innovation variance are free (bounded below
#' at 0.001). Occasion errors are either constant within a domain
#' (`error = "constant"`, one variance per domain) or Wiley-Wiley
#' boundary-constrained (`error = "wiley"`: first two and last two waves
#' share an error variance, interior waves free). With 3 waves the Wiley
#' form collapses to the constant form (a message says so). Latent means are
#' fixed at 0 and observed means are free. `g`, when requested, has variance
#' 1 and a free loading per indicator, and is orthogonal to all states.
#'
#' **Data.** Raw `data.frame` scores only (full-information ML through
#' `umxRAM`). Columns named in `selDVs` need not be standardized.
#'
#' @param name The name of the model (defaults to `"simplexQ"`).
#' @param selDVs Indicator columns in `data`, wave-ordered within domain:
#'   either a character vector (single domain) or a named list of character
#'   vectors (multi-domain, list names are domain names). Domains may have
#'   different numbers of waves (minimum 3).
#' @param data Raw `data.frame` holding the indicators.
#' @param g Logical: add a time-invariant general factor across domains
#'   (default `FALSE`; needs at least 2 domains).
#' @param error Occasion-error specification: `"constant"` (default) or
#'   `"wiley"` (Wiley-Wiley boundary equalities).
#' @param arLbound Lower bound for lag-1 AR paths (default 0).
#' @param arUbound Upper bound for lag-1 AR paths (default 0.999).
#' @param bridges Optional named character vector of directed domain pairs
#'   `c(fromDomain = "toDomain")` adding one lag-1 AR path from the last
#'   latent state of `fromDomain` to the first latent state of `toDomain`
#'   (label `ar_bridge_<from>_to_<to>`, bounds as for within-domain AR
#'   paths). Use to bridge an instrument swap split into two domains
#'   (e.g. `bridges = c(cards_table = "cards_comp")`); unbridged domains
#'   remain independent chains. `NULL` (default) adds no bridges.
#' @param autoRun Whether to run the model (default from
#'   `getOption("umx_auto_run")`).
#' @param tryHard Fitting method passed to OpenMx: `"no"` uses `mxRun`,
#'   `"yes"` uses `mxTryHard`, plus `"ordinal"`, `"search"`, `"auto"`.
#' @param optimizer Optionally set the optimizer for the run (default `NULL`).
#' @return A fitted `MxModelSimplexQ` model.
#' @export
#' @family Longitudinal Simplex Functions
#' @seealso - [umxSTARTS()] for the same model with permanent traits,
#'   [umxSimplex()] for the twin simplex, [umxCLPM()] for bivariate
#'   cross-lagged panel models.
#' @references
#' * Wiley, D. E., & Wiley, M. G. (1970). The PSA causal model: A method for
#'   data analysis with multiple variables. In E. F. Borgatta & G. W. Bohrnstedt
#'   (Eds.), *Sociological Methodology* (pp. 103-133).
#' * Joreskog, K. G. (1970). Estimation and testing of simplex models.
#'   *British Journal of Mathematical and Statistical Psychology*, *23*(2),
#'   121-145.
#' @examples
#' \dontrun{
#' # Simulate a 4-wave quasi-simplex and fit it
#' set.seed(42)
#' n = 2000
#' s1 = rnorm(n, sd = sqrt(0.5))
#' s2 = 0.8 * s1 + rnorm(n, sd = sqrt(0.3))
#' s3 = 0.7 * s2 + rnorm(n, sd = sqrt(0.3))
#' s4 = 0.9 * s3 + rnorm(n, sd = sqrt(0.3))
#' df = data.frame(y1 = s1 + rnorm(n, sd = sqrt(0.2)), y2 = s2 + rnorm(n, sd = sqrt(0.2)),
#'                 y3 = s3 + rnorm(n, sd = sqrt(0.2)), y4 = s4 + rnorm(n, sd = sqrt(0.2)))
#' m1 = umxSimplexQ(selDVs = paste0("y", 1:4), data = df)
#' umxSummary(m1)
#' }
umxSimplexQ <- function(name = "simplexQ", selDVs, data, g = FALSE,
		error = c("constant", "wiley"), arLbound = 0, arUbound = 0.999, bridges = NULL,
		autoRun = getOption("umx_auto_run"),
		tryHard = c("no", "yes", "ordinal", "search", "auto"), optimizer = NULL) {
	error = match.arg(error)
	tryHard = match.arg(tryHard)
	selDVsList = xmu_simplexQ_domains(selDVs)
	built = xmu_make_simplexQ_paths(selDVsList = selDVsList, data = data, g = g,
		traits = FALSE, traitDomains = character(0), error = error,
		traitLoading = "equal", arLbound = arLbound, arUbound = arUbound, traitLbound = 0,
		bridges = bridges)
	selVars = unlist(selDVsList, use.names = FALSE)
	oldOptimizer = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldOptimizer, silent = TRUE), add = TRUE)
	if (!is.null(optimizer)) umx_set_optimizer(optimizer, silent = TRUE)
	model = umxRAM(name, built$paths, data = data[, selVars, drop = FALSE], autoRun = FALSE)
	model = xmu_simplexQ_as(model, "MxModelSimplexQ")
	model@spec = built$spec
	model = xmu_safe_run_summary(model, autoRun = autoRun, tryHard = tryHard)
	return(model)
}


#' Stable trait, autoregressive trait, and state (STARTS) model
#'
#' @description
#' Fits a longitudinal STARTS model: each observed score decomposes into a
#' permanent domain trait, a decaying lag-1 autoregressive state, and
#' occasion-specific error,
#'
#' \deqn{y_{d,t} = \lambda_{\tau,d} \tau_d + s_{d,t} + e_{d,t}}
#' \deqn{s_{d,t} = \beta_{d,t} s_{d,t-1} + \zeta_{d,t}}
#'
#' plus an optional time-invariant general factor `g` across domains,
#' \deqn{y_{d,t} = \lambda_{g,d,t} g + \lambda_{\tau,d} \tau_d + s_{d,t} + e_{d,t}}.
#' The quasi-simplex of [umxSimplexQ()] is the nested special case with all
#' trait loadings fixed at 0; [umxSTARTSDropTraits()] refits it for the
#' likelihood-ratio comparison.
#'
#' @details
#' **Identification.** Trait loadings are equal across waves within a domain
#' with trait variance 1 (`traitLoading = "equal"`, the prototype scaling),
#' or fixed at 1 with free trait variance (`traitLoading = "fixed"`, the
#' classic Kenny-Zautra scaling). Traits, `g`, and states are mutually
#' orthogonal. State and error identification follows [umxSimplexQ()]:
#' `s -> y` loadings fixed at 1, free state/innovation variances, constant
#' or Wiley-Wiley occasion errors, latent means 0, observed means free.
#' Trait domains need at least 4 waves; other domains at least 3.
#'
#' @param name The name of the model (defaults to `"STARTS"`).
#' @param selDVs Indicator columns in `data`, wave-ordered within domain:
#'   either a character vector (single domain) or a named list of character
#'   vectors (multi-domain, list names are domain names). Domains may have
#'   different numbers of waves (minimum 4 for trait domains, 3 otherwise).
#' @param data Raw `data.frame` holding the indicators.
#' @param g Logical: add a time-invariant general factor across domains
#'   (default `FALSE`; needs at least 2 domains).
#' @param error Occasion-error specification: `"constant"` (default) or
#'   `"wiley"` (Wiley-Wiley boundary equalities).
#' @param traitLoading `"equal"` (default: one free loading per trait domain,
#'   shared across waves, trait variance 1) or `"fixed"` (loadings fixed
#'   at 1, trait variance free).
#' @param traitDomains Character vector naming the domains that receive a
#'   permanent trait (default `NULL`: all domains).
#' @param arLbound Lower bound for lag-1 AR paths (default 0).
#' @param arUbound Upper bound for lag-1 AR paths (default 0.999).
#' @param traitLbound Lower bound for trait loadings in `"equal"` mode
#'   (default 0).
#' @param bridges Optional named character vector of directed domain pairs
#'   `c(fromDomain = "toDomain")` adding one lag-1 AR path from the last
#'   latent state of `fromDomain` to the first latent state of `toDomain`
#'   (label `ar_bridge_<from>_to_<to>`, bounds as for within-domain AR
#'   paths). Use to bridge an instrument swap split into two domains
#'   (e.g. `bridges = c(cards_table = "cards_comp")`); unbridged domains
#'   remain independent chains. `NULL` (default) adds no bridges.
#' @param autoRun Whether to run the model (default from
#'   `getOption("umx_auto_run")`).
#' @param tryHard Fitting method passed to OpenMx: `"no"` uses `mxRun`,
#'   `"yes"` uses `mxTryHard`, plus `"ordinal"`, `"search"`, `"auto"`.
#' @param optimizer Optionally set the optimizer for the run (default `NULL`).
#' @return A fitted `MxModelSTARTS` model.
#' @export
#' @family Longitudinal Simplex Functions
#' @seealso - [umxSimplexQ()] for the nested quasi-simplex without traits,
#'   [umxSTARTSDropTraits()] to refit it, [umxCLPM()] for bivariate
#'   cross-lagged panel models including the older STARTS1995 form.
#' @references
#' * Kenny, D. A., & Zautra, A. (1995). The trait-state-error model for
#'   multiwave data. *Journal of Consulting and Clinical Psychology*, *63*,
#'   52-59. \doi{10.1037/0022-006X.63.1.52}
#' @examples
#' \dontrun{
#' set.seed(42)
#' n = 2000
#' trait = rnorm(n, sd = 0.5)
#' s1 = rnorm(n, sd = sqrt(0.4))
#' s2 = 0.7 * s1 + rnorm(n, sd = sqrt(0.3))
#' s3 = 0.7 * s2 + rnorm(n, sd = sqrt(0.3))
#' s4 = 0.7 * s3 + rnorm(n, sd = sqrt(0.3))
#' df = data.frame(y1 = trait + s1 + rnorm(n, sd = sqrt(0.2)),
#'                 y2 = trait + s2 + rnorm(n, sd = sqrt(0.2)),
#'                 y3 = trait + s3 + rnorm(n, sd = sqrt(0.2)),
#'                 y4 = trait + s4 + rnorm(n, sd = sqrt(0.2)))
#' m1 = umxSTARTS(selDVs = paste0("y", 1:4), data = df)
#' umxSummary(m1)
#' umxCompare(m1, umxSTARTSDropTraits(m1))
#' }
umxSTARTS <- function(name = "STARTS", selDVs, data, g = FALSE,
		error = c("constant", "wiley"), traitLoading = c("equal", "fixed"),
		traitDomains = NULL, arLbound = 0, arUbound = 0.999, traitLbound = 0, bridges = NULL,
		autoRun = getOption("umx_auto_run"),
		tryHard = c("no", "yes", "ordinal", "search", "auto"), optimizer = NULL) {
	error = match.arg(error)
	traitLoading = match.arg(traitLoading)
	tryHard = match.arg(tryHard)
	selDVsList = xmu_simplexQ_domains(selDVs)
	if (is.null(traitDomains)) traitDomains = names(selDVsList)
	built = xmu_make_simplexQ_paths(selDVsList = selDVsList, data = data, g = g,
		traits = TRUE, traitDomains = traitDomains, error = error,
		traitLoading = traitLoading, arLbound = arLbound, arUbound = arUbound,
		traitLbound = traitLbound, bridges = bridges)
	selVars = unlist(selDVsList, use.names = FALSE)
	oldOptimizer = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldOptimizer, silent = TRUE), add = TRUE)
	if (!is.null(optimizer)) umx_set_optimizer(optimizer, silent = TRUE)
	model = umxRAM(name, built$paths, data = data[, selVars, drop = FALSE], autoRun = FALSE)
	model = xmu_simplexQ_as(model, "MxModelSTARTS")
	model@spec = built$spec
	model = xmu_safe_run_summary(model, autoRun = autoRun, tryHard = tryHard)
	return(model)
}


#' Drop STARTS traits: refit the nested quasi-simplex
#'
#' @description
#' Given a fitted [umxSTARTS()] model, refits the same longitudinal model
#' with all permanent-trait loadings removed (the quasi-simplex special
#' case). The two models are nested with degrees of freedom equal to the
#' number of trait domains, so `umxCompare(mSTARTS, umxSTARTSDropTraits(mSTARTS))`
#' is the classic STARTS likelihood-ratio test of whether permanent traits
#' are needed at all, with AIC/BIC alongside.
#'
#' @details
#' The nested model is the fitted STARTS model with its permanent-trait
#' latents removed from every RAM matrix (`A`, `S`, `M`, `F`) and from
#' `latentVars`: all other cells -- fitted values, bounds, equality labels,
#' bridges, and any post-build edits made with `mxModel()`/`umxModify()` --
#' are preserved exactly, and the refit starts from the STARTS estimates.
#' The data are those stored in the fitted model unless `data` supplies a
#' `data.frame` with the same indicator columns.
#'
#' @param model A fitted (or built) `MxModelSTARTS` model from [umxSTARTS()].
#' @param data Optional raw `data.frame` to refit on; defaults to the data
#'   stored in `model`.
#' @param autoRun Whether to run the refit model (default from
#'   `getOption("umx_auto_run")`).
#' @param tryHard Fitting method passed to OpenMx: `"no"` uses `mxRun`,
#'   `"yes"` uses `mxTryHard`, plus `"ordinal"`, `"search"`, `"auto"`.
#' @return A fitted `MxModelSimplexQ` model with all traits dropped.
#' @export
#' @family Longitudinal Simplex Functions
#' @seealso - [umxSTARTS()], [umxSimplexQ()], `umxCompare()`.
#' @examples
#' \dontrun{
#' # m1 = umxSTARTS(selDVs = ..., data = ...)
#' # umxCompare(m1, umxSTARTSDropTraits(m1))
#' }
umxSTARTSDropTraits <- function(model, data = NULL,
		autoRun = getOption("umx_auto_run"),
		tryHard = c("no", "yes", "ordinal", "search", "auto")) {
	tryHard = match.arg(tryHard)
	if (!inherits(model, "MxModelSTARTS")) {
		stop("umxSTARTSDropTraits: model must be an MxModelSTARTS from umxSTARTS(), you gave me a ", class(model)[1])
	}
	spec = model@spec
	if (is.null(spec) || length(spec) == 0L) {
		stop("umxSTARTSDropTraits: this model's spec slot is empty; rebuild it with umxSTARTS() so the specification can be recovered.")
	}
	if (is.null(data)) {
		data = model@data@observed
	}
	if (is.null(data)) {
		stop("umxSTARTSDropTraits: no data stored in the model; supply data = <data.frame>.")
	}
	data = as.data.frame(data)
	selVars = unlist(spec$selDVs, use.names = FALSE)
	qsModel = model
	qsModel@name = paste0(model@name, "_QS")
	# Drop trait latents from every RAM matrix (and latentVars), preserving all
	# other cells exactly: fitted values, bounds, equality labels, bridges,
	# and any post-build edits survive into the nested fit.
	dropVars = paste0("trait_", spec$traitDomains)
	if (length(dropVars) > 0L) {
		for (matName in c("A", "S", "M", "F")) {
			mat = qsModel@matrices[[matName]]
			if (!is.null(mat)) {
				for (compName in c("values", "labels", "free", "lbound", "ubound")) {
					compMat = methods::slot(mat, compName)
					if (!is.null(rownames(compMat))) {
						compMat = compMat[!(rownames(compMat) %in% dropVars), , drop = FALSE]
					}
					if (!is.null(colnames(compMat))) {
						compMat = compMat[, !(colnames(compMat) %in% dropVars), drop = FALSE]
					}
					methods::slot(mat, compName) = compMat
				}
				qsModel@matrices[[matName]] = mat
			}
		}
		qsModel@latentVars = setdiff(qsModel@latentVars, dropVars)
	}
	newSpec = spec
	newSpec$traits = FALSE
	newSpec$traitDomains = character(0)
	qsModel@spec = newSpec
	class(qsModel) = "MxModelSimplexQ"
	qsModel@data = OpenMx::mxData(observed = data[, selVars, drop = FALSE], type = "raw")
	# Fresh empty output: surgery invalidates the STARTS run stored in the model
	qsModel@output = OpenMx::mxModel(paste0(model@name, "_QS_template"))@output
	qsModel = xmu_safe_run_summary(qsModel, autoRun = autoRun, tryHard = tryHard)
	return(qsModel)
}


#' Extract AR paths and variance decomposition from a simplexQ/STARTS model
#'
#' @description
#' Internal extractor shared by the `umxSummary` methods and the variance
#' decomposition plot. Standardised paths come from
#' `OpenMx::mxStandardizeRAMpaths()`; shares are squared standardised
#' loadings for latent components and the standardised residual share for
#' occasion error, so orthogonal components sum to 100% per indicator.
#'
#' @param model A fitted `MxModelSimplexQ` or `MxModelSTARTS` model.
#' @return A list with `arPaths` (one row per lag: `domain`, `from`, `to`,
#'   `beta` disattenuated, `se`, `rawBeta`) and `decomposition` (one row per
#'   indicator: `domain`, `indicator`, `wave`, loadings and percent shares).
#' @keywords internal
#' @family xmu internal not for end user
xmu_simplex_decomposition <- function(model) {
	if (!inherits(model, "MxModelSimplexQ")) {
		stop("xmu_simplex_decomposition: model must be an MxModelSimplexQ or MxModelSTARTS, you gave me a ", class(model)[1])
	}
	spec = model@spec
	if (is.null(spec) || length(spec) == 0L) {
		stop("xmu_simplex_decomposition: this model's spec slot is empty; build it with umxSimplexQ()/umxSTARTS() first.")
	}
	stdPaths = tryCatch(OpenMx::mxStandardizeRAMpaths(model, SE = TRUE),
		error = function(e) OpenMx::mxStandardizeRAMpaths(model, SE = FALSE))
	getStd = function(mat, rowName, colName, what = "Std.Value") {
		sel = stdPaths$matrix == mat & stdPaths$row == rowName & stdPaths$col == colName
		if (!any(sel)) return(NA_real_)
		as.numeric(stdPaths[[what]][sel][1L])
	}
	arRows = list()
	decompRows = list()
	rowIdx = 0L
	for (dName in names(spec$selDVs)) {
		indicators = spec$selDVs[[dName]]
		traitName = paste0("trait_", dName)
		hasTrait = dName %in% spec$traitDomains
		for (t in seq_along(indicators)) {
			vName = indicators[t]
			stateName = paste0("s_", vName)
			gLoad = if (spec$g) getStd("A", vName, "g") else 0
			if (is.na(gLoad)) gLoad = 0
			traitLoad = if (hasTrait) getStd("A", vName, traitName) else 0
			if (is.na(traitLoad)) traitLoad = 0
			stateLoad = getStd("A", vName, stateName)
			if (is.na(stateLoad)) stateLoad = 0
			errorShare = getStd("S", vName, vName)
			if (is.na(errorShare)) errorShare = 0
			rowIdx = rowIdx + 1L
			decompRows[[rowIdx]] = data.frame(domain = dName, indicator = vName, wave = t,
				g_Load = gLoad, trait_Load = traitLoad, state_Load = stateLoad,
				pct_g = 100 * gLoad^2, pct_trait = 100 * traitLoad^2,
				pct_ar = 100 * stateLoad^2, pct_error = 100 * errorShare,
				stringsAsFactors = FALSE)
			if (t >= 2L) {
				prevState = paste0("s_", indicators[t - 1L])
				betaStd = getStd("A", stateName, prevState)
				betaSE = getStd("A", stateName, prevState, what = "Std.SE")
				rawBeta = tryCatch(as.numeric(model$A$values[stateName, prevState]),
					error = function(e) NA_real_)
				arRows[[length(arRows) + 1L]] = data.frame(domain = dName,
					from = indicators[t - 1L], to = vName,
					beta = betaStd, se = betaSE, rawBeta = rawBeta,
					stringsAsFactors = FALSE)
			}
		}
	}
	if (length(spec$bridges) > 0L) {
		for (bIdx in seq_along(spec$bridges)) {
			fromDomain = names(spec$bridges)[bIdx]
			toDomain = unname(spec$bridges[bIdx])
			fromIndicators = spec$selDVs[[fromDomain]]
			toIndicators = spec$selDVs[[toDomain]]
			fromInd = fromIndicators[length(fromIndicators)]
			toInd = toIndicators[1L]
			fromState = paste0("s_", fromInd)
			toState = paste0("s_", toInd)
			betaStd = getStd("A", toState, fromState)
			betaSE = getStd("A", toState, fromState, what = "Std.SE")
			rawBeta = tryCatch(as.numeric(model$A$values[toState, fromState]),
				error = function(e) NA_real_)
			arRows[[length(arRows) + 1L]] = data.frame(domain = paste0(fromDomain, "->", toDomain),
				from = fromInd, to = toInd,
				beta = betaStd, se = betaSE, rawBeta = rawBeta,
				stringsAsFactors = FALSE)
		}
	}
	decomposition = decompRows[[1L]]
	if (length(decompRows) > 1L) {
		for (rIdx in 2:length(decompRows)) {
			decomposition = rbind(decomposition, decompRows[[rIdx]])
		}
	}
	if (length(arRows) > 0L) {
		arPaths = arRows[[1L]]
		if (length(arRows) > 1L) {
			for (rIdx in 2:length(arRows)) {
				arPaths = rbind(arPaths, arRows[[rIdx]])
			}
		}
	} else {
		arPaths = data.frame(domain = character(0), from = character(0), to = character(0),
			beta = numeric(0), se = numeric(0), rawBeta = numeric(0), stringsAsFactors = FALSE)
	}
	list(arPaths = arPaths, decomposition = decomposition)
}


#' Report a fitted quasi-simplex / STARTS model
#'
#' @description
#' Shared reporter behind `umxSummary.MxModelSimplexQ` and
#' `umxSummary.MxModelSTARTS`: fit table, disattenuated lag-1 AR paths with
#' standard errors, and the per-wave variance decomposition (stable `g`,
#' permanent trait, AR state, occasion error shares).
#'
#' @param model A fitted `MxModelSimplexQ` or `MxModelSTARTS` model.
#' @param digits Number of decimal digits for tables (default 2).
#' @param file Optional decomposition-plot file path (default `NA`: no plot).
#' @param comparison Optional model to compare with `umxCompare` reporting.
#' @param std Logical: show disattenuated (standardized) AR paths with SEs
#'   (default `TRUE`); `FALSE` shows raw AR paths. Decomposition shares are
#'   standardized by definition in both cases.
#' @param ... Unused, for generic compatibility.
#' @return Invisibly returns `model`.
#' @keywords internal
#' @family xmu internal not for end user
xmu_simplex_summary <- function(model, digits = 2, file = NA, comparison = NULL, std = TRUE, ...) {
	umx_has_been_run(model, stop = TRUE)
	xmu_show_fit_or_comparison(model, comparison = comparison, digits = digits)
	spec = model@spec
	ext = xmu_simplex_decomposition(model)
	arTab = ext$arPaths
	if (std) {
		arShow = data.frame(Domain = arTab$domain, From = arTab$from, To = arTab$to,
			beta = round(arTab$beta, digits), SE = round(arTab$se, digits),
			stringsAsFactors = FALSE)
		arCaption = "Table: Disattenuated lag-1 AR paths (standardized)"
	} else {
		arShow = data.frame(Domain = arTab$domain, From = arTab$from, To = arTab$to,
			beta = round(arTab$rawBeta, digits), SE = NA_real_,
			stringsAsFactors = FALSE)
		arCaption = "Table: Raw lag-1 AR paths"
	}
	umx_print(arShow, digits = digits, zero.print = ".")
	message(arCaption)
	decomp = ext$decomposition
	decompShow = data.frame(Domain = decomp$domain, Indicator = decomp$indicator,
		Wave = decomp$wave, stringsAsFactors = FALSE, check.names = FALSE)
	if (spec$g) decompShow[["% g"]] = round(decomp$pct_g, digits)
	if (inherits(model, "MxModelSTARTS")) decompShow[["% trait"]] = round(decomp$pct_trait, digits)
	decompShow[["% AR state"]] = round(decomp$pct_ar, digits)
	decompShow[["% occasion error"]] = round(decomp$pct_error, digits)
	umx_print(decompShow, digits = digits, zero.print = ".")
	message("Table: Variance decomposition (%)")
	if (!is.na(file)) {
		ggplot2::ggsave(file, plot = xmu_plot_variance_decomposition(model))
	}
	return(invisible(model))
}


#' Variance decomposition plot for quasi-simplex / STARTS models
#'
#' @description
#' Internal builder behind `plot.MxModelSimplexQ` and
#' `plot.MxModelSTARTS`. Returns a stacked-bar `ggplot2` object (built
#' incrementally, never printed) showing each indicator's variance split
#' across waves, faceted by domain.
#'
#' @param model A fitted `MxModelSimplexQ` or `MxModelSTARTS` model.
#' @param digits Ignored (kept for method symmetry).
#' @return A `ggplot2` object.
#' @keywords internal
#' @family xmu internal not for end user
xmu_plot_variance_decomposition <- function(model, digits = 1) {
	spec = model@spec
	ext = xmu_simplex_decomposition(model)
	decomp = ext$decomposition
	barDF = data.frame(domain = decomp$domain, wave = decomp$wave,
		component = "AR state", pct = decomp$pct_ar, stringsAsFactors = FALSE)
	barRows = list(barDF)
	barRows[[length(barRows) + 1L]] = data.frame(domain = decomp$domain, wave = decomp$wave,
		component = "occasion error", pct = decomp$pct_error, stringsAsFactors = FALSE)
	if (spec$g) {
		barRows[[length(barRows) + 1L]] = data.frame(domain = decomp$domain, wave = decomp$wave,
			component = "g", pct = decomp$pct_g, stringsAsFactors = FALSE)
	}
	if (inherits(model, "MxModelSTARTS")) {
		barRows[[length(barRows) + 1L]] = data.frame(domain = decomp$domain, wave = decomp$wave,
			component = "trait", pct = decomp$pct_trait, stringsAsFactors = FALSE)
	}
	barDF = barRows[[1L]]
	for (rIdx in 2:length(barRows)) {
		barDF = rbind(barDF, barRows[[rIdx]])
	}
	barDF$domain = factor(barDF$domain, levels = names(spec$selDVs))
	componentLevels = c("occasion error", "AR state", "trait", "g")
	barDF$component = factor(barDF$component, levels = intersect(componentLevels, unique(barDF$component)))
	componentColors = c(g = "#1F618D", trait = "#8E44AD", "AR state" = "#E67E22",
		"occasion error" = "#BDC3C7")
	maxWave = max(barDF$wave)
	p = ggplot2::ggplot(barDF, ggplot2::aes(x = wave, y = pct, fill = component))
	p = p + ggplot2::geom_col(width = 0.72, color = "white", linewidth = 0.25)
	p = p + ggplot2::facet_wrap(~ domain)
	p = p + ggplot2::scale_x_continuous(breaks = seq_len(maxWave), labels = seq_len(maxWave))
	p = p + ggplot2::scale_y_continuous(limits = c(0, 102), breaks = seq(0, 100, by = 25))
	p = p + ggplot2::scale_fill_manual(values = componentColors[levels(barDF$component)])
	p = p + ggplot2::labs(title = "Variance decomposition", x = "Wave",
		y = "Percentage of variance (%)", fill = NULL)
	p = p + ggplot2::theme_minimal(base_size = 11)
	p = p + ggplot2::theme(legend.position = "bottom",
		axis.text.x = ggplot2::element_text(angle = 35, hjust = 1),
		panel.grid.minor = ggplot2::element_blank())
	return(p)
}


#' Summarize a quasi-simplex model
#'
#' @description
#' Reports fit, disattenuated lag-1 AR paths, and the per-wave variance
#' decomposition (`% AR state` vs `% occasion error`, plus `% g` when a
#' general factor was fitted) for a model from [umxSimplexQ()].
#'
#' @param model A fitted `MxModelSimplexQ` model.
#' @param digits Number of decimal digits (default 2).
#' @param file Optional decomposition-plot file path (default `NA`).
#' @param comparison Optional model for fit comparison reporting.
#' @param std Logical: standardized (disattenuated) AR paths (default `TRUE`).
#' @param ... Unused.
#' @return Invisibly returns `model`.
#' @family Longitudinal Simplex Functions
#' @seealso - [umxSimplexQ()], [umxSummary.MxModelSTARTS()]
#' @examples
#' \dontrun{
#' # m1 = umxSimplexQ(selDVs = ..., data = ...)
#' # umxSummary(m1)
#' }
#' @exportS3Method umxSummary MxModelSimplexQ
umxSummary.MxModelSimplexQ <- function(model, digits = 2, file = NA, comparison = NULL, std = TRUE, ...) {
	xmu_simplex_summary(model = model, digits = digits, file = file,
		comparison = comparison, std = std, ...)
}


#' Summarize a STARTS model
#'
#' @description
#' Reports fit, disattenuated lag-1 AR paths, and the per-wave four-way
#' variance decomposition (`% g` when fitted, `% trait`, `% AR state`,
#' `% occasion error`) for a model from [umxSTARTS()].
#'
#' @param model A fitted `MxModelSTARTS` model.
#' @param digits Number of decimal digits (default 2).
#' @param file Optional decomposition-plot file path (default `NA`).
#' @param comparison Optional model for fit comparison reporting.
#' @param std Logical: standardized (disattenuated) AR paths (default `TRUE`).
#' @param ... Unused.
#' @return Invisibly returns `model`.
#' @family Longitudinal Simplex Functions
#' @seealso - [umxSTARTS()], [umxSummary.MxModelSimplexQ()]
#' @examples
#' \dontrun{
#' # m1 = umxSTARTS(selDVs = ..., data = ...)
#' # umxSummary(m1)
#' }
#' @exportS3Method umxSummary MxModelSTARTS
umxSummary.MxModelSTARTS <- function(model, digits = 2, file = NA, comparison = NULL, std = TRUE, ...) {
	xmu_simplex_summary(model = model, digits = digits, file = file,
		comparison = comparison, std = std, ...)
}


#' Plot the variance decomposition of a quasi-simplex model
#'
#' @description
#' Stacked-bar plot of each indicator's standardized variance split across
#' waves (`% AR state` and `% occasion error`, plus `% g` when fitted),
#' faceted by domain. Returns a `ggplot2` object.
#'
#' @param x A fitted `MxModelSimplexQ` model.
#' @param digits Ignored (kept for method symmetry).
#' @param ... Unused.
#' @return A `ggplot2` object (not printed).
#' @family Longitudinal Simplex Functions
#' @seealso - [plot.MxModelSTARTS()], [umxSummary.MxModelSimplexQ()]
#' @examples
#' \dontrun{
#' # m1 = umxSimplexQ(selDVs = ..., data = ...)
#' # plot(m1)
#' }
#' @exportS3Method plot MxModelSimplexQ
plot.MxModelSimplexQ <- function(x, digits = 1, ...) {
	xmu_plot_variance_decomposition(model = x, digits = digits)
}


#' Plot the variance decomposition of a STARTS model
#'
#' @description
#' Stacked-bar plot of each indicator's standardized variance split across
#' waves (`% g` when fitted, `% trait`, `% AR state`, `% occasion error`),
#' faceted by domain. Returns a `ggplot2` object.
#'
#' @param x A fitted `MxModelSTARTS` model.
#' @param digits Ignored (kept for method symmetry).
#' @param ... Unused.
#' @return A `ggplot2` object (not printed).
#' @family Longitudinal Simplex Functions
#' @seealso - [plot.MxModelSimplexQ()], [umxSummary.MxModelSTARTS()]
#' @examples
#' \dontrun{
#' # m1 = umxSTARTS(selDVs = ..., data = ...)
#' # plot(m1)
#' }
#' @exportS3Method plot MxModelSTARTS
plot.MxModelSTARTS <- function(x, digits = 1, ...) {
	xmu_plot_variance_decomposition(model = x, digits = digits)
}


#' Coerce a RAM model to a simplexQ/STARTS model class by slot copy
#'
#' @description
#' `umxRAM()` returns an `MxRAMModel`, which cannot be instantiated with
#' `new()` (RAM initialization fails on an empty model), so the target
#' subclass cannot be constructed fresh. This helper instead relabels the
#' RAM model's class in place (the same device as the `MxModelGSEM`
#' coercion in `umx-package.R`), preserving every RAM slot, and initializes
#' any target-only slots (currently `spec`) to `list()`.
#'
#' @param model An `MxRAMModel` (or `MxModel`) to coerce.
#' @param className Target subclass name to construct.
#' @return The model relabeled to class `className`, with RAM slots preserved and target-only slots initialized.
#' @keywords internal
#' @family xmu internal not for end user
xmu_simplexQ_as <- function(model, className) {
	out = model
	class(out) = className
	for (slotName in setdiff(methods::slotNames(out), methods::slotNames(model))) {
		methods::slot(out, slotName) = list()
	}
	return(out)
}
