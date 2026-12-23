#' Purcell (2002) Bivariate GxE model: Suitable when twins differ on the moderator.
#'
#' GxE interaction models test the hypothesis that the strength of genetic 
#' and environmental influences vary parametrically across levels of a measured environment.
#' 
#' Whereas univariate [umxGxE()] models assume the twins share the moderator,
#' or have zero correlation on the moderator, [umxGxEbiv()] allows testing moderation in 
#' cases where members of a twin pair differ on the moderator (Purcell, 2002; van der Sluis et al., 2012).
#'
#' This is the same model we teach at Boulder.
#'
#' The following figure shows this bivariate GxE model as a path diagram (Twin 1 shown). Whereas
#' the univariate model incorporates the moderator in the means model, the bivariate model incorporates
#' the moderator as a first class variable, with its own ACE (or ADE) structure, shared pathways to the
#' trait of interest, and the ability to moderate both specific and shared A, C (or D), and E influences
#' on the trait of interest.
#'
#' ![](GxEbiv.png)
#'
#' Twin 1 and twin 2 A, C (or D), and E latent traits are connected in the standard fashion, with the
#' covariance of the T1 and T2 latent additive genetic traits set to `dzAr` (default 0.5) for DZ and
#' 1.0 for MZ pairs, and the second component set to `dzCr` (default 1.0 for shared environment C, or
#' 0.25 for genetic dominance D) for DZ and 1.0 for MZ pairs. For the sake of clarity, C (or D) and E
#' paths are omitted in the diagram; these mirror those for A.
#'
#' @details
#' **Two-step GxE workflow (van der Sluis, Posthuma, & Dolan, 2012):**
#' Use `umxGxEbiv()` first to test moderation on the moderator-trait cross-paths
#' (`aBeta1`, `cBeta1`, `eBeta1`). When cross-path moderation is present, univariate GxE
#' models suffer inflated false-positive rates on trait-specific moderation, whereas the
#' bivariate model controls Type I error. Conversely, if cross-path moderation can be ruled out,
#' an extended univariate moderation model ([umxGxE()]) provides substantially higher statistical
#' power to detect moderation unique to the trait. For family-level moderators shared identically
#' by both twins (`r(M1, M2) = 1`), the bivariate covariance matrix is singular and [umxGxE()]
#' must be used instead.
#'
#' **ADE moderation (`dzCr = 0.25`):**
#' Setting `dzCr = 0.25` fits an ADE bivariate moderation model (auto-named `"GxEbiv_ADE"` when
#' `name = "GxEbiv"`). Existing ACE models can also be switched dynamically via
#' `umxModify(m1, "dzCr_r1c1", value = 0.25)`. Note two structural caveats for ADE moderation:
#' (1) separating additive (\eqn{r_{DZ} = 0.5}) from dominant (\eqn{r_{DZ} = 0.25}) genetic
#' moderation across four slopes (`aBeta1`, `aBeta2`, `cBeta1`, `cBeta2`) has low power and high
#' collinearity, so prefer omnibus genetic-moderation tests (dropping A and D moderation betas
#' together) before interpreting A vs. D moderation separately; and (2) the single `dzCr` value
#' applies to both the moderator and the trait.
#'
#' **Scaling, bounds, and boundary identifiability:**
#' Always center and scale the moderator and trait (e.g., via [umx_scale_wide_twin_data()]) before
#' fitting; uncentered or extreme-scale moderators induce severe intercept-slope collinearity
#' (`a21`/`a22` vs. `aBeta1`/`aBeta2`) and inflate Hessian condition numbers. By default,
#' `lboundACE = NA` leaves Cholesky path loadings unbounded (matching [umxGxE()]): variances remain
#' non-negative because paths are squared, while avoiding boundary-trap local minima when a
#' moderated path crosses zero. If a moderator loading (`a11`, `c11`, or `e11`) drops to ~0, the
#' corresponding common (`21`, `Beta1`) and unique (`22`, `Beta2`) paths on the trait are
#' rotationally non-identified; fix the `21` and `Beta1` paths to 0 via [umxModify()] before
#' interpreting unique moderation.
#'
#' **Phenotype scaling and skewness (Murray et al., 2016):**
#' Bivariate GxE estimates are also sensitive to the measurement scale of the dependent
#' variable. When a phenotype is skewed and correlated with the moderator, mean differences
#' across the moderator fall into stretched or compressed tails of the scale, which can induce
#' spurious GxE moderation (in the direction of `sign(skew) * sign(r)`) or mask and reverse
#' true effects. Even high correlation between raw and rescaled scores (`r > 0.97`) does not
#' protect against scaling artifacts. When the DV is substantially skewed and correlated with
#' the moderator, `umxGxEbiv` emits a diagnostic warning rather than auto-transforming the DV,
#' because genuine GxE itself induces marginal non-normality and blindly normalizing can
#' attenuate true moderation. As a sensitivity check, Murray et al. (2016) recommend comparing
#' results against IRT factor scores for polytomous item-level scales or a normalizing
#' transformation (e.g., `log10`) for binary or short scales.
#'
#' @param name The name of the model (defaults to `"GxEbiv"`, or `"GxEbiv_ADE"` when `dzCr = 0.25`).
#' @param selDVs The dependent variable (e.g. `"wt"`).
#' @param selDefs The definition variable / moderator (e.g. `"ht"`).
#' @param sep Expand variable base names, i.e., `"_T"` makes `var` -> `var_T1` and `var_T2`.
#' @param dzData The DZ dataframe containing the Twin 1 and Twin 2 DV and moderator (4 columns).
#' @param mzData The MZ dataframe containing the Twin 1 and Twin 2 DV and moderator (4 columns).
#' @param lboundACE If not `NA`, lower-bound the diagonal Cholesky main-effect paths (`a11..e22`) at this value (default = `NA`, matching [umxGxE()]; set to `0` if positive diagonal loadings are desired).
#' @param lboundM If not `NA`, lower-bound the moderation beta paths (`aBeta1..eBeta2`) at this value (default = `NA`).
#' @param dropMissingDef Whether to automatically drop rows with missing definition variables (gives a warning; default = `FALSE`).
#' @param dzAr The DZ additive genetic correlation (default = `0.5`).
#' @param dzCr The DZ shared-environment or dominance correlation (default = `1` for ACE; set to `0.25` for ADE).
#' @param autoRun Whether to run the model (default), or just to create it and return without running.
#' @param tryHard Default (`"no"`) uses normal `mxRun`. `"yes"` uses `mxTryHard`. Other options: `"ordinal"`, `"search"`, `"auto"` (picks to suit the model).
#' @param optimizer Optionally set the optimizer (default `NULL` does nothing).
#' @return - GxEbiv [OpenMx::mxModel()]
#' @export
#' @family Twin Modeling Functions
#' @seealso - [plot()], [umxSummary()], [umxGxE()]
#' @references
#' - Purcell, S. (2002). Variance components models for gene-environment interaction in twin analysis. \emph{Twin Research}, 
#' \strong{6}, 554-571. \doi{10.1375/twin.5.6.554}.
#' 
#' - van der Sluis, S., Posthuma, D., & Dolan, C. V. (2012). A note on false positives and
#' power in G x E modelling of twin data. \emph{Behavior Genetics}, 
#' \strong{42}, 170-186. \doi{10.1007/s10519-011-9480-3}.
#'
#' - Murray, A. L., Molenaar, D., Johnson, W., & Krueger, R. F. (2016). Dependence of
#' Gene-by-Environment Interactions (GxE) on Scaling: Comparing the Use of Sum Scores,
#' Transformed Sum Scores and IRT Scores for the Phenotype in Tests of GxE.
#' \emph{Behavior Genetics}, \strong{46}, 552-572. \doi{10.1007/s10519-016-9783-5}.
#'
#' @examples
#' require(umx)
#' data(twinData)
#' selDVs  = "wt"
#' selDefs = "ht"
#' df = umx_scale_wide_twin_data(twinData, varsToScale = c("ht", "wt"), sep = "")
#' mzData  = subset(df, zygosity %in%  c("MZFF", "MZMM"))
#' dzData  = subset(df, zygosity %in%  c("DZFF", "DZMM", "DZOS"))
#'
#' \dontrun{
#' m1 = umxGxEbiv(selDVs = selDVs, selDefs = selDefs, 
#' 	dzData = dzData, mzData = mzData, sep = "", dropMissingDef = TRUE)
#'
#' # Fit ADE bivariate moderation
#' m1_ade = umxGxEbiv(selDVs = selDVs, selDefs = selDefs,
#' 	dzData = dzData, mzData = mzData, sep = "", dzCr = 0.25, dropMissingDef = TRUE)
#'
#' # Plot Moderation
#' umxSummaryGxEbiv(m1)
#' umxSummary(m1, location = "topright")
#' umxSummary(m1, separateGraphs = FALSE)
#' m2 = umxModify(m1, update = c("cBeta2_r1c1", "eBeta1_r1c1", "eBeta2_r1c1"), comparison = TRUE)
#'
#' # TODO: teach umxReduce to test all relevant hypotheses for umxGxEbiv
#' umxReduce(m1)
#' }
umxGxEbiv <- function(name = "GxEbiv", selDVs, selDefs, dzData, mzData, sep = NULL, lboundACE = NA, lboundM = NA, dropMissingDef = FALSE, dzAr = 0.5, dzCr = 1, autoRun = getOption("umx_auto_run"), tryHard = c("no", "yes", "ordinal", "search", "auto"), optimizer = NULL) {
	tryHard = match.arg(tryHard)
	nSib = 2
	if (!is.numeric(dzAr) || length(dzAr) != 1L || !is.finite(dzAr)) {
		stop("dzAr must be a single finite number (default 0.5)")
	}
	if (!is.numeric(dzCr) || length(dzCr) != 1L || !is.finite(dzCr)) {
		stop("dzCr must be a single finite number (default 1 for ACE, or 0.25 for ADE)")
	}
	if (isTRUE(all.equal(dzCr, 0.25)) && identical(name, "GxEbiv")) {
		name = "GxEbiv_ADE"
	}
	oldOptimizer = NULL
	if (!is.null(optimizer)) {
		oldOptimizer = umx_set_optimizer(silent = TRUE)
		umx_set_optimizer(optimizer)
		on.exit(umx_set_optimizer(oldOptimizer, silent = TRUE), add = TRUE)
	}
	if (!is.null(sep)) {
		if (length(sep) > 1) {
			stop("sep should be just one word, like '_T'. I will add 1 and 2 afterwards... \n", 
				"i.e., you have to name your variables 'obese_T1' and 'obese_T2' etc.")
		}
		selDVs  = umx_paste_names(selDVs, sep, 1:nSib)
		selDefs = umx_paste_names(selDefs, sep, 1:nSib)
	}
	if (any(selDefs %in% selDVs)) {
		warning("selDefs was found in selDVs: You probably gave me all the variables in selDVs instead of just the DEPENDENT variable")
	}
	if (length(selDVs) / nSib != 1) {
		umx_msg(selDVs)
		stop("selDVs list must be 1 variable... You tried ", length(selDVs) / nSib, " or perhaps you didn't set sep= ?")
	}
	if (length(selDefs) != 2) {
		umx_msg(selDefs)
		stop("selDefs list must be 2 variables... You tried ", length(selDefs), " or perhaps you didn't set sep = ?")
	}
	umx_check_names(selDefs, mzData)
	umx_check_names(selDefs, dzData)
	umx_check_names(selDVs, mzData)
	umx_check_names(selDVs, dzData)

	umx_check(!umx_is_cov(dzData, boolean = TRUE), "stop", "Data must be raw for umxGxEbiv")
	umx_check(!umx_is_cov(mzData, boolean = TRUE), "stop", "Data must be raw for umxGxEbiv")
	for (thisDef in selDefs) {
		if (!is.numeric(mzData[, thisDef]) || !is.numeric(dzData[, thisDef])) {
			stop("Moderator column ", omxQuotes(thisDef), " must be numeric in both mzData and dzData")
		}
	}

	# selVars is used to set the dimnames for the expectation and means ordering, so in this hand-assembled function order matters...
	# 2021-01-19: was selVars = c(selDVs, selDefs)
	# expMean variable order = m_mod, m_trait, m_mod, m_trait
	# expectations have dimnames = selVars
	selVars = c(selDefs[1], selDVs[1], selDefs[2], selDVs[2]) #MN
	# drop any unused variables and resolve missing definition variables before computing starts/diagnostics
	dzData = dzData[, selVars]
	mzData = mzData[, selVars]
	mzData = xmu_data_missing(mzData, selVars = selDefs, dropMissingDef = dropMissingDef, hint = "mzData")
	dzData = xmu_data_missing(dzData, selVars = selDefs, dropMissingDef = dropMissingDef, hint = "dzData")

	# Guard against constant or family-shared (r == 1) moderators that make the 4x4 covariance matrix singular
	modMZ1 = mzData[, selDefs[1]]
	modMZ2 = mzData[, selDefs[2]]
	modDZ1 = dzData[, selDefs[1]]
	modDZ2 = dzData[, selDefs[2]]
	sdMZ1 = stats::sd(modMZ1, na.rm = TRUE)
	sdMZ2 = stats::sd(modMZ2, na.rm = TRUE)
	sdDZ1 = stats::sd(modDZ1, na.rm = TRUE)
	sdDZ2 = stats::sd(modDZ2, na.rm = TRUE)
	if ((nrow(mzData) >= 3L && is.finite(sdMZ1) && is.finite(sdMZ2) && (sdMZ1 == 0 || sdMZ2 == 0)) ||
		(nrow(dzData) >= 3L && is.finite(sdDZ1) && is.finite(sdDZ2) && (sdDZ1 == 0 || sdDZ2 == 0))) {
		stop("Moderator has zero variance in at least one group. umxGxEbiv requires a non-constant twin-varying moderator; see umxGxE().")
	}
	rModMZ = NA_real_
	rModDZ = NA_real_
	if (nrow(mzData) >= 3L && is.finite(sdMZ1) && is.finite(sdMZ2) && sdMZ1 > 0 && sdMZ2 > 0) {
		rModMZ = stats::cor(modMZ1, modMZ2, use = "pairwise.complete.obs")
	}
	if (nrow(dzData) >= 3L && is.finite(sdDZ1) && is.finite(sdDZ2) && sdDZ1 > 0 && sdDZ2 > 0) {
		rModDZ = stats::cor(modDZ1, modDZ2, use = "pairwise.complete.obs")
	}
	if (is.finite(rModMZ) && is.finite(rModDZ) && rModMZ > 0.9999 && rModDZ > 0.9999) {
		stop("Moderator is identical across twin 1 and twin 2 (r > 0.9999 in both MZ and DZ), making the bivariate covariance matrix singular. Use umxGxE() for family-level moderators (van der Sluis et al., 2012).")
	}
	if (nrow(mzData) >= 30L && nrow(dzData) >= 30L && is.finite(rModMZ) && is.finite(rModDZ) && abs(rModMZ) < 0.02 && abs(rModDZ) < 0.02) {
		message("Note: Twin correlations on the moderator are near zero (rMZ = ", round(rModMZ, 3), ", rDZ = ", round(rModDZ, 3),
			"). For a purely twin-specific uncorrelated moderator, umxGxE() is more parsimonious and powerful.")
	}

	# Pooled MZ+DZ moments for well-scaled, non-saddle-point starting values
	modVals = c(modMZ1, modMZ2, modDZ1, modDZ2)
	dvVals  = c(mzData[, selDVs[1]], mzData[, selDVs[2]], dzData[, selDVs[1]], dzData[, selDVs[2]])
	modVar  = stats::var(modVals, na.rm = TRUE)
	if (!is.finite(modVar) || modVar <= 0) { modVar = 1 }
	dvVar   = stats::var(dvVals, na.rm = TRUE)
	if (!is.finite(dvVar) || dvVar <= 0) { dvVar = 1 }
	modMean = mean(modVals, na.rm = TRUE)
	if (!is.finite(modMean)) { modMean = 0 }
	dvMean  = mean(dvVals, na.rm = TRUE)
	if (!is.finite(dvMean)) { dvMean = 0 }
	modSD   = sqrt(modVar)
	if (nrow(mzData) >= 3L && nrow(dzData) >= 3L && is.finite(modSD) && modSD > 0 &&
		(abs(modMean) / modSD > 1.5 || modSD > 10 || modSD < 0.1)) {
		warning("Moderator appears uncentered or on an extreme scale (mean = ", round(modMean, 2), ", SD = ", round(modSD, 2),
			"). Uncentered or badly scaled moderators inflate Hessian condition numbers via intercept-slope collinearity; consider umx_scale_wide_twin_data().")
	}
	xmu_gxe_check_skew(dvVals = dvVals, modVals = modVals)

	rMT1 = NA_real_
	rMT2 = NA_real_
	m1All = c(modMZ1, modDZ1)
	t1All = c(mzData[, selDVs[1]], dzData[, selDVs[1]])
	m2All = c(modMZ2, modDZ2)
	t2All = c(mzData[, selDVs[2]], dzData[, selDVs[2]])
	if (sum(stats::complete.cases(m1All, t1All)) >= 3L &&
		isTRUE(stats::sd(m1All, na.rm = TRUE) > 0) && isTRUE(stats::sd(t1All, na.rm = TRUE) > 0)) {
		rMT1 = stats::cor(m1All, t1All, use = "pairwise.complete.obs")
	}
	if (sum(stats::complete.cases(m2All, t2All)) >= 3L &&
		isTRUE(stats::sd(m2All, na.rm = TRUE) > 0) && isTRUE(stats::sd(t2All, na.rm = TRUE) > 0)) {
		rMT2 = stats::cor(m2All, t2All, use = "pairwise.complete.obs")
	}
	rMT = mean(c(rMT1, rMT2), na.rm = TRUE)
	if (!is.finite(rMT)) { rMT = 0 }
	rMT = max(-0.85, min(0.85, rMT))
	shareFrac  = max(0.04, rMT^2)
	sgn        = if (rMT < 0) -1 else 1
	startMod   = sqrt(c(0.45, 0.20, 0.35) * modVar)
	startCross = sgn * sqrt(c(0.45, 0.20, 0.35) * shareFrac * dvVar)
	startUniq  = sqrt(c(0.45, 0.20, 0.35) * (1 - shareFrac) * dvVar)

	model = mxModel(name, 
		mxModel("top",
			umxMatrix("dzAr"  , "Full" , nrow = 1, ncol = 1, free = FALSE, values = dzAr),
			umxMatrix("dzCr"  , "Full" , nrow = 1, ncol = 1, free = FALSE, values = dzCr),
			umxMatrix("a11"   , "Lower", nrow = 1, ncol = 1, free = TRUE, values = startMod[1]), 
			umxMatrix("c11"   , "Lower", nrow = 1, ncol = 1, free = TRUE, values = startMod[2]), 
			umxMatrix("e11"   , "Lower", nrow = 1, ncol = 1, free = TRUE, values = startMod[3]),
			umxMatrix("a21"   , "Lower", nrow = 1, ncol = 1, free = TRUE, values = startCross[1]), 
			umxMatrix("c21"   , "Lower", nrow = 1, ncol = 1, free = TRUE, values = startCross[2]), 
			umxMatrix("e21"   , "Lower", nrow = 1, ncol = 1, free = TRUE, values = startCross[3]),
			umxMatrix("a22"   , "Lower", nrow = 1, ncol = 1, free = TRUE, values = startUniq[1]), 
			umxMatrix("c22"   , "Lower", nrow = 1, ncol = 1, free = TRUE, values = startUniq[2]), 
			umxMatrix("e22"   , "Lower", nrow = 1, ncol = 1, free = TRUE, values = startUniq[3]),
			umxMatrix("aBeta1", "Lower", nrow = 1, ncol = 1, free = TRUE, values = .0), 
			umxMatrix("cBeta1", "Lower", nrow = 1, ncol = 1, free = TRUE, values = .0), 
			umxMatrix("eBeta1", "Lower", nrow = 1, ncol = 1, free = TRUE, values = .0),	
			umxMatrix("aBeta2", "Lower", nrow = 1, ncol = 1, free = TRUE, values = .0), 
			umxMatrix("cBeta2", "Lower", nrow = 1, ncol = 1, free = TRUE, values = .0), 
			umxMatrix("eBeta2", "Lower", nrow = 1, ncol = 1, free = TRUE, values = .0),
			# Assemble Cholesky correlation structures for twin 1 and twin 2 
			umxMatrix("PsAmz", "Symm", nrow = 4, ncol = 4, free = FALSE, values = c(1, 0, 1.0, 0, 1, 0, 1.0, 1, 0, 1)), 
			mxAlgebra(name = "PsAdz", rbind(
				cbind(1,    0, dzAr,    0),
				cbind(0,    1,    0, dzAr),
				cbind(dzAr, 0,    1,    0),
				cbind(0, dzAr,    0,    1)
			)),
			umxMatrix("PsCmz", "Symm", nrow = 4, ncol = 4, free = FALSE, values = c(1, 0, 1.0, 0, 1, 0, 1.0, 1, 0, 1)),
			mxAlgebra(name = "PsCdz", rbind(
				cbind(1,    0, dzCr,    0),
				cbind(0,    1,    0, dzCr),
				cbind(dzCr, 0,    1,    0),
				cbind(0, dzCr,    0,    1)
			)),
			umxMatrix("expMean", "Full", nrow = 1, ncol = 4, free = TRUE, values = c(modMean, dvMean, modMean, dvMean), labels = c("m_mod", "m_trait", "m_mod", "m_trait"))
		),
		mxModel("MZ", 
			# Matrices generated to hold A, C/D, and E computed Variance Components
			# This is a Cholesky decomposition for twin 1 and twin 2 (mz and dz) 
			# note that mod1 appears in the top left part (twin 1) and mod2 in the bottom right part (twin 2)
			# Definition variables to create moderated paths (M -> T)
			umxMatrix("mod1", "Full", nrow = 1, ncol = 1, free = FALSE, labels = paste0("data.", selDefs[1])), 
			umxMatrix("mod2", "Full", nrow = 1, ncol = 1, free = FALSE, labels = paste0("data.", selDefs[2])), 
			mxAlgebra(name = "chA", 
				rbind(
					cbind(top.a11,                         0,                               0,       0),
					cbind(top.a21 + (mod1 %x% top.aBeta1), top.a22 + (mod1 %x% top.aBeta2), 0,       0),
					cbind(0,                               0,                               top.a11, 0), 
					cbind(0,                               0,                               top.a21 + (mod2 %x% top.aBeta1), top.a22 + (mod2 %x% top.aBeta2)))
			), 
			mxAlgebra(name = "chC", 
				rbind(
					cbind(top.c11,                                                       0,                               0,                              0), 
					cbind(top.c21 + (mod1 %x% top.cBeta1), top.c22 + (mod1 %x% top.cBeta2),                               0,                              0), 
					cbind(0,                                                             0,                         top.c11,                              0), 
					cbind(0,                                                             0, top.c21 + (mod2 %x% top.cBeta1), top.c22 + (mod2 %x% top.cBeta2)))
			), 
			mxAlgebra(name = "chE", 
				rbind(
					cbind(                        top.e11,                               0, 0, 0), 
					cbind(top.e21 + (mod1 %x% top.eBeta1), top.e22 + (mod1 %x% top.eBeta2), 0, 0), 
					cbind(                              0,                               0, top.e11, 0), 
					cbind(                              0,                               0, top.e21 + (mod2 %x% top.eBeta1), top.e22 + (mod2 %x% top.eBeta2)))
			), 
			mxAlgebra(name = "Amz", chA %&% top.PsAmz), 
			mxAlgebra(name = "C",   chC %&% top.PsCmz), 
			mxAlgebra(name = "E",   chE %*% t(chE)), 
			mxAlgebra(name = "expCovMZ", Amz + C + E), 
			mxData(mzData, type = "raw"), 
			mxExpectationNormal("expCovMZ", means = "top.expMean", dimnames = selVars), mxFitFunctionML()
		),
		mxModel("DZ", 
			umxMatrix("mod1", "Full", nrow = 1, ncol = 1, free = FALSE, labels = paste0("data.", selDefs[1])), # "data.defmod1"
			umxMatrix("mod2", "Full", nrow = 1, ncol = 1, free = FALSE, labels = paste0("data.", selDefs[2])), # "data.defmod2"
			mxAlgebra(name = "chA", 
				rbind(
					cbind(top.a11,                         0,                               0,       0),
					cbind(top.a21 + (mod1 %x% top.aBeta1), top.a22 + (mod1 %x% top.aBeta2), 0,       0),
					cbind(0,                               0,                               top.a11, 0), 
					cbind(0,                               0,                               top.a21 + (mod2 %x% top.aBeta1), top.a22 + (mod2 %x% top.aBeta2)))
			), 
			mxAlgebra(name = "chC", 
				rbind(
					cbind(top.c11,                                                       0,                               0,                              0), 
					cbind(top.c21 + (mod1 %x% top.cBeta1), top.c22 + (mod1 %x% top.cBeta2),                               0,                              0), 
					cbind(0,                                                             0,                         top.c11,                              0), 
					cbind(0,                                                             0, top.c21 + (mod2 %x% top.cBeta1), top.c22 + (mod2 %x% top.cBeta2)))
			), 
			mxAlgebra(name = "chE", 
				rbind(
					cbind(                        top.e11,                               0, 0, 0), 
					cbind(top.e21 + (mod1 %x% top.eBeta1), top.e22 + (mod1 %x% top.eBeta2), 0, 0), 
					cbind(                              0,                               0, top.e11, 0), 
					cbind(                              0,                               0, top.e21 + (mod2 %x% top.eBeta1), top.e22 + (mod2 %x% top.eBeta2)))
			), 
			mxAlgebra(name = "Adz", chA %&% top.PsAdz), 
			mxAlgebra(name = "C",   chC %&% top.PsCdz), 
			mxAlgebra(name = "E",   chE %*% t(chE)), 
			mxAlgebra(name = "expCovDZ", Adz + C + E), 
			mxData(dzData, type = "raw"), 
			mxExpectationNormal("expCovDZ", means = "top.expMean", dimnames = selVars), mxFitFunctionML()
		),
		mxFitFunctionMultigroup(c("MZ", "DZ"))
	)
	if (!is.na(lboundACE)) {
		model = omxSetParameters(model, labels = c("a11_r1c1", "c11_r1c1", "e11_r1c1", "a22_r1c1", "c22_r1c1", "e22_r1c1"), lbound = lboundACE)
	}
	if (!is.na(lboundM)) {
		model = omxSetParameters(model, labels = c("aBeta1_r1c1", "aBeta2_r1c1", "cBeta1_r1c1", "cBeta2_r1c1", "eBeta1_r1c1", "eBeta2_r1c1"), lbound = lboundM)
	}
	model = as(model, "MxModelGxEbiv")
	model = xmu_safe_run_summary(model, autoRun = autoRun, tryHard = tryHard)
	invisible(model)
}

#' Detect whether a umxGxEbiv model is parameterized as ADE (dzCr == 0.25)
#' @param model A [umxGxEbiv()] model.
#' @return Logical scalar.
#' @noRd
xmu_GxEbiv_isADE <- function(model) {
	if (is.null(model$top$dzCr)) {
		return(FALSE)
	}
	isTRUE(all.equal(unname(model$top$dzCr$values[1, 1]), 0.25))
}

#' Summarize a bivariate GxE twin model
#'
#' `umxSummaryGxEbiv` summarizes a bivariate moderation model, as returned by [umxGxEbiv()].
#'
#' @aliases umxSummary.MxModelGxEbiv
#' @param model A fitted [umxGxEbiv()] model to summarize
#' @param std Whether to show the standardized model (not implemented! TRUE)
#' @param CIs Confidence intervals (FALSE)
#' @param xlab label for the x-axis of plot
#' @param location default = "topleft"
#' @param comparison mxCompare model with this model if offered up (default = NULL).
#' @param reduce  Whether to run and tabulate a complete model reduction...(Defaults to FALSE)
#' @param separateGraphs Std and raw plots in separate graphs? (default = FALSE)
#' @param report markdown or html (html opens in browser)
#' @param digits round to how many digits (default = 2)
#' @param returnStd Whether to return the standardized form of the model (default = FALSE)
#' @param ... Optional additional parameters
#' @return - optional [OpenMx::mxModel()]
#' @family Twin Modeling Functions
#' @export
#' @seealso - \code{\link{umxGxEbiv}()}, [plot()], [umxSummary()] work for IP, CP, GxE, and ACE models.
#' @references <https://github.com/tbates/umx>, <https://tbates.github.io>
#' @examples
#' data(twinData)
#' df = umx_scale_wide_twin_data(twinData, varsToScale = c("ht", "wt"), sep = "")
#' mzData  = subset(df, zygosity %in% c("MZFF", "MZMM"))
#' dzData  = subset(df, zygosity %in% c("DZFF", "DZMM", "DZOS"))
#'
#' \dontrun{
#' m1 = umxGxEbiv(selDVs = "wt", selDefs = "ht", 
#' 	dzData = dzData, mzData = mzData, sep = "", dropMissingDef = TRUE)
#' # Plot Moderation
#' umxSummary(m1)
#' umxSummary(m1, location = "topright")
#' umxSummary(m1, separateGraphs = FALSE)
#' }
umxSummaryGxEbiv <- function(model = NULL, digits = 2, xlab = NA, location = "topleft", separateGraphs = FALSE, comparison = NULL, std = NULL, reduce = FALSE, CIs = NULL, report = c("markdown", "html"), returnStd = NULL, ...) {
	message("umxSummaryGxEbiv is beta code: You likely might also want to run summary(model) ")
	report = match.arg(report)
	umx_has_been_run(model, stop = TRUE)
	
	if (any(!is.null(c(returnStd, std, CIs)))) {
		message("For GxE, returnStd, extended, std, or CIs are not yet implemented...")
	}

	xmu_show_fit_or_comparison(model, comparison = comparison, digits = digits)

	isADE = xmu_GxEbiv_isADE(model)
	cLab = if (isADE) "d" else "c"
	if (isADE) {
		message("ADE model (dzCr = 0.25). Underlying OpenMx parameter labels remain c11_r1c1, cBeta1_r1c1, etc. for umxModify().")
	}

	# TODO umxSummaryGxEbiv these already exist if a_std exists..
	# TODO replace all this with umx_standardizeGxEbiv
	# Calculate standardized variance components

	tmp = cbind(model$top.aBeta1$values, model$top.cBeta1$values, model$top.eBeta1$values)
	tmp = data.frame(tmp)
	names(tmp) = c("aBeta1", paste0(cLab, "Beta1"), "eBeta1")
	message("a, ", cLab, ", and e Betas on the common paths")
	umx_print(tmp, digits = digits)
	
	tmp = cbind(model$top.aBeta2$values, model$top.cBeta2$values, model$top.eBeta2$values)
	tmp = data.frame(tmp)
	message("a, ", cLab, ", and e Betas on the unique paths")
	names(tmp) = c("aBeta2", paste0(cLab, "Beta2"), "eBeta2")
	umx_print(tmp, digits = digits)

	tmp = rbind(
		cbind(model$top$a11$values, NA                  , model$top$c11$values, NA                  , model$top$e11$values, NA),
		cbind(model$top$a21$values, model$top$a22$values, model$top$c21$values, model$top$c22$values, model$top$e21$values, model$top$e22$values)
	)
	tmp = data.frame(tmp)
	names(tmp) = c("a1", "a2", paste0(cLab, "1"), paste0(cLab, "2"), "e1", "e2")
	umx_print(tmp, digits = digits)

	# Flag rotational non-identifiability when a moderator component loading is ~0 while its trait cross-path is non-zero
	compDefs = list(
		list(label = "A", x11 = model$top$a11$values[1, 1], x21 = model$top$a21$values[1, 1], xB1 = model$top$aBeta1$values[1, 1], drop = "c('a21_r1c1', 'aBeta1_r1c1')"),
		list(label = if (isADE) "D" else "C", x11 = model$top$c11$values[1, 1], x21 = model$top$c21$values[1, 1], xB1 = model$top$cBeta1$values[1, 1], drop = "c('c21_r1c1', 'cBeta1_r1c1')"),
		list(label = "E", x11 = model$top$e11$values[1, 1], x21 = model$top$e21$values[1, 1], xB1 = model$top$eBeta1$values[1, 1], drop = "c('e21_r1c1', 'eBeta1_r1c1')")
	)
	for (cd in compDefs) {
		if (is.finite(cd$x11) && is.finite(cd$x21) && is.finite(cd$xB1) &&
			abs(cd$x11) < 1e-3 && max(abs(cd$x21), abs(cd$xB1)) > 0.01) {
			message("Note: Moderator loading for ", cd$label, " is near zero (", round(cd$x11, 4),
				"), making common and unique ", cd$label, " trait paths rotationally non-identified. Consider fixing ",
				cd$drop, " to 0 via umxModify().")
		}
	}

	if (reduce) {
		stop("Sorry, umxReduce not yet implemented for umxGxEbiv")
		# TODO umxReduce not yet implemented for umxGxEbiv!
		umxReduce(model = model, report = report)
	}
	invisible(model)
}

#' @export
umxSummary.MxModelGxEbiv <- umxSummaryGxEbiv


#' Moderator values pooled from a GxEbiv model
#'
#' Collects the unique sorted moderator values over both twins and zygosities,
#' used as the x-axis when plotting moderation.
#'
#' @param model A [umxGxEbiv()] model (fitted or not).
#' @return Sorted unique moderator values.
xmu_GxEbiv_moderatorValues <- function(model) {
	mzData  = model$MZ$data$observed
	dzData  = model$DZ$data$observed
	selDefs = c(sub("^data\\.", "", model$MZ$mod1$labels), sub("^data\\.", "", model$MZ$mod2$labels))
	mzdef1 = as.vector(mzData[, selDefs[1]])
	mzdef2 = as.vector(mzData[, selDefs[2]])
	dzdef1 = as.vector(dzData[, selDefs[1]])
	dzdef2 = as.vector(dzData[, selDefs[2]])
	allValuesOfDefVar = c(mzdef1, mzdef2, dzdef1, dzdef2)
	vals = sort(unique(allValuesOfDefVar))
	vals[!is.na(vals)]
}

#' Variance components across moderator values for a GxEbiv model
#'
#' Computes raw and standardized A, C (or D), E variance of the trait at each
#' moderator value from the model's path estimates.
#'
#' @param model A [umxGxEbiv()] model (fitted or not).
#' @param moderatorValues Moderator values at which to compute variances.
#' @return A list with `raw` (Va, Vc or Vd, Ve, Vt columns) and `std` matrices.
xmu_GxEbiv_variances <- function(model, moderatorValues) {
	a21 = model$top.a21$values
	a22 = model$top.a22$values
	Ba1 = model$top.aBeta1$values
	Ba2 = model$top.aBeta2$values

	c21 = model$top.c21$values
	c22 = model$top.c22$values
	Bc1 = model$top.cBeta1$values
	Bc2 = model$top.cBeta2$values

	e21 = model$top.e21$values
	e22 = model$top.e22$values
	Be1 = model$top.eBeta1$values
	Be2 = model$top.eBeta2$values	

	Va  = (c(a21) + moderatorValues * c(Ba1))^2 + (c(a22) + moderatorValues * c(Ba2))^2
	Vc  = (c(c21) + moderatorValues * c(Bc1))^2 + (c(c22) + moderatorValues * c(Bc2))^2
	Ve  = (c(e21) + moderatorValues * c(Be1))^2 + (c(e22) + moderatorValues * c(Be2))^2
	Vt  = Va + Vc + Ve

	secondCol = if (xmu_GxEbiv_isADE(model)) "Vd" else "Vc"
	out    = as.matrix(cbind(Va, Vc, Ve, Vt))
	colnames(out) = c("Va", secondCol, "Ve", "Vt")
	outStd = as.matrix(cbind(Va / Vt, Vc / Vt, Ve / Vt))
	colnames(outStd) = c("Va", secondCol, "Ve")
	list(raw = out, std = outStd)
}


#' Plot the results of a bivariate GxE test for moderation of ACE or ADE components.
#'
#' Plot GxEbiv results (bivariate environmental moderation of ACE or ADE components).
#' Options include plotting the raw and standardized graphs separately, or in a combined panel.
#' You can also set the label for the x axis (xlab), and choose the location of the legend.
#'
#' @aliases plot.MxModelGxEbiv
#' @param x A fitted [umxGxEbiv()] model to plot
#' @param xlab String to use for the x label (default = NA, which will use the variable name)
#' @param location Where to plot the legend (default = "topleft")
#' see ?legend for alternatives like bottomright
#' @param separateGraphs (default = FALSE)
#' @param moderatorValues Moderator values at which to plot (default = NULL, uses the observed values)
#' @param ... Optional additional parameters
#' @return None
#' @family Plotting functions
#' @export
#' @seealso - [plot()], [umxSummary()] work for IP, CP, GxE, SAT, and ACE models.
#' @seealso - [umxGxEbiv()]
#' @references <https://tbates.github.io>
#' @examples
#' require(umx)
#' data(twinData)
#' \dontrun{
#' selDVs  = "wt"; selDefs = "ht"
#' df = umx_scale_wide_twin_data(data = twinData, varsToScale = c("ht", "wt"), sep = "")
#' mzData  = subset(df, zygosity %in%  c("MZFF", "MZMM"))
#' dzData  = subset(df, zygosity %in%  c("DZFF", "DZMM", "DZOS"))
#'
#' m1 = umxGxEbiv(selDVs = selDVs, selDefs = selDefs, 
#' 	dzData = dzData, mzData = mzData, sep = "", dropMissingDef = TRUE)
#' # Plot Moderation
#' plot(m1)
#' umxPlotGxEbiv(m1, xlab = "ht", separateGraphs = TRUE, location = "topleft")
#' }
umxPlotGxEbiv <- function(x, xlab = NA, location = "topleft", separateGraphs = FALSE, moderatorValues = NULL, ...) {
	if (class(x)[[1]] != "MxModelGxEbiv") {
		stop("The first parameter of umxPlotGxEbiv must be a umxGxEbiv model, you gave me a ", class(x))
	}
	model = x # to remind us that x has to be a umxGxEbiv model
	if (is.null(moderatorValues)) {
		defVarValues = xmu_GxEbiv_moderatorValues(model)
	} else {
		defVarValues = moderatorValues
	}
	if (is.na(xlab)) {
		defName = sub("^data\\.", "", model$MZ$mod1$labels)
		xlab = sub("(_T)?[0-9]$", "", defName)
	}
	comp = xmu_GxEbiv_variances(model, defVarValues)
	out = comp$raw
	outStd = comp$std

	isADE = xmu_GxEbiv_isADE(model)
	cLab = if (isADE) "d" else "c"

	mainTab = data.frame(rbind(
		cbind(model$top.a11$values, NA, model$top.c11$values, NA, model$top.e11$values, NA),
		cbind(model$top.a21$values, model$top.a22$values, model$top.c21$values, model$top.c22$values, model$top.e21$values, model$top.e22$values)
	))
	names(mainTab) = c("a1", "a2", paste0(cLab, "1"), paste0(cLab, "2"), "e1", "e2")
	row.names(mainTab) = c("moderator", "trait")
	umx_print(mainTab, digits = 2)

	betaTab = data.frame(rbind(
		cbind(model$top.aBeta1$values, model$top.cBeta1$values, model$top.eBeta1$values),
		cbind(model$top.aBeta2$values, model$top.cBeta2$values, model$top.eBeta2$values)
	))
	names(betaTab) = c("aBeta", paste0(cLab, "Beta"), "eBeta")
	row.names(betaTab) = c("common paths", "unique paths")
	umx_print(betaTab, digits = 2)

	if (!separateGraphs) {
		graphics::par(mfrow = c(1, 2)) # one row, two columns for raw and std variance
	}
	acergb = c("red", "green", "blue", "black")
	legRaw = if (isADE) c("additive (A)", "dominance (D)", "unique (E)", "total") else c("genetic", "shared", "unique", "total")
	legStd = legRaw[1:3]
	graphics::matplot(x = defVarValues, y = out, type = "l", lty = 1:4, col = acergb, xlab = xlab, ylab = "Variance", main = "Raw Moderation Effects")
	graphics::legend(location, legend = legRaw, lty = 1:4, col = acergb)
	graphics::matplot(defVarValues, outStd, type = "l", lty = 1:3, col = acergb[1:3], ylim = 0:1, xlab = xlab, ylab = "Standardized Variance", main = "Standardized Moderation Effects")
	graphics::legend(location, legend = legStd, lty = 1:3, col = acergb[1:3])
	graphics::par(mfrow = c(1, 1)) # back to black
}

#' @export
plot.MxModelGxEbiv <- umxPlotGxEbiv
