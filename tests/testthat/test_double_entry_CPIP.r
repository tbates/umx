library(umx)
library(testthat)

# Failing-first tests for umxCP_DE() and umxIP_DE() (tbates/umx#272).
# Mirrors tests/testthat/test_double_entry.r but on Common and Independent
# Pathway cores: guards, DE equate structure, threshold fixing, one small
# fit each, summary and plot dispatch.

test_that("umxCP_DE works with prepped data and equates paths", {
	data(twinData)
	twinData = umx_scale_wide_twin_data(data = twinData, varsToScale = "wt", sep = "")
	cuts = quantile(twinData$wt1, probs = 0.2, na.rm = TRUE)
	prepData = umx_make_double_entry_data(twinData, cols = list(wt = cuts), sep = "")
	mzData = prepData[prepData$zygosity %in% "MZFF", ]
	dzData = prepData[prepData$zygosity %in% "DZFF", ]

	# 1. Require at least one double-entry pair (pure continuous alone -> use umxCP)
	expect_error(
		umxCP_DE(selDVs = "wt", sep = "", dzData = dzData, mzData = mzData),
		regexp = "requires at least one double-entry pair"
	)

	# 2. Orphan _cont without adjacent _cens
	expect_error(
		umxCP_DE(selDVs = "wt_cont", sep = "", dzData = dzData, mzData = mzData),
		regexp = "needs an adjacent"
	)

	# 3. Structure with free thresholds (no fit)
	m1 = umxCP_DE(selDVs = c("wt_cont", "wt_cens"), sep = "", dzData = dzData, mzData = mzData, autoRun = FALSE, addCI = FALSE, fixCensorThresholds = "no")

	expect_true(inherits(m1, "MxModel"))
	expect_true(inherits(m1, "MxModelCP_DE"))
	expect_equal(class(m1$MZ$expectation)[[1]], "MxExpectationNormal")

	# wt_cont is row 1, wt_cens is row 2: common loadings equated
	expect_equal(m1$top$cp_loadings$labels[2, 1], m1$top$cp_loadings$labels[1, 1])
	# Specifics: cens row equated to cont row; cens factor column fixed at 0
	for (matName in c("as", "cs", "es")) {
		expect_equal(m1$top[[matName]]$labels[2, 1], m1$top[[matName]]$labels[1, 1])
		expect_equal(m1$top[[matName]]$free[2, 1], m1$top[[matName]]$free[1, 1])
		expect_equal(m1$top[[matName]]$free[2, 2], FALSE)
		expect_equal(m1$top[[matName]]$values[2, 2], 0)
	}
})

test_that("umxIP_DE works with prepped data and equates paths", {
	data(twinData)
	twinData = umx_scale_wide_twin_data(data = twinData, varsToScale = "wt", sep = "")
	cuts = quantile(twinData$wt1, probs = 0.2, na.rm = TRUE)
	prepData = umx_make_double_entry_data(twinData, cols = list(wt = cuts), sep = "")
	mzData = prepData[prepData$zygosity %in% "MZFF", ]
	dzData = prepData[prepData$zygosity %in% "DZFF", ]

	# 1. Require at least one double-entry pair (pure continuous alone -> use umxIP)
	expect_error(
		umxIP_DE(selDVs = "wt", sep = "", dzData = dzData, mzData = mzData),
		regexp = "requires at least one double-entry pair"
	)

	# 2. Orphan _cont without adjacent _cens
	expect_error(
		umxIP_DE(selDVs = "wt_cont", sep = "", dzData = dzData, mzData = mzData),
		regexp = "needs an adjacent"
	)

	# 3. Structure with free thresholds (no fit)
	m1 = umxIP_DE(selDVs = c("wt_cont", "wt_cens"), sep = "", dzData = dzData, mzData = mzData, autoRun = FALSE, addCI = FALSE, fixCensorThresholds = "no")

	expect_true(inherits(m1, "MxModel"))
	expect_true(inherits(m1, "MxModelIP_DE"))
	expect_equal(class(m1$MZ$expectation)[[1]], "MxExpectationNormal")

	# wt_cont is row 1, wt_cens is row 2: common loadings equated
	for (matName in c("ai", "ci", "ei")) {
		expect_equal(m1$top[[matName]]$labels[2, 1], m1$top[[matName]]$labels[1, 1])
	}
	# Specifics: cens row equated to cont row; cens factor column fixed at 0
	for (matName in c("as", "cs", "es")) {
		expect_equal(m1$top[[matName]]$labels[2, 1], m1$top[[matName]]$labels[1, 1])
		expect_equal(m1$top[[matName]]$free[2, 1], m1$top[[matName]]$free[1, 1])
		expect_equal(m1$top[[matName]]$free[2, 2], FALSE)
		expect_equal(m1$top[[matName]]$values[2, 2], 0)
	}
})

test_that("umxCP_DE and umxIP_DE fix censor thresholds from prep metadata", {
	data(twinData)
	twinData = umx_scale_wide_twin_data(data = twinData, varsToScale = "wt", sep = "")
	cut = -0.5
	prep = umx_make_double_entry_data(twinData, cols = list(wt = cut), sep = "")
	mzData = prep[prep$zygosity %in% "MZFF", ]
	dzData = prep[prep$zygosity %in% "DZFF", ]

	# CP_DE auto-fix from attr (no fit)
	mCP = umxCP_DE(
		selDVs = c("wt_cont", "wt_cens"), sep = "",
		mzData = mzData, dzData = dzData,
		autoRun = FALSE, addCI = FALSE,
		fixCensorThresholds = "auto"
	)
	expect_false(any(mCP$top$deviations_for_thresh$free[1, ]))
	expect_equal(as.numeric(mCP$top$deviations_for_thresh$values[1, 1]), cut)
	expect_equal(mCP$top$expMean$labels[1, "wt_cens1"], mCP$top$expMean$labels[1, "wt_cont1"])
	expect_true(isTRUE(attr(mCP, "umxDE")$fixedCensorThresholds))
	expect_true(is.null(mCP$top$constrain_Bin_var_to_1))
	expect_true(is.null(mCP$top$binLabels))

	# IP_DE auto-fix from attr (no fit)
	mIP = umxIP_DE(
		selDVs = c("wt_cont", "wt_cens"), sep = "",
		mzData = mzData, dzData = dzData,
		autoRun = FALSE, addCI = FALSE,
		fixCensorThresholds = "auto"
	)
	expect_false(any(mIP$top$deviations_for_thresh$free[1, ]))
	expect_equal(as.numeric(mIP$top$deviations_for_thresh$values[1, 1]), cut)
	expect_equal(mIP$top$expMean$labels[1, "wt_cens1"], mIP$top$expMean$labels[1, "wt_cont1"])
	expect_true(isTRUE(attr(mIP, "umxDE")$fixedCensorThresholds))
	expect_true(is.null(mIP$top$constrain_Bin_var_to_1))
	expect_true(is.null(mIP$top$binLabels))
})

test_that("umxCP_DE fits prepped data; summary and plot dispatch", {
	data(twinData)
	twinData = umx_scale_wide_twin_data(data = twinData, varsToScale = "wt", sep = "")
	cuts = quantile(twinData$wt1, probs = 0.2, na.rm = TRUE)
	prepData = umx_make_double_entry_data(twinData, cols = list(wt = cuts), sep = "")
	mzData = prepData[prepData$zygosity %in% "MZFF", ]
	dzData = prepData[prepData$zygosity %in% "DZFF", ]

	m1 = umxCP_DE(
		selDVs = c("wt_cont", "wt_cens"), sep = "",
		dzData = dzData, mzData = mzData,
		addCI = FALSE, tryHard = "yes"
	)
	expect_true(inherits(m1, "MxModelCP_DE"))
	expect_true(is.finite(m1$output$Minus2LogLikelihood))

	# Summary runs without error
	expect_error(umxSummary(m1), NA)

	# Plot keeps wt_cens, omits wt_cont
	dotOut = plot(m1)
	expect_true(any(grepl("wt_cens", dotOut)))
	expect_false(any(grepl("wt_cont", dotOut)))
})

test_that("umxIP_DE fits prepped data; summary and plot dispatch", {
	data(twinData)
	twinData = umx_scale_wide_twin_data(data = twinData, varsToScale = "wt", sep = "")
	cuts = quantile(twinData$wt1, probs = 0.2, na.rm = TRUE)
	prepData = umx_make_double_entry_data(twinData, cols = list(wt = cuts), sep = "")
	mzData = prepData[prepData$zygosity %in% "MZFF", ]
	dzData = prepData[prepData$zygosity %in% "DZFF", ]

	m1 = umxIP_DE(
		selDVs = c("wt_cont", "wt_cens"), sep = "",
		dzData = dzData, mzData = mzData,
		addCI = FALSE, tryHard = "yes"
	)
	expect_true(inherits(m1, "MxModelIP_DE"))
	expect_true(is.finite(m1$output$Minus2LogLikelihood))

	# Summary runs without error
	expect_error(umxSummary(m1), NA)

	# Plot keeps wt_cens, omits wt_cont
	dotOut = plot(m1)
	expect_true(any(grepl("wt_cens", dotOut)))
	expect_false(any(grepl("wt_cont", dotOut)))
})

test_that("two-sided umxCP_DE and umxIP_DE support fixed and free thresholds and unit-space mxRefModels df", {
	set.seed(20262)
	nMZ = 180
	nDZ = 180
	cutL = -0.85
	cutU =  0.85

	fAMZ = rnorm(nMZ)
	fCMZ = rnorm(nMZ)
	fE1MZ = rnorm(nMZ)
	fE2MZ = rnorm(nMZ)
	mzLat = data.frame(
		zyg = "MZ",
		y11 = 0.7 * fAMZ + 0.3 * fCMZ + 0.5 * fE1MZ + rnorm(nMZ, 0, 0.4),
		y12 = 0.7 * fAMZ + 0.3 * fCMZ + 0.5 * fE2MZ + rnorm(nMZ, 0, 0.4),
		y21 = 0.6 * fAMZ + 0.3 * fCMZ + 0.5 * fE1MZ + rnorm(nMZ, 0, 0.5),
		y22 = 0.6 * fAMZ + 0.3 * fCMZ + 0.5 * fE2MZ + rnorm(nMZ, 0, 0.5),
		stringsAsFactors = FALSE
	)
	fAS = rnorm(nDZ, 0, sqrt(0.5))
	fA1DZ = fAS + rnorm(nDZ, 0, sqrt(0.5))
	fA2DZ = fAS + rnorm(nDZ, 0, sqrt(0.5))
	fCDZ = rnorm(nDZ)
	fE1DZ = rnorm(nDZ)
	fE2DZ = rnorm(nDZ)
	dzLat = data.frame(
		zyg = "DZ",
		y11 = 0.7 * fA1DZ + 0.3 * fCDZ + 0.5 * fE1DZ + rnorm(nDZ, 0, 0.4),
		y12 = 0.7 * fA2DZ + 0.3 * fCDZ + 0.5 * fE2DZ + rnorm(nDZ, 0, 0.4),
		y21 = 0.6 * fA1DZ + 0.3 * fCDZ + 0.5 * fE1DZ + rnorm(nDZ, 0, 0.5),
		y22 = 0.6 * fA2DZ + 0.3 * fCDZ + 0.5 * fE2DZ + rnorm(nDZ, 0, 0.5),
		stringsAsFactors = FALSE
	)
	allDat = rbind(mzLat, dzLat)
	prep = umx_make_double_entry_data(allDat, cols = list(y1 = c(lower = cutL, upper = cutU)), sep = "")
	mzData = prep[prep$zyg == "MZ", ]
	dzData = prep[prep$zyg == "DZ", ]

	# Free two-sided thresholds check (build only)
	mCPFree = umxCP_DE(
		selDVs = c("y1_cont", "y1_cens", "y2"), sep = "",
		mzData = mzData, dzData = dzData,
		fixCensorThresholds = "no", autoRun = FALSE, addCI = FALSE
	)
	expect_true(all(mCPFree$top$deviations_for_thresh$free[1:2, 1]))
	expect_equal(as.numeric(mCPFree$top$deviations_for_thresh$lbound[2, 1]), 1e-4)

	mIPFree = umxIP_DE(
		selDVs = c("y1_cont", "y1_cens", "y2"), sep = "",
		mzData = mzData, dzData = dzData,
		fixCensorThresholds = "no", autoRun = FALSE, addCI = FALSE
	)
	expect_true(all(mIPFree$top$deviations_for_thresh$free[1:2, 1]))
	expect_equal(as.numeric(mIPFree$top$deviations_for_thresh$lbound[2, 1]), 1e-4)

	# Fixed two-sided fit for CP and IP
	mCP = umxCP_DE(
		selDVs = c("y1_cont", "y1_cens", "y2"), sep = "",
		mzData = mzData, dzData = dzData,
		fixCensorThresholds = "auto", addCI = FALSE
	)
	expect_true(is.finite(mCP$output$Minus2LogLikelihood))
	expect_false(any(mCP$top$deviations_for_thresh$free[1:2, ]))
	expect_equal(as.numeric(mCP$top$deviations_for_thresh$values[1:2, 1]), c(cutL, cutU - cutL))
	expect_equal(attr(mCP, "umxDE")$fixedCuts[["y1_cens"]], c(lower = cutL, upper = cutU))
	expect_error(umxSummary(mCP), NA)

	# Unit-space multigroup mxRefModels (requires OpenMx with unit-space multigroup ref models)
	# 2 groups x 4 twin-trait units: satPar = 2 * (4*5/2 + 4) = 28, indPar = 2 * (2*4) = 16
	if (exists("generateMultigroupUnitReferenceModels", envir = asNamespace("OpenMx"), inherits = FALSE)) {
		refsCP = mxRefModels(mCP, run = TRUE)
		smCP = summary(mCP, refModels = refsCP)
		# CP has 1 nonlinear equality constraint (Var(CP) = 1), so effective EP = estimatedParameters - 1
		expect_equal(length(omxGetParameters(refsCP$Saturated)), 28L)
		expect_equal(length(omxGetParameters(refsCP$Independence)), 16L)
		expect_equal(as.integer(smCP$ChiDoF), 28L - (as.integer(smCP$estimatedParameters) - 1L))
	} else {
		expect_error(xmu_mxRefModels(mCP, run = TRUE), "install\\.OpenMx\\(\"GenomicMx\"\\)")
		expect_error(umxFitIndices(mCP), "install\\.OpenMx\\(\"GenomicMx\"\\)")
	}

	mIP = umxIP_DE(
		selDVs = c("y1_cont", "y1_cens", "y2"), sep = "",
		mzData = mzData, dzData = dzData,
		fixCensorThresholds = "auto", addCI = FALSE
	)
	expect_true(is.finite(mIP$output$Minus2LogLikelihood))
	expect_false(any(mIP$top$deviations_for_thresh$free[1:2, ]))
	expect_equal(as.numeric(mIP$top$deviations_for_thresh$values[1:2, 1]), c(cutL, cutU - cutL))
	expect_error(umxSummary(mIP), NA)
})
