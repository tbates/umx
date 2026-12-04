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
