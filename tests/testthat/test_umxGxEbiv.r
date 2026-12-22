library(testthat)
library(umx)
library(OpenMx)

# Fixes: lboundM targets the betas; starts follow the data; symmetric input
# checks; quiet build; summary labels betas by path, honors digits, returns
# the model, and drops the dead file parameter; ADE support (dzAr/dzCr),
# lboundACE = NA default, singularity/scaling guards, and rotational identifiability note.
test_that("GxEbiv lboundACE defaults to NA, explicit lboundACE works, and lboundM targets the beta paths", {
	set.seed(31)
	nFam = 60
	zygosity = sample(c("MZFF", "MZMM", "DZFF", "DZMM"), nFam, replace = TRUE)
	ht1 = rnorm(nFam, mean = 0, sd = 1)
	ht2 = 0.5 * ht1 + rnorm(nFam, sd = 0.86)
	wt1 = rnorm(nFam, mean = 0, sd = 1)
	wt2 = rnorm(nFam, mean = 0, sd = 1)
	data = data.frame(zygosity = zygosity, ht1 = ht1, ht2 = ht2, wt1 = wt1, wt2 = wt2)
	mz = subset(data, zygosity %in% c("MZFF", "MZMM"))
	dz = subset(data, zygosity %in% c("DZFF", "DZMM"))
	m = withCallingHandlers(
		umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = dz, mzData = mz, sep = "", dropMissingDef = TRUE, autoRun = FALSE),
		message = function(m) invokeRestart("muffleMessage"))
	expect_true(is.na(m$top$a11$lbound[[1]]))
	expect_true(is.na(m$top$c11$lbound[[1]]))
	expect_true(is.na(m$top$a22$lbound[[1]]))
	expect_true(is.na(m$top$aBeta1$lbound[[1]]))

	m2 = withCallingHandlers(
		umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = dz, mzData = mz, sep = "", dropMissingDef = TRUE, autoRun = FALSE, lboundACE = 0, lboundM = -0.5),
		message = function(m) invokeRestart("muffleMessage"))
	for (nm in c("aBeta1", "aBeta2", "cBeta1", "cBeta2", "eBeta1", "eBeta2")) {
		expect_equal(unname(m2$top[[nm]]$lbound[[1]]), -0.5)
	}
	for (nm in c("a11", "c11", "e11", "a22", "c22", "e22")) {
		expect_equal(unname(m2$top[[nm]]$lbound[[1]]), 0)
	}
})

test_that("GxEbiv checks var names, raw data, numeric defs, and dzAr/dzCr", {
	set.seed(32)
	nFam = 60
	zygosity = sample(c("MZFF", "MZMM", "DZFF", "DZMM"), nFam, replace = TRUE)
	ht1 = rnorm(nFam, mean = 0, sd = 1)
	ht2 = 0.5 * ht1 + rnorm(nFam, sd = 0.86)
	wt1 = rnorm(nFam, mean = 0, sd = 1)
	wt2 = rnorm(nFam, mean = 0, sd = 1)
	data = data.frame(zygosity = zygosity, ht1 = ht1, ht2 = ht2, wt1 = wt1, wt2 = wt2)
	mz = subset(data, zygosity %in% c("MZFF", "MZMM"))
	dz = subset(data, zygosity %in% c("DZFF", "DZMM"))
	mzBad = mz
	mzBad$wt1 = NULL
	expect_error(withCallingHandlers(
		umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = dz, mzData = mzBad, sep = "", dropMissingDef = TRUE, autoRun = FALSE),
		message = function(m) invokeRestart("muffleMessage")), "wt1")
	expect_error(withCallingHandlers(
		umxGxEbiv(selDVs = c("wt1", "wt2"), selDefs = "ht", dzData = dz, mzData = mz, sep = NULL, dropMissingDef = TRUE, autoRun = FALSE),
		message = function(m) invokeRestart("muffleMessage")), "must be 2")

	# Raw data required for mzData as well as dzData
	mzCov = cov(mz[, c("ht1", "wt1", "ht2", "wt2")])
	expect_error(
		umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = dz, mzData = mzCov, sep = "", autoRun = FALSE),
		"raw")

	# Non-numeric moderator rejected
	mzChar = mz
	mzChar$ht1 = as.character(mzChar$ht1)
	expect_error(
		umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = dz, mzData = mzChar, sep = "", autoRun = FALSE),
		"numeric")

	# Invalid dzAr / dzCr rejected
	expect_error(umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = dz, mzData = mz, sep = "", dzAr = NA, autoRun = FALSE), "dzAr")
	expect_error(umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = dz, mzData = mz, sep = "", dzCr = c(1, 0.25), autoRun = FALSE), "dzCr")
})

test_that("GxEbiv guards against shared/constant moderators and warns on uncentered moderators", {
	set.seed(35)
	nFam = 80
	zygosity = rep(c("MZFF", "DZFF"), each = nFam / 2)
	ht1 = rnorm(nFam)
	wt1 = rnorm(nFam)
	wt2 = rnorm(nFam)

	# Identical twin moderator (r == 1 in both MZ and DZ) -> stop pointing to umxGxE()
	sharedDF = data.frame(zygosity = zygosity, ht1 = ht1, ht2 = ht1, wt1 = wt1, wt2 = wt2)
	expect_error(
		umxGxEbiv(selDVs = "wt", selDefs = "ht",
			dzData = subset(sharedDF, zygosity == "DZFF"),
			mzData = subset(sharedDF, zygosity == "MZFF"),
			sep = "", autoRun = FALSE),
		"umxGxE")

	# Zero-variance moderator -> stop
	constDF = data.frame(zygosity = zygosity, ht1 = rep(5, nFam), ht2 = rep(5, nFam), wt1 = wt1, wt2 = wt2)
	expect_error(
		umxGxEbiv(selDVs = "wt", selDefs = "ht",
			dzData = subset(constDF, zygosity == "DZFF"),
			mzData = subset(constDF, zygosity == "MZFF"),
			sep = "", autoRun = FALSE),
		"zero variance")

	# Uncentered moderator -> warning recommending umx_scale_wide_twin_data()
	uncentDF = data.frame(zygosity = zygosity, ht1 = ht1 + 50, ht2 = 0.5 * ht1 + rnorm(nFam, sd = 0.86) + 50, wt1 = wt1, wt2 = wt2)
	expect_warning(withCallingHandlers(
		umxGxEbiv(selDVs = "wt", selDefs = "ht",
			dzData = subset(uncentDF, zygosity == "DZFF"),
			mzData = subset(uncentDF, zygosity == "MZFF"),
			sep = "", autoRun = FALSE),
		message = function(m) invokeRestart("muffleMessage")),
		"umx_scale_wide_twin_data")
})

test_that("GxEbiv build is quiet", {
	set.seed(33)
	nFam = 60
	zygosity = sample(c("MZFF", "MZMM", "DZFF", "DZMM"), nFam, replace = TRUE)
	ht1 = rnorm(nFam, mean = 0, sd = 1)
	ht2 = 0.5 * ht1 + rnorm(nFam, sd = 0.86)
	wt1 = rnorm(nFam, mean = 0, sd = 1)
	wt2 = rnorm(nFam, mean = 0, sd = 1)
	data = data.frame(zygosity = zygosity, ht1 = ht1, ht2 = ht2, wt1 = wt1, wt2 = wt2)
	mz = subset(data, zygosity %in% c("MZFF", "MZMM"))
	dz = subset(data, zygosity %in% c("DZFF", "DZMM"))
	msgs = character(0)
	withCallingHandlers(
		umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = dz, mzData = mz, sep = "", dropMissingDef = TRUE, autoRun = FALSE),
		message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
	expect_false(any(grepl("selDVs:", msgs, fixed = TRUE)))
})

test_that("GxEbiv starts follow pooled data, stay off zero C/D saddle point, and match r(M,T) sign", {
	set.seed(34)
	nFam = 80
	zygosity = rep(c("MZFF", "DZFF"), each = nFam / 2)
	ht1 = rnorm(nFam, mean = 0, sd = 2)
	ht2 = 0.5 * ht1 + rnorm(nFam, sd = 1.7)
	# Negative moderator-trait correlation
	wt1 = -0.6 * ht1 + rnorm(nFam, sd = 1.2)
	wt2 = -0.6 * ht2 + rnorm(nFam, sd = 1.2)
	data = data.frame(zygosity = zygosity, ht1 = ht1, ht2 = ht2, wt1 = wt1, wt2 = wt2)
	mz = subset(data, zygosity == "MZFF")
	dz = subset(data, zygosity == "DZFF")
	m = withCallingHandlers(
		umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = dz, mzData = mz, sep = "", dropMissingDef = TRUE, autoRun = FALSE),
		message = function(m) invokeRestart("muffleMessage"))

	modVals = c(mz$ht1, mz$ht2, dz$ht1, dz$ht2)
	dvVals  = c(mz$wt1, mz$wt2, dz$wt1, dz$wt2)
	modVar  = var(modVals)
	dvVar   = var(dvVals)
	modMean = mean(modVals)
	dvMean  = mean(dvVals)

	a11 = unname(m$top$a11$values[[1]])
	c11 = unname(m$top$c11$values[[1]])
	e11 = unname(m$top$e11$values[[1]])
	a21 = unname(m$top$a21$values[[1]])
	c21 = unname(m$top$c21$values[[1]])
	e21 = unname(m$top$e21$values[[1]])
	a22 = unname(m$top$a22$values[[1]])
	c22 = unname(m$top$c22$values[[1]])
	e22 = unname(m$top$e22$values[[1]])

	expect_equal(a11^2 + c11^2 + e11^2, modVar, tolerance = 1e-8)
	expect_equal(a21^2 + c21^2 + e21^2 + a22^2 + c22^2 + e22^2, dvVar, tolerance = 1e-8)
	expect_gt(c11, 0)
	expect_gt(c22, 0)
	expect_lt(a21, 0)
	expect_lt(c21, 0)
	expect_equal(unname(m$top$aBeta1$values[[1]]), 0)
	expect_equal(unname(m$top$expMean$values[1, ]), c(modMean, dvMean, modMean, dvMean), tolerance = 1e-8)
})

test_that("GxEbiv 1-row build has finite starts", {
	oneMZ = data.frame(ht1 = 1.5, wt1 = 0, ht2 = 1.5, wt2 = 0)
	oneDZ = data.frame(ht1 = 1.5, wt1 = 0, ht2 = 1.5, wt2 = 0)
	m = withCallingHandlers(
		umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = oneDZ, mzData = oneMZ, sep = "", dropMissingDef = TRUE, autoRun = FALSE),
		message = function(m) invokeRestart("muffleMessage"))
	expect_true(all(is.finite(c(m$top$a11$values, m$top$a21$values, m$top$c11$values, m$top$expMean$values))))
})

test_that("GxEbiv ADE parameterization (dzCr = 0.25), custom dzAr, and umxModify switching work", {
	oneMZ = data.frame(ht1 = 0.5, wt1 = 0.1, ht2 = -0.3, wt2 = 0.2)
	oneDZ = data.frame(ht1 = 0.2, wt1 = -0.1, ht2 = 0.4, wt2 = 0.3)

	mADE = withCallingHandlers(
		umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = oneDZ, mzData = oneMZ, sep = "", dzCr = 0.25, autoRun = FALSE),
		message = function(m) invokeRestart("muffleMessage"))
	expect_equal(mADE$name, "GxEbiv_ADE")
	expect_equal(unname(mADE$top$dzCr$values[1, 1]), 0.25)
	expect_equal(unname(mxEval(top.PsCmz, mADE))[1, 3], 1.0)
	expect_equal(unname(mxEval(top.PsCdz, mADE, compute = TRUE))[1, 3], 0.25)
	expect_equal(unname(mxEval(top.PsCdz, mADE, compute = TRUE))[2, 4], 0.25)

	# Custom dzAr propagates into PsAdz
	mCustomA = withCallingHandlers(
		umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = oneDZ, mzData = oneMZ, sep = "", dzAr = 0.6, autoRun = FALSE),
		message = function(m) invokeRestart("muffleMessage"))
	expect_equal(unname(mxEval(top.PsAdz, mCustomA, compute = TRUE))[1, 3], 0.6)
	expect_equal(unname(mxEval(top.PsAdz, mCustomA, compute = TRUE))[2, 4], 0.6)

	# Dynamic switching via umxModify("dzCr_r1c1", value = 0.25)
	mACE = withCallingHandlers(
		umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = oneDZ, mzData = oneMZ, sep = "", dzCr = 1, autoRun = FALSE),
		message = function(m) invokeRestart("muffleMessage"))
	mACE = omxSetParameters(mACE, labels = names(omxGetParameters(mACE)), free = FALSE)
	mACE = mxRun(mACE, silent = TRUE)
	mSwitched = umxModify(mACE, update = "dzCr_r1c1", value = 0.25, free = FALSE, autoRun = TRUE)
	expect_equal(unname(mSwitched$top$dzCr$values[1, 1]), 0.25)
	expect_equal(unname(mSwitched$DZ$C$result[1, 3]), 0.25 * unname(mSwitched$MZ$C$result[1, 3]), tolerance = 1e-8)
})

test_that("GxEbiv ADE converges cleanly and outperforms ACE on simulated ADE data", {
	set.seed(101)
	simBivADE = function(n, rA, rD) {
		zA1 = rnorm(n); zA2 = rA * zA1 + sqrt(1 - rA^2) * rnorm(n)
		zD1 = rnorm(n); zD2 = rD * zD1 + sqrt(1 - rD^2) * rnorm(n)
		zE1 = rnorm(n); zE2 = rnorm(n)
		uA1 = rnorm(n); uA2 = rA * uA1 + sqrt(1 - rA^2) * rnorm(n)
		uD1 = rnorm(n); uD2 = rD * uD1 + sqrt(1 - rD^2) * rnorm(n)
		uE1 = rnorm(n); uE2 = rnorm(n)
		m1 = 0.55 * zA1 + 0.60 * zD1 + 0.58 * zE1
		m2 = 0.55 * zA2 + 0.60 * zD2 + 0.58 * zE2
		t1 = (0.25 + 0.10 * m1) * zA1 + (0.25 + 0.15 * m1) * zD1 + 0.15 * zE1 +
			(0.45 + 0.15 * m1) * uA1 + (0.60 + 0.20 * m1) * uD1 + 0.45 * uE1
		t2 = (0.25 + 0.10 * m2) * zA2 + (0.25 + 0.15 * m2) * zD2 + 0.15 * zE2 +
			(0.45 + 0.15 * m2) * uA2 + (0.60 + 0.20 * m2) * uD2 + 0.45 * uE2
		data.frame(m1 = m1, t1 = t1, m2 = m2, t2 = t2)
	}
	mzADE = simBivADE(400, rA = 1.0, rD = 1.0)
	dzADE = simBivADE(400, rA = 0.5, rD = 0.25)

	fitADE = withCallingHandlers(
		umxGxEbiv(selDVs = "t", selDefs = "m", dzData = dzADE, mzData = mzADE, sep = "", dzCr = 0.25, autoRun = TRUE),
		message = function(m) invokeRestart("muffleMessage"))
	fitACE = withCallingHandlers(
		umxGxEbiv(selDVs = "t", selDefs = "m", dzData = dzADE, mzData = mzADE, sep = "", dzCr = 1.0, autoRun = TRUE),
		message = function(m) invokeRestart("muffleMessage"))

	expect_equal(fitADE$output$status$code, 0)
	expect_lt(fitADE$output$Minus2LogLikelihood, fitACE$output$Minus2LogLikelihood - 2)

	# ADE summary prints d labels and umxModify label note
	msgs = character(0)
	out = capture.output(withCallingHandlers(umxSummaryGxEbiv(fitADE),
		message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }))
	expect_true(any(grepl("a, d, and e Betas on the common paths", msgs, fixed = TRUE)))
	expect_true(any(grepl("a, d, and e Betas on the unique paths", msgs, fixed = TRUE)))
	expect_true(any(grepl("c11_r1c1", msgs, fixed = TRUE)))
	expect_true(any(grepl("dBeta1", out, fixed = TRUE)))
	expect_true(any(grepl("d1", out, fixed = TRUE)))
})

test_that("GxEbiv summary has no file parameter", {
	expect_false("file" %in% names(formals(umxSummaryGxEbiv)))
})

# Shared fitted model for the summary assertions below (one small fit).
data(twinData)
gxebivDF = umx_scale_wide_twin_data(data = twinData, varsToScale = c("ht", "wt"), sep = "")
gxebivMZ = subset(gxebivDF, zygosity %in% c("MZFF", "MZMM"))[1:100, ]
gxebivDZ = subset(gxebivDF, zygosity %in% c("DZFF", "DZMM", "DZOS"))[1:100, ]
fitGxEbiv = withCallingHandlers(
	umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = gxebivDZ, mzData = gxebivMZ, sep = "", dropMissingDef = TRUE, autoRun = TRUE),
	message = function(m) invokeRestart("muffleMessage"))

test_that("GxEbiv summary labels betas by path", {
	msgs = character(0)
	out = capture.output(withCallingHandlers(umxSummaryGxEbiv(fitGxEbiv),
		message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }))
	expect_true(any(grepl("common paths", msgs, fixed = TRUE)))
	expect_true(any(grepl("unique paths", msgs, fixed = TRUE)))
	expect_false(any(grepl("Betas on defVar", msgs, fixed = TRUE)))
})

test_that("GxEbiv summary flags rotational non-identifiability when c11 ~ 0 with non-zero c21/cBeta1", {
	mRot = fitGxEbiv
	mRot$top$c11$values[1, 1] = 0
	mRot$top$c21$values[1, 1] = 0.25
	mRot$top$cBeta1$values[1, 1] = 0.15
	msgs = character(0)
	out = capture.output(withCallingHandlers(umxSummaryGxEbiv(mRot),
		message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }))
	expect_true(any(grepl("rotationally non-identified", msgs, fixed = TRUE)))
})

test_that("GxEbiv summary honors digits", {
	out2 = capture.output(withCallingHandlers(umxSummaryGxEbiv(fitGxEbiv, digits = 2),
		message = function(m) invokeRestart("muffleMessage")))
	out4 = capture.output(withCallingHandlers(umxSummaryGxEbiv(fitGxEbiv, digits = 4),
		message = function(m) invokeRestart("muffleMessage")))
	i2 = grep("a1|a2", out2, fixed = TRUE)
	i4 = grep("a1|a2", out4, fixed = TRUE)
	expect_equal(length(i2), 1)
	expect_equal(length(i4), 1)
	expect_false(identical(out2[i2:(i2 + 3)], out4[i4:(i4 + 3)]))
})

test_that("GxEbiv summary notice omits comparison", {
	msgs = character(0)
	out = capture.output(withCallingHandlers(umxSummaryGxEbiv(fitGxEbiv, std = TRUE),
		message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }))
	notice = msgs[grepl("not yet implemented", msgs, fixed = TRUE)]
	expect_equal(length(notice), 1)
	expect_false(any(grepl("comparison", notice, fixed = TRUE)))
})

test_that("GxEbiv summary returns the model", {
	out = capture.output(res <- withCallingHandlers(umxSummaryGxEbiv(fitGxEbiv),
		message = function(m) invokeRestart("muffleMessage")))
	expect_true(is(res, "MxModelGxEbiv"))
})

test_that("GxEbiv emits Murray et al. (2016) skew x correlation warning on skewed correlated DVs only", {
	set.seed(36)
	nFam = 120
	ht1 = rnorm(nFam)
	ht2 = 0.5 * ht1 + rnorm(nFam, sd = 0.86)

	# Positive skew + positive r -> positive spurious bias direction
	wtPos1 = exp(0.6 * ht1 + rnorm(nFam, sd = 0.7))
	wtPos2 = exp(0.6 * ht2 + rnorm(nFam, sd = 0.7))
	mzPos = data.frame(ht1 = ht1[1:60], ht2 = ht2[1:60], wt1 = wtPos1[1:60], wt2 = wtPos2[1:60])
	dzPos = data.frame(ht1 = ht1[61:120], ht2 = ht2[61:120], wt1 = wtPos1[61:120], wt2 = wtPos2[61:120])
	expect_warning(
		withCallingHandlers(
			umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = dzPos, mzData = mzPos, sep = "", autoRun = FALSE),
			message = function(m) invokeRestart("muffleMessage")
		),
		"spurious positive GxE.*Murray et al., 2016"
	)

	# Negative skew + positive r -> negative spurious bias direction
	mzNeg = data.frame(ht1 = -mzPos$ht1, ht2 = -mzPos$ht2, wt1 = -mzPos$wt1, wt2 = -mzPos$wt2)
	dzNeg = data.frame(ht1 = -dzPos$ht1, ht2 = -dzPos$ht2, wt1 = -dzPos$wt1, wt2 = -dzPos$wt2)
	expect_warning(
		withCallingHandlers(
			umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = dzNeg, mzData = mzNeg, sep = "", autoRun = FALSE),
			message = function(m) invokeRestart("muffleMessage")
		),
		"spurious negative GxE.*Murray et al., 2016"
	)

	# Normal correlated DV -> no Murray warning
	wtNorm1 = 0.6 * ht1 + rnorm(nFam, sd = 0.7)
	wtNorm2 = 0.6 * ht2 + rnorm(nFam, sd = 0.7)
	mzNorm = data.frame(ht1 = ht1[1:60], ht2 = ht2[1:60], wt1 = wtNorm1[1:60], wt2 = wtNorm2[1:60])
	dzNorm = data.frame(ht1 = ht1[61:120], ht2 = ht2[61:120], wt1 = wtNorm1[61:120], wt2 = wtNorm2[61:120])
	wNorm = character(0)
	withCallingHandlers(
		umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = dzNorm, mzData = mzNorm, sep = "", autoRun = FALSE),
		message = function(m) invokeRestart("muffleMessage"),
		warning = function(w) { wNorm <<- c(wNorm, conditionMessage(w)); invokeRestart("muffleWarning") }
	)
	expect_false(any(grepl("Murray et al", wNorm, fixed = TRUE)))

	# Skewed uncorrelated DV -> no Murray warning
	wtUnc1 = exp(rnorm(nFam, sd = 0.9))
	wtUnc2 = exp(rnorm(nFam, sd = 0.9))
	htOrth1 = as.numeric(residuals(stats::lm(ht1 ~ wtUnc1 + wtUnc2)))
	htOrth2 = as.numeric(residuals(stats::lm(ht2 ~ wtUnc1 + wtUnc2)))
	mzUnc = data.frame(ht1 = htOrth1[1:60], ht2 = htOrth2[1:60], wt1 = wtUnc1[1:60], wt2 = wtUnc2[1:60])
	dzUnc = data.frame(ht1 = htOrth1[61:120], ht2 = htOrth2[61:120], wt1 = wtUnc1[61:120], wt2 = wtUnc2[61:120])
	wUnc = character(0)
	withCallingHandlers(
		umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = dzUnc, mzData = mzUnc, sep = "", autoRun = FALSE),
		message = function(m) invokeRestart("muffleMessage"),
		warning = function(w) { wUnc <<- c(wUnc, conditionMessage(w)); invokeRestart("muffleWarning") }
	)
	expect_false(any(grepl("Murray et al", wUnc, fixed = TRUE)))
})
