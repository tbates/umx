test_that("umxSimplexQ recovers known QS parameters from simulated data", {
	# True latent state covariance for T = 5, built by hand
	betaTrue = c(0.8, 0.7, 0.9, 0.6)
	psiTrue = c(0.5, rep(0.3, 4))
	thetaTrue = 0.2
	nWave = 5L
	stateCov = matrix(0, nrow = nWave, ncol = nWave)
	stateCov[1, 1] = psiTrue[1]
	for (t in 2:nWave) {
		stateCov[t, t] = betaTrue[t - 1]^2 * stateCov[t - 1, t - 1] + psiTrue[t]
		for (j in 1:(t - 1)) {
			stateCov[t, j] = betaTrue[t - 1] * stateCov[t - 1, j]
			stateCov[j, t] = stateCov[t, j]
		}
	}
	sigmaTrue = stateCov + diag(thetaTrue, nWave)
	set.seed(42)
	simData = MASS::mvrnorm(4000, mu = rep(0, nWave), Sigma = sigmaTrue)
	df = as.data.frame(simData)
	names(df) = paste0("y", 1:nWave)

	mQS = umxSimplexQ(selDVs = paste0("y", 1:nWave), data = df, autoRun = TRUE, tryHard = "no")
	expect_true(inherits(mQS, "MxModelSimplexQ"))
	ext = umx:::xmu_simplex_decomposition(mQS)

	# Disattenuated betas: beta_t * SD(s_{t-1}) / SD(s_t)
	sdState = sqrt(diag(stateCov))
	expectedBeta = betaTrue * sdState[1:(nWave - 1)] / sdState[2:nWave]
	expect_lt(max(abs(ext$arPaths$beta - expectedBeta)), 0.06)

	# Decomposition: sums to 100, error share recovered
	shareSum = ext$decomposition$pct_ar + ext$decomposition$pct_error
	expect_lt(max(abs(shareSum - 100)), 0.6)
	expectedErrPct = 100 * thetaTrue / diag(sigmaTrue)
	expect_lt(max(abs(ext$decomposition$pct_error - expectedErrPct)), 6)

	# Wiley frees T-2 error variances vs 1 constant: EP diff = 2 at T = 5
	mWiley = umxSimplexQ(selDVs = paste0("y", 1:nWave), data = df,
		error = "wiley", autoRun = TRUE, tryHard = "no")
	expect_equal(length(coef(mWiley)) - length(coef(mQS)), 2L)
	expect_true(summary(mWiley)$Minus2LogLikelihood <= summary(mQS)$Minus2LogLikelihood + 1e-6)

	# T = 3 Wiley collapses to constant (message + same EP)
	df3 = df[, paste0("y", 1:3)]
	m3Const = umxSimplexQ(selDVs = paste0("y", 1:3), data = df3, autoRun = TRUE, tryHard = "no")
	expect_message(umxSimplexQ(selDVs = paste0("y", 1:3), data = df3,
		error = "wiley", autoRun = TRUE, tryHard = "no"), "collapse")
	m3Wiley = umxSimplexQ(selDVs = paste0("y", 1:3), data = df3,
		error = "wiley", autoRun = TRUE, tryHard = "no")
	expect_equal(length(coef(m3Wiley)), length(coef(m3Const)))

	# Invariant: same fitted theta on row-shuffled data gives identical -2LL
	set.seed(7)
	dfShuffled = df[sample.int(nrow(df)), ]
	mEval = mQS
	mEval@data@observed = dfShuffled
	mEval = OpenMx::mxRun(mEval, useOptimizer = FALSE, silent = TRUE)
	expect_lt(abs(summary(mEval)$Minus2LogLikelihood - summary(mQS)$Minus2LogLikelihood), 1e-6)

	# Summary surfaces: tables go to stdout, captions are messages
	printedQS = utils::capture.output(umxSummary(mQS))
	expect_true(any(grepl("% AR state", printedQS)))
	expect_true(any(grepl("beta", printedQS)))
	expect_message(umxSummary(mQS), "Variance decomposition")
	pQS = plot(mQS)
	expect_s3_class(pQS, "ggplot")
})


test_that("umxSTARTS recovers traits and g, and umxSTARTSDropTraits nests correctly", {
	set.seed(2026)
	n = 6000
	nWave = 5L
	gTrue = rnorm(n)
	traitA = rnorm(n)
	traitB = rnorm(n)
	traitC = rnorm(n)
	makeDomain = function(betaVec, traitVec, traitLoad) {
		states = matrix(0, nrow = n, ncol = nWave)
		states[, 1] = rnorm(n, sd = sqrt(0.4))
		psiVec = rep(0.25, nWave - 1)
		for (t in 2:nWave) {
			states[, t] = betaVec[t - 1] * states[, t - 1] + rnorm(n, sd = sqrt(psiVec[t - 1]))
		}
		varState = numeric(nWave)
		varState[1] = 0.4
		for (t in 2:nWave) varState[t] = betaVec[t - 1]^2 * varState[t - 1] + psiVec[t - 1]
		stdBeta = betaVec * sqrt(varState[1:(nWave - 1)]) / sqrt(varState[2:nWave])
		obs = matrix(0, nrow = n, ncol = nWave)
		for (t in 1:nWave) {
			obs[, t] = 0.55 * gTrue + traitLoad * traitVec + states[, t] + rnorm(n, sd = sqrt(0.2))
		}
		list(obs = obs, stdBeta = stdBeta)
	}
	betaA = c(0.75, 0.8, 0.7, 0.75)
	betaB = c(0.6, 0.7, 0.8, 0.65)
	betaC = c(0.7, 0.75, 0.65, 0.8)
	domA = makeDomain(betaA, traitA, 0.5)
	domB = makeDomain(betaB, traitB, 0.45)
	domC = makeDomain(betaC, traitC, 0.4)
	df = data.frame(a1 = domA$obs[, 1], a2 = domA$obs[, 2], a3 = domA$obs[, 3],
		a4 = domA$obs[, 4], a5 = domA$obs[, 5],
		b1 = domB$obs[, 1], b2 = domB$obs[, 2], b3 = domB$obs[, 3],
		b4 = domB$obs[, 4], b5 = domB$obs[, 5],
		c1 = domC$obs[, 1], c2 = domC$obs[, 2], c3 = domC$obs[, 3],
		c4 = domC$obs[, 4], c5 = domC$obs[, 5])
	selDVs = list(A = paste0("a", 1:nWave), B = paste0("b", 1:nWave), C = paste0("c", 1:nWave))

	mSTARTS = umxSTARTS(selDVs = selDVs, data = df, g = TRUE, autoRun = TRUE, tryHard = "no")
	expect_true(inherits(mSTARTS, "MxModelSTARTS"))
	expect_true(inherits(mSTARTS, "MxModelSimplexQ"))
	ext = umx:::xmu_simplex_decomposition(mSTARTS)
	expect_true(all(ext$decomposition$pct_trait > 5))
	expect_true(all(ext$decomposition$pct_g > 5))
	expectedBeta = c(domA$stdBeta, domB$stdBeta, domC$stdBeta)
	expect_lt(max(abs(ext$arPaths$beta - expectedBeta)), 0.08)
	shareSum = ext$decomposition$pct_g + ext$decomposition$pct_trait +
		ext$decomposition$pct_ar + ext$decomposition$pct_error
	expect_lt(max(abs(shareSum - 100)), 0.8)

	# Nested QS: df = number of trait domains = 3, QS fits no better
	mQS = umxSTARTSDropTraits(mSTARTS, autoRun = TRUE, tryHard = "no")
	expect_true(inherits(mQS, "MxModelSimplexQ"))
	expect_equal(length(coef(mQS)) - length(coef(mSTARTS)), -3L)
	expect_true(summary(mQS)$Minus2LogLikelihood >= summary(mSTARTS)$Minus2LogLikelihood - 1e-6)

	printedS = utils::capture.output(umxSummary(mSTARTS))
	expect_true(any(grepl("% trait", printedS)))
	pS = plot(mSTARTS)
	expect_s3_class(pS, "ggplot")
})


test_that("umxSimplexQ/STARTS clean errors", {
	df = data.frame(y1 = rnorm(50), y2 = rnorm(50), y3 = rnorm(50), y4 = rnorm(50))
	expect_error(umxSimplexQ(selDVs = c("y1", "y2"), data = df), "at least 3 waves")
	expect_error(umxSTARTS(selDVs = c("y1", "y2", "y3"), data = df), "at least 4 waves")
	expect_error(umxSimplexQ(selDVs = paste0("y", 1:4), data = df, g = TRUE), "at least 2 domains")
	expect_error(umxSimplexQ(selDVs = c("y1", "y2", "nope", "y4"), data = df), "nope")
	dfFactor = df
	dfFactor$y1 = factor(df$y1 > 0)
	expect_error(umxSimplexQ(selDVs = paste0("y", 1:4), data = dfFactor), "numeric")
	expect_error(umxSTARTSDropTraits(list()), "MxModelSTARTS")
})


test_that("MxModelSimplexQ/STARTS inherit MxRAMModel (post-build mxModel paths work)", {
	set.seed(99)
	n = 200
	df = data.frame(
		y1 = rnorm(n), y2 = rnorm(n), y3 = rnorm(n), y4 = rnorm(n),
		a1 = rnorm(n), a2 = rnorm(n), a3 = rnorm(n), a4 = rnorm(n)
	)
	mQS = umxSimplexQ(selDVs = c("y1", "y2", "y3", "y4"), data = df, autoRun = FALSE)
	expect_true(inherits(mQS, "MxModelSimplexQ"))
	expect_true(is(mQS, "MxRAMModel"))
	mAdd = OpenMx::mxModel(mQS, umxPath(from = "s_y1", to = "s_y3", fixedAt = 0, labels = "lag2_fixed"))
	expect_true(inherits(mAdd, "MxModelSimplexQ"))
	expect_true(is(mAdd, "MxRAMModel"))
	mRun = OpenMx::mxRun(mAdd, silent = TRUE)
	expect_true(inherits(mRun, "MxModelSimplexQ"))
	expect_equal(mRun$output$status$code, 0L)

	mSTARTS = umxSTARTS(selDVs = list(c("a1", "a2", "a3", "a4"), c("y1", "y2", "y3", "y4")),
		data = df, autoRun = FALSE)
	expect_true(inherits(mSTARTS, "MxModelSTARTS"))
	expect_true(is(mSTARTS, "MxRAMModel"))
	mAddS = OpenMx::mxModel(mSTARTS, umxPath(from = "s_a1", to = "s_a3", fixedAt = 0, labels = "lag2_fixed"))
	expect_true(inherits(mAddS, "MxModelSTARTS"))
	expect_true(is(mAddS, "MxRAMModel"))
})


test_that("umxSTARTS allows 3-wave domains omitted from traitDomains (>=4 waves only for trait domains)", {
	set.seed(11)
	n = 300
	sa = matrix(0, n, 4)
	sa[, 1] = rnorm(n, 0, sqrt(0.5))
	for (t in 2:4) {
		sa[, t] = 0.7 * sa[, t - 1] + rnorm(n, 0, sqrt(0.3))
	}
	se = matrix(0, n, 3)
	se[, 1] = rnorm(n, 0, sqrt(0.5))
	for (t in 2:3) {
		se[, t] = 0.6 * se[, t - 1] + rnorm(n, 0, sqrt(0.3))
	}
	traitA = rnorm(n)
	df = data.frame(
		a1 = traitA + sa[, 1] + rnorm(n, 0, sqrt(0.2)),
		a2 = traitA + sa[, 2] + rnorm(n, 0, sqrt(0.2)),
		a3 = traitA + sa[, 3] + rnorm(n, 0, sqrt(0.2)),
		a4 = traitA + sa[, 4] + rnorm(n, 0, sqrt(0.2)),
		e1 = se[, 1] + rnorm(n, 0, sqrt(0.2)),
		e2 = se[, 2] + rnorm(n, 0, sqrt(0.2)),
		e3 = se[, 3] + rnorm(n, 0, sqrt(0.2))
	)

	# Non-trait domain e has only 3 waves: builds, fits, decomposes
	mMixed = umxSTARTS(selDVs = list(a = c("a1", "a2", "a3", "a4"), e = c("e1", "e2", "e3")),
		data = df, traitDomains = "a", autoRun = TRUE, tryHard = "no")
	expect_true(inherits(mMixed, "MxModelSTARTS"))
	expect_true(is(mMixed, "MxRAMModel"))
	expect_equal(mMixed$output$status$code, 0L)
	ext = umx:::xmu_simplex_decomposition(mMixed)
	pctCols = grep("^pct_", names(ext$decomposition), value = TRUE)
	expect_lt(max(abs(rowSums(ext$decomposition[, pctCols, drop = FALSE]) - 100)), 0.6)
	expect_lt(max(ext$decomposition$pct_trait[5:7]), 1e-8)

	# Trait domain with 3 waves still errors (>= 4); non-trait domain with 2 waves errors (>= 3)
	expect_error(umxSTARTS(selDVs = list(a = c("a1", "a2", "a3"), e = c("e1", "e2", "e3", "a4")),
		data = df, traitDomains = "a", autoRun = FALSE), "at least 4 waves")
	expect_error(umxSTARTS(selDVs = list(a = c("a1", "a2", "a3", "a4"), e = c("e1", "e2")),
		data = df, traitDomains = "a", autoRun = FALSE), "at least 3 waves")
})


test_that("bridges link split domains across an instrument swap (constant + wiley regimes)", {
	set.seed(21)
	n = 300
	sChain = matrix(0, n, 7)
	sChain[, 1] = rnorm(n, 0, sqrt(0.5))
	for (t in 2:7) {
		sChain[, t] = 0.65 * sChain[, t - 1] + rnorm(n, 0, sqrt(0.3))
	}
	traitPost = rnorm(n, 0, 0.5)
	df = data.frame(
		p1 = sChain[, 1] + rnorm(n, 0, 0.45), p2 = sChain[, 2] + rnorm(n, 0, 0.45),
		p3 = sChain[, 3] + rnorm(n, 0, 0.45),
		q1 = traitPost + sChain[, 4] + rnorm(n, 0, 0.3),
		q2 = traitPost + sChain[, 5] + rnorm(n, 0, 0.3),
		q3 = traitPost + sChain[, 6] + rnorm(n, 0, 0.3),
		q4 = traitPost + sChain[, 7] + rnorm(n, 0, 0.3)
	)
	sel = list(pre = c("p1", "p2", "p3"), post = c("q1", "q2", "q3", "q4"))

	# Constant errors: each instrument domain gets its own error variance; bridge fits
	mB = umxSTARTS(selDVs = sel, data = df, traitDomains = "post",
		bridges = c(pre = "post"), autoRun = TRUE, tryHard = "no")
	expect_equal(mB$output$status$code, 0L)
	expect_equal(mB@spec$bridges, c(pre = "post"))
	expect_true("ar_bridge_pre_to_post" %in% names(omxGetParameters(mB)))
	expect_true("err_pre" %in% names(omxGetParameters(mB)))
	expect_true("err_post" %in% names(omxGetParameters(mB)))
	ext = umx:::xmu_simplex_decomposition(mB)
	bridgeRows = ext$arPaths$from == "p3" & ext$arPaths$to == "q1"
	expect_true(any(bridgeRows))
	expect_true(is.finite(ext$arPaths$beta[bridgeRows][1L]))

	# Wiley: 3-wave pre domain collapses to constant error; post domain keeps boundary equalities
	mW = umxSTARTS(selDVs = sel, data = df, traitDomains = "post",
		bridges = c(pre = "post"), error = "wiley", autoRun = FALSE)
	expect_equal(mW$S$labels["p1", "p1"], mW$S$labels["p3", "p3"])
	expect_equal(mW$S$labels["q1", "q1"], mW$S$labels["q2", "q2"])
	expect_equal(mW$S$labels["q3", "q3"], mW$S$labels["q4", "q4"])
	expect_false(mW$S$labels["q1", "q1"] == mW$S$labels["q3", "q3"])

	# Bridges also work on umxSimplexQ; invalid bridges error informatively
	mQS2 = umxSimplexQ(selDVs = sel, data = df, bridges = c(pre = "post"), autoRun = FALSE)
	expect_true("ar_bridge_pre_to_post" %in% names(omxGetParameters(mQS2)))
	expect_error(umxSTARTS(selDVs = sel, data = df, traitDomains = "post",
		bridges = c(pre = "nope"), autoRun = FALSE), "not in selDVs")
	expect_error(umxSTARTS(selDVs = sel, data = df, traitDomains = "post",
		bridges = c(pre = "pre"), autoRun = FALSE), "must differ")
})


test_that("umxSTARTSDropTraits preserves post-build edits and bridges (matrix surgery)", {
	set.seed(22)
	n = 300
	sChain = matrix(0, n, 7)
	sChain[, 1] = rnorm(n, 0, sqrt(0.5))
	for (t in 2:7) {
		sChain[, t] = 0.65 * sChain[, t - 1] + rnorm(n, 0, sqrt(0.3))
	}
	traitPost = rnorm(n, 0, 0.5)
	df = data.frame(
		p1 = sChain[, 1] + rnorm(n, 0, 0.45), p2 = sChain[, 2] + rnorm(n, 0, 0.45),
		p3 = sChain[, 3] + rnorm(n, 0, 0.45),
		q1 = traitPost + sChain[, 4] + rnorm(n, 0, 0.3),
		q2 = traitPost + sChain[, 5] + rnorm(n, 0, 0.3),
		q3 = traitPost + sChain[, 6] + rnorm(n, 0, 0.3),
		q4 = traitPost + sChain[, 7] + rnorm(n, 0, 0.3)
	)
	sel = list(pre = c("p1", "p2", "p3"), post = c("q1", "q2", "q3", "q4"))
	mB = umxSTARTS(selDVs = sel, data = df, traitDomains = "post",
		bridges = c(pre = "post"), autoRun = TRUE, tryHard = "no")

	# Post-build edits: an added fixed lag path and a fixed error variance
	mEdit = OpenMx::mxModel(mB, umxPath(from = "s_p1", to = "s_q1", fixedAt = 0, labels = "lagx_fixed"))
	mEdit = umxModify(mEdit, "err_pre", value = 0.21)
	mEditRun = OpenMx::mxRun(mEdit, silent = TRUE)
	expect_equal(mEditRun$output$status$code, 0L)

	mQS = umxSTARTSDropTraits(mEditRun, autoRun = TRUE, tryHard = "no")
	expect_true(inherits(mQS, "MxModelSimplexQ"))
	expect_true(is(mQS, "MxRAMModel"))
	expect_equal(mQS$output$status$code, 0L)
	expect_false(any(grepl("^trait_", rownames(mQS$A$values))))
	expect_false(any(grepl("^trait_", mQS@latentVars)))
	expect_true("lagx_fixed" %in% mQS$A$labels)
	expect_equal(mQS$S$labels["p1", "p1"], "err_pre")
	expect_false(mQS$S$free["p1", "p1"])
	expect_equal(as.numeric(mQS$S$values["p1", "p1"]), 0.21)
	expect_true("ar_bridge_pre_to_post" %in% names(omxGetParameters(mQS)))
	expect_equal(mQS@spec$bridges, c(pre = "post"))
	expect_false(mQS@spec$traits)
	expect_equal(length(mQS@spec$traitDomains), 0L)
	expect_true(mQS$output$Minus2LogLikelihood >= mEditRun$output$Minus2LogLikelihood - 1e-6)

	# Unrun nested model reports not-run, then fits cleanly
	mQS0 = umxSTARTSDropTraits(mEditRun, autoRun = FALSE)
	expect_true(inherits(mQS0, "MxModelSimplexQ"))
	expect_false(umx_has_been_run(mQS0))
	mQS0run = OpenMx::mxRun(mQS0, silent = TRUE)
	expect_equal(mQS0run$output$status$code, 0L)
})


test_that("mxModel() and umxModify() preserve MxModelSimplexQ class and spec slot", {
	set.seed(31)
	n = 100
	df = data.frame(y1 = rnorm(n), y2 = rnorm(n), y3 = rnorm(n), y4 = rnorm(n))
	m = umxSimplexQ(selDVs = c("y1", "y2", "y3", "y4"), data = df, autoRun = FALSE)
	spec0 = m@spec
	mPath = OpenMx::mxModel(m, umxPath(from = "s_y1", to = "s_y3", fixedAt = 0, labels = "lag2_fixed"))
	expect_true(inherits(mPath, "MxModelSimplexQ"))
	expect_true(is(mPath, "MxRAMModel"))
	expect_equal(mPath@spec, spec0)
	errLab = grep("^err_", names(omxGetParameters(m)), value = TRUE)[1L]
	mMod = umxModify(m, errLab, value = 0.123)
	expect_true(inherits(mMod, "MxModelSimplexQ"))
	expect_true(is(mMod, "MxRAMModel"))
	expect_equal(mMod@spec, spec0)
	expect_equal(mMod$S$labels["y1", "y1"], errLab)
	expect_equal(as.numeric(mMod$S$values["y1", "y1"]), 0.123)
})


test_that("edge cases: DropTraits numObs follows supplied data; traitDomains = character(0) resolves pre-check", {
	set.seed(41)
	n = 200
	sa = matrix(0, n, 4)
	sa[, 1] = rnorm(n, 0, sqrt(0.5))
	for (t in 2:4) {
		sa[, t] = 0.7 * sa[, t - 1] + rnorm(n, 0, sqrt(0.3))
	}
	sb = matrix(0, n, 3)
	sb[, 1] = rnorm(n, 0, sqrt(0.5))
	for (t in 2:3) {
		sb[, t] = 0.6 * sb[, t - 1] + rnorm(n, 0, sqrt(0.3))
	}
	traitA = rnorm(n, 0, 0.5)
	df200 = data.frame(
		a1 = traitA + sa[, 1] + rnorm(n, 0, sqrt(0.2)),
		a2 = traitA + sa[, 2] + rnorm(n, 0, sqrt(0.2)),
		a3 = traitA + sa[, 3] + rnorm(n, 0, sqrt(0.2)),
		a4 = traitA + sa[, 4] + rnorm(n, 0, sqrt(0.2)),
		b1 = sb[, 1] + rnorm(n, 0, sqrt(0.2)),
		b2 = sb[, 2] + rnorm(n, 0, sqrt(0.2)),
		b3 = sb[, 3] + rnorm(n, 0, sqrt(0.2))
	)
	m = umxSTARTS(selDVs = list(a = c("a1", "a2", "a3", "a4"), b = c("b1", "b2", "b3")),
		data = df200, traitDomains = "a", autoRun = TRUE, tryHard = "no")
	expect_equal(m@data@numObs, 200L)

	# Supplied 120-row data: observed and numObs both follow the new data
	df120 = df200[1:120, ]
	mQS = umxSTARTSDropTraits(m, data = df120, autoRun = FALSE)
	expect_equal(nrow(mQS@data@observed), 120L)
	expect_equal(mQS@data@numObs, 120L)
	mQSrun = OpenMx::mxRun(mQS, silent = TRUE)
	expect_equal(mQSrun$output$status$code, 0L)
	expect_true(is.finite(mQSrun$output$Minus2LogLikelihood))

	# Explicit character(0) means all domains: the 3-wave domain is a trait domain and errors
	expect_error(umxSTARTS(selDVs = list(a = c("a1", "a2", "a3"), b = c("b1", "b2", "b3", "a4")),
		data = df200, traitDomains = character(0), autoRun = FALSE), "at least 4 waves")

	# Naming only b as trait domain lets the 3-wave a domain pass as non-trait
	mOk = umxSTARTS(selDVs = list(a = c("a1", "a2", "a3"), b = c("b1", "b2", "b3", "a4")),
		data = df200, traitDomains = "b", autoRun = FALSE)
	expect_true(inherits(mOk, "MxModelSTARTS"))
	expect_equal(mOk@spec$traitDomains, "b")
})
