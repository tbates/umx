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
