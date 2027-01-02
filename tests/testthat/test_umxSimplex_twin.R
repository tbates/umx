test_that("umxSimplex implied covariances match hand-built algebra (incl. dzAr/dzCr)", {
	# Known truth, 4 waves. Tolerances in recovery tests reflect that the
	# C transmitted/specific split is only weakly identified at T = 4.
	nVar = 4L
	atTrue = c(80, 60, 70, 65)
	aiTrue = c(0.6, 0.7, 0.65)
	asTrue = 30
	ctTrue = c(40, 35, 30, 35)
	ciTrue = c(0.5, 0.6, 0.55)
	csTrue = 20
	esTrue = c(40, 45, 40, 42)
	dzArTrue = 0.3
	dzCrTrue = 0.8
	Iden = diag(nVar)
	AiM = matrix(0, nVar, nVar)
	CiM = matrix(0, nVar, nVar)
	for (t in 2:nVar) {
		AiM[t, t - 1] = aiTrue[t - 1]
		CiM[t, t - 1] = ciTrue[t - 1]
	}
	Acomp = solve(Iden - AiM) %*% diag(atTrue) %*% t(solve(Iden - AiM)) + diag(rep(asTrue, nVar))
	Ccomp = solve(Iden - CiM) %*% diag(ctTrue) %*% t(solve(Iden - CiM)) + diag(rep(csTrue, nVar))
	Ecomp = diag(esTrue)
	ACEcomp = Acomp + Ccomp + Ecomp
	ACcomp = Acomp + Ccomp
	hACcomp = dzArTrue * Acomp + dzCrTrue * Ccomp
	waveNames = paste0("IQ_age", 1:nVar)
	expandedNames = c(paste0(waveNames, "_T1"), paste0(waveNames, "_T2"))
	MZcovTrue = rbind(cbind(ACEcomp, ACcomp), cbind(ACcomp, ACEcomp))
	DZcovTrue = rbind(cbind(ACEcomp, hACcomp), cbind(hACcomp, ACEcomp))
	dimnames(MZcovTrue) = list(expandedNames, expandedNames)
	dimnames(DZcovTrue) = list(expandedNames, expandedNames)

	set.seed(11)
	mzSmall = as.data.frame(MASS::mvrnorm(20, mu = rep(0, 8), Sigma = MZcovTrue))
	dzSmall = as.data.frame(MASS::mvrnorm(20, mu = rep(0, 8), Sigma = DZcovTrue))
	names(mzSmall) = expandedNames
	names(dzSmall) = expandedNames

	mBuilt = umxSimplex(selDVs = waveNames, dzData = dzSmall, mzData = mzSmall, sep = "_T",
		dzAr = dzArTrue, dzCr = dzCrTrue, autoRun = FALSE)
	truthLabels = c(paste0("at_r", 1:nVar, "c", 1:nVar), paste0("ct_r", 1:nVar, "c", 1:nVar),
		"as_r1c1", "cs_r1c1", paste0("es_r", 1:nVar, "c", 1:nVar),
		paste0("ai_r", 2:nVar, "c", 1:(nVar - 1)), paste0("ci_r", 2:nVar, "c", 1:(nVar - 1)))
	truthValues = c(atTrue, ctTrue, asTrue, csTrue, esTrue, aiTrue, ciTrue)
	mTruth = OpenMx::omxSetParameters(mBuilt, labels = truthLabels, values = truthValues, strict = TRUE)
	mzGot = OpenMx::mxGetExpected(mTruth, "covariance", subname = "MZ")
	dzGot = OpenMx::mxGetExpected(mTruth, "covariance", subname = "DZ")
	expect_lt(max(abs(mzGot - MZcovTrue)), 1e-6)
	expect_lt(max(abs(dzGot - DZcovTrue)), 1e-6)

	# dzAr/dzCr regression: defaults (.5/1) must differ from (.3/.8) in DZ block
	mDefault = umxSimplex(selDVs = waveNames, dzData = dzSmall, mzData = mzSmall, sep = "_T", autoRun = FALSE)
	mDefaultTruth = OpenMx::omxSetParameters(mDefault, labels = truthLabels, values = truthValues, strict = TRUE)
	expect_lt(max(abs(OpenMx::mxGetExpected(mDefaultTruth, "covariance", subname = "MZ") - MZcovTrue)), 1e-6)
	expect_gt(max(abs(OpenMx::mxGetExpected(mDefaultTruth, "covariance", subname = "DZ") - DZcovTrue)), 1)
})


test_that("umxSimplex recovers known parameters from simulated twin data", {
	nVar = 4L
	atTrue = c(80, 60, 70, 65)
	aiTrue = c(0.6, 0.7, 0.65)
	asTrue = 30
	ctTrue = c(40, 35, 30, 35)
	ciTrue = c(0.5, 0.6, 0.55)
	csTrue = 20
	esTrue = c(40, 45, 40, 42)
	Iden = diag(nVar)
	AiM = matrix(0, nVar, nVar)
	CiM = matrix(0, nVar, nVar)
	for (t in 2:nVar) {
		AiM[t, t - 1] = aiTrue[t - 1]
		CiM[t, t - 1] = ciTrue[t - 1]
	}
	Acomp = solve(Iden - AiM) %*% diag(atTrue) %*% t(solve(Iden - AiM)) + diag(rep(asTrue, nVar))
	Ccomp = solve(Iden - CiM) %*% diag(ctTrue) %*% t(solve(Iden - CiM)) + diag(rep(csTrue, nVar))
	Ecomp = diag(esTrue)
	ACEcomp = Acomp + Ccomp + Ecomp
	ACcomp = Acomp + Ccomp
	hACcomp = 0.3 * Acomp + 0.8 * Ccomp
	waveNames = paste0("IQ_age", 1:nVar)
	expandedNames = c(paste0(waveNames, "_T1"), paste0(waveNames, "_T2"))
	MZSigma = rbind(cbind(ACEcomp, ACcomp), cbind(ACcomp, ACEcomp))
	DZSigma = rbind(cbind(ACEcomp, hACcomp), cbind(hACcomp, ACEcomp))
	meanVec = rep(c(100, 105, 110, 108), 2)
	set.seed(321)
	mzSim = as.data.frame(MASS::mvrnorm(6000, mu = meanVec, Sigma = MZSigma))
	dzSim = as.data.frame(MASS::mvrnorm(6000, mu = meanVec, Sigma = DZSigma))
	names(mzSim) = expandedNames
	names(dzSim) = expandedNames

	mFit = umxSimplex(selDVs = waveNames, dzData = dzSim, mzData = mzSim, sep = "_T",
		dzAr = 0.3, dzCr = 0.8, autoRun = TRUE, tryHard = "no")
	# No status-code assertion: stock CRAN OpenMx returns 5 (non-convex Hessian)
	# on this weakly identified fit while the recovery checks below are the test.
	cf = coef(mFit)
	getP = function(nm) unname(cf[nm])
	# Tolerances reflect weak identification of the C transmitted/specific
	# split at T = 4 (see implied-covariance asserts below, which are tight)
	expect_lt(max(abs(c(getP(paste0("at_r", 1:4, "c", 1:4)) - atTrue) / atTrue)), 0.15)
	expect_lt(max(abs(c(getP(paste0("ct_r", 1:4, "c", 1:4)) - ctTrue) / ctTrue)), 0.20)
	expect_lt(abs(getP("as_r1c1") - asTrue) / asTrue, 0.20)
	expect_lt(abs(getP("cs_r1c1") - csTrue) / csTrue, 0.40)
	expect_lt(max(abs(c(getP(paste0("es_r", 1:4, "c", 1:4)) - esTrue) / esTrue)), 0.15)
	expect_lt(max(abs(getP(paste0("ai_r", 2:4, "c", 1:3)) - aiTrue)), 0.08)
	expect_lt(max(abs(getP(paste0("ci_r", 2:4, "c", 1:3)) - ciTrue)), 0.15)

	# Well-identified quantity: fitted implied covariances vs population
	mzFitCov = OpenMx::mxGetExpected(mFit, "covariance", subname = "MZ")
	dzFitCov = OpenMx::mxGetExpected(mFit, "covariance", subname = "DZ")
	expect_lt(max(abs(mzFitCov - MZSigma) / MZSigma), 0.10)
	expect_lt(max(abs(dzFitCov - DZSigma) / DZSigma), 0.10)

	# Invariant: fitted optimum beats truth; row shuffle leaves -2LL unchanged
	truthLabels = c(paste0("at_r", 1:4, "c", 1:4), paste0("ct_r", 1:4, "c", 1:4),
		"as_r1c1", "cs_r1c1", paste0("es_r", 1:4, "c", 1:4),
		paste0("ai_r", 2:4, "c", 1:3), paste0("ci_r", 2:4, "c", 1:3))
	truthValues = c(atTrue, ctTrue, asTrue, csTrue, esTrue, aiTrue, ciTrue)
	mAtTruth = OpenMx::omxSetParameters(mFit, labels = truthLabels, values = truthValues, strict = TRUE)
	mAtTruth = OpenMx::mxRun(mAtTruth, useOptimizer = FALSE, silent = TRUE)
	expect_true(summary(mFit)$Minus2LogLikelihood <= summary(mAtTruth)$Minus2LogLikelihood + 1e-6)
	set.seed(5)
	mShuffled = mFit
	mShuffled$MZ@data@observed = mzSim[sample.int(nrow(mzSim)), ]
	mShuffled$DZ@data@observed = dzSim[sample.int(nrow(dzSim)), ]
	mShuffled = OpenMx::mxRun(mShuffled, useOptimizer = FALSE, silent = TRUE)
	expect_lt(abs(summary(mShuffled)$Minus2LogLikelihood - summary(mFit)$Minus2LogLikelihood), 1e-6)
})


test_that("standardize, summary surfaces, and plot operate on a fitted twin simplex", {
	nVar = 3L
	atTrue = c(80, 60, 70)
	aiTrue = c(0.6, 0.7)
	asTrue = 30
	ctTrue = c(25, 25, 20)
	ciTrue = c(0.5, 0.6)
	csTrue = 15
	esTrue = c(40, 45, 40)
	Iden = diag(nVar)
	AiM = matrix(0, nVar, nVar); AiM[2, 1] = aiTrue[1]; AiM[3, 2] = aiTrue[2]
	CiM = matrix(0, nVar, nVar); CiM[2, 1] = ciTrue[1]; CiM[3, 2] = ciTrue[2]
	Acomp = solve(Iden - AiM) %*% diag(atTrue) %*% t(solve(Iden - AiM)) + diag(rep(asTrue, nVar))
	Ccomp = solve(Iden - CiM) %*% diag(ctTrue) %*% t(solve(Iden - CiM)) + diag(rep(csTrue, nVar))
	Ecomp = diag(esTrue)
	ACEcomp = Acomp + Ccomp + Ecomp
	ACcomp = Acomp + Ccomp
	hACcomp = 0.5 * Acomp + Ccomp
	waveNames = paste0("IQ_age", 1:nVar)
	expandedNames = c(paste0(waveNames, "_T1"), paste0(waveNames, "_T2"))
	MZSigma = rbind(cbind(ACEcomp, ACcomp), cbind(ACcomp, ACEcomp))
	DZSigma = rbind(cbind(ACEcomp, hACcomp), cbind(hACcomp, ACEcomp))
	set.seed(99)
	mzSim = as.data.frame(MASS::mvrnorm(800, mu = rep(0, 6), Sigma = MZSigma))
	dzSim = as.data.frame(MASS::mvrnorm(800, mu = rep(0, 6), Sigma = DZSigma))
	names(mzSim) = expandedNames
	names(dzSim) = expandedNames
	mFit = umxSimplex(selDVs = waveNames, dzData = dzSim, mzData = mzSim, sep = "_T",
		autoRun = TRUE, tryHard = "no")

	# Standardisation invariant: diag(ACE) = 1 after re-evaluation
	mStd = xmu_standardize_Simplex(mFit)
	mStdEval = OpenMx::mxRun(mStd, useOptimizer = FALSE, silent = TRUE)
	expect_lt(max(abs(diag(mStdEval$top$ACE$result) - 1)), 1e-6)
	rawACE = diag(mFit$top$ACE$result)
	expect_lt(max(abs(diag(mStd$top$as$values) - coef(mFit)["as_r1c1"] / rawACE)), 1e-8)
	expect_true(all(is.finite(mStd$top$ai$values)))

	# Summary surfaces (tables to stdout, captions are messages)
	printed = utils::capture.output(umxSummary(mFit))
	expect_true(any(grepl("IQ_age1_T1", printed)))
	expect_message(umxSummary(mFit), "Transmitted Influences")
	invisible(utils::capture.output(umxSummary(mFit, extended = TRUE)))
	invisible(utils::capture.output(umxSummary(mFit, showRg = TRUE)))
	ret = umxSummary(mFit, returnStd = TRUE)
	expect_true(inherits(ret, "MxModelSimplex"))
	expect_message(umxSummary(mFit, CIs = TRUE), "No confidence intervals stored")

	# addCI builds a model carrying interval requests (runtime profiling is
	# too slow for the suite; the summary message path above covers absence)
	mCIbuilt = umxSimplex(selDVs = waveNames, dzData = dzSim, mzData = mzSim, sep = "_T",
		addCI = TRUE, autoRun = FALSE)
	expect_true(length(mCIbuilt@intervals) > 0L)

	# Plot: component argument and A-only default
	plotTextAll = paste(utils::capture.output(plot(mFit, component = "all", file = NA)), collapse = "\n")
	expect_true(grepl("at1", plotTextAll))
	expect_true(grepl("ct1", plotTextAll))
	expect_true(grepl("et1", plotTextAll))
	plotTextA = paste(utils::capture.output(plot(mFit, file = NA)), collapse = "\n")
	expect_true(grepl("at1", plotTextA))
	expect_false(grepl("ct1", plotTextA))

	# 10 waves: base-name extraction must keep IQ_age10 intact
	nWave10 = 10L
	waveNames10 = paste0("IQ_age", 1:nWave10)
	expanded10 = c(paste0(waveNames10, "_T1"), paste0(waveNames10, "_T2"))
	set.seed(3)
	fakeMZ = as.data.frame(matrix(rnorm(10 * 20), nrow = 10))
	names(fakeMZ) = expanded10
	m10 = umxSimplex(selDVs = waveNames10, dzData = fakeMZ, mzData = fakeMZ, sep = "_T", autoRun = FALSE)
	plotText10 = paste(utils::capture.output(plot(m10, file = NA, std = FALSE)), collapse = "\n")
	expect_true(grepl("IQ_age10", plotText10))
})
