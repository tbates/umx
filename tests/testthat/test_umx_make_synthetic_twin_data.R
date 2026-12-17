# Tests for umx_make_synthetic_twin_data() and its internal helpers

test_that("complete-data empirical synthesis matches FIML moments and reproduces umxACE", {
	data(twinData)
	mz = subset(twinData, zygosity == "MZFF", select = c("wt1", "wt2", "bmi1", "bmi2"))
	dz = subset(twinData, zygosity == "DZFF", select = c("wt1", "wt2", "bmi1", "bmi2"))
	mz = mz[stats::complete.cases(mz), ]
	dz = dz[stats::complete.cases(dz), ]
	mz = mz[seq_len(200L), ]
	dz = dz[seq_len(200L), ]

	mAce = umxACE(selDVs = c("wt", "bmi"), sep = "", mzData = mz, dzData = dz, tryHard = "no")

	syn = umx_make_synthetic_twin_data(mAce, seed = 42L, verifyModel = TRUE, tryHard = "no")
	expect_s3_class(syn, "umxSyntheticTwinData")
	expect_equal(nrow(syn$data), nrow(mz) + nrow(dz))
	expect_equal(syn$data$famID[1L], 10001L)
	expect_equal(syn$data$famID[nrow(syn$data)], 10000L + nrow(mz) + nrow(dz))

	# Exact FIML moment matching invariant (< 1e-10 on complete data)
	expect_true(all(syn$fidelity$maxMeanDiff < 1e-10))
	expect_true(all(syn$fidelity$maxCovDiff < 1e-10))
	expect_true(all(syn$fidelity$maxCorDiff < 1e-10))
	expect_true(all(syn$fidelity$converged))

	# Unbiased cov() AND OpenMx MLE cov both match real data
	selVars = c("wt1", "bmi1", "wt2", "bmi2")
	expect_lt(max(abs(stats::cov(syn$groups$MZ[, selVars]) - stats::cov(mz[, selVars]))), 1e-10)
	expect_lt(max(abs(stats::cov(syn$groups$DZ[, selVars]) - stats::cov(dz[, selVars]))), 1e-10)

	# Optimizer-free likelihood invariant: same fitted theta yields same -2LL on synthetic data
	mAceEval = mAce
	mAceEval$MZ@data = OpenMx::mxData(observed = syn$groups$MZ[, selVars], type = "raw")
	mAceEval$DZ@data = OpenMx::mxData(observed = syn$groups$DZ[, selVars], type = "raw")
	mAceEval = OpenMx::mxRun(mAceEval, useOptimizer = FALSE)
	expect_lt(abs(summary(mAceEval)$Minus2LogLikelihood - summary(mAce)$Minus2LogLikelihood), 1e-8)

	# Structural ACE refit recovers -2LL, AIC, model-implied moments, and standardized A/C/E
	# (invariant to Cholesky sign flips and flat likelihood valleys near c = 0)
	expect_false(is.null(syn$modelComparison))
	fitTab = syn$modelComparison$fit
	llDiff = fitTab$diff[fitTab$metric == "minus2LL"]
	aicDiff = fitTab$diff[fitTab$metric == "AIC"]
	expect_lt(abs(llDiff), 1e-4)
	expect_lt(abs(aicDiff), 1e-4)

	mSynth = syn$modelComparison$synthModel
	for (gName in c("MZ", "DZ")) {
		exReal = OpenMx::mxGetExpected(mAce, c("covariance", "means"), subname = gName)
		exSynth = OpenMx::mxGetExpected(mSynth, c("covariance", "means"), subname = gName)
		sdReal = sqrt(diag(exReal$covariance))
		sdSynth = sqrt(diag(exSynth$covariance))
		expect_lt(max(abs(stats::cov2cor(exSynth$covariance) - stats::cov2cor(exReal$covariance))), 1e-3)
		expect_lt(max(abs(sdSynth - sdReal) / sdReal), 1e-3)
		expect_lt(max(abs(as.numeric(exSynth$means) - as.numeric(exReal$means)) / sdReal), 1e-3)
	}
	aReal = OpenMx::mxEval(A, mAce$top)
	cReal = OpenMx::mxEval(C, mAce$top)
	eReal = OpenMx::mxEval(E, mAce$top)
	vReal = aReal + cReal + eReal
	aSynth = OpenMx::mxEval(A, mSynth$top)
	cSynth = OpenMx::mxEval(C, mSynth$top)
	eSynth = OpenMx::mxEval(E, mSynth$top)
	vSynth = aSynth + cSynth + eSynth
	dReal = diag(1 / sqrt(diag(vReal)))
	dSynth = diag(1 / sqrt(diag(vSynth)))
	expect_lt(max(abs(dSynth %*% aSynth %*% dSynth - dReal %*% aReal %*% dReal)), 1e-3)
	expect_lt(max(abs(dSynth %*% cSynth %*% dSynth - dReal %*% cReal %*% dReal)), 1e-3)
	expect_lt(max(abs(dSynth %*% eSynth %*% dSynth - dReal %*% eReal %*% dReal)), 1e-3)

	# print method runs cleanly and mentions key sections
	printed = utils::capture.output(print(syn))
	expect_true(any(grepl("umxSyntheticTwinData", printed)))
	expect_true(any(grepl("Fidelity", printed)))
	expect_true(any(grepl("Privacy audit", printed)))
	expect_true(any(grepl("Model refit verification", printed)))
})


test_that("missing-data pattern synthesis matches 5-variable FIML moments and recovers umxCP", {
	set.seed(2026L)
	nVar = 5L
	nMz = 220L
	nDz = 220L
	selDVs = paste0("v", seq_len(nVar))
	selVars = c(paste0(selDVs, "_T1"), paste0(selDVs, "_T2"))

	# True 1-factor common pathway generative parameters
	loadings = c(0.75, 0.70, 0.65, 0.60, 0.55)
	aC = sqrt(0.50)
	cC = sqrt(0.20)
	eC = sqrt(0.30)
	aS = rep(sqrt(0.20), nVar)
	eS = sqrt(pmax(0.15, 1 - loadings^2 - aS^2))

	makeGroup = function(nPair, rA) {
		fA1 = stats::rnorm(nPair)
		fA2 = rA * fA1 + sqrt(1 - rA^2) * stats::rnorm(nPair)
		fC = stats::rnorm(nPair)
		fE1 = stats::rnorm(nPair)
		fE2 = stats::rnorm(nPair)
		fac1 = aC * fA1 + cC * fC + eC * fE1
		fac2 = aC * fA2 + cC * fC + eC * fE2
		mat = matrix(0, nrow = nPair, ncol = 2L * nVar)
		for (j in seq_len(nVar)) {
			sA1 = stats::rnorm(nPair)
			sA2 = rA * sA1 + sqrt(1 - rA^2) * stats::rnorm(nPair)
			mat[, j] = 10 + j + loadings[j] * fac1 + aS[j] * sA1 + eS[j] * stats::rnorm(nPair)
			mat[, nVar + j] = 10 + j + loadings[j] * fac2 + aS[j] * sA2 + eS[j] * stats::rnorm(nPair)
		}
		df = as.data.frame(mat)
		names(df) = selVars
		df
	}

	mz = makeGroup(nMz, 1.0)
	dz = makeGroup(nDz, 0.5)

	# Inject structured ~20% differential missingness (each pattern repeated >= 15 times)
	applyBlocks = function(df) {
		n = nrow(df)
		# Block 1: Twin 2 missing completely (12% of pairs)
		b1 = seq_len(round(0.12 * n))
		df[b1, (nVar + 1L):(2L * nVar)] = NA_real_
		# Block 2: vars 4-5 missing in both twins (10% of pairs)
		b2 = seq.int(max(b1) + 1L, max(b1) + round(0.10 * n))
		df[b2, c(4L, 5L, nVar + 4L, nVar + 5L)] = NA_real_
		# Block 3: var 5 missing in Twin 1 only (10% of pairs)
		b3 = seq.int(max(b2) + 1L, max(b2) + round(0.10 * n))
		df[b3, 5L] = NA_real_
		df
	}
	mz = applyBlocks(mz)
	dz = applyBlocks(dz)

	syn = umx_make_synthetic_twin_data(
		mzData = mz, dzData = dz, selDVs = selDVs, sep = "_T",
		empirical = TRUE, missing = "pattern", seed = 101L, tryHard = "no"
	)

	# FIML moments match tightly under missingness
	expect_true(all(syn$fidelity$converged))
	expect_true(all(syn$fidelity$maxMeanDiff < 1e-4))
	expect_true(all(syn$fidelity$maxCovDiff < 1e-4))
	expect_true(all(syn$fidelity$maxCorDiff < 1e-4))

	# Exact pairwise-N matrix preservation
	mzSynthPairN = crossprod(!is.na(as.matrix(syn$groups$MZ[, selVars])))
	dzSynthPairN = crossprod(!is.na(as.matrix(syn$groups$DZ[, selVars])))
	dimnames(mzSynthPairN) = list(selVars, selVars)
	dimnames(dzSynthPairN) = list(selVars, selVars)
	expect_equal(mzSynthPairN, syn$sufficientStats$MZ$pairwiseN)
	expect_equal(dzSynthPairN, syn$sufficientStats$DZ$pairwiseN)

	# Missingness mask row order was permuted (not identical row-by-row to original)
	expect_false(identical(is.na(as.matrix(syn$groups$MZ[, selVars])), is.na(as.matrix(mz[, selVars]))))

	# Structural umxCP recovery on 5-variable missing data
	mReal = umxCP(selDVs = selDVs, sep = "_T", nFac = 1L, mzData = mz, dzData = dz, tryHard = "no")
	mSynth = umxCP(selDVs = selDVs, sep = "_T", nFac = 1L, mzData = syn$groups$MZ, dzData = syn$groups$DZ, tryHard = "no")
	expect_lt(abs(summary(mSynth)$Minus2LogLikelihood - summary(mReal)$Minus2LogLikelihood), 5)
	cReal = stats::coef(mReal)
	cSynth = stats::coef(mSynth)
	# Compare squared factor loadings & ACE path magnitudes (sign-invariant for factor loadings)
	common = intersect(names(cReal), names(cSynth))
	expect_lt(max(abs(abs(cSynth[common]) - abs(cReal[common]))), 0.05)
})


test_that("stochastic mode via mxGenerateData preserves missing counts and recovers moments at large N", {
	data(twinData)
	mz = subset(twinData, zygosity == "MZFF", select = c("wt1", "wt2", "bmi1", "bmi2"))
	dz = subset(twinData, zygosity == "DZFF", select = c("wt1", "wt2", "bmi1", "bmi2"))
	mz = mz[seq_len(250L), ]
	dz = dz[seq_len(250L), ]

	# Stochastic draw matching observed N and missingness mask
	synStoch = umx_make_synthetic_twin_data(
		mzData = mz, dzData = dz, selDVs = c("wt", "bmi"), sep = "",
		empirical = FALSE, missing = "pattern", minPatternN = 1L, seed = 77L, tryHard = "no"
	)
	expect_equal(nrow(synStoch$groups$MZ), nrow(mz))
	expect_equal(nrow(synStoch$groups$DZ), nrow(dz))
	expect_equal(sum(is.na(synStoch$groups$MZ)), sum(is.na(mz)))
	expect_equal(sum(is.na(synStoch$groups$DZ)), sum(is.na(dz)))

	# Large-N complete stochastic draw recovers target moments closely
	synBig = umx_make_synthetic_twin_data(
		mzData = mz, dzData = dz, selDVs = c("wt", "bmi"), sep = "",
		empirical = FALSE, missing = "none", nPerGroup = 4000L, seed = 88L, tryHard = "no"
	)
	expect_equal(nrow(synBig$groups$MZ), 4000L)
	expect_equal(nrow(synBig$groups$DZ), 4000L)
	expect_true(all(synBig$fidelity$maxCorDiff < 0.05))

	# Stochastic draw from a fitted structural umxACE model (source = "model")
	mzComp = mz[stats::complete.cases(mz), ]
	dzComp = dz[stats::complete.cases(dz), ]
	mAce = umxACE(selDVs = c("wt", "bmi"), sep = "", mzData = mzComp, dzData = dzComp, tryHard = "no")
	synModStoch = umx_make_synthetic_twin_data(
		mAce, source = "model", empirical = FALSE, missing = "none", seed = 89L, tryHard = "no"
	)
	expect_equal(nrow(synModStoch$groups$MZ), nrow(mzComp))
	expect_equal(sum(is.na(synModStoch$groups$MZ)), 0L)
})


test_that("combined data input, source='model', equateTwins, swapTwins, and digits behave as specified", {
	data(twinData)
	subDf = subset(twinData, zygosity %in% c("MZFF", "DZFF"), select = c("zygosity", "wt1", "wt2", "bmi1", "bmi2"))
	subDf = subDf[stats::complete.cases(subDf), ]
	mzIdx = which(subDf$zygosity == "MZFF")[seq_len(150L)]
	dzIdx = which(subDf$zygosity == "DZFF")[seq_len(150L)]
	combDf = subDf[c(mzIdx, dzIdx), ]

	# Combined data input with equateTwins = TRUE and swapTwins = TRUE (no warning)
	synEq = umx_make_synthetic_twin_data(
		data = combDf, selDVs = c("wt", "bmi"), sep = "",
		zyg = "zygosity", MZ = "MZFF", DZ = "DZFF",
		equateTwins = TRUE, swapTwins = TRUE, seed = 11L, tryHard = "no"
	)
	mzMom = synEq$sufficientStats$MZ
	expect_lt(max(abs(mzMom$means[1:2] - mzMom$means[3:4])), 1e-10)
	expect_lt(max(abs(mzMom$cov[1:2, 1:2] - mzMom$cov[3:4, 3:4])), 1e-10)
	expect_lt(max(abs(mzMom$cov[1:2, 3:4] - t(mzMom$cov[1:2, 3:4]))), 1e-10)

	# swapTwins = TRUE with equateTwins = FALSE warns
	expect_warning(
		umx_make_synthetic_twin_data(
			data = combDf, selDVs = c("wt", "bmi"), sep = "",
			zyg = "zygosity", MZ = "MZFF", DZ = "DZFF",
			equateTwins = FALSE, swapTwins = TRUE, seed = 12L, tryHard = "no"
		),
		"equateTwins = FALSE"
	)

	# source = "model" uses model-implied moments and rounding reflects in fidelity
	mzSub = combDf[combDf$zygosity == "MZFF", ]
	dzSub = combDf[combDf$zygosity == "DZFF", ]
	mAce = umxACE(selDVs = c("wt", "bmi"), sep = "", mzData = mzSub, dzData = dzSub, tryHard = "no")
	synMod = umx_make_synthetic_twin_data(
		mAce, source = "model", digits = 2L, seed = 13L, tryHard = "no"
	)
	expect_true(all(synMod$fidelity$maxCorDiff < 0.01))
	expect_equal(synMod$groups$MZ$wt1, round(synMod$groups$MZ$wt1, 2L))
})


test_that("privacy audit flags exact-copy injection and rare missingness patterns", {
	set.seed(303L)
	n = 120L
	selVars = c("x1", "y1", "x2", "y2")
	realMz = as.data.frame(matrix(stats::rnorm(n * 4L), nrow = n, ncol = 4L))
	realDz = as.data.frame(matrix(stats::rnorm(n * 4L), nrow = n, ncol = 4L))
	names(realMz) = selVars
	names(realDz) = selVars

	# Clean parametric synthesis: DCR median ratio near ~1, minDcr > 0
	synClean = umx_make_synthetic_twin_data(
		mzData = realMz, dzData = realDz, selDVs = selVars, sep = NULL,
		seed = 304L, tryHard = "no"
	)
	expect_true(all(synClean$privacy$summary$minDcrSynthToReal > 0.01))
	expect_true(all(synClean$privacy$summary$dcrMedianRatio > 0.5))
	expect_equal(sum(synClean$privacy$summary$nRarePatterns), 0L)

	# Exact copy injection triggers low-DCR warning
	badSynth = synClean$groups
	badSynth$MZ[1L, selVars] = realMz[1L, selVars]
	expect_warning(
		xmu_synthetic_privacy_audit(
			realDataList = list(MZ = realMz, DZ = realDz),
			synthDataList = badSynth,
			selVars = selVars,
			minPatternN = 5L
		),
		"nearly identical to a real record"
	)

	# Singleton missingness pattern triggers rare-pattern warning
	realMzRare = realMz
	realMzRare[1L, c("x2", "y2")] = NA_real_
	expect_warning(
		umx_make_synthetic_twin_data(
			mzData = realMzRare, dzData = realDz, selDVs = selVars, sep = NULL,
			minPatternN = 5L, seed = 305L, tryHard = "no"
		),
		"missingness pattern"
	)
})


test_that("export bundle writes all CSV/README/R files and _verify_cov.R executes cleanly", {
	data(twinData)
	mz = subset(twinData, zygosity == "MZFF", select = c("wt1", "wt2", "bmi1", "bmi2"))
	dz = subset(twinData, zygosity == "DZFF", select = c("wt1", "wt2", "bmi1", "bmi2"))
	mz = mz[stats::complete.cases(mz), ][seq_len(120L), ]
	dz = dz[stats::complete.cases(dz), ][seq_len(120L), ]

	outDir = tempfile("umx_synth_bundle_")
	on.exit(unlink(outDir, recursive = TRUE), add = TRUE)

	syn = umx_make_synthetic_twin_data(
		mzData = mz, dzData = dz, selDVs = c("wt", "bmi"), sep = "",
		seed = 505L, outDir = outDir, prefix = "twin_test", tryHard = "no"
	)

	expectedFiles = c(
		"twin_test_data.csv",
		"twin_test_MZ_cov.csv",
		"twin_test_MZ_cor.csv",
		"twin_test_MZ_means.csv",
		"twin_test_MZ_pairwiseN.csv",
		"twin_test_DZ_cov.csv",
		"twin_test_DZ_cor.csv",
		"twin_test_DZ_means.csv",
		"twin_test_DZ_pairwiseN.csv",
		"twin_test_missing_patterns.csv",
		"twin_test_verify_cov.R",
		"twin_test_README.md"
	)
	for (f in expectedFiles) {
		expect_true(file.exists(file.path(outDir, f)), info = paste("Missing file:", f))
	}

	# Run exported standalone covariance verification script in outDir
	oldWd = getwd()
	on.exit(setwd(oldWd), add = TRUE)
	setwd(outDir)
	env = new.env(parent = globalenv())
	sys.source("twin_test_verify_cov.R", envir = env)
	expect_true(exists("satCovModel", envir = env))
	expect_true(inherits(env$satCovModel, "MxModel"))
	expect_equal(env$satCovModel@output$status$code, 0L)
})


test_that("clean errors are raised on definition variables and non-numeric/factor columns", {
	data(twinData)
	mz = subset(twinData, zygosity == "MZFF", select = c("wt1", "wt2", "age"))
	dz = subset(twinData, zygosity == "DZFF", select = c("wt1", "wt2", "age"))
	mz = mz[stats::complete.cases(mz), ][seq_len(100L), ]
	dz = dz[stats::complete.cases(dz), ][seq_len(100L), ]

	# Definition variable model (explicit data.age definition variable in means)
	makeDefSub = function(gName, dfG) {
		OpenMx::mxModel(
			gName,
			OpenMx::mxMatrix("Full", 1L, 2L, free = TRUE, values = c(57, 57), name = "b0"),
			OpenMx::mxMatrix("Full", 1L, 2L, free = TRUE, values = c(0, 0), name = "bAge"),
			OpenMx::mxMatrix("Full", 1L, 1L, free = FALSE, labels = "data.age", name = "defAge"),
			OpenMx::mxAlgebra(b0 + bAge * defAge, dimnames = list(NULL, c("wt1", "wt2")), name = "expMean"),
			OpenMx::mxMatrix("Symm", 2L, 2L, free = TRUE, values = c(60, 40, 40, 60), dimnames = list(c("wt1", "wt2"), c("wt1", "wt2")), name = "expCov"),
			OpenMx::mxData(dfG, type = "raw"),
			OpenMx::mxExpectationNormal("expCov", "expMean", dimnames = c("wt1", "wt2")),
			OpenMx::mxFitFunctionML()
		)
	}
	mDef = OpenMx::mxModel("DefTwin", makeDefSub("MZ", mz), makeDefSub("DZ", dz), OpenMx::mxFitFunctionMultigroup(c("MZ", "DZ")))
	expect_error(
		umx_make_synthetic_twin_data(mDef, tryHard = "no"),
		"definition variables"
	)

	# Ordinal / factor column in raw data
	mzOrd = mz
	mzOrd$wt1 = ordered(cut(mzOrd$wt1, breaks = 3L))
	dzOrd = dz
	dzOrd$wt1 = ordered(cut(dzOrd$wt1, breaks = 3L))
	expect_error(
		umx_make_synthetic_twin_data(mzData = mzOrd, dzData = dzOrd, selDVs = "wt", sep = "", tryHard = "no"),
		"continuous"
	)
})
