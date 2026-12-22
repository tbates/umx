library(testthat)
library(umx)

test_that("umxGxE", {
	require(umx)
	data(twinData) 
	twinData$age1 = twinData$age2 = twinData$age
	selDVs  = "bmi"
	selDefs = "age"
	mzData  = subset(twinData, zygosity == "MZFF")[1:100,]
	dzData  = subset(twinData, zygosity == "DZFF")[1:100,]
	m1 = umxGxE(selDVs= "bmi", selDefs= "age", sep= "", dzData= dzData, mzData= mzData, tryHard= "yes")
	
	# Select the data on the fly with data= and zygosity levels
	m1 = umxGxE(selDVs= "bmi", selDefs= "age", sep="", dzData= "DZFF", mzData= "MZFF", data= twinData)

	# Summary prints the fit row as well as the parameter table (plots need a device)
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off(), add = TRUE)
	expect_output(umxSummaryGxE(m1), "minus2LL")
})

test_that("umxGxE ordinal", {
	require(umx)
	data(twinData)
	# Center and scale shared moderator so V(M = 0) == 1 sits at mean age and M^2 is O(1)
	ageZ = as.numeric(scale(twinData$age))
	twinData$age1 = twinData$age2 = ageZ

	# Cut to form binary DV (2 levels)
	obLevels = c('normal', 'obese')
	cuts = quantile(twinData[, "bmi1"], probs = 0.5, na.rm = TRUE)
	twinData$obese1 = cut(twinData$bmi1, breaks = c(-Inf, cuts, Inf), labels = obLevels)
	twinData$obese2 = cut(twinData$bmi2, breaks = c(-Inf, cuts, Inf), labels = obLevels)
	ordDVs = c("obese1", "obese2")
	twinData[, ordDVs] = umxFactor(twinData[, ordDVs])

	mzData = subset(twinData, zygosity == "MZFF")[1:100, ]
	dzData = subset(twinData, zygosity == "DZFF")[1:100, ]

	m1 = umxGxE(selDVs = "obese", selDefs = "age", sep = "", dzData = dzData, mzData = mzData, tryHard = "yes")
	expect_true(m1$output$status$code == 0 || m1$output$status$code == 1)
	expect_false(m1$top$intercept$free[1, 1])
	expect_true(m1$top$betaLin$free[1, 1])
	expect_true(m1$top$betaQuad$free[1, 1])

	# Test reduction
	m2 = umxReduce(m1)
	expect_true(!is.null(m2))
})


test_that("umxGxE_window", {
	require(umx)
	data(twinData) # Dataset of Australian twins, built into OpenMx
	twinData = twinData[!is.na(twinData["age"]), ]
	mzData = subset(twinData, zygosity == "MZFF")
	dzData = subset(twinData, zygosity == "DZFF")

	m1 = umxGxE_window(selDVs = "bmi", moderator = "age", sep= "", mzData = mzData, dzData = dzData, target = 40, plotWindow = TRUE)
	m1 = umxGxE_window(selDVs = "bmi", moderator = "age", sep= "", mzData = mzData, dzData = dzData, plotWindow = TRUE, tryHard = "yes")

})


test_that("umxGxE M1 != M2 fits van der Sluis (2012) extended univariate means (Issue #302)", {
	set.seed(2026)
	aM = 0.8; eM = 0.6; muM = 5.0
	aC = 0.5; eC = 0.2
	aU = 0.5; cU = 0.3; eU = 0.6; muT = 10.0

	simPair = function(n, rA) {
		AM1 = rnorm(n); AM2 = rA * AM1 + sqrt(1 - rA^2) * rnorm(n)
		EM1 = rnorm(n); EM2 = rnorm(n)
		M1 = muM + aM * AM1 + eM * EM1
		M2 = muM + aM * AM2 + eM * EM2
		AU1 = rnorm(n); AU2 = rA * AU1 + sqrt(1 - rA^2) * rnorm(n)
		CU  = rnorm(n); EU1 = rnorm(n); EU2 = rnorm(n)
		T1 = muT + aC * AM1 + eC * EM1 + aU * AU1 + cU * CU + eU * EU1
		T2 = muT + aC * AM2 + eC * EM2 + aU * AU2 + cU * CU + eU * EU2
		cov1 = rnorm(n); cov2 = rnorm(n)
		data.frame(T1 = T1, T2 = T2, M1 = M1, M2 = M2, cov1 = cov1, cov2 = cov2)
	}
	mzSim = simPair(400, 1.0)
	dzSim = simPair(400, 0.5)

	m12 = suppressMessages(umxGxE(selDVs = "T", selDefs = "M", sep = "", mzData = mzSim, dzData = dzSim, tryHard = "yes"))
	expect_true(m12$output$status$code %in% c(0, 1))
	est = coef(m12)
	expect_equal(length(est), 12L)
	expect_true(all(c("meanMZ", "meanDZ", "betaSelfMZ_r1c1", "betaCoTwinMZ_r1c1", "betaSelfDZ_r1c1", "betaCoTwinDZ_r1c1") %in% names(est)))

	# Analytical van der Sluis et al. (2012) Eqs. 6-7
	calcTheory = function(rA) {
		varM = aM^2 + eM^2
		covM1M2 = rA * aM^2
		covT1M1 = aC * aM + eC * eM
		covT1M2 = rA * aC * aM
		S = matrix(c(varM, covM1M2, covM1M2, varM), 2, 2)
		b = solve(S, c(covT1M1, covT1M2))
		c(b0 = muT - sum(b) * muM, b1 = b[1], b2 = b[2])
	}
	thMZ = calcTheory(1.0)
	thDZ = calcTheory(0.5)
	expect_lt(abs(est[["betaSelfMZ_r1c1"]]   - thMZ[["b1"]]), 0.12)
	expect_lt(abs(est[["betaCoTwinMZ_r1c1"]] - thMZ[["b2"]]), 0.12)
	expect_lt(abs(est[["betaSelfDZ_r1c1"]]   - thDZ[["b1"]]), 0.12)
	expect_lt(abs(est[["betaCoTwinDZ_r1c1"]] - thDZ[["b2"]]), 0.12)

	# Beats equated-means 9-parameter model (old behavior)
	m9 = omxSetParameters(m12, labels = c("meanMZ", "meanDZ"), newlabels = "meanEq", values = mean(c(est[["meanMZ"]], est[["meanDZ"]])))
	m9 = omxSetParameters(m9, labels = c("betaSelfMZ_r1c1", "betaSelfDZ_r1c1"), newlabels = "betaSelfEq", values = mean(c(est[["betaSelfMZ_r1c1"]], est[["betaSelfDZ_r1c1"]])))
	m9 = omxSetParameters(m9, labels = c("betaCoTwinMZ_r1c1", "betaCoTwinDZ_r1c1"), newlabels = "betaCoTwinEq", values = mean(c(est[["betaCoTwinMZ_r1c1"]], est[["betaCoTwinDZ_r1c1"]])))
	m9 = mxTryHard(m9, silent = TRUE)
	expect_equal(length(coef(m9)), 9L)
	expect_gt(m9$output$Minus2LogLikelihood - m12$output$Minus2LogLikelihood, 0)

	# Exact shift invariance of -2LL when moderator is shifted by +10
	mzShift = mzSim; dzShift = dzSim
	mzShift$M1 = mzShift$M1 + 10; mzShift$M2 = mzShift$M2 + 10
	dzShift$M1 = dzShift$M1 + 10; dzShift$M2 = dzShift$M2 + 10
	m12Shift = suppressMessages(umxGxE(selDVs = "T", selDefs = "M", sep = "", mzData = mzShift, dzData = dzShift, tryHard = "yes"))
	expect_true(m12Shift$output$status$code %in% c(0, 1))
	expect_lt(abs(m12Shift$output$Minus2LogLikelihood - m12$output$Minus2LogLikelihood), 1e-3)

	# Compatible with selCovs and summary/plot helpers
	mCov = suppressMessages(umxGxE(selDVs = "T", selDefs = "M", selCovs = "cov", sep = "", mzData = mzSim, dzData = dzSim, autoRun = FALSE))
	expect_equal(length(omxGetParameters(mCov)), 13L)
	expect_true("cov_b_Var1" %in% names(omxGetParameters(mCov)))

	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off(), add = TRUE)
	expect_output(umxSummaryGxE(m12), "betaSelfMZ_r1c1")
})

test_that("umxGxE handles mixed concordance (MZ identical, DZ discordant) cleanly", {
	set.seed(2027)
	simPair = function(n, rA) {
		AM1 = rnorm(n); AM2 = rA * AM1 + sqrt(1 - rA^2) * rnorm(n)
		EM1 = rnorm(n); EM2 = rnorm(n)
		M1 = 2 + 0.8 * AM1 + 0.6 * EM1
		M2 = 2 + 0.8 * AM2 + 0.6 * EM2
		T1 = 5 + 0.5 * AM1 + 0.5 * rnorm(n)
		T2 = 5 + 0.5 * AM2 + 0.5 * rnorm(n)
		data.frame(T1 = T1, T2 = T2, M1 = M1, M2 = M2)
	}
	mzPGS = simPair(300, 1.0)
	mzPGS$M2 = mzPGS$M1 # 100%-concordant MZ moderator (e.g., PGS)
	dzPGS = simPair(300, 0.5)

	mPGS = suppressMessages(umxGxE(selDVs = "T", selDefs = "M", sep = "", mzData = mzPGS, dzData = dzPGS, tryHard = "yes"))
	expect_true(mPGS$output$status$code %in% c(0, 1))
	expect_equal(length(coef(mPGS)), 11L)
	expect_false(mPGS$top$betaCoTwinMZ$free[1, 1])
	expect_equal(mPGS$top$betaCoTwinMZ$values[1, 1], 0)
	expect_true(mPGS$top$betaSelfMZ$free[1, 1])
	expect_true(mPGS$top$betaSelfDZ$free[1, 1])
	expect_true(mPGS$top$betaCoTwinDZ$free[1, 1])
})

test_that("umxGxE binary DV with M1 != M2 frees moderator slopes and interceptDZ", {
	set.seed(2028)
	simPair = function(n, rA) {
		AM1 = rnorm(n); AM2 = rA * AM1 + sqrt(1 - rA^2) * rnorm(n)
		EM1 = rnorm(n); EM2 = rnorm(n)
		M1 = 0.8 * AM1 + 0.6 * EM1
		M2 = 0.8 * AM2 + 0.6 * EM2
		T1 = 0.5 * AM1 + 0.5 * rnorm(n)
		T2 = 0.5 * AM2 + 0.5 * rnorm(n)
		data.frame(T1 = T1, T2 = T2, M1 = M1, M2 = M2)
	}
	mzB = simPair(150, 1.0)
	dzB = simPair(150, 0.5)
	cutT = median(c(mzB$T1, dzB$T1))
	mzB$T1 = umxFactor(ifelse(mzB$T1 > cutT, "hi", "lo"))
	mzB$T2 = umxFactor(ifelse(mzB$T2 > cutT, "hi", "lo"))
	dzB$T1 = umxFactor(ifelse(dzB$T1 > cutT, "hi", "lo"))
	dzB$T2 = umxFactor(ifelse(dzB$T2 > cutT, "hi", "lo"))

	mBin = suppressMessages(umxGxE(selDVs = "T", selDefs = "M", sep = "", mzData = mzB, dzData = dzB, tryHard = "yes"))
	expect_true(mBin$output$status$code %in% c(0, 1))
	expect_false(mBin$top$interceptMZ$free[1, 1])
	expect_true(mBin$top$interceptDZ$free[1, 1])
	expect_true(mBin$top$betaSelfMZ$free[1, 1])
	expect_true(mBin$top$betaCoTwinMZ$free[1, 1])
	expect_true(mBin$top$betaSelfDZ$free[1, 1])
	expect_true(mBin$top$betaCoTwinDZ$free[1, 1])
	expect_equal(length(coef(mBin)), 12L)
})

test_that("umxGxE emits Murray et al. (2016) skew x correlation warning on skewed correlated continuous DVs only", {
	set.seed(2029)
	nFam = 120
	mod1 = rnorm(nFam)
	mod2 = mod1
	# Positive skew + positive r -> positive spurious bias direction
	yPos1 = exp(0.6 * mod1 + rnorm(nFam, sd = 0.7))
	yPos2 = exp(0.6 * mod2 + rnorm(nFam, sd = 0.7))
	mzPos = data.frame(T1 = yPos1[1:60], T2 = yPos2[1:60], M1 = mod1[1:60], M2 = mod2[1:60])
	dzPos = data.frame(T1 = yPos1[61:120], T2 = yPos2[61:120], M1 = mod1[61:120], M2 = mod2[61:120])
	expect_warning(
		suppressMessages(umxGxE(selDVs = "T", selDefs = "M", sep = "", mzData = mzPos, dzData = dzPos, autoRun = FALSE)),
		"spurious positive GxE.*Murray et al., 2016"
	)

	# Negative skew + positive r -> negative spurious bias direction
	mzNegSkew = mzPos; dzNegSkew = dzPos
	mzNegSkew$T1 = -mzPos$T1; mzNegSkew$T2 = -mzPos$T2
	dzNegSkew$T1 = -dzPos$T1; dzNegSkew$T2 = -dzPos$T2
	mzNegSkew$M1 = -mzPos$M1; mzNegSkew$M2 = -mzPos$M2
	dzNegSkew$M1 = -dzPos$M1; dzNegSkew$M2 = -dzPos$M2
	expect_warning(
		suppressMessages(umxGxE(selDVs = "T", selDefs = "M", sep = "", mzData = mzNegSkew, dzData = dzNegSkew, autoRun = FALSE)),
		"spurious negative GxE.*Murray et al., 2016"
	)

	# Positive skew + negative r -> negative spurious bias direction
	mzNegR = mzPos; dzNegR = dzPos
	mzNegR$M1 = -mzPos$M1; mzNegR$M2 = -mzPos$M2
	dzNegR$M1 = -dzPos$M1; dzNegR$M2 = -dzPos$M2
	expect_warning(
		suppressMessages(umxGxE(selDVs = "T", selDefs = "M", sep = "", mzData = mzNegR, dzData = dzNegR, autoRun = FALSE)),
		"spurious negative GxE.*Murray et al., 2016"
	)

	# Normal correlated DV -> no Murray warning
	yNorm1 = 0.6 * mod1 + rnorm(nFam, sd = 0.7)
	yNorm2 = 0.6 * mod2 + rnorm(nFam, sd = 0.7)
	mzNorm = data.frame(T1 = yNorm1[1:60], T2 = yNorm2[1:60], M1 = mod1[1:60], M2 = mod2[1:60])
	dzNorm = data.frame(T1 = yNorm1[61:120], T2 = yNorm2[61:120], M1 = mod1[61:120], M2 = mod2[61:120])
	wNorm = character(0)
	withCallingHandlers(
		suppressMessages(umxGxE(selDVs = "T", selDefs = "M", sep = "", mzData = mzNorm, dzData = dzNorm, autoRun = FALSE)),
		warning = function(w) { wNorm <<- c(wNorm, conditionMessage(w)); invokeRestart("muffleWarning") }
	)
	expect_false(any(grepl("Murray et al", wNorm, fixed = TRUE)))

	# Skewed but uncorrelated DV -> no Murray warning
	yUnc1 = exp(rnorm(nFam, sd = 0.9))
	yUnc2 = exp(rnorm(nFam, sd = 0.9))
	modOrth = as.numeric(residuals(stats::lm(rnorm(nFam) ~ yUnc1 + yUnc2)))
	mzUnc = data.frame(T1 = yUnc1[1:60], T2 = yUnc2[1:60], M1 = modOrth[1:60], M2 = modOrth[1:60])
	dzUnc = data.frame(T1 = yUnc1[61:120], T2 = yUnc2[61:120], M1 = modOrth[61:120], M2 = modOrth[61:120])
	wUnc = character(0)
	withCallingHandlers(
		suppressMessages(umxGxE(selDVs = "T", selDefs = "M", sep = "", mzData = mzUnc, dzData = dzUnc, autoRun = FALSE)),
		warning = function(w) { wUnc <<- c(wUnc, conditionMessage(w)); invokeRestart("muffleWarning") }
	)
	expect_false(any(grepl("Murray et al", wUnc, fixed = TRUE)))

	# Binary factor DV -> no Murray warning
	cutPos = stats::quantile(c(yPos1, yPos2), probs = 0.85)
	mzBin = mzPos; dzBin = dzPos
	mzBin$T1 = umxFactor(ifelse(mzBin$T1 > cutPos, "hi", "lo"))
	mzBin$T2 = umxFactor(ifelse(mzBin$T2 > cutPos, "hi", "lo"))
	dzBin$T1 = umxFactor(ifelse(dzBin$T1 > cutPos, "hi", "lo"))
	dzBin$T2 = umxFactor(ifelse(dzBin$T2 > cutPos, "hi", "lo"))
	wBin = character(0)
	withCallingHandlers(
		suppressMessages(umxGxE(selDVs = "T", selDefs = "M", sep = "", mzData = mzBin, dzData = dzBin, autoRun = FALSE)),
		warning = function(w) { wBin <<- c(wBin, conditionMessage(w)); invokeRestart("muffleWarning") }
	)
	expect_false(any(grepl("Murray et al", wBin, fixed = TRUE)))
})
