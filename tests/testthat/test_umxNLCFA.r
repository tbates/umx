# ==============================================================================
# = Truth-Seeking 3-Tier Test Suite for umxNLCFA() and umxSLODR()              =
# = Tier 1: Mathematical & API invariants (GH moments, SHASH moments, S4/opt)  =
# = Tier 2: Independent pure-R marginal -2LL parity & native/mixture parity    =
# = Tier 3: Known-population recovery & SLODR falsification (ceiling/skew/true)=
# ==============================================================================

library(testthat)
library(umx)

hasNativeNlcfa = exists("mxFitFunctionNLCFA", envir = asNamespace("OpenMx"), inherits = FALSE)

# Independent pure-R evaluator of the exact marginal -2LL for umxNLCFA
# Computes sum_i -2 * log( sum_q w_q * prod_j L_{ij}(z_q) ) directly from
# statistical definitions (dnorm / pnorm) using log-sum-exp, with zero OpenMx calls.
ref_nlcfa_m2ll <- function(data, selDVs, covs = NULL,
	nu, lam1, lam2, logPsi, tau1, nodes, weights, betaCov = NULL,
	lower = rep(-Inf, length(selDVs)), upper = rep(Inf, length(selDVs))) {

	nObs = nrow(data)
	nVar = length(selDVs)
	Q = length(nodes)
	logW = log(weights / sum(weights))

	# Pre-extract covariate matrix if present
	covShift = matrix(0, nrow = nObs, ncol = nVar)
	if (!is.null(covs) && length(covs) > 0L) {
		xCov = matrix(0, nrow = nObs, ncol = length(covs))
		for (cIdx in seq_len(length(covs))) {
			xCov[, cIdx] = as.numeric(data[[covs[cIdx]]])
		}
		covShift = xCov %*% betaCov
	}

	# Pre-extract raw indicator values (single input representation)
	xList = vector("list", nVar)
	for (j in seq_len(nVar)) {
		xList[[j]] = as.numeric(data[[selDVs[j]]])
	}

	# Accumulate log-likelihood matrix: nObs x Q
	logLikMat = matrix(0, nrow = nObs, ncol = Q)
	for (q in seq_len(Q)) {
		zq = nodes[q]
		zq2c = zq^2 - 1
		llq = rep(logW[q], nObs)
		for (j in seq_len(nVar)) {
			muVec = nu[j] + lam1[j] * zq + lam2[j] * zq2c + covShift[, j]
			sdVal = sqrt(exp(logPsi[j] + tau1[j] * zq))
			xVal = xList[[j]]
			loJ = lower[j]
			upJ = upper[j]
			lowMask = is.finite(loJ) & !is.na(xVal) & (xVal <= loJ)
			highMask = is.finite(upJ) & !is.na(xVal) & (xVal >= upJ)
			midMask = !is.na(xVal) & !lowMask & !highMask
			if (any(midMask)) {
				llq[midMask] = llq[midMask] + stats::dnorm(xVal[midMask], mean = muVec[midMask], sd = sdVal, log = TRUE)
			}
			if (any(lowMask)) {
				llq[lowMask] = llq[lowMask] + stats::pnorm((loJ - muVec[lowMask]) / sdVal, lower.tail = TRUE, log.p = TRUE)
			}
			if (any(highMask)) {
				llq[highMask] = llq[highMask] + stats::pnorm((upJ - muVec[highMask]) / sdVal, lower.tail = FALSE, log.p = TRUE)
			}
		}
		logLikMat[, q] = llq
	}

	# Numerically stable row-wise log-sum-exp (plain loop)
	maxRow = numeric(nObs)
	for (i in seq_len(nObs)) {
		maxRow[i] = max(logLikMat[i, ])
	}
	rowLogLik = maxRow + log(rowSums(exp(logLikMat - maxRow)))
	-2 * sum(rowLogLik)
}

# Helper to compute standardized SHASH weights directly from mathematical definition
ref_shash_weights <- function(nodes, eps) {
	m0 = stats::integrate(function(z) sqrt(1 + z^2) * stats::dnorm(z), -Inf, Inf, rel.tol = 1e-13)$value
	shEps = sinh(eps)
	muY = m0 * shEps
	sdY = sqrt(1 + (3 - m0^2) * shEps^2)
	y = muY + sdY * nodes
	u = asinh(y) - eps
	w = (cosh(u) / sqrt(1 + y^2)) * exp(-0.5 * sinh(u)^2) + 1e-300
	w / sum(w)
}

# Helper to simulate from standardized 1-parameter SHASH(eps)
sim_shash_g <- function(n, eps) {
	m0 = stats::integrate(function(z) sqrt(1 + z^2) * stats::dnorm(z), -Inf, Inf, rel.tol = 1e-13)$value
	shEps = sinh(eps)
	muY = m0 * shEps
	sdY = sqrt(1 + (3 - m0^2) * shEps^2)
	z = stats::rnorm(n)
	y = sinh(asinh(z) + eps)
	(y - muY) / sdY
}

# ==============================================================================
# TIER 1: Mathematical & API Invariants
# ==============================================================================

test_that("Tier 1: Golub-Welsch Gauss-Hermite quadrature satisfies exact standard normal moments", {
	for (Q in c(5L, 11L, 15L)) {
		gh = umx:::xmu_nlcfa_gh_quadrature(Q)
		expect_equal(length(gh$nodes), Q)
		expect_equal(length(gh$weights), Q)
		expect_true(all(gh$weights > 0))
		expect_equal(sum(gh$weights), 1, tolerance = 1e-12)
		expect_equal(sum(gh$weights * gh$nodes), 0, tolerance = 1e-12)
		expect_equal(sum(gh$weights * gh$nodes^2), 1, tolerance = 1e-12)
		expect_equal(sum(gh$weights * gh$nodes^3), 0, tolerance = 1e-12)
		expect_equal(sum(gh$weights * gh$nodes^4), 3, tolerance = 1e-11)
	}
})

test_that("Tier 1: Standardized 1-parameter SHASH quadrature has exact mean 0, variance 1, Gaussian nesting, and skew anti-symmetry", {
	grid = umx:::xmu_nlcfa_shash_grid(Q = 25L)
	x = grid$nodes
	epsVec = c(-1.0, -0.5, 0.0, 0.5, 1.0)
	skewVec = numeric(length(epsVec))
	for (k in seq_len(length(epsVec))) {
		w = ref_shash_weights(x, epsVec[k])
		mu = sum(w * x)
		va = sum(w * (x - mu)^2)
		sk = sum(w * ((x - mu) / sqrt(va))^3)
		kt = sum(w * ((x - mu) / sqrt(va))^4) - 3
		tol = if (abs(epsVec[k]) == 0.0) 1e-5 else if (abs(epsVec[k]) <= 0.5) 5e-4 else 5e-3
		expect_equal(mu, 0, tolerance = tol)
		expect_equal(va, 1, tolerance = tol)
		skewVec[k] = sk
		if (epsVec[k] == 0.0) {
			expect_equal(sk, 0, tolerance = 1e-10)
			expect_equal(kt, 0, tolerance = 1e-4)
		}
	}
	# Anti-symmetry: skew(-eps) == -skew(eps), positive eps -> positive skew
	expect_equal(skewVec[1L], -skewVec[5L], tolerance = 1e-10)
	expect_equal(skewVec[2L], -skewVec[4L], tolerance = 1e-10)
	expect_true(skewVec[4L] > 0.3)
	expect_true(skewVec[2L] < -0.3)
})

test_that("Tier 1: autoRun = FALSE, class persistence across mxRun(), and optimizer restoration", {
	set.seed(101)
	n = 150
	g = stats::rnorm(n)
	df = data.frame(
		y1 = 0.7 * g + stats::rnorm(n, 0, 0.7),
		y2 = 0.7 * g + stats::rnorm(n, 0, 0.7),
		y3 = 0.7 * g + stats::rnorm(n, 0, 0.7)
	)
	origOpt = umx_set_optimizer(silent = TRUE)
	mBuild = umxNLCFA("t1_build", selDVs = c("y1", "y2", "y3"), data = df, Q = 7L,
		autoRun = FALSE, optimizer = "SLSQP")
	expect_equal(umx_set_optimizer(silent = TRUE), origOpt)
	expect_s4_class(mBuild, "MxModelNLCFA")
	expect_false(umx_has_been_run(mBuild))
	if (hasNativeNlcfa) {
		expect_true(inherits(mBuild$fitfunction, "MxFitFunctionNLCFA"))
	}

	mRun = OpenMx::mxRun(mBuild, silent = TRUE)
	expect_s4_class(mRun, "MxModelNLCFA")
	expect_true(umx_has_been_run(mRun))
	outSum = umxSummary(mRun, showDiagnostics = FALSE)
	expect_true(is.list(outSum))
	expect_equal(nrow(outSum$parameters), 3L)
	expect_equal(outSum$fit$Engine, if (hasNativeNlcfa) "nlcfa" else "mixture")
})

test_that("Tier 1: single censoring interface (deleted arguments absent from formals)", {
	for (fnName in c("umxNLCFA", "umxSLODR")) {
		fnFormals = formals(get(fnName, envir = asNamespace("umx")))
		for (badArg in c("DEvars", "doubleEntrySuffix", "fixCensorThresholds", "censorCuts")) {
			expect_false(badArg %in% names(fnFormals))
		}
		expect_true("lower" %in% names(fnFormals))
		expect_true("upper" %in% names(fnFormals))
	}
})

# ==============================================================================
# TIER 2: Independent Formula Parity (-2LL from statistical definition)
# ==============================================================================

test_that("Tier 2: Exact -2LL parity across all 6 regimes plus active-tail edges on both native nlcfa and mixture fallback engines", {
	set.seed(202)
	n = 120
	g = stats::rnorm(n)
	age = stats::rnorm(n)
	sex = stats::rbinom(n, 1, 0.5)
	dfRaw = data.frame(
		y1  = 1.0 + 0.75 * g - 0.12 * (g^2 - 1) + 0.25 * age - 0.15 * sex + stats::rnorm(n, 0, 0.6),
		y2  = 2.0 + 0.65 * g - 0.08 * (g^2 - 1) - 0.10 * age + 0.30 * sex + stats::rnorm(n, 0, 0.7),
		y3  = 0.5 + 0.80 * g - 0.10 * (g^2 - 1) + 0.15 * age + 0.10 * sex + stats::rnorm(n, 0, 0.65),
		y4  = -0.5 + 0.70 * g - 0.05 * (g^2 - 1) - 0.20 * age - 0.25 * sex + stats::rnorm(n, 0, 0.75),
		age = age,
		sex = sex
	)
	selDVs = c("y1", "y2", "y3", "y4")

	# Non-trivial test parameter vector
	nuT = c(0.8, 1.9, 0.4, -0.3)
	lam1T = c(0.72, 0.61, 0.84, 0.68)
	lam2T = c(-0.14, 0.09, -0.11, -0.06)
	logPsiT = log(c(0.42, 0.55, 0.38, 0.61))
	tau1T = c(0.22, -0.18, 0.15, -0.10)
	betaT = matrix(c(0.20, -0.12, 0.18, -0.25, -0.14, 0.28, 0.08, -0.20), nrow = 2L, ncol = 4L, byrow = TRUE)

	dfCens = dfRaw
	cutLeft = 0.2
	cutRight = 2.6
	dfCens$y1 = pmax(dfCens$y1, cutLeft)
	dfCens$y2 = pmin(dfCens$y2, cutRight)
	expect_true(sum(dfCens$y1 <= cutLeft) > 5L)
	expect_true(sum(dfCens$y2 >= cutRight) > 5L)
	loRef = rep(-Inf, 4L)
	loRef[1L] = cutLeft
	upRef = rep(Inf, 4L)
	upRef[2L] = cutRight

	# Two-sided battery data: y1 and y2 clamped at both bounds
	dfTwo = dfRaw
	dfTwo$y1 = pmin(pmax(dfTwo$y1, cutLeft), cutRight)
	dfTwo$y2 = pmin(pmax(dfTwo$y2, cutLeft), cutRight)
	loTwoRef = c(cutLeft, cutLeft, -Inf, -Inf)
	upTwoRef = c(cutRight, cutRight, Inf, Inf)

	gh11 = umx:::xmu_nlcfa_gh_quadrature(11L)
	sh21 = umx:::xmu_nlcfa_shash_grid(21L)
	sh19 = umx:::xmu_nlcfa_shash_grid(19L)
	sh15 = umx:::xmu_nlcfa_shash_grid(15L)
	sh17 = umx:::xmu_nlcfa_shash_grid(17L)

	ref1 = ref_nlcfa_m2ll(dfRaw, selDVs, nu = nuT, lam1 = lam1T, lam2 = lam2T,
		logPsi = logPsiT, tau1 = rep(0, 4L), nodes = gh11$nodes, weights = gh11$weights)
	ref2 = ref_nlcfa_m2ll(dfRaw, selDVs, nu = nuT, lam1 = lam1T, lam2 = lam2T,
		logPsi = logPsiT, tau1 = rep(0, 4L), nodes = sh21$nodes, weights = ref_shash_weights(sh21$nodes, -0.6))
	ref3 = ref_nlcfa_m2ll(dfRaw, selDVs, nu = nuT, lam1 = lam1T, lam2 = lam2T,
		logPsi = logPsiT, tau1 = tau1T, nodes = gh11$nodes, weights = gh11$weights)
	ref4 = ref_nlcfa_m2ll(dfCens, selDVs,
		nu = nuT, lam1 = lam1T, lam2 = lam2T, logPsi = logPsiT, tau1 = rep(0, 4L),
		nodes = sh19$nodes, weights = ref_shash_weights(sh19$nodes, 0.45),
		lower = loRef, upper = upRef)
	ref6 = ref_nlcfa_m2ll(dfTwo, selDVs,
		nu = nuT, lam1 = lam1T, lam2 = lam2T, logPsi = logPsiT, tau1 = rep(0, 4L),
		nodes = sh17$nodes, weights = ref_shash_weights(sh17$nodes, 0.3),
		lower = loTwoRef, upper = upTwoRef)
	# Active-tail edge references (P6: no interior points within 1e-12 of a bound)
	refEdgeA = ref_nlcfa_m2ll(dfRaw, selDVs, nu = nuT, lam1 = lam1T, lam2 = lam2T,
		logPsi = logPsiT, tau1 = rep(0, 4L), nodes = gh11$nodes, weights = gh11$weights,
		lower = c(-Inf, -Inf, -Inf, -99))
	refEdgeB = ref_nlcfa_m2ll(dfCens, selDVs, nu = nuT, lam1 = lam1T, lam2 = lam2T,
		logPsi = logPsiT, tau1 = rep(0, 4L), nodes = sh19$nodes,
		weights = ref_shash_weights(sh19$nodes, 0.45),
		lower = loRef, upper = c(99, cutRight, Inf, Inf))
	ref5 = ref_nlcfa_m2ll(dfRaw, selDVs, covs = c("age", "sex"),
		nu = nuT, lam1 = lam1T, lam2 = lam2T, logPsi = logPsiT, tau1 = tau1T,
		nodes = sh15$nodes, weights = ref_shash_weights(sh15$nodes, -0.35), betaCov = betaT)

	enginesToTest = if (hasNativeNlcfa) c("nlcfa", "mixture") else c("mixture")
	for (eng in enginesToTest) {
		# --- Regime 1: Uncensored Gaussian NLCFA ---
		m1 = umxNLCFA(paste0("t2_gauss_", eng), selDVs = selDVs, data = dfRaw, Q = 11L, engine = eng, autoRun = FALSE)
		m1$nu$values[] = nuT
		m1$lam1$values[] = lam1T
		m1$lam2$values[] = lam2T
		m1$logPsi$values[] = logPsiT
		m1Eval = OpenMx::mxRun(m1, useOptimizer = FALSE, silent = TRUE)
		expect_equal(as.numeric(m1Eval$output$Minus2LogLikelihood), ref1, tolerance = 1e-6)

		# --- Regime 2: Uncensored SHASH NLCFA (epsG = -0.6) ---
		m2 = umxNLCFA(paste0("t2_shash_", eng), selDVs = selDVs, data = dfRaw, latentDensity = "shash", Q = 21L, engine = eng, autoRun = FALSE)
		m2$nu$values[] = nuT
		m2$lam1$values[] = lam1T
		m2$lam2$values[] = lam2T
		m2$logPsi$values[] = logPsiT
		m2$epsG$values[1L, 1L] = -0.6
		m2Eval = OpenMx::mxRun(m2, useOptimizer = FALSE, silent = TRUE)
		expect_equal(as.numeric(m2Eval$output$Minus2LogLikelihood), ref2, tolerance = 1e-6)

		# --- Regime 3: Heteroscedastic NLCFA (non-zero tau1) ---
		m3 = umxNLCFA(paste0("t2_het_", eng), selDVs = selDVs, data = dfRaw, heteroscedastic = TRUE, Q = 11L, engine = eng, autoRun = FALSE)
		m3$nu$values[] = nuT
		m3$lam1$values[] = lam1T
		m3$lam2$values[] = lam2T
		m3$logPsi$values[] = logPsiT
		m3$tau1$values[] = tau1T
		m3Eval = OpenMx::mxRun(m3, useOptimizer = FALSE, silent = TRUE)
		expect_equal(as.numeric(m3Eval$output$Minus2LogLikelihood), ref3, tolerance = 1e-6)

		# --- Regime 4: Mixed uncensored + left-censored + right-censored Tobit ---
		m4 = umxNLCFA(paste0("t2_cens_", eng), selDVs = selDVs, data = dfCens,
			lower = c(y1 = cutLeft), upper = c(y2 = cutRight),
			latentDensity = "shash", Q = 19L, engine = eng, autoRun = FALSE)
		m4$nu$values[] = nuT
		m4$lam1$values[] = lam1T
		m4$lam2$values[] = lam2T
		m4$logPsi$values[] = logPsiT
		m4$epsG$values[1L, 1L] = 0.45
		m4Eval = OpenMx::mxRun(m4, useOptimizer = FALSE, silent = TRUE)
		expect_equal(as.numeric(m4Eval$output$Minus2LogLikelihood), ref4, tolerance = 1e-6)

		# --- Regime 5: Covariate-adjusted NLCFA ---
		m5 = umxNLCFA(paste0("t2_cov_", eng), selDVs = selDVs, covs = c("age", "sex"), data = dfRaw,
			heteroscedastic = TRUE, latentDensity = "shash", Q = 15L, engine = eng, autoRun = FALSE)
		m5$nu$values[] = nuT
		m5$lam1$values[] = lam1T
		m5$lam2$values[] = lam2T
		m5$logPsi$values[] = logPsiT
		m5$tau1$values[] = tau1T
		m5$betaCov$values[,] = betaT
		m5$epsG$values[1L, 1L] = -0.35
		m5Eval = OpenMx::mxRun(m5, useOptimizer = FALSE, silent = TRUE)
		expect_equal(as.numeric(m5Eval$output$Minus2LogLikelihood), ref5, tolerance = 1e-6)

		# --- Regime 6: Simultaneous two-sided censoring on y1 and y2 ---
		m6 = umxNLCFA(paste0("t2_two_", eng), selDVs = selDVs, data = dfTwo,
			lower = c(y1 = cutLeft, y2 = cutLeft), upper = c(y1 = cutRight, y2 = cutRight),
			latentDensity = "shash", Q = 17L, engine = eng, autoRun = FALSE)
		m6$nu$values[] = nuT
		m6$lam1$values[] = lam1T
		m6$lam2$values[] = lam2T
		m6$logPsi$values[] = logPsiT
		m6$epsG$values[1L, 1L] = 0.3
		m6Eval = OpenMx::mxRun(m6, useOptimizer = FALSE, silent = TRUE)
		# Stock mxExpectationNormal ordinal CDFs carry ~1e-5 relative MVN error on 3-level factors; native C++ is exact
		tol6 = if (eng == "mixture") 1e-4 else 1e-6
		expect_equal(as.numeric(m6Eval$output$Minus2LogLikelihood), ref6, tolerance = tol6)
	}

	# Active-tail edges: inactive bounds match exact uncensored -2LL on both engines
	for (eng in enginesToTest) {
		warnSeen = character(0)
		mEdgeA = withCallingHandlers(
			umxNLCFA(paste0("t2_edgeA_", eng), selDVs = selDVs, data = dfRaw,
				lower = c(y4 = -99), Q = 11L, engine = eng, autoRun = FALSE),
			warning = function(w) {
				warnSeen <<- c(warnSeen, conditionMessage(w))
			}
		)
		expect_true(any(grepl("0 observations at or beyond", warnSeen, fixed = TRUE)))
		mEdgeA$nu$values[] = nuT
		mEdgeA$lam1$values[] = lam1T
		mEdgeA$lam2$values[] = lam2T
		mEdgeA$logPsi$values[] = logPsiT
		mEdgeAEval = OpenMx::mxRun(mEdgeA, useOptimizer = FALSE, silent = TRUE)
		expect_equal(as.numeric(mEdgeAEval$output$Minus2LogLikelihood), refEdgeA, tolerance = 1e-6)
		expect_equal(as.numeric(mEdgeAEval$output$Minus2LogLikelihood), ref1, tolerance = 1e-6)

		mEdgeB = umxNLCFA(paste0("t2_edgeB_", eng), selDVs = selDVs, data = dfCens,
			lower = c(y1 = cutLeft), upper = c(y1 = 99, y2 = cutRight),
			latentDensity = "shash", Q = 19L, engine = eng, autoRun = FALSE)
		mEdgeB$nu$values[] = nuT
		mEdgeB$lam1$values[] = lam1T
		mEdgeB$lam2$values[] = lam2T
		mEdgeB$logPsi$values[] = logPsiT
		mEdgeB$epsG$values[1L, 1L] = 0.45
		mEdgeBEval = OpenMx::mxRun(mEdgeB, useOptimizer = FALSE, silent = TRUE)
		expect_equal(as.numeric(mEdgeBEval$output$Minus2LogLikelihood), refEdgeB, tolerance = 1e-6)
	}

	# Full optimization parity between native and mixture on censored SHASH (+ diagnostics identity)
	if (hasNativeNlcfa) {
		mFitNat = umxNLCFA("t2_fit_nat", selDVs = selDVs, data = dfCens,
			lower = c(y1 = cutLeft), upper = c(y2 = cutRight),
			latentDensity = "shash", Q = 15L, engine = "nlcfa", autoRun = TRUE)
		mFitMix = umxNLCFA("t2_fit_mix", selDVs = selDVs, data = dfCens,
			lower = c(y1 = cutLeft), upper = c(y2 = cutRight),
			latentDensity = "shash", Q = 15L, engine = "mixture", autoRun = TRUE)
		expect_equal(mFitNat$output$status$code, 0)
		expect_equal(mFitMix$output$status$code, 0)
		expect_equal(
			as.numeric(mFitNat$output$Minus2LogLikelihood),
			as.numeric(mFitMix$output$Minus2LogLikelihood),
			tolerance = 1e-4
		)
		expect_equal(
			OpenMx::omxGetParameters(mFitNat),
			OpenMx::omxGetParameters(mFitMix)[names(OpenMx::omxGetParameters(mFitNat))],
			tolerance = 2e-3
		)
		diagNat = umxSummary(mFitNat, showDiagnostics = FALSE)$diagnostics
		diagMix = umxSummary(mFitMix, showDiagnostics = FALSE)$diagnostics
		for (cn in c("N", "Mean", "SD", "Skew", "Kurt", "PctMin", "PctMax", "PctCens")) {
			expect_equal(diagNat[[cn]], diagMix[[cn]])
		}
	}
})

test_that("Tier 2: Exact zero-lag same-grid SHASH nesting and exact linear 1-factor CFA parity vs umxRAM", {
	set.seed(203)
	n = 250
	g = stats::rnorm(n)
	df = data.frame(
		y1 = 0.70 * g + stats::rnorm(n, 0, sqrt(1 - 0.70^2)),
		y2 = 0.75 * g + stats::rnorm(n, 0, sqrt(1 - 0.75^2)),
		y3 = 0.65 * g + stats::rnorm(n, 0, sqrt(1 - 0.65^2)),
		y4 = 0.80 * g + stats::rnorm(n, 0, sqrt(1 - 0.80^2))
	)
	selDVs = c("y1", "y2", "y3", "y4")

	# Same-grid Gaussian (freeSkewG = FALSE) vs SHASH fixed at epsG = 0
	mFix = umxNLCFA("t2_fix", selDVs = selDVs, data = df, latentDensity = "shash",
		freeSkewG = FALSE, Q = 21L, autoRun = FALSE)
	mFree = umxNLCFA("t2_free", selDVs = selDVs, data = df, latentDensity = "shash",
		freeSkewG = TRUE, Q = 21L, autoRun = FALSE)
	eFix = OpenMx::mxRun(mFix, useOptimizer = FALSE, silent = TRUE)
	eFree = OpenMx::mxRun(mFree, useOptimizer = FALSE, silent = TRUE)
	expect_equal(
		as.numeric(eFix$output$Minus2LogLikelihood),
		as.numeric(eFree$output$Minus2LogLikelihood),
		tolerance = 1e-10
	)

	# Linear Gaussian NLCFA on Q = 25 matches exact analytical MVN 1-factor umxRAM to < 1e-4
	mLinNlcfa = umxNLCFA("t2_lin_nlcfa", selDVs = selDVs, data = df,
		freeLam2 = FALSE, latentDensity = "shash", freeSkewG = FALSE, Q = 25L, autoRun = TRUE)
	mLinRam = umxRAM("t2_lin_ram", data = df,
		umxPath("g", to = selDVs, values = 0.7),
		umxPath(v.m. = selDVs),
		umxPath(v1m0 = "g"),
		autoRun = TRUE
	)
	expect_equal(mLinNlcfa$output$status$code, 0)
	expect_equal(mLinRam$output$status$code, 0)
	expect_equal(
		as.numeric(mLinNlcfa$output$Minus2LogLikelihood),
		as.numeric(mLinRam$output$Minus2LogLikelihood),
		tolerance = 1e-4
	)
})

# ==============================================================================
# TIER 3: Known-Population Structural Recovery & Falsification
# ==============================================================================

test_that("Tier 3A: Tobit-bound umxNLCFA eliminates spurious SLODR caused purely by ceiling censoring", {
	set.seed(301)
	n = 750
	g = stats::rnorm(n)
	lamTrue = 0.75
	sdE = sqrt(1 - lamTrue^2)
	dfLat = data.frame(
		y1 = lamTrue * g + stats::rnorm(n, 0, sdE),
		y2 = lamTrue * g + stats::rnorm(n, 0, sdE),
		y3 = lamTrue * g + stats::rnorm(n, 0, sdE),
		y4 = lamTrue * g + stats::rnorm(n, 0, sdE),
		y5 = lamTrue * g + stats::rnorm(n, 0, sdE)
	)
	# Apply ~20% right ceiling censoring on y1 and y2 with exact finite cuts
	cut1 = round(as.numeric(stats::quantile(dfLat$y1, 0.80)), 3)
	cut2 = round(as.numeric(stats::quantile(dfLat$y2, 0.80)), 3)
	dfObs = dfLat
	dfObs$y1 = pmin(dfObs$y1, cut1)
	dfObs$y2 = pmin(dfObs$y2, cut2)
	selDVs = c("y1", "y2", "y3", "y4", "y5")

	# 1. Naive uncensored Gaussian NLCFA produces large spurious negative lam2 on y1 & y2
	mNaiveLin = umxNLCFA("t3a_naive_lin", selDVs = selDVs, data = dfObs,
		freeLam2 = FALSE, latentDensity = "gaussian", Q = 15L)
	mNaiveNl = umxNLCFA("t3a_naive_nl", selDVs = selDVs, data = dfObs,
		freeLam2 = TRUE, latentDensity = "gaussian", Q = 15L)
	lrtNaive = as.numeric(mNaiveLin$output$Minus2LogLikelihood) - as.numeric(mNaiveNl$output$Minus2LogLikelihood)
	expect_true(lrtNaive > 25)
	expect_true(mean(as.numeric(mNaiveNl$lam2$values)[1L:2L]) < -0.08)

	# 2. Tobit-bound umxNLCFA recovers true constant-g structure (zero SLODR)
	expect_true(sum(dfObs$y1 >= cut1) >= 120L)
	expect_true(sum(dfObs$y2 >= cut2) >= 120L)

	mTobitLin = umxNLCFA("t3a_tobit_lin", selDVs = selDVs, data = dfObs,
		upper = c(y1 = cut1, y2 = cut2),
		freeLam2 = FALSE, latentDensity = "gaussian", Q = 15L)
	mTobitNl = umxNLCFA("t3a_tobit_nl", selDVs = selDVs, data = dfObs,
		upper = c(y1 = cut1, y2 = cut2),
		freeLam2 = TRUE, latentDensity = "gaussian", Q = 15L)
	expect_equal(mTobitNl$output$status$code, 0)
	lrtTobit = as.numeric(mTobitLin$output$Minus2LogLikelihood) - as.numeric(mTobitNl$output$Minus2LogLikelihood)
	pTobit = stats::pchisq(max(0, lrtTobit), df = 5, lower.tail = FALSE)
	expect_true(pTobit > 0.05)
	expect_lt(abs(mean(as.numeric(mTobitNl$lam1$values)) - lamTrue), 0.06)
	expect_lt(abs(mean(as.numeric(mTobitNl$lam2$values)[1L:2L])), 0.05)
})

test_that("Tier 3B: umxSLODR separates genuine latent g skewness from spurious Gaussian SLODR", {
	set.seed(302)
	n = 800
	epsTrue = -0.55
	g = sim_shash_g(n, epsTrue)
	lamTrue = 0.75
	sdE = sqrt(1 - lamTrue^2)
	dfSkew = data.frame(
		y1 = lamTrue * g + stats::rnorm(n, 0, sdE),
		y2 = lamTrue * g + stats::rnorm(n, 0, sdE),
		y3 = lamTrue * g + stats::rnorm(n, 0, sdE),
		y4 = lamTrue * g + stats::rnorm(n, 0, sdE),
		y5 = lamTrue * g + stats::rnorm(n, 0, sdE)
	)
	selDVs = c("y1", "y2", "y3", "y4", "y5")

	res = umxSLODR(selDVs = selDVs, data = dfSkew, Q = 19L)
	expect_s3_class(res, "umxSLODR")
	expect_equal(nrow(res$comparison), 4L)
	expect_equal(nrow(res$tests), 3L)

	# Standard Gaussian NLCFA falsely flags SLODR on skewed linear g
	expect_true(res$tests$dMinus2LL[1L] > 15)
	expect_true(res$comparison$mean_L2_std[2L] < -0.05)

	# Linear-SHASH detects latent g skewness and recovers negative epsG
	expect_true(res$tests$dMinus2LL[2L] > 15)
	epsHat = as.numeric(res$models$linear_shash$epsG$values[1L, 1L])
	expect_lt(abs(epsHat - epsTrue), 0.15)
	expect_true(res$comparison$g_Skew[3L] < -0.3)

	# Once latent skew is modeled, omnibus LRT retains Linear-SHASH and BIC prefers Linear-SHASH over both NLCFA models
	expect_true(res$tests$p[3L] > 0.05)
	expect_true(res$comparison$BIC[3L] < res$comparison$BIC[2L])
	expect_true(res$comparison$BIC[3L] < res$comparison$BIC[4L])

	# Verify S3 print and plot methods on umxSLODR
	pSlodr = plot(res, model = "nlcfa_shash", what = "R2")
	expect_s3_class(pSlodr, "ggplot")
	expect_silent(ggplot2::ggplot_build(pSlodr))
})

test_that("Tier 3C: umxNLCFA recovers genuine negative SLODR with SHASH latent g free", {
	set.seed(303)
	n = 800
	g = stats::rnorm(n)
	lam1True = 0.75
	lam2True = -0.15
	sdE = sqrt(0.40)
	dfTrue = data.frame(
		y1 = lam1True * g + lam2True * (g^2 - 1) + stats::rnorm(n, 0, sdE),
		y2 = lam1True * g + lam2True * (g^2 - 1) + stats::rnorm(n, 0, sdE),
		y3 = lam1True * g + lam2True * (g^2 - 1) + stats::rnorm(n, 0, sdE),
		y4 = lam1True * g + lam2True * (g^2 - 1) + stats::rnorm(n, 0, sdE),
		y5 = lam1True * g + lam2True * (g^2 - 1) + stats::rnorm(n, 0, sdE)
	)
	selDVs = c("y1", "y2", "y3", "y4", "y5")

	mShash = umxNLCFA("t3c_true_slodr", selDVs = selDVs, data = dfTrue,
		latentDensity = "shash", freeSkewG = TRUE, Q = 19L)
	expect_equal(mShash$output$status$code, 0)
	lam2Hat = as.numeric(mShash$lam2$values)
	expect_true(all(lam2Hat < -0.05))
	expect_lt(abs(mean(lam2Hat) - lam2True), 0.05)
	expect_lt(abs(as.numeric(mShash$epsG$values[1L, 1L])), 0.30)

	sumOut = umxSummary(mShash, showDiagnostics = TRUE)
	expect_true(mean(sumOut$parameters$R2_gM2) > mean(sumOut$parameters$R2_gP2))
})

test_that("Tier 3D: Scale invariance on IQ-scaled indicators (mean 100, SD 15) with covariates", {
	set.seed(304)
	n = 400
	g = stats::rnorm(n)
	age = stats::rnorm(n)
	betaAgeTrue = 3.0
	dfZ = data.frame(
		y1  = 0.75 * g - 0.10 * (g^2 - 1) + 0.20 * age + stats::rnorm(n, 0, 0.65),
		y2  = 0.70 * g - 0.08 * (g^2 - 1) + 0.20 * age + stats::rnorm(n, 0, 0.70),
		y3  = 0.80 * g - 0.12 * (g^2 - 1) + 0.20 * age + stats::rnorm(n, 0, 0.60),
		y4  = 0.68 * g - 0.09 * (g^2 - 1) + 0.20 * age + stats::rnorm(n, 0, 0.72),
		age = age
	)
	dfIQ = dfZ
	for (v in c("y1", "y2", "y3", "y4")) {
		dfIQ[[v]] = 100 + 15 * dfZ[[v]]
	}
	selDVs = c("y1", "y2", "y3", "y4")

	mZ = umxNLCFA("t3d_z", selDVs = selDVs, covs = "age", data = dfZ, Q = 11L)
	mIQ = umxNLCFA("t3d_iq", selDVs = selDVs, covs = "age", data = dfIQ, Q = 11L)
	expect_equal(mZ$output$status$code, 0)
	expect_equal(mIQ$output$status$code, 0)

	sZ = umxSummary(mZ, showDiagnostics = FALSE)
	sIQ = umxSummary(mIQ, showDiagnostics = FALSE)
	expect_equal(sIQ$parameters$lam1_std, sZ$parameters$lam1_std, tolerance = 1e-3)
	expect_equal(sIQ$parameters$lam2_std, sZ$parameters$lam2_std, tolerance = 1e-3)
	expect_lt(abs(mean(as.numeric(mIQ$betaCov$values)) - betaAgeTrue), 1.5)
})

test_that("Tier 3E: S3 plotting, engine routing, zero-censored warning, mocked CRAN fallback, prefix safety, and Polite note validation", {
	set.seed(305)
	n = 160
	g = stats::rnorm(n)
	df = data.frame(
		y1 = pmin(0.7 * g + stats::rnorm(n, 0, 0.7), 0.8),
		y2 = 0.7 * g + stats::rnorm(n, 0, 0.7),
		y3 = 0.7 * g + stats::rnorm(n, 0, 0.7),
		age = stats::rnorm(n)
	)
	upVec = c(y1 = 0.8)

	# Auto engine: native when installed, stock mixture otherwise; bounds reach the engine
	mAuto = umxNLCFA("t3e_auto", selDVs = c("y1", "y2", "y3"), data = df, upper = upVec,
		latentDensity = "shash", Q = 11L)
	expect_equal(mAuto$output$status$code, 0)
	if (hasNativeNlcfa) {
		expect_true(inherits(mAuto$fitfunction, "MxFitFunctionNLCFA"))
		expect_equal(as.numeric(mAuto$fitfunction@upper[1L]), 0.8, tolerance = 1e-12)
	} else {
		expect_false(is.null(mAuto$dupMat))
	}

	# Explicit mixture engine with bounds builds dupMat and converges
	mMix = umxNLCFA("t3e_mix", selDVs = c("y1", "y2", "y3"), data = df, upper = upVec,
		latentDensity = "shash", Q = 11L, engine = "mixture")
	expect_equal(mMix$output$status$code, 0)
	expect_false(is.null(mMix$dupMat))

	# Warning when a finite bound has 0 censored observations (both engines)
	expect_warning(
		umxNLCFA("t3e_zero_cens", selDVs = c("y1", "y2", "y3"), data = df,
			upper = c(y1 = 999), Q = 7L, autoRun = FALSE),
		"0 observations at or beyond"
	)

	# Prefix safety: 'y' must not swallow 'y1' as a twin on the mixture path
	dfPre = data.frame(
		y = pmin(0.7 * g + stats::rnorm(n, 0, 0.7), 0.8),
		y1 = 0.7 * g + stats::rnorm(n, 0, 0.7),
		y2 = 0.7 * g + stats::rnorm(n, 0, 0.7)
	)
	mPre = umxNLCFA("t3e_prefix", selDVs = c("y", "y1", "y2"), data = dfPre,
		upper = c(y = 0.8), engine = "mixture", Q = 7L, autoRun = FALSE)
	expect_false(is.null(mPre$dupMat))
	expect_equal(colnames(mPre$dupMat$values), c("y_cont", "y_cens", "y1", "y2"))

	# Simulated legacy/CRAN OpenMx: no native fit function -> auto falls back to mixture
	testthat::local_mocked_bindings(xmu_nlcfa_get_native_fitfun = function() NULL, .package = "umx")
	mMock = umxNLCFA("t3e_mock", selDVs = c("y1", "y2", "y3"), data = df, upper = upVec,
		latentDensity = "shash", Q = 11L, engine = "auto", autoRun = FALSE)
	expect_false(inherits(mMock$fitfunction, "MxFitFunctionNLCFA"))
	expect_false(is.null(mMock$dupMat))
	expect_error(
		umxNLCFA("t3e_mock_err", selDVs = c("y1", "y2", "y3"), data = df, upper = upVec,
			engine = "nlcfa", autoRun = FALSE),
		"requires an OpenMx build with mxFitFunctionNLCFA"
	)

	# Plot methods (R2, loadings, density) return valid ggplot objects
	for (w in c("R2", "loadings", "density")) {
		p = plot(mAuto, what = w)
		expect_s3_class(p, "ggplot")
		expect_silent(ggplot2::ggplot_build(p))
	}

	# Input validation errors
	expect_error(umxNLCFA("bad1", selDVs = c("y1", "y2"), data = df), "Polite note:")
	expect_error(umxNLCFA("bad2", selDVs = c("y1_cont", "y2", "y3"), data = df), "was not found in data")
	dfBad = df
	dfBad$y2 = as.character(dfBad$y2)
	expect_error(umxNLCFA("bad3", selDVs = c("y1", "y2", "y3"), data = dfBad), "must be numeric")
	expect_error(umxNLCFA("bad4", selDVs = c("y1", "y2", "y3"), data = df,
		latentDensity = "gaussian", freeSkewG = TRUE), "Polite note:")
	expect_error(umxNLCFA("bad5", selDVs = c("y1", "y2", "y3"), data = df, Q = 2L), "Polite note:")
	dfNaCov = df
	dfNaCov$age[5L] = NA_real_
	expect_error(umxNLCFA("bad6", selDVs = c("y1", "y2", "y3"), covs = "age", data = dfNaCov), "Polite note:")
	expect_error(umxNLCFA("bad7", selDVs = c("y1", "y2", "y3"), covs = "y1", data = df, autoRun = FALSE), "appear in both")
	expect_error(umxNLCFA("bad8", selDVs = c("y1", "y2", "y3"), data = df,
		lower = c(y1 = 1), upper = c(y1 = 0), autoRun = FALSE), "must be strictly less than upper")
	expect_error(umxNLCFA("bad9", selDVs = c("y1", "y2", "y3"), data = df,
		upper = c(z9 = 1), autoRun = FALSE), "Polite note:")
})

test_that("Tier 3F: Native direct lower/upper two-sided Tobit + continuous covariate + heterogeneous SLODR + SHASH", {
	skip_if_not(hasNativeNlcfa, "Requires OpenMx build with mxFitFunctionNLCFA()")

	set.seed(306)
	n = 800
	epsTrue = -0.35
	g = sim_shash_g(n, epsTrue)
	age = stats::rnorm(n)
	lam1True = c(0.80, 0.75, 0.72, 0.78, 0.74)
	lam2True = c(-0.18, -0.18, -0.18, 0.0, 0.0)
	betaTrue = c(0.30, 0.25, 0.20, 0.35, 0.15)
	sdE = sqrt(0.35)

	dfLat = data.frame(
		y1 = lam1True[1L] * g + lam2True[1L] * (g^2 - 1) + betaTrue[1L] * age + stats::rnorm(n, 0, sdE),
		y2 = lam1True[2L] * g + lam2True[2L] * (g^2 - 1) + betaTrue[2L] * age + stats::rnorm(n, 0, sdE),
		y3 = lam1True[3L] * g + lam2True[3L] * (g^2 - 1) + betaTrue[3L] * age + stats::rnorm(n, 0, sdE),
		y4 = lam1True[4L] * g + lam2True[4L] * (g^2 - 1) + betaTrue[4L] * age + stats::rnorm(n, 0, sdE),
		y5 = lam1True[5L] * g + lam2True[5L] * (g^2 - 1) + betaTrue[5L] * age + stats::rnorm(n, 0, sdE),
		age = age
	)
	low1 = round(as.numeric(stats::quantile(dfLat$y1, 0.12)), 3)
	up1  = round(as.numeric(stats::quantile(dfLat$y1, 0.85)), 3)
	up2  = round(as.numeric(stats::quantile(dfLat$y2, 0.82)), 3)
	low3 = round(as.numeric(stats::quantile(dfLat$y3, 0.15)), 3)

	dfObs = dfLat
	dfObs$y1 = pmin(pmax(dfObs$y1, low1), up1)
	dfObs$y2 = pmin(dfObs$y2, up2)
	dfObs$y3 = pmax(dfObs$y3, low3)

	selDVs = c("y1", "y2", "y3", "y4", "y5")
	res = umxSLODR(
		selDVs = selDVs, data = dfObs, covs = "age",
		lower = c(y1 = low1, y3 = low3),
		upper = c(y1 = up1, y2 = up2),
		Q = 19L
	)
	expect_s3_class(res, "umxSLODR")
	expect_true(all(res$comparison$Status == 0L))
	expect_true(res$tests$p[3L] < 0.001)
	expect_true(all(res$diagnostics$PctCens[1L:3L] > 10))
	expect_true(all(res$diagnostics$PctCens[4L:5L] == 0))

	mFull = res$models$nlcfa_shash
	lam2Hat = as.numeric(mFull$lam2$values)
	expect_true(all(lam2Hat[1L:3L] < -0.08))
	expect_true(all(abs(lam2Hat[4L:5L]) < 0.07))
	epsHat = as.numeric(mFull$epsG$values[1L, 1L])
	expect_true(epsHat < -0.15)
	expect_lt(abs(epsHat - epsTrue), 0.35)
	expect_lt(max(abs(as.numeric(mFull$betaCov$values) - betaTrue)), 0.10)

	gEAP = attr(mFull$fitfunction$result, "gEAP")
	expect_equal(length(gEAP), n)
	expect_true(stats::cor(gEAP, g) > 0.80)
})

test_that("Tier 3G: Two-sided raw-bound invariance across mixture and native engines, fixed Thr matrix, recovery, and diagnostics identity", {
	set.seed(307)
	n = 320
	g = stats::rnorm(n)
	lam1True = c(0.80, 0.75, 0.70, 0.72)
	lam2True = c(-0.15, -0.15, 0.0, 0.0)
	sdE = sqrt(0.40)

	dfLat = data.frame(
		y1 = lam1True[1L] * g + lam2True[1L] * (g^2 - 1) + stats::rnorm(n, 0, sdE),
		y2 = lam1True[2L] * g + lam2True[2L] * (g^2 - 1) + stats::rnorm(n, 0, sdE),
		y3 = lam1True[3L] * g + lam2True[3L] * (g^2 - 1) + stats::rnorm(n, 0, sdE),
		y4 = lam1True[4L] * g + lam2True[4L] * (g^2 - 1) + stats::rnorm(n, 0, sdE)
	)
	low1 = round(as.numeric(stats::quantile(dfLat$y1, 0.15)), 3)
	up1  = round(as.numeric(stats::quantile(dfLat$y1, 0.85)), 3)
	up2  = round(as.numeric(stats::quantile(dfLat$y2, 0.85)), 3)

	dfObs = dfLat
	dfObs$y1 = pmin(pmax(dfObs$y1, low1), up1)
	dfObs$y2 = pmin(dfObs$y2, up2)
	selDVs = c("y1", "y2", "y3", "y4")
	lo = c(y1 = low1)
	up = c(y1 = up1, y2 = up2)

	# Fixed-threshold mixture build: Thr holds both cuts for y1; NA row 2 for 1-sided y2
	mMix = umxNLCFA("t3g_mix", selDVs = selDVs, data = dfObs, lower = lo, upper = up,
		Q = 11L, engine = "mixture", autoRun = FALSE)
	expect_equal(as.numeric(mMix$GH_1$Thr$values[1:2, "y1_cens"]), c(low1, up1))
	expect_equal(as.numeric(mMix$GH_1$Thr$values[1, "y2_cens"]), up2)
	expect_true(is.na(mMix$GH_1$Thr$values[2, "y2_cens"]))

	# Same parameter vector -> same -2LL on mixture and native; native fit recovers truth
	if (hasNativeNlcfa) {
		mDir = umxNLCFA("t3g_dir", selDVs = selDVs, data = dfObs, lower = lo, upper = up,
			Q = 11L, engine = "nlcfa", autoRun = FALSE)
		pars = omxGetParameters(mDir)
		mMixSame = omxSetParameters(mMix, labels = names(pars), values = as.numeric(pars))
		eMix = mxRun(mMixSame, useOptimizer = FALSE)
		eDir = mxRun(mDir, useOptimizer = FALSE)
		llMix = as.numeric(eMix$output$Minus2LogLikelihood)
		llDir = as.numeric(eDir$output$Minus2LogLikelihood)
		expect_lt(abs(llMix - llDir), 1e-5)

		mFitNat = mxRun(mDir)
		expect_equal(as.integer(mFitNat$output$status$code), 0L)
		expect_lt(max(abs(as.numeric(mFitNat$lam1$values) - lam1True)), 0.20)
	}

	# Fit mixture engine and verify convergence & recovery
	mMixFit = mxRun(mMix)
	expect_equal(as.integer(mMixFit$output$status$code), 0L)
	expect_lt(max(abs(as.numeric(mMixFit$lam1$values) - lam1True)), 0.20)

	# Diagnostics identical across engines (raw bounds vs internal double-entry)
	if (hasNativeNlcfa) {
		diagMix = umxSummary(mMixFit, showDiagnostics = FALSE)$diagnostics
		diagNat = umxSummary(mFitNat, showDiagnostics = FALSE)$diagnostics
		expect_equal(diagMix$PctCens, diagNat$PctCens)
		expect_equal(diagMix$Mean, diagNat$Mean)
		expect_equal(diagMix$SD, diagNat$SD)
	}
})


test_that("Tier 3H: umxSLODR Tobit smoke on engine = 'mixture' (stock OpenMx fallback path)", {
	set.seed(308)
	n = 250
	g = stats::rnorm(n)
	dfLat = data.frame(
		y1 = 0.75 * g + stats::rnorm(n, 0, sqrt(0.44)),
		y2 = 0.75 * g + stats::rnorm(n, 0, sqrt(0.44)),
		y3 = 0.75 * g + stats::rnorm(n, 0, sqrt(0.44)),
		y4 = 0.75 * g + stats::rnorm(n, 0, sqrt(0.44))
	)
	up1 = round(as.numeric(stats::quantile(dfLat$y1, 0.82)), 3)
	lo2 = round(as.numeric(stats::quantile(dfLat$y2, 0.18)), 3)
	dfObs = dfLat
	dfObs$y1 = pmin(dfObs$y1, up1)
	dfObs$y2 = pmax(dfObs$y2, lo2)
	res = umxSLODR(selDVs = c("y1", "y2", "y3", "y4"), data = dfObs,
		lower = c(y2 = lo2), upper = c(y1 = up1), Q = 11L, engine = "mixture")
	expect_s3_class(res, "umxSLODR")
	expect_true(all(res$comparison$Status == 0L))
	expect_true(res$diagnostics$PctCens[1L] > 5)
	expect_true(res$diagnostics$PctCens[2L] > 5)
	expect_true(all(res$diagnostics$PctCens[3L:4L] == 0))
})

# =============================================================================
# Tier 4: umxSLODR reporting, APA p-values, S3 c()/umxSummary(), umxCompare()
# =============================================================================
test_that("Tier 4: umxSLODR/umxNLCFA APA p-values, fixed-zero SHASH hiding, c(), umxSummary(), and umxCompare() collation", {
	oldStore = getOption("umx_table_collate")
	on.exit(options(umx_table_collate = oldStore), add = TRUE)
	options(umx_table_collate = NULL)

	set.seed(202604)
	n = 500L
	zRaw = stats::rnorm(n)
	# Strongly skewed latent factor plus negative quadratic curvature so LRT and Wald p-values are < 0.001
	gRaw = zRaw - 0.35 * (zRaw^2 - 1)
	g = as.numeric(scale(gRaw))
	dfSlodr = data.frame(
		y1 = 0.85 * g - 0.22 * (g^2 - 1) + stats::rnorm(n, 0, 0.45),
		y2 = 0.80 * g - 0.20 * (g^2 - 1) + stats::rnorm(n, 0, 0.45),
		y3 = 0.78 * g - 0.18 * (g^2 - 1) + stats::rnorm(n, 0, 0.45),
		y4 = 0.75 * g - 0.16 * (g^2 - 1) + stats::rnorm(n, 0, 0.45)
	)
	selDVs = c("y1", "y2", "y3", "y4")

	capture.output({
		s1 = umxSLODR(selDVs = selDVs, data = dfSlodr, name = "WaveA", Q = 15L)
		s2 = umxSLODR(selDVs = selDVs, data = dfSlodr[1:400, ], name = "WaveB", Q = 15L)
		s3 = umxSLODR(selDVs = selDVs, data = dfSlodr[101:500, ], name = "WaveC", Q = 15L)
	})

	expect_equal(s1$name, "WaveA")
	expect_true(is.numeric(s1$tests$p))
	expect_lt(min(s1$tests$p, na.rm = TRUE), 0.001)

	# 1. print.umxSLODR() formats tiny p-values as "< 0.001" (never literal "|0 |") and keeps x$tests$p numeric
	outPrint = capture.output({ retPrint = print(s1) })
	expect_identical(retPrint, s1)
	expect_true(any(grepl("Four-Model Nested SLODR Comparison: 'WaveA'", outPrint, fixed = TRUE)))
	expect_true(any(grepl("< 0.001", outPrint, fixed = TRUE)))
	lrtLines = outPrint[grep("Standard SLODR|Latent g Skewness|SLODR Beyond Skew", outPrint)]
	expect_equal(length(lrtLines), 3L)
	expect_false(any(grepl("\\|0\\s*\\|$", lrtLines)))
	expect_true(is.numeric(s1$tests$p))

	# 2. umxSummaryNLCFA() omits SHASH table when freeSkewG = FALSE, shows it when freeSkewG = TRUE, and formats lam2_p
	outGauss = capture.output({ sumGauss = umxSummaryNLCFA(s1$models$nlcfa_gauss, showDiagnostics = FALSE) })
	expect_false(any(grepl("Standardized SHASH Latent Factor", outGauss, fixed = TRUE)))
	expect_true(is.numeric(sumGauss$parameters$lam2_p))
	expect_lt(min(sumGauss$parameters$lam2_p, na.rm = TRUE), 0.001)
	expect_true(any(grepl("< 0.001", outGauss, fixed = TRUE)))

	outShash = capture.output({ sumShash = umxSummaryNLCFA(s1$models$nlcfa_shash, showDiagnostics = FALSE) })
	expect_true(any(grepl("Standardized SHASH Latent Factor", outShash, fixed = TRUE)))
	expect_true(is.numeric(sumShash$parameters$lam2_p))

	# 3. c.umxSLODR() preserves umxSLODR objects as a list and rejects non-umxSLODR items
	pairList = c(s2, s3)
	expect_true(is.list(pairList))
	expect_equal(length(pairList), 2L)
	expect_s3_class(pairList[[1L]], "umxSLODR")
	expect_s3_class(pairList[[2L]], "umxSLODR")
	expect_error(c(s1, s1$models$linear_gauss), "umxSLODR")

	# 4. umxCompare() direct and c() forms plus collate = init / auto / show / off
	outCmp2 = capture.output({ tabCmp2 = umxCompare(s1, s2) })
	expect_equal(nrow(tabCmp2), 2L)
	expect_equal(tabCmp2$Model, c("WaveA", "WaveB"))
	expect_equal(tabCmp2$N, c(500L, 400L))
	expect_true(all(c("Model", "N", "Gauss_L2", "SHASH_L2", "R2_gM2", "R2_gP2", "g_Skew", "d2LL_SLODR", "p_SLODR", "p_Skew", "Status") %in% names(tabCmp2)))
	expect_true(any(grepl("< 0.001", c(tabCmp2$p_SLODR, tabCmp2$p_Skew), fixed = TRUE)))
	expect_true(any(grepl("SLODR Model Comparison", outCmp2, fixed = TRUE)))

	capture.output({ tabCmp3 = umxCompare(s1, c(s2, s3)) })
	expect_equal(nrow(tabCmp3), 3L)
	expect_equal(tabCmp3$Model, c("WaveA", "WaveB", "WaveC"))

	capture.output({ umxCompare(s1, collate = "init") })
	capture.output({ umxCompare(s2) })
	capture.output({ umxCompare(s3) })
	outCollate = capture.output({ tabCollate = umxCompare(collate = "show") })
	expect_equal(tabCollate, tabCmp3)
	expect_true(any(grepl("NLCFA-Gauss and NLCFA-SHASH", outCollate, fixed = TRUE)))

	# Mixed ML + SLODR collation fails cleanly while preserving SLODR store
	mRam = umxRAM("ram_mix", data = dfSlodr[, c("y1", "y2")],
		umxPath("y1", to = "y2"),
		umxPath(v.m. = c("y1", "y2"))
	)
	expect_error(umxCompare(mRam, mRam, silent = TRUE), "cannot stack|storing SLODR")
	expect_null(umxCompare(collate = "off"))
	expect_null(getOption("umx_table_collate"))

	# Mixed MxModel + umxSLODR in a single umxCompare() call fails cleanly
	expect_error(umxCompare(s1, mRam), "Cannot mix umxSLODR")
	expect_error(umxCompare(mRam, s1), "Cannot mix umxSLODR")

	# 5. umxSummary() S3 dispatch for single, submodel (which), and multiple umxSLODR objects
	outSum1 = capture.output({ retSum1 = umxSummary(s1, showNote = FALSE) })
	expect_identical(retSum1, s1)
	expect_true(any(grepl("Four-Model Nested SLODR Comparison: 'WaveA'", outSum1, fixed = TRUE)))

	outSumSub = capture.output({ retSumSub = umxSummary(s1, which = "nlcfa_shash", showNote = FALSE) })
	expect_true(is.list(retSumSub))
	expect_true(any(grepl("Standardized SHASH Latent Factor", outSumSub, fixed = TRUE)))

	capture.output({ tabSumMulti = umxSummary(s1, s2, s3, showNote = FALSE) })
	expect_equal(tabSumMulti, tabCmp3)
})

