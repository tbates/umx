# ==============================================================================
# = Truth-Seeking 3-Tier Test Suite for umxNLCFA() and umxSLODR()              =
# = Tier 1: Mathematical & API invariants (GH moments, SHASH moments, S4/opt)  =
# = Tier 2: Independent pure-R marginal -2LL formula parity (all 5 regimes)    =
# = Tier 3: Known-population recovery & SLODR falsification (ceiling/skew/true)=
# ==============================================================================

library(testthat)
library(umx)

# Independent pure-R evaluator of the exact marginal -2LL for umxNLCFA
# Computes sum_i -2 * log( sum_q w_q * prod_j L_{ij}(z_q) ) directly from
# statistical definitions (dnorm / pnorm) using log-sum-exp, with zero OpenMx calls.
ref_nlcfa_m2ll <- function(data, selDVs, DEvars = character(0), covs = NULL,
	nu, lam1, lam2, logPsi, tau1, nodes, weights, betaCov = NULL,
	thr = NULL, doubleEntrySuffix = c("_cont", "_cens")) {

	nObs = nrow(data)
	nVar = length(selDVs)
	Q = length(nodes)
	logW = log(weights / sum(weights))
	sCont = doubleEntrySuffix[1L]
	sCens = doubleEntrySuffix[2L]

	# Pre-extract covariate matrix if present
	covShift = matrix(0, nrow = nObs, ncol = nVar)
	if (!is.null(covs) && length(covs) > 0L) {
		xCov = matrix(0, nrow = nObs, ncol = length(covs))
		for (cIdx in seq_len(length(covs))) {
			xCov[, cIdx] = as.numeric(data[[covs[cIdx]]])
		}
		covShift = xCov %*% betaCov
	}

	# Pre-extract indicator values and censoring metadata
	isDE = selDVs %in% DEvars
	contList = vector("list", nVar)
	censList = vector("list", nVar)
	censIsLeft = logical(nVar)
	thrVec = rep(NA_real_, nVar)

	for (j in seq_len(nVar)) {
		v = selDVs[j]
		if (isDE[j]) {
			contCol = paste0(v, sCont)
			censCol = paste0(v, sCens)
			contList[[j]] = as.numeric(data[[contCol]])
			fCol = data[[censCol]]
			censList[[j]] = fCol
			lv = levels(fCol)
			# Level 1 = <= thr (left censored), Level 2 = > thr (right censored)
			censIsLeft[j] = identical(lv[1L], "censored")
			thrVec[j] = as.numeric(thr[[censCol]])
		} else {
			contList[[j]] = as.numeric(data[[v]])
		}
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
			xCont = contList[[j]]
			obsMask = !is.na(xCont)
			if (any(obsMask)) {
				llq[obsMask] = llq[obsMask] + stats::dnorm(xCont[obsMask], mean = muVec[obsMask], sd = sdVal, log = TRUE)
			}
			if (isDE[j]) {
				xCens = censList[[j]]
				censMask = !is.na(xCens)
				if (any(censMask)) {
					zThr = (thrVec[j] - muVec[censMask]) / sdVal
					if (censIsLeft[j]) {
						llq[censMask] = llq[censMask] + stats::pnorm(zThr, lower.tail = TRUE, log.p = TRUE)
					} else {
						llq[censMask] = llq[censMask] + stats::pnorm(zThr, lower.tail = FALSE, log.p = TRUE)
					}
				}
			}
		}
		logLikMat[, q] = llq
	}

	# Numerically stable row-wise log-sum-exp
	maxRow = apply(logLikMat, 1L, max)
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

	mRun = OpenMx::mxRun(mBuild, silent = TRUE)
	expect_s4_class(mRun, "MxModelNLCFA")
	expect_true(umx_has_been_run(mRun))
	outSum = umxSummary(mRun, showDiagnostics = FALSE)
	expect_true(is.list(outSum))
	expect_equal(nrow(outSum$parameters), 3L)
})

# ==============================================================================
# TIER 2: Independent Formula Parity (-2LL from statistical definition)
# ==============================================================================

test_that("Tier 2: Exact -2LL parity across all 5 regimes (Gaussian, SHASH, Heteroscedastic, Mixed DE Tobit, Covariates)", {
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

	# --- Regime 1: Uncensored Gaussian NLCFA ---
	m1 = umxNLCFA("t2_gauss", selDVs = selDVs, data = dfRaw, Q = 11L, autoRun = FALSE)
	m1$nu$values[] = nuT
	m1$lam1$values[] = lam1T
	m1$lam2$values[] = lam2T
	m1$logPsi$values[] = logPsiT
	m1Eval = OpenMx::mxRun(m1, useOptimizer = FALSE, silent = TRUE)
	gh11 = umx:::xmu_nlcfa_gh_quadrature(11L)
	ref1 = ref_nlcfa_m2ll(dfRaw, selDVs, nu = nuT, lam1 = lam1T, lam2 = lam2T,
		logPsi = logPsiT, tau1 = rep(0, 4L), nodes = gh11$nodes, weights = gh11$weights)
	expect_equal(as.numeric(m1Eval$output$Minus2LogLikelihood), ref1, tolerance = 1e-6)

	# --- Regime 2: Uncensored SHASH NLCFA (epsG = -0.6) ---
	m2 = umxNLCFA("t2_shash", selDVs = selDVs, data = dfRaw, latentDensity = "shash", Q = 21L, autoRun = FALSE)
	m2$nu$values[] = nuT
	m2$lam1$values[] = lam1T
	m2$lam2$values[] = lam2T
	m2$logPsi$values[] = logPsiT
	m2$epsG$values[1L, 1L] = -0.6
	m2Eval = OpenMx::mxRun(m2, useOptimizer = FALSE, silent = TRUE)
	sh21 = umx:::xmu_nlcfa_shash_grid(21L)
	wSh = ref_shash_weights(sh21$nodes, -0.6)
	ref2 = ref_nlcfa_m2ll(dfRaw, selDVs, nu = nuT, lam1 = lam1T, lam2 = lam2T,
		logPsi = logPsiT, tau1 = rep(0, 4L), nodes = sh21$nodes, weights = wSh)
	expect_equal(as.numeric(m2Eval$output$Minus2LogLikelihood), ref2, tolerance = 1e-6)

	# --- Regime 3: Heteroscedastic NLCFA (non-zero tau1) ---
	m3 = umxNLCFA("t2_het", selDVs = selDVs, data = dfRaw, heteroscedastic = TRUE, Q = 11L, autoRun = FALSE)
	m3$nu$values[] = nuT
	m3$lam1$values[] = lam1T
	m3$lam2$values[] = lam2T
	m3$logPsi$values[] = logPsiT
	m3$tau1$values[] = tau1T
	m3Eval = OpenMx::mxRun(m3, useOptimizer = FALSE, silent = TRUE)
	ref3 = ref_nlcfa_m2ll(dfRaw, selDVs, nu = nuT, lam1 = lam1T, lam2 = lam2T,
		logPsi = logPsiT, tau1 = tau1T, nodes = gh11$nodes, weights = gh11$weights)
	expect_equal(as.numeric(m3Eval$output$Minus2LogLikelihood), ref3, tolerance = 1e-6)

	# --- Regime 4: Mixed uncensored + left-censored + right-censored DE Tobit ---
	dfCens = dfRaw
	cutLeft = 0.2
	cutRight = 2.6
	dfCens$y1 = pmax(dfCens$y1, cutLeft)
	dfCens$y2 = pmin(dfCens$y2, cutRight)
	dfDE = umx_make_double_entry_data(
		dfCens,
		cols = list(y1 = paste0("<= ", cutLeft), y2 = paste0(">= ", cutRight)),
		sep = "", nSib = 1
	)
	expect_true(sum(!is.na(dfDE$y1_cens)) > 5L)
	expect_true(sum(!is.na(dfDE$y2_cens)) > 5L)
	m4 = umxNLCFA("t2_de", selDVs = selDVs, DEvars = c("y1", "y2"), data = dfDE,
		latentDensity = "shash", Q = 19L, autoRun = FALSE)
	m4$nu$values[] = nuT
	m4$lam1$values[] = lam1T
	m4$lam2$values[] = lam2T
	m4$logPsi$values[] = logPsiT
	m4$epsG$values[1L, 1L] = 0.45
	m4Eval = OpenMx::mxRun(m4, useOptimizer = FALSE, silent = TRUE)
	sh19 = umx:::xmu_nlcfa_shash_grid(19L)
	wSh4 = ref_shash_weights(sh19$nodes, 0.45)
	ref4 = ref_nlcfa_m2ll(dfDE, selDVs, DEvars = c("y1", "y2"),
		nu = nuT, lam1 = lam1T, lam2 = lam2T, logPsi = logPsiT, tau1 = rep(0, 4L),
		nodes = sh19$nodes, weights = wSh4,
		thr = list(y1_cens = cutLeft, y2_cens = cutRight))
	expect_equal(as.numeric(m4Eval$output$Minus2LogLikelihood), ref4, tolerance = 1e-6)

	# --- Regime 5: Covariate-adjusted NLCFA (definition variables inside mxExpectationMixture) ---
	m5 = umxNLCFA("t2_cov", selDVs = selDVs, covs = c("age", "sex"), data = dfRaw,
		heteroscedastic = TRUE, latentDensity = "shash", Q = 15L, autoRun = FALSE)
	m5$nu$values[] = nuT
	m5$lam1$values[] = lam1T
	m5$lam2$values[] = lam2T
	m5$logPsi$values[] = logPsiT
	m5$tau1$values[] = tau1T
	m5$betaCov$values[,] = betaT
	m5$epsG$values[1L, 1L] = -0.35
	m5Eval = OpenMx::mxRun(m5, useOptimizer = FALSE, silent = TRUE)
	sh15 = umx:::xmu_nlcfa_shash_grid(15L)
	wSh5 = ref_shash_weights(sh15$nodes, -0.35)
	ref5 = ref_nlcfa_m2ll(dfRaw, selDVs, covs = c("age", "sex"),
		nu = nuT, lam1 = lam1T, lam2 = lam2T, logPsi = logPsiT, tau1 = tau1T,
		nodes = sh15$nodes, weights = wSh5, betaCov = betaT)
	expect_equal(as.numeric(m5Eval$output$Minus2LogLikelihood), ref5, tolerance = 1e-6)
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

test_that("Tier 3A: Double-entry Tobit umxNLCFA eliminates spurious SLODR caused purely by ceiling censoring", {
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

	# 2. Double-entry Tobit umxNLCFA recovers true constant-g structure (zero SLODR)
	dfDE = umx_make_double_entry_data(
		dfObs,
		cols = list(y1 = paste0(">= ", cut1), y2 = paste0(">= ", cut2)),
		sep = "", nSib = 1
	)
	expect_true(sum(!is.na(dfDE$y1_cens)) >= 120L)
	expect_true(sum(!is.na(dfDE$y2_cens)) >= 120L)

	mDeLin = umxNLCFA("t3a_de_lin", selDVs = selDVs, DEvars = c("y1", "y2"), data = dfDE,
		freeLam2 = FALSE, latentDensity = "gaussian", Q = 15L)
	mDeNl = umxNLCFA("t3a_de_nl", selDVs = selDVs, DEvars = c("y1", "y2"), data = dfDE,
		freeLam2 = TRUE, latentDensity = "gaussian", Q = 15L)
	expect_equal(mDeNl$output$status$code, 0)
	lrtDe = as.numeric(mDeLin$output$Minus2LogLikelihood) - as.numeric(mDeNl$output$Minus2LogLikelihood)
	pDe = stats::pchisq(max(0, lrtDe), df = 5, lower.tail = FALSE)
	expect_true(pDe > 0.05)
	expect_lt(abs(mean(as.numeric(mDeNl$lam1$values)) - lamTrue), 0.06)
	expect_lt(abs(mean(as.numeric(mDeNl$lam2$values)[1L:2L])), 0.05)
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

	# Once latent skew is modeled, NLCFA-SHASH shows no genuine SLODR beyond skew
	expect_true(res$tests$p[3L] > 0.05)
	expect_lt(abs(res$comparison$mean_L2_std[4L]), 0.05)
	expect_true(res$comparison$BIC[3L] < res$comparison$BIC[2L])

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
	expect_lt(abs(as.numeric(mShash$epsG$values[1L, 1L])), 0.20)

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

test_that("Tier 3E: S3 plotting, DEvars auto-detection, zero-censored warning, and Polite note input validation", {
	set.seed(305)
	n = 160
	g = stats::rnorm(n)
	df = data.frame(
		y1 = pmin(0.7 * g + stats::rnorm(n, 0, 0.7), 0.8),
		y2 = 0.7 * g + stats::rnorm(n, 0, 0.7),
		y3 = 0.7 * g + stats::rnorm(n, 0, 0.7),
		age = stats::rnorm(n)
	)
	dfDE = umx_make_double_entry_data(df, cols = list(y1 = ">= 0.8"), sep = "", nSib = 1)

	# Auto-detect DEvars from umxDoubleEntry attribute when DEvars = NULL
	expect_message(
		mAuto <- umxNLCFA("t3e_auto", selDVs = c("y1", "y2", "y3"), data = dfDE,
			latentDensity = "shash", Q = 11L),
		"using double-entry censored pairs"
	)
	expect_equal(mAuto$output$status$code, 0)
	expect_false(is.null(mAuto$dupMat))

	# Warning when a DEvars column has 0 censored observations
	dfEmptyDE = umx_make_double_entry_data(df, cols = list(y1 = ">= 999"), sep = "", nSib = 1)
	expect_warning(
		umxNLCFA("t3e_zero_cens", selDVs = c("y1", "y2", "y3"), DEvars = "y1",
			data = dfEmptyDE, Q = 7L, autoRun = FALSE),
		"0 censored observations"
	)

	# Plot methods (R2, loadings, density) return valid ggplot objects
	for (w in c("R2", "loadings", "density")) {
		p = plot(mAuto, what = w)
		expect_s3_class(p, "ggplot")
		expect_silent(ggplot2::ggplot_build(p))
	}

	# Input validation errors
	expect_error(umxNLCFA("bad1", selDVs = c("y1", "y2"), data = df), "Polite note:")
	expect_error(umxNLCFA("bad2", selDVs = c("y1_cont", "y2", "y3"), data = dfDE), "Polite note:")
	expect_error(umxNLCFA("bad3", selDVs = c("y1", "y2", "y3"), DEvars = "y9", data = dfDE), "Polite note:")
	expect_error(umxNLCFA("bad4", selDVs = c("y1", "y2", "y3"), data = df,
		latentDensity = "gaussian", freeSkewG = TRUE), "Polite note:")
	expect_error(umxNLCFA("bad5", selDVs = c("y1", "y2", "y3"), data = df, Q = 2L), "Polite note:")

	dfNaCov = df
	dfNaCov$age[5L] = NA_real_
	expect_error(umxNLCFA("bad6", selDVs = c("y1", "y2", "y3"), covs = "age", data = dfNaCov), "Polite note:")
})
