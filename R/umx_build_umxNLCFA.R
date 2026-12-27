#
#   Copyright 2007-2026 Timothy C. Bates
#
#   Licensed under the Apache License, Version 2.0 (the "License");
#   you may not use this file except in compliance with the License.
#   You may obtain a copy of the License at
#
#        https://www.apache.org/licenses/LICENSE-2.0
#
#   Unless required by applicable law or agreed to in writing, software
#   distributed under the License is distributed on an "AS IS" BASIS,
#   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
#   See the License for the specific language governing permissions and
#   limitations under the License.

# ==============================================================================
# = Nonlinear Confirmatory Factor Analysis (SLODR, SHASH latent g, Tobit)      =
# ==============================================================================

# Feature-detect native C++ mxFitFunctionNLCFA in the installed OpenMx namespace
# without triggering R CMD check notes on stock CRAN OpenMx builds.
xmu_nlcfa_get_native_fitfun <- function() {
	get0("mxFitFunctionNLCFA", envir = asNamespace("OpenMx"), inherits = FALSE, ifnotfound = NULL)
}

# Exact E[sqrt(1 + Z^2)] for Z ~ N(0, 1), used to analytically standardize the
# 1-parameter Jones-Pewsey sinh-arcsinh (SHASH) latent factor density.
xmu_nlcfa_shash_m0 <- function() {
	stats::integrate(function(z) sqrt(1 + z^2) * stats::dnorm(z), -Inf, Inf, rel.tol = 1e-13)$value
}

#' Compute Golub-Welsch Gauss-Hermite quadrature nodes and probability weights
#'
#' @param Q Integer number of quadrature nodes (at least 3).
#' @return A list with numeric vectors `nodes` and `weights` (summing to 1) for a standard normal variable.
#' @family xmu internal not for end user
xmu_nlcfa_gh_quadrature <- function(Q = 15L) {
	Q = as.integer(Q)
	if (is.na(Q) || Q < 3L) {
		stop("Polite note: Q must be an integer >= 3 (got ", Q, ").", call. = FALSE)
	}
	offDiag = sqrt(seq_len(Q - 1L) / 2)
	jacobi = matrix(0, nrow = Q, ncol = Q)
	for (k in seq_len(Q - 1L)) {
		jacobi[k, k + 1L] = offDiag[k]
		jacobi[k + 1L, k] = offDiag[k]
	}
	eig = eigen(jacobi, symmetric = TRUE)
	ord = order(eig$values)
	nodes = sqrt(2) * eig$values[ord]
	weights = eig$vectors[1L, ord]^2
	weights = weights / sum(weights)
	list(nodes = nodes, weights = weights)
}

#' Compute uniform grid nodes and Gaussian reference weights for SHASH quadrature
#'
#' @param Q Integer number of quadrature nodes (at least 5).
#' @param lim Positive half-width of the symmetric grid on the standardized latent factor (default 5.5).
#' @return A list with `nodes`, normalized Gaussian `weights`, and `m0` constant.
#' @family xmu internal not for end user
xmu_nlcfa_shash_grid <- function(Q = 25L, lim = 5.5) {
	Q = as.integer(Q)
	if (is.na(Q) || Q < 5L) {
		stop("Polite note: Q must be an integer >= 5 for latentDensity = \"shash\" (got ", Q, ").", call. = FALSE)
	}
	nodes = seq(-lim, lim, length.out = Q)
	weights = stats::dnorm(nodes)
	weights = weights / sum(weights)
	list(nodes = nodes, weights = weights, m0 = xmu_nlcfa_shash_m0())
}

#' Normalize user-supplied lower or upper censoring bounds aligned to selDVs
#'
#' @param boundVec NULL, scalar numeric, length-J numeric, or named numeric subset of `selDVs`.
#' @param selDVs Character vector of base indicator names.
#' @param defaultVal Default sentinel (`-Inf` for lower, `+Inf` for upper).
#' @param argName Argument name for error messages (`"lower"` or `"upper"`).
#' @return Named numeric vector of length `length(selDVs)`.
#' @family xmu internal not for end user
xmu_nlcfa_resolve_bounds <- function(boundVec, selDVs, defaultVal, argName) {
	nVar = length(selDVs)
	out = rep(defaultVal, nVar)
	names(out) = selDVs
	if (is.null(boundVec) || length(boundVec) == 0L) {
		return(out)
	}
	if (!is.numeric(boundVec)) {
		stop("Polite note: '", argName, "' must be NULL or a numeric vector.", call. = FALSE)
	}
	bNames = names(boundVec)
	if (!is.null(bNames)) {
		if (any(!nzchar(bNames))) {
			stop("Polite note: named '", argName, "' bounds must have non-empty names matching selDVs.", call. = FALSE)
		}
		bad = setdiff(bNames, selDVs)
		if (length(bad) > 0L) {
			stop("Polite note: unknown indicator name(s) in '", argName, "': ", paste(bad, collapse = ", "), ".", call. = FALSE)
		}
		for (nm in bNames) {
			val = as.numeric(boundVec[[nm]])
			if (!is.na(val)) {
				out[nm] = val
			}
		}
		return(out)
	}
	if (length(boundVec) == 1L) {
		val = as.numeric(boundVec[1L])
		if (!is.na(val)) {
			out[] = val
		}
		return(out)
	}
	if (length(boundVec) != nVar) {
		stop("Polite note: unnamed '", argName, "' must have length 1 or length(selDVs) = ", nVar,
			" (got ", length(boundVec), ").", call. = FALSE)
	}
	for (j in seq_len(nVar)) {
		val = as.numeric(boundVec[j])
		if (!is.na(val)) {
			out[j] = val
		}
	}
	out
}

#' Compute per-indicator distributional and censoring diagnostics for NLCFA
#'
#' @param data Raw data frame.
#' @param selDVs Character vector of base indicator names.
#' @param DEvars Character vector of double-entry base names (possibly empty).
#' @param doubleEntrySuffix Length-2 character vector `c("_cont", "_cens")`.
#' @param lower Optional numeric vector of direct left-censoring bounds (aligned to `selDVs`).
#' @param upper Optional numeric vector of direct right-censoring bounds (aligned to `selDVs`).
#' @return A `data.frame` with per-indicator `N`, `Mean`, `SD`, `Skew`, `Kurt`, `PctMin`, `PctMax`, and `PctCens`.
#' @family xmu internal not for end user
xmu_nlcfa_diagnostics <- function(data, selDVs, DEvars = character(0),
	doubleEntrySuffix = c("_cont", "_cens"), lower = NULL, upper = NULL) {
	nVar = length(selDVs)
	sCont = doubleEntrySuffix[1L]
	sCens = doubleEntrySuffix[2L]
	hasLow = is.numeric(lower) && (length(lower) == nVar)
	hasUp  = is.numeric(upper) && (length(upper) == nVar)
	out = data.frame(
		Indicator = selDVs,
		N         = integer(nVar),
		Mean      = numeric(nVar),
		SD        = numeric(nVar),
		Skew      = numeric(nVar),
		Kurt      = numeric(nVar),
		PctMin    = numeric(nVar),
		PctMax    = numeric(nVar),
		PctCens   = numeric(nVar),
		stringsAsFactors = FALSE
	)
	for (j in seq_len(nVar)) {
		v = selDVs[j]
		isDE = v %in% DEvars
		if (isDE) {
			contCol = paste0(v, sCont)
			censCol = paste0(v, sCens)
			xCont = data[[contCol]]
			xCens = data[[censCol]]
			obsCont = xCont[!is.na(xCont)]
			nCens = sum(!is.na(xCens))
			nTot = length(obsCont) + nCens
			out$N[j] = as.integer(nTot)
			out$PctCens[j] = if (nTot > 0L) 100 * nCens / nTot else NA_real_
			xStat = obsCont
		} else {
			xAll = as.numeric(data[[v]])
			xNonNa = xAll[!is.na(xAll)]
			nTot = length(xNonNa)
			out$N[j] = as.integer(nTot)
			lowJ = if (hasLow) lower[j] else -Inf
			upJ  = if (hasUp) upper[j] else Inf
			if (is.finite(lowJ) || is.finite(upJ)) {
				isCens = (is.finite(lowJ) & (xNonNa <= lowJ)) | (is.finite(upJ) & (xNonNa >= upJ))
				nCens = sum(isCens)
				out$PctCens[j] = if (nTot > 0L) 100 * nCens / nTot else NA_real_
				xStat = xNonNa[!isCens]
			} else {
				out$PctCens[j] = 0
				xStat = xNonNa
			}
		}
		if (length(xStat) >= 3L) {
			mx = mean(xStat)
			sx = stats::sd(xStat)
			out$Mean[j] = mx
			out$SD[j] = sx
			if (is.finite(sx) && sx > 0) {
				z = (xStat - mx) / sx
				out$Skew[j] = mean(z^3)
				out$Kurt[j] = mean(z^4) - 3
			} else {
				out$Skew[j] = NA_real_
				out$Kurt[j] = NA_real_
			}
			out$PctMin[j] = 100 * mean(xStat == min(xStat))
			out$PctMax[j] = 100 * mean(xStat == max(xStat))
		} else {
			out$Mean[j] = NA_real_
			out$SD[j] = NA_real_
			out$Skew[j] = NA_real_
			out$Kurt[j] = NA_real_
			out$PctMin[j] = NA_real_
			out$PctMax[j] = NA_real_
		}
	}
	out
}

#' Compute scale-adaptive starting values for umxNLCFA
#'
#' @param data Raw data frame.
#' @param selDVs Base indicator names.
#' @param DEvars Double-entry indicator base names.
#' @param doubleEntrySuffix Suffix pair `c("_cont", "_cens")`.
#' @param covs Optional covariate names.
#' @param anchor Integer index of the sign-identifying anchor indicator.
#' @return A list with `nu`, `lam1`, `logPsi`, `logPsiLow`, `logPsiHigh`, `lam1Lbound`, `sdy`, and `betaCov`.
#' @family xmu internal not for end user
xmu_nlcfa_start_values <- function(data, selDVs, DEvars = character(0), doubleEntrySuffix = c("_cont", "_cens"), covs = NULL, anchor = 1L) {
	nVar = length(selDVs)
	nCov = length(covs)
	sCont = doubleEntrySuffix[1L]
	yMat = matrix(NA_real_, nrow = nrow(data), ncol = nVar)
	for (j in seq_len(nVar)) {
		colName = if (selDVs[j] %in% DEvars) paste0(selDVs[j], sCont) else selDVs[j]
		yMat[, j] = as.numeric(data[[colName]])
	}

	startNu = numeric(nVar)
	sdy = numeric(nVar)
	startBeta = if (nCov > 0L) matrix(0, nrow = nCov, ncol = nVar) else NULL
	residMat = yMat

	if (nCov > 0L) {
		xCov = matrix(0, nrow = nrow(data), ncol = nCov)
		for (cIdx in seq_len(nCov)) {
			xCov[, cIdx] = as.numeric(data[[covs[cIdx]]])
		}
		designMat = cbind(1, xCov)
		for (j in seq_len(nVar)) {
			ok = is.finite(yMat[, j])
			if (sum(ok) > (nCov + 2L)) {
				fitLm = stats::lm.fit(designMat[ok, , drop = FALSE], yMat[ok, j])
				coefs = fitLm$coefficients
				coefs[!is.finite(coefs)] = 0
				startNu[j] = coefs[1L]
				startBeta[, j] = coefs[-1L]
				residMat[ok, j] = yMat[ok, j] - as.numeric(designMat[ok, , drop = FALSE] %*% coefs)
			} else {
				startNu[j] = mean(yMat[, j], na.rm = TRUE)
				if (!is.finite(startNu[j])) startNu[j] = 0
			}
			sdVal = stats::sd(residMat[, j], na.rm = TRUE)
			sdy[j] = if (is.finite(sdVal) && sdVal > 1e-6) sdVal else 1
		}
	} else {
		for (j in seq_len(nVar)) {
			mVal = mean(yMat[, j], na.rm = TRUE)
			sdVal = stats::sd(yMat[, j], na.rm = TRUE)
			startNu[j] = if (is.finite(mVal)) mVal else 0
			sdy[j] = if (is.finite(sdVal) && sdVal > 1e-6) sdVal else 1
		}
	}

	corMat = stats::cor(residMat, use = "pairwise.complete.obs")
	corMat[!is.finite(corMat)] = 0.3
	diag(corMat) = 1
	eig = eigen(corMat, symmetric = TRUE)
	v1 = eig$vectors[, 1L]
	if (v1[anchor] < 0) {
		v1 = -v1
	}
	rLoad = v1 * sqrt(max(0.25, eig$values[1L]))
	for (j in seq_len(nVar)) {
		if (!is.finite(rLoad[j])) rLoad[j] = 0.5
		if (rLoad[j] > 0.90) rLoad[j] = 0.90
		if (rLoad[j] < -0.90) rLoad[j] = -0.90
	}
	if (rLoad[anchor] < 0.25) {
		rLoad[anchor] = 0.50
	}

	startLam1 = rLoad * sdy
	startPsi = pmax(0.05 * sdy^2, (1 - rLoad^2) * sdy^2)
	logPsi = log(startPsi)
	logPsiLow = log(1e-4 * sdy^2)
	logPsiHigh = log(100 * sdy^2)
	lam1Lbound = rep(NA_real_, nVar)
	lam1Lbound[anchor] = 0.01 * sdy[anchor]

	list(
		nu         = startNu,
		lam1       = startLam1,
		logPsi     = logPsi,
		logPsiLow  = logPsiLow,
		logPsiHigh = logPsiHigh,
		lam1Lbound = lam1Lbound,
		sdy        = sdy,
		betaCov    = startBeta
	)
}

#' Copy converged starting values between nested MxModelNLCFA models
#'
#' @param target Unrun `MxModelNLCFA` receiving starting values.
#' @param source Fitted `MxModelNLCFA` supplying starting values.
#' @param copyLam2 Logical; copy `lam2` matrix values.
#' @param copyEpsG Logical; copy `epsG` matrix value.
#' @return Updated `target` model.
#' @family xmu internal not for end user
xmu_nlcfa_copy_starts <- function(target, source, copyLam2 = FALSE, copyEpsG = FALSE) {
	if (is.null(source$output) || !is.finite(as.numeric(source$output$Minus2LogLikelihood))) {
		return(target)
	}
	copyMat = function(tgt, src, matName) {
		if (is.null(tgt[[matName]]) || is.null(src[[matName]])) {
			return(tgt)
		}
		vals = src[[matName]]$values
		if (length(vals) != length(tgt[[matName]]$values) || any(!is.finite(vals))) {
			return(tgt)
		}
		lb = tgt[[matName]]$lbound
		ub = tgt[[matName]]$ubound
		for (idx in seq_along(vals)) {
			v = vals[idx]
			if (!is.null(lb) && is.finite(lb[idx])) {
				margin = max(1e-4, 1e-4 * abs(lb[idx]))
				if (v <= lb[idx]) v = lb[idx] + margin
			}
			if (!is.null(ub) && is.finite(ub[idx])) {
				margin = max(1e-4, 1e-4 * abs(ub[idx]))
				if (v >= ub[idx]) v = ub[idx] - margin
			}
			vals[idx] = v
		}
		tgt[[matName]]$values[] = vals
		tgt
	}
	for (mn in c("nu", "lam1", "logPsi", "tau1", "betaCov")) {
		target = copyMat(target, source, mn)
	}
	if (isTRUE(copyLam2)) {
		target = copyMat(target, source, "lam2")
	}
	if (isTRUE(copyEpsG)) {
		target = copyMat(target, source, "epsG")
	}
	target
}

#' Select the better converged solution between two candidate NLCFA fits
#'
#' @param mA First fitted `MxModelNLCFA`.
#' @param mB Second fitted `MxModelNLCFA`.
#' @return The preferred fitted `MxModelNLCFA`.
#' @family xmu internal not for end user
xmu_nlcfa_pick_better <- function(mA, mB) {
	llA = as.numeric(mA$output$Minus2LogLikelihood)
	llB = as.numeric(mB$output$Minus2LogLikelihood)
	stA = if (!is.null(mA$output$status$code)) as.integer(mA$output$status$code) else 99L
	stB = if (!is.null(mB$output$status$code)) as.integer(mB$output$status$code) else 99L
	okA = is.finite(llA)
	okB = is.finite(llB)
	if (okA && !okB) return(mA)
	if (okB && !okA) return(mB)
	if (!okA && !okB) return(mA)
	goodA = (stA %in% c(0L, 1L))
	goodB = (stB %in% c(0L, 1L))
	if (goodA && !goodB) return(mA)
	if (goodB && !goodA) return(mB)
	if (llB < llA) return(mB)
	mA
}

#' Extract implied moments of the latent factor distribution from an MxModelNLCFA
#'
#' @param model A fitted `MxModelNLCFA` object.
#' @return A list with `mean`, `sd`, `skew`, `kurt`, `epsG`, `epsG_SE`, `nodes`, and normalized `weights`.
#' @family xmu internal not for end user
xmu_nlcfa_latent_moments <- function(model) {
	if (!is.null(model$W)) {
		w = as.numeric(OpenMx::mxEval(W, model))
		x = as.numeric(model$gGrid$values)
	} else if (inherits(model$fitfunction, "MxFitFunctionNLCFA")) {
		x = as.numeric(model$fitfunction@nodes)
		if (identical(model$fitfunction@latentDensity, "shash") && !is.null(model$epsG)) {
			eps = as.numeric(model$epsG$values[1L, 1L])
			m0 = as.numeric(model$fitfunction@shashM0)
			if (!is.finite(m0)) {
				m0 = xmu_nlcfa_shash_m0()
			}
			shEps = sinh(eps)
			muY = m0 * shEps
			sdY = sqrt(1 + (3 - m0^2) * shEps^2)
			y = muY + sdY * x
			u = asinh(y) - eps
			w = (cosh(u) / sqrt(1 + y^2)) * exp(-0.5 * sinh(u)^2) + 1e-300
		} else {
			w = as.numeric(model$fitfunction@weights)
		}
	} else {
		stop("Polite note: unable to extract quadrature weights from model '", model$name, "'.", call. = FALSE)
	}
	w = w / sum(w)
	mu = sum(w * x)
	v = sum(w * (x - mu)^2)
	sdx = sqrt(max(v, 1e-12))
	z = (x - mu) / sdx
	sk = sum(w * z^3)
	kt = sum(w * z^4) - 3
	epsVal = NA_real_
	epsSe = NA_real_
	if (!is.null(model$epsG)) {
		epsVal = as.numeric(model$epsG$values[1L, 1L])
		if (!is.null(model$output$standardErrors) && ("g_eps" %in% rownames(model$output$standardErrors))) {
			epsSe = as.numeric(model$output$standardErrors["g_eps", 1L])
		}
	}
	list(mean = mu, sd = sdx, skew = sk, kurt = kt, epsG = epsVal, epsG_SE = epsSe, nodes = x, weights = w)
}

#' Single-factor Nonlinear Confirmatory Factor Analysis with Tobit Censoring and SHASH Latent Factor
#'
#' @description
#' `umxNLCFA` fits a single-factor nonlinear confirmatory factor analysis (NLCFA)
#' model for subject-level tests of ability differentiation (Spearman's Law of
#' Diminishing Returns, SLODR; Tucker-Drob, 2009) and general nonlinear factor
#' models. When the installed OpenMx build provides native C++
#' `mxFitFunctionNLCFA()` with closed-form analytic gradients, `engine = "auto"`
#' selects it automatically; otherwise it falls back seamlessly to stock OpenMx
#' [OpenMx::mxExpectationMixture()].
#'
#' Unlike standard Gaussian-factor NLCFA, `umxNLCFA` jointly handles three
#' measurement confounds that otherwise generate spurious differentiation:
#' 1. **Floor and ceiling censoring** via either direct `lower`/`upper` bounds
#'    (including simultaneous two-sided censoring on `engine = "nlcfa"`) or
#'    double-entry Tobit pairs prepared with [umx_make_double_entry_data()]
#'    (`DEvars`), freely mixed with uncensored continuous indicators in the same
#'    battery.
#' 2. **Non-Gaussian / skewed latent factor distributions** via an analytically
#'    standardized 1-parameter Jones-Pewsey sinh-arcsinh (`SHASH`) latent
#'    density (`latentDensity = "shash"`), which nests exact \eqn{N(0, 1)}
#'    smoothly at `g_eps = 0` with strictly positive Fisher information.
#' 3. **Residual heteroscedasticity** (`heteroscedastic = TRUE`), allowing
#'    indicator residual variances to vary log-linearly with the latent factor
#'    (Molenaar, Dolan, & van der Maas, 2011; Murray, Dixon, & Johnson, 2013).
#'
#' @details
#' For examinee \eqn{i} and manifest indicator \eqn{j = 1, \dots, J}, conditional
#' on latent ability \eqn{g = z_q} at quadrature node \eqn{q = 1, \dots, Q}:
#'
#' \deqn{\mu_{ij}(z_q) = \nu_j + \lambda_{1j} z_q + \lambda_{2j}(z_q^2 - 1) + x_i' \beta_j}
#' \deqn{\psi_j(z_q) = \exp(\eta_{0j} + \tau_{1j} z_q)}
#'
#' Centering the quadratic term as \eqn{z_q^2 - 1} makes \eqn{\nu_j} orthogonal
#' to \eqn{\lambda_{2j}} under \eqn{E[g] = 0, \mathrm{Var}(g) = 1}. The local
#' (tangential) factor loading at latent ability \eqn{g} is
#' \eqn{\lambda_j(g) = \lambda_{1j} + 2\lambda_{2j} g}, yielding local
#' proportion of variance explained
#' \eqn{R_j^2(g) = \lambda_j(g)^2 / (\lambda_j(g)^2 + \psi_j(g))}.
#'
#' When `latentDensity = "gaussian"`, exact Golub-Welsch Gauss-Hermite nodes
#' and weights are used (default `Q = 21L`). When `latentDensity = "shash"`,
#' quadrature runs on a fixed symmetric grid over `[-5.5, 5.5]` (default
#' `Q = 25L`) with weights from the standardized 1-parameter `SHASH` density
#' \eqn{Y = \sinh(\mathrm{asinh}(Z) + \varepsilon)}, standardized to exact mean
#' 0 and variance 1. Setting `latentDensity = "shash"` and `freeSkewG = FALSE`
#' evaluates Gaussian \eqn{g} on the exact same quadrature grid, enabling exact
#' nested likelihood-ratio tests via [umxCompare()] with zero grid mismatch.
#'
#' Censoring may be specified in two ways:
#' * **Direct bounds** (`lower` and/or `upper`, supported on `engine = "nlcfa"`):
#'   pass raw numeric columns in `selDVs` and specify per-indicator floor
#'   (`lower`, observations `<= lower` left-censored) and/or ceiling (`upper`,
#'   observations `>= upper` right-censored), including simultaneous two-sided
#'   censoring on the same indicator.
#' * **Double-entry pairs** (`DEvars`, supported on both engines): prepare the
#'   data with [umx_make_double_entry_data()] using `sep = ""` and `nSib = 1`.
#'   When `engine = "nlcfa"` is active with fixed cuts, double-entry pairs are
#'   translated automatically into single numeric columns with exact Tobit
#'   bounds for bit-identical log-likelihoods; free censoring thresholds
#'   (`fixCensorThresholds = "no"`) fall back automatically to
#'   `engine = "mixture"`.
#'
#' @param name Model name (default `"NLCFA"`).
#' @param selDVs Character vector of base indicator names (at least 3). Do not include `_cont` or `_cens` suffixes.
#' @param data A raw `data.frame` (or `umx_double_entry_data` from [umx_make_double_entry_data()]).
#' @param DEvars Optional character vector of base indicator names (subset of `selDVs`) modeled as double-entry censored Tobit pairs. When `NULL` (default) and `data` carries a `umxDoubleEntry` attribute from [umx_make_double_entry_data()], matching base names in `selDVs` are detected automatically. Pass `character(0)` to force uncensored continuous columns even on prepped data.
#' @param doubleEntrySuffix Length-2 suffix vector for continuous and censored columns (default `c("_cont", "_cens")`).
#' @param fixCensorThresholds One of `c("yes", "auto", "no")`. `"yes"` fixes every DE threshold from `censorCuts` or the `umxDoubleEntry` attribute; `"auto"` fixes finite known cuts and frees unknown cuts; `"no"` frees all DE thresholds.
#' @param censorCuts Optional named numeric vector (1-sided cuts) or named list of length-1 or strictly increasing length-2 numeric vectors (two-sided floor + ceiling, e.g. `list(y1 = c(lower = -1, upper = 1))`) on the analysis scale (names may be base, `_cont`, or `_cens`).
#' @param lower Optional numeric vector of direct left (floor) censoring bounds (scalar, length `length(selDVs)`, or named by `selDVs`; `-Inf` or `NA` means uncensored). Requires native `mxFitFunctionNLCFA()`.
#' @param upper Optional numeric vector of direct right (ceiling) censoring bounds (scalar, length `length(selDVs)`, or named by `selDVs`; `+Inf` or `NA` means uncensored). Requires native `mxFitFunctionNLCFA()`.
#' @param covs Optional character vector of complete numeric covariates (e.g., `"age"`, `"sex"`) entering indicator means linearly. Missing values in `covs` are not allowed.
#' @param freeLam2 Logical; if `TRUE` (default), estimate quadratic loadings `lam2`. Set `FALSE` for the nested linear factor model.
#' @param heteroscedastic Logical; if `TRUE`, free log-linear residual heteroscedasticity `tau1` (default `FALSE`).
#' @param latentDensity Latent factor density: `"gaussian"` (default; exact Gauss-Hermite quadrature) or `"shash"` (standardized 1-parameter sinh-arcsinh density).
#' @param freeSkewG Optional logical controlling whether the `SHASH` skewness parameter `g_eps` is free. Defaults to `TRUE` when `latentDensity = "shash"` and `FALSE` when `latentDensity = "gaussian"`. Set `latentDensity = "shash", freeSkewG = FALSE` for an exact same-grid Gaussian reference model.
#' @param Q Optional integer number of quadrature nodes. Defaults to `21L` for `"gaussian"` and `25L` for `"shash"`.
#' @param anchor Integer index (or name in `selDVs`) of the indicator whose linear loading is lower-bounded positive for sign identification (default `1L`).
#' @param engine Backend estimation engine: `"auto"` (default; uses native C++ `mxFitFunctionNLCFA()` when installed and eligible, else falls back to `"mixture"`), `"nlcfa"` (require native C++ fit function), or `"mixture"` (force stock `mxExpectationMixture()`).
#' @param autoRun Logical; run the model immediately (default `getOption("umx_auto_run")`).
#' @param tryHard Passed to [xmu_safe_run_summary()]: `"no"` (default), `"yes"`, `"ordinal"`, `"search"`, or `"auto"`.
#' @param optimizer Optional OpenMx optimizer name (restored on exit).
#' @param verbose Logical; print build diagnostics (default `FALSE`).
#' @return An [OpenMx::mxModel()] of subclass `MxModelNLCFA`.
#' @export
#' @family Core Model Building Functions
#' @seealso [umxSLODR()], [umxSummaryNLCFA()], [umxPlotNLCFA()], [umx_make_double_entry_data()], [umxRAM_DE()], [umxCompare()]
#' @references
#' * Molenaar, D., Dolan, C. V., & van der Maas, H. L. J. (2011). Modeling ability differentiation in the second-order factor model. *Structural Equation Modeling*, **18**(4), 578-594. \doi{10.1080/10705511.2011.607095}
#' * Murray, A. L., Dixon, H., & Johnson, W. (2013). Spearman's law of diminishing returns: A statistical artifact? *Intelligence*, **41**(5), 439-451. \doi{10.1016/j.intell.2013.06.007}
#' * Tucker-Drob, E. M. (2009). Differentiation of cognitive abilities across the life span. *Developmental Psychology*, **45**(4), 1097-1118. \doi{10.1037/a0015864}
#' @examples
#' set.seed(42)
#' n = 250
#' g = rnorm(n)
#' df = data.frame(
#' 	y1 = 0.70 * g + rnorm(n, 0, sqrt(1 - 0.70^2)),
#' 	y2 = 0.70 * g + rnorm(n, 0, sqrt(1 - 0.70^2)),
#' 	y3 = 0.70 * g + rnorm(n, 0, sqrt(1 - 0.70^2)),
#' 	y4 = 0.70 * g + rnorm(n, 0, sqrt(1 - 0.70^2))
#' )
#' m1 = umxNLCFA("demo_nlcfa", selDVs = c("y1", "y2", "y3", "y4"), data = df, Q = 9L)
#' umxSummary(m1)
#' p = plot(m1)
#'
#' \dontrun{
#' # Right-censored ceiling battery with double-entry Tobit + SHASH latent g
#' dfCeil = df
#' dfCeil$y1 = pmin(dfCeil$y1, 1.0)
#' dfCeil$y2 = pmin(dfCeil$y2, 1.0)
#' dfDE = umx_make_double_entry_data(dfCeil, cols = list(y1 = ">= 1.0", y2 = ">= 1.0"),
#' 	sep = "", nSib = 1)
#' mTobit = umxNLCFA("demo_tobit_shash", selDVs = c("y1", "y2", "y3", "y4"),
#' 	DEvars = c("y1", "y2"), data = dfDE, latentDensity = "shash")
#' umxSummary(mTobit)
#' plot(mTobit, what = "density")
#' }
umxNLCFA <- function(name = "NLCFA", selDVs, data,
	DEvars = NULL, doubleEntrySuffix = c("_cont", "_cens"),
	fixCensorThresholds = c("yes", "auto", "no"), censorCuts = NULL,
	lower = NULL, upper = NULL,
	covs = NULL,
	freeLam2 = TRUE,
	heteroscedastic = FALSE,
	latentDensity = c("gaussian", "shash"),
	freeSkewG = NULL,
	Q = NULL,
	anchor = 1L,
	engine = c("auto", "nlcfa", "mixture"),
	autoRun = getOption("umx_auto_run"),
	tryHard = c("no", "yes", "ordinal", "search", "auto"),
	optimizer = NULL,
	verbose = FALSE) {

	latentDensity       = match.arg(latentDensity)
	fixCensorThresholds = match.arg(fixCensorThresholds)
	engine              = match.arg(engine)
	tryHard             = match.arg(tryHard)
	doubleEntrySuffix   = as.character(doubleEntrySuffix)
	if (length(doubleEntrySuffix) != 2L) {
		stop("Polite note: doubleEntrySuffix must have length 2, e.g. c(\"_cont\", \"_cens\").", call. = FALSE)
	}
	sCont = doubleEntrySuffix[1L]
	sCens = doubleEntrySuffix[2L]

	if (missing(data) || is.null(data)) {
		stop("Polite note: in umxNLCFA, you must supply a raw data.frame via 'data = '.", call. = FALSE)
	}
	if (missing(selDVs) || !is.character(selDVs) || length(selDVs) < 3L || anyNA(selDVs) || any(!nzchar(selDVs))) {
		stop("Polite note: selDVs must be a character vector of at least 3 indicator base names.", call. = FALSE)
	}
	selDVs = unique(selDVs)
	nVar = length(selDVs)
	for (v in selDVs) {
		if (endsWith(v, sCont) || endsWith(v, sCens)) {
			baseGuess = sub(paste0(sCont, "$"), "", sub(paste0(sCens, "$"), "", v))
			stop("Polite note: selDVs must contain base indicator names without double-entry suffixes. Use '", baseGuess, "' not '", v, "'.", call. = FALSE)
		}
	}

	# Preserve umxDoubleEntry metadata across data.frame / tibble coercion
	savedDEattr = attr(data, "umxDoubleEntry")
	if (inherits(data, "tbl") || !is.data.frame(data)) {
		data = as.data.frame(data)
	}
	if (inherits(data, "umx_double_entry_data")) {
		class(data) = "data.frame"
	}
	if (!is.null(savedDEattr)) {
		attr(data, "umxDoubleEntry") = savedDEattr
	}

	# Resolve anchor index
	if (is.character(anchor) && length(anchor) == 1L) {
		anchorIdx = match(anchor, selDVs)
		if (is.na(anchorIdx)) {
			stop("Polite note: anchor '", anchor, "' was not found in selDVs.", call. = FALSE)
		}
	} else if (is.numeric(anchor) && length(anchor) == 1L && is.finite(anchor)) {
		anchorIdx = as.integer(anchor)
		if (anchorIdx < 1L || anchorIdx > nVar) {
			stop("Polite note: anchor index must be between 1 and ", nVar, " (got ", anchor, ").", call. = FALSE)
		}
	} else {
		stop("Polite note: anchor must be a single indicator index or name in selDVs.", call. = FALSE)
	}

	# Resolve direct lower/upper bounds
	lowerVec = xmu_nlcfa_resolve_bounds(lower, selDVs, -Inf, "lower")
	upperVec = xmu_nlcfa_resolve_bounds(upper, selDVs, Inf, "upper")
	for (j in seq_len(nVar)) {
		if (is.finite(lowerVec[j]) && is.finite(upperVec[j]) && lowerVec[j] >= upperVec[j]) {
			stop("Polite note: for indicator '", selDVs[j], "', lower (", lowerVec[j],
				") must be strictly less than upper (", upperVec[j], ").", call. = FALSE)
		}
	}
	hasDirectBounds = any(is.finite(lowerVec)) || any(is.finite(upperVec))

	# Resolve DEvars (auto-detect from umxDoubleEntry attribute when DEvars is NULL)
	if (is.null(DEvars)) {
		detectedDE = character(0)
		if (!is.null(savedDEattr$pairs)) {
			for (p in savedDEattr$pairs) {
				if (!is.null(p$base) && (p$base %in% selDVs)) {
					contCol = paste0(p$base, sCont)
					censCol = paste0(p$base, sCens)
					if ((contCol %in% colnames(data)) && (censCol %in% colnames(data))) {
						detectedDE = c(detectedDE, p$base)
					}
				}
			}
		}
		DEvars = unique(detectedDE)
		if (length(DEvars) > 0L) {
			message("umxNLCFA: using double-entry censored pairs from data attribute for: ", paste(DEvars, collapse = ", "))
		}
	} else if (isFALSE(DEvars)) {
		DEvars = character(0)
	} else {
		if (!is.character(DEvars) || anyNA(DEvars) || any(!nzchar(DEvars))) {
			stop("Polite note: DEvars must be NULL, character(0), or a character vector of base indicator names.", call. = FALSE)
		}
		DEvars = unique(DEvars)
		for (b in DEvars) {
			if (endsWith(b, sCont) || endsWith(b, sCens)) {
				baseGuess = sub(paste0(sCont, "$"), "", sub(paste0(sCens, "$"), "", b))
				stop("Polite note: DEvars must contain base names without suffix. Use '", baseGuess, "' not '", b, "'.", call. = FALSE)
			}
			if (!(b %in% selDVs)) {
				stop("Polite note: DEvars entry '", b, "' must also appear in selDVs.", call. = FALSE)
			}
		}
	}

	# Disallow conflicting DEvars and direct lower/upper on the same indicator
	for (j in seq_len(nVar)) {
		v = selDVs[j]
		if ((v %in% DEvars) && (is.finite(lowerVec[j]) || is.finite(upperVec[j]))) {
			stop("Polite note: indicator '", v, "' cannot be specified in both DEvars and lower/upper. Use one censoring representation per indicator.", call. = FALSE)
		}
	}

	# Validate columns in data and assemble manifest order
	dataCols = colnames(data)
	allManifests = character(0)
	censCols = character(0)
	censBaseForCol = character(0)
	nLevelsByCens = integer(0)
	hasTooManyLevelsCens = FALSE
	for (j in seq_len(nVar)) {
		v = selDVs[j]
		if (v %in% DEvars) {
			contCol = paste0(v, sCont)
			censCol = paste0(v, sCens)
			if (!(contCol %in% dataCols)) {
				stop("Polite note: DEvars base '", v, "' requires column '", contCol, "' in data. Did you call umx_make_double_entry_data()?", call. = FALSE)
			}
			if (!(censCol %in% dataCols)) {
				stop("Polite note: DEvars base '", v, "' requires column '", censCol, "' in data. Did you call umx_make_double_entry_data()?", call. = FALSE)
			}
			if (!is.ordered(data[[censCol]]) && !is.factor(data[[censCol]])) {
				stop("Polite note: censored column '", censCol, "' must be an ordered factor from umx_make_double_entry_data().", call. = FALSE)
			}
			if (!is.ordered(data[[censCol]])) {
				data[[censCol]] = ordered(data[[censCol]])
			}
			nLev = as.integer(nlevels(data[[censCol]]))
			if (nLev < 2L || nLev >= 4L) {
				hasTooManyLevelsCens = TRUE
			}
			if (sum(!is.na(data[[censCol]])) == 0L) {
				warning("Polite note: DEvars indicator '", v, "' has 0 censored observations in '", censCol,
					"'; check your censoring cut rule in umx_make_double_entry_data().", call. = FALSE)
			}
			allManifests = c(allManifests, contCol, censCol)
			censCols = c(censCols, censCol)
			censBaseForCol = c(censBaseForCol, v)
			nLevelsByCens = c(nLevelsByCens, nLev)
		} else {
			if (!(v %in% dataCols)) {
				stop("Polite note: indicator '", v, "' was not found in data.", call. = FALSE)
			}
			if (!is.numeric(data[[v]])) {
				stop("Polite note: uncensored indicator '", v, "' must be numeric.", call. = FALSE)
			}
			allManifests = c(allManifests, v)
		}
	}
	nMan = length(allManifests)
	nCens = length(censCols)

	# Validate covariates (definition variables / native covs cannot contain NA)
	if (!is.null(covs)) {
		if (!is.character(covs) || anyNA(covs) || any(!nzchar(covs))) {
			stop("Polite note: covs must be NULL or a character vector of column names in data.", call. = FALSE)
		}
		covs = unique(covs)
		for (cv in covs) {
			if (!(cv %in% dataCols)) {
				stop("Polite note: covariate '", cv, "' was not found in data.", call. = FALSE)
			}
			if (!is.numeric(data[[cv]])) {
				stop("Polite note: covariate '", cv, "' must be numeric for OpenMx definition variables.", call. = FALSE)
			}
			if (anyNA(data[[cv]])) {
				stop("Polite note: covariate '", cv, "' contains NA values; OpenMx definition variables require complete data (filter or impute missing covariate rows first).", call. = FALSE)
			}
		}
	}
	nCov = length(covs)

	if (hasTooManyLevelsCens) {
		stop("Polite note: double-entry _cens columns in umxNLCFA must have 2 levels (one-sided) or 3 levels (two-sided floor + ceiling); >= 4 levels are not supported.", call. = FALSE)
	}

	# Parse censoring threshold metadata via existing xmu_ram_de_parse_censor_meta()
	thrValsList = vector("list", nCens)
	thrFreeList = vector("list", nCens)
	nThreshByCens = if (nCens > 0L) as.integer(nLevelsByCens - 1L) else integer(0)
	maxThresh = if (nCens > 0L) max(nThreshByCens) else 0L
	censorMeta = NULL
	if (nCens > 0L) {
		censorMeta = xmu_ram_de_parse_censor_meta(
			data = data,
			DEvars = DEvars,
			doubleEntrySuffix = doubleEntrySuffix,
			fixCensorThresholds = fixCensorThresholds,
			censorCuts = censorCuts
		)
		# Index prep cuts for data-scale free-threshold starts when fixCensorThresholds = "no"
		prepCutsByCens = list()
		if (!is.null(savedDEattr$pairs)) {
			for (p in savedDEattr$pairs) {
				pCuts = if (!is.null(p$cuts) && length(p$cuts) > 0L) as.numeric(p$cuts) else if (!is.null(p$cut) && is.finite(p$cut)) as.numeric(p$cut) else numeric(0)
				if (isTRUE(p$fixable) && length(pCuts) > 0L && all(is.finite(pCuts))) {
					prepCutsByCens[[p$cens]] = pCuts
				}
			}
		}
		for (k in seq_len(nCens)) {
			cc = censCols[k]
			nt = nThreshByCens[k]
			if (cc %in% names(censorMeta$fixedCuts)) {
				cv = as.numeric(censorMeta$fixedCuts[[cc]])
				if (length(cv) != nt || any(!is.finite(cv))) {
					stop("Polite note: fixed cut count for '", cc, "' (", length(cv), ") does not match its threshold count (", nt, ").", call. = FALSE)
				}
				if (nt == 2L && !(cv[1L] < cv[2L])) {
					stop("Polite note: two-sided fixed cuts for '", cc, "' must satisfy lower < upper.", call. = FALSE)
				}
				thrValsList[[k]] = cv
				thrFreeList[[k]] = rep(FALSE, nt)
			} else {
				contCol = paste0(censBaseForCol[k], sCont)
				xObs = as.numeric(data[[contCol]])
				xFin = xObs[is.finite(xObs)]
				mStart = if (length(xFin) > 0L) mean(xFin) else 0
				if (nt == 1L) {
					sVal = if ((cc %in% names(prepCutsByCens)) && length(prepCutsByCens[[cc]]) == 1L) prepCutsByCens[[cc]][1L] else mStart
					thrValsList[[k]] = sVal
					thrFreeList[[k]] = TRUE
				} else {
					if ((cc %in% names(prepCutsByCens)) && length(prepCutsByCens[[cc]]) == 2L && prepCutsByCens[[cc]][1L] < prepCutsByCens[[cc]][2L]) {
						thrValsList[[k]] = prepCutsByCens[[cc]]
					} else if (length(xFin) >= 2L && min(xFin) < max(xFin)) {
						thrValsList[[k]] = c(min(xFin), max(xFin))
					} else {
						thrValsList[[k]] = c(mStart - 1, mStart + 1)
					}
					thrFreeList[[k]] = c(TRUE, TRUE)
				}
			}
		}
	}
	hasFreeThr = if (nCens > 0L) any(unlist(thrFreeList)) else FALSE
	hasFreeTwoSidedThr = FALSE
	if (nCens > 0L) {
		for (k in seq_len(nCens)) {
			if (nThreshByCens[k] == 2L && any(thrFreeList[[k]])) {
				hasFreeTwoSidedThr = TRUE
				break
			}
		}
	}

	# Feature-detect native C++ mxFitFunctionNLCFA and resolve backend engine
	nativeFitFun = xmu_nlcfa_get_native_fitfun()
	hasNative = !is.null(nativeFitFun)

	# Attempt DE-to-native single-column translation when native engine is a candidate
	canTranslateDE = TRUE
	deTranslateReason = ""
	nativeLower = lowerVec
	nativeUpper = upperVec
	nativeColsList = NULL
	if (hasNative && !hasFreeThr && !identical(engine, "mixture")) {
		nativeColsList = vector("list", nVar)
		names(nativeColsList) = selDVs
		for (j in seq_len(nVar)) {
			v = selDVs[j]
			if (v %in% DEvars) {
				k = match(v, censBaseForCol)
				contCol = paste0(v, sCont)
				censCol = paste0(v, sCens)
				xCont = as.numeric(data[[contCol]])
				fCens = data[[censCol]]
				fInt = as.integer(fCens)
				if (nThreshByCens[k] == 2L) {
					cutL = thrValsList[[k]][1L]
					cutU = thrValsList[[k]][2L]
					lowMask = !is.na(fInt) & (fInt == 1L)
					midMask = !is.na(fInt) & (fInt == 2L) & is.na(xCont)
					highMask = !is.na(fInt) & (fInt == 3L)
					if (any(midMask)) {
						canTranslateDE = FALSE
						deTranslateReason = paste0("indicator '", v, "' has middle-level ordinal observations without continuous values")
						break
					}
					if (any(is.finite(xCont) & (xCont <= cutL))) {
						canTranslateDE = FALSE
						deTranslateReason = paste0("indicator '", v, "' has uncensored continuous values <= lower cut ", cutL)
						break
					}
					if (any(is.finite(xCont) & (xCont >= cutU))) {
						canTranslateDE = FALSE
						deTranslateReason = paste0("indicator '", v, "' has uncensored continuous values >= upper cut ", cutU)
						break
					}
					yMerged = xCont
					yMerged[lowMask] = cutL
					yMerged[highMask] = cutU
					nativeColsList[[j]] = yMerged
					nativeLower[j] = cutL
					nativeUpper[j] = cutU
				} else {
					lv = levels(fCens)
					cutVal = thrValsList[[k]][1L]
					if (identical(lv[1L], "censored")) {
						isLeft = TRUE
					} else if (length(lv) >= 2L && identical(lv[2L], "censored")) {
						isLeft = FALSE
					} else if (!is.null(censorMeta$sideByCens) && (censCol %in% names(censorMeta$sideByCens))) {
						isLeft = identical(censorMeta$sideByCens[[censCol]], "left")
					} else {
						isLeft = TRUE
					}
					censCode = if (isLeft) 1L else 2L
					censMask = !is.na(fInt) & (fInt == censCode)
					oppMask = !is.na(fInt) & (fInt != censCode) & is.na(xCont)
					if (any(oppMask)) {
						canTranslateDE = FALSE
						deTranslateReason = paste0("indicator '", v, "' has opposite-tail ordinal observations without continuous values")
						break
					}
					if (isLeft && any(is.finite(xCont) & (xCont <= cutVal))) {
						canTranslateDE = FALSE
						deTranslateReason = paste0("indicator '", v, "' has uncensored continuous values <= left cut ", cutVal)
						break
					}
					if (!isLeft && any(is.finite(xCont) & (xCont >= cutVal))) {
						canTranslateDE = FALSE
						deTranslateReason = paste0("indicator '", v, "' has uncensored continuous values >= right cut ", cutVal)
						break
					}
					yMerged = xCont
					yMerged[censMask] = cutVal
					nativeColsList[[j]] = yMerged
					if (isLeft) {
						nativeLower[j] = cutVal
					} else {
						nativeUpper[j] = cutVal
					}
				}
			} else {
				nativeColsList[[j]] = as.numeric(data[[v]])
			}
		}
	}

	if (identical(engine, "nlcfa")) {
		if (!hasNative) {
			stop("Polite note: engine = \"nlcfa\" requires an OpenMx build with mxFitFunctionNLCFA(). Use engine = \"mixture\" (or engine = \"auto\") on CRAN OpenMx.", call. = FALSE)
		}
		if (hasFreeThr) {
			stop("Polite note: engine = \"nlcfa\" requires fixed known censoring bounds (fixCensorThresholds = \"yes\" or finite censorCuts). Use engine = \"mixture\" to freely estimate censoring thresholds.", call. = FALSE)
		}
		if (!canTranslateDE) {
			stop("Polite note: cannot translate DEvars to native mxFitFunctionNLCFA() (", deTranslateReason, "). Use engine = \"mixture\" or pass raw numeric columns with lower/upper.", call. = FALSE)
		}
		useEngine = "nlcfa"
	} else if (identical(engine, "mixture")) {
		if (hasDirectBounds) {
			stop("Polite note: direct lower/upper censoring bounds require engine = \"nlcfa\" (OpenMx with mxFitFunctionNLCFA()). For engine = \"mixture\", prepare one-sided censored columns with umx_make_double_entry_data() and pass DEvars.", call. = FALSE)
		}
		useEngine = "mixture"
	} else {
		if (hasDirectBounds) {
			if (!hasNative) {
				stop("Polite note: direct lower/upper censoring bounds require an OpenMx build with mxFitFunctionNLCFA(). On CRAN OpenMx, use umx_make_double_entry_data() and DEvars for one-sided censoring.", call. = FALSE)
			}
			if (hasFreeThr) {
				stop("Polite note: cannot mix free DE censoring thresholds with direct lower/upper bounds.", call. = FALSE)
			}
			if (!canTranslateDE) {
				stop("Polite note: cannot translate DEvars alongside direct lower/upper bounds (", deTranslateReason, ").", call. = FALSE)
			}
			useEngine = "nlcfa"
		} else if (hasNative && !hasFreeThr && canTranslateDE) {
			useEngine = "nlcfa"
		} else {
			useEngine = "mixture"
		}
	}

	# Resolve latent density & quadrature grid
	if (is.null(freeSkewG)) {
		freeSkewG = identical(latentDensity, "shash")
	}
	freeSkewG = isTRUE(freeSkewG)
	if (freeSkewG && identical(latentDensity, "gaussian")) {
		stop("Polite note: freeSkewG = TRUE requires latentDensity = \"shash\".", call. = FALSE)
	}
	if (is.null(Q)) {
		Q = if (identical(latentDensity, "shash")) 25L else 21L
	}
	Q = as.integer(Q)

	if (identical(latentDensity, "shash")) {
		gridInfo = xmu_nlcfa_shash_grid(Q = Q)
		nodes = gridInfo$nodes
		weights = gridInfo$weights
		m0Val = gridInfo$m0
	} else {
		gh = xmu_nlcfa_gh_quadrature(Q = Q)
		nodes = gh$nodes
		weights = gh$weights
		m0Val = NA_real_
	}

	# Scale-adaptive starting values (computed on raw/DE input for identical starts across engines)
	starts = xmu_nlcfa_start_values(
		data = data,
		selDVs = selDVs,
		DEvars = DEvars,
		doubleEntrySuffix = doubleEntrySuffix,
		covs = covs,
		anchor = anchorIdx
	)

	# Prepare engine-specific model dataset
	if (identical(useEngine, "nlcfa")) {
		nativeList = nativeColsList
		if (nCov > 0L) {
			for (cv in covs) {
				nativeList[[cv]] = as.numeric(data[[cv]])
			}
		}
		modelData = as.data.frame(nativeList, stringsAsFactors = FALSE)
	} else {
		keepCols = c(allManifests, covs)
		modelData = data[, keepCols, drop = FALSE]
	}

	# Optimizer override with clean on.exit restoration
	oldOptimizer = NULL
	if (!is.null(optimizer)) {
		oldOptimizer = umx_set_optimizer(silent = TRUE)
		umx_set_optimizer(optimizer)
		on.exit(umx_set_optimizer(oldOptimizer, silent = TRUE), add = TRUE)
	}

	# Build parent MxModel with shared parameter matrices (identical across engines)
	nuMat = OpenMx::mxMatrix(
		"Full", nrow = 1L, ncol = nVar, free = TRUE,
		values = starts$nu, labels = paste0("nu_", selDVs),
		dimnames = list("nu", selDVs), name = "nu"
	)
	lam1Mat = OpenMx::mxMatrix(
		"Full", nrow = 1L, ncol = nVar, free = TRUE,
		values = starts$lam1, labels = paste0("lam1_", selDVs),
		lbound = starts$lam1Lbound,
		dimnames = list("lam1", selDVs), name = "lam1"
	)
	lam2Mat = OpenMx::mxMatrix(
		"Full", nrow = 1L, ncol = nVar, free = isTRUE(freeLam2),
		values = rep(0, nVar), labels = paste0("lam2_", selDVs),
		dimnames = list("lam2", selDVs), name = "lam2"
	)
	logPsiMat = OpenMx::mxMatrix(
		"Full", nrow = 1L, ncol = nVar, free = TRUE,
		values = starts$logPsi, labels = paste0("logPsi_", selDVs),
		lbound = starts$logPsiLow, ubound = starts$logPsiHigh,
		dimnames = list("logPsi", selDVs), name = "logPsi"
	)
	tau1Mat = OpenMx::mxMatrix(
		"Full", nrow = 1L, ncol = nVar, free = isTRUE(heteroscedastic),
		values = rep(0, nVar), labels = paste0("tau1_", selDVs),
		lbound = -1.5, ubound = 1.5,
		dimnames = list("tau1", selDVs), name = "tau1"
	)
	gGridMat = OpenMx::mxMatrix(
		"Full", nrow = Q, ncol = 1L, free = FALSE,
		values = nodes, name = "gGrid"
	)

	model = OpenMx::mxModel(
		name,
		OpenMx::mxData(modelData, type = "raw"),
		nuMat, lam1Mat, lam2Mat, logPsiMat, tau1Mat, gGridMat
	)

	if (nCov > 0L) {
		betaLabels = matrix("", nrow = nCov, ncol = nVar)
		for (cIdx in seq_len(nCov)) {
			for (j in seq_len(nVar)) {
				betaLabels[cIdx, j] = paste0("beta_", covs[cIdx], "_to_", selDVs[j])
			}
		}
		betaCovMat = OpenMx::mxMatrix(
			"Full", nrow = nCov, ncol = nVar, free = TRUE,
			values = starts$betaCov, labels = betaLabels,
			dimnames = list(covs, selDVs), name = "betaCov"
		)
		model = OpenMx::mxModel(model, betaCovMat)
	}

	if (identical(useEngine, "nlcfa")) {
		if (identical(latentDensity, "shash")) {
			model = OpenMx::mxModel(
				model,
				OpenMx::mxMatrix("Full", nrow = 1L, ncol = 1L, free = freeSkewG, values = 0.0,
					lbound = -1.5, ubound = 1.5, labels = "g_eps", name = "epsG")
			)
		}
		ffNlcfa = nativeFitFun(
			nu = "nu",
			lam1 = "lam1",
			lam2 = "lam2",
			logPsi = "logPsi",
			tau1 = "tau1",
			betaCov = if (nCov > 0L) "betaCov" else NA_character_,
			epsG = if (identical(latentDensity, "shash")) "epsG" else NA_character_,
			dims = selDVs,
			covs = if (nCov > 0L) covs else character(0),
			lower = nativeLower,
			upper = nativeUpper,
			nodes = nodes,
			weights = weights,
			latentDensity = latentDensity,
			shashM0 = if (identical(latentDensity, "shash")) m0Val else NA_real_,
			data = "data",
			verbose = if (isTRUE(verbose)) 1L else 0L
		)
		model = OpenMx::mxModel(model, ffNlcfa)
	} else {
		if (nCens > 0L) {
			dupMatVals = matrix(0, nrow = nVar, ncol = nMan)
			colCursor = 1L
			for (j in seq_len(nVar)) {
				if (selDVs[j] %in% DEvars) {
					dupMatVals[j, colCursor] = 1
					dupMatVals[j, colCursor + 1L] = 1
					colCursor = colCursor + 2L
				} else {
					dupMatVals[j, colCursor] = 1
					colCursor = colCursor + 1L
				}
			}
			dupMat = OpenMx::mxMatrix(
				"Full", nrow = nVar, ncol = nMan, free = FALSE,
				values = dupMatVals, dimnames = list(selDVs, allManifests),
				name = "dupMat"
			)
			model = OpenMx::mxModel(model, dupMat)
		}

		# Latent factor quadrature weights: fixed Gauss-Hermite or standardized 1-parameter SHASH
		if (identical(latentDensity, "gaussian")) {
			model = OpenMx::mxModel(
				model,
				OpenMx::mxMatrix("Full", nrow = Q, ncol = 1L, free = FALSE, values = weights, name = "W")
			)
		} else {
			model = OpenMx::mxModel(
				model,
				OpenMx::mxMatrix("Unit", nrow = Q, ncol = 1L, name = "onesQ"),
				OpenMx::mxMatrix("Full", nrow = 1L, ncol = 1L, free = FALSE, values = m0Val, name = "m0Const"),
				OpenMx::mxMatrix("Full", nrow = 1L, ncol = 1L, free = freeSkewG, values = 0.0,
					lbound = -1.5, ubound = 1.5, labels = "g_eps", name = "epsG"),
				OpenMx::mxAlgebra(0.5 * (exp(epsG) - exp(-epsG)), name = "shEps"),
				OpenMx::mxAlgebra(m0Const * shEps, name = "muY"),
				OpenMx::mxAlgebra(sqrt(1 + (3 - m0Const^2) * (shEps^2)), name = "sdY"),
				OpenMx::mxAlgebra((onesQ %*% muY) + (onesQ %*% sdY) * gGrid, name = "yGrid"),
				OpenMx::mxAlgebra(log(yGrid + sqrt(1 + yGrid^2)) - (onesQ %*% epsG), name = "uGrid"),
				OpenMx::mxAlgebra(0.5 * (exp(uGrid) - exp(-uGrid)), name = "shU"),
				OpenMx::mxAlgebra(0.5 * (exp(uGrid) + exp(-uGrid)), name = "chU"),
				OpenMx::mxAlgebra((chU / sqrt(1 + yGrid^2)) * exp(-0.5 * (shU^2)) + 1e-300, name = "W")
			)
		}

		# Build Q quadrature mixture components using stock mxExpectationNormal + mxFitFunctionML(vector = TRUE)
		compNames = paste0("GH_", seq_len(Q))
		muBaseStr = paste0(name, ".nu + zq %x% ", name, ".lam1 + zq2c %x% ", name, ".lam2")
		if (nCov > 0L) {
			muBaseStr = paste0(muBaseStr, " + covDef %*% ", name, ".betaCov")
		}
		if (nCens > 0L) {
			muExpr = parse(text = paste0("(", muBaseStr, ") %*% ", name, ".dupMat"))[[1L]]
			sgExpr = parse(text = paste0("vec2diag(exp(", name, ".logPsi + zq %x% ", name, ".tau1) %*% ", name, ".dupMat)"))[[1L]]
		} else {
			muExpr = parse(text = muBaseStr)[[1L]]
			sgExpr = parse(text = paste0("vec2diag(exp(", name, ".logPsi + zq %x% ", name, ".tau1))"))[[1L]]
		}

		for (q in seq_len(Q)) {
			zqVal = nodes[q]
			mZq = OpenMx::mxMatrix("Full", nrow = 1L, ncol = 1L, free = FALSE, values = zqVal, name = "zq")
			mZq2c = OpenMx::mxMatrix("Full", nrow = 1L, ncol = 1L, free = FALSE, values = zqVal^2 - 1, name = "zq2c")
			algMu = eval(as.call(list(quote(OpenMx::mxAlgebra), muExpr, name = "Mu")))
			algSigma = eval(as.call(list(quote(OpenMx::mxAlgebra), sgExpr, name = "Sigma")))

			compItems = list(mZq, mZq2c, algMu, algSigma)
			if (nCov > 0L) {
				mCovDef = OpenMx::mxMatrix(
					"Full", nrow = 1L, ncol = nCov, free = FALSE,
					labels = paste0("data.", covs), dimnames = list("cov", covs),
					name = "covDef"
				)
				compItems[[length(compItems) + 1L]] = mCovDef
			}
			if (nCens > 0L) {
				if (maxThresh == 2L && hasFreeTwoSidedThr) {
					devValMat = matrix(0.001, nrow = 2L, ncol = nCens)
					devFreeMat = matrix(FALSE, nrow = 2L, ncol = nCens)
					devLabMat = matrix(NA_character_, nrow = 2L, ncol = nCens)
					devLbMat = matrix(NA_real_, nrow = 2L, ncol = nCens)
					for (k in seq_len(nCens)) {
						devValMat[1L, k] = thrValsList[[k]][1L]
						devFreeMat[1L, k] = thrFreeList[[k]][1L]
						devLabMat[1L, k] = paste0("thr1_", censCols[k])
						if (nThreshByCens[k] == 2L) {
							devValMat[2L, k] = max(thrValsList[[k]][2L] - thrValsList[[k]][1L], 0.1)
							devFreeMat[2L, k] = thrFreeList[[k]][2L]
							devLabMat[2L, k] = paste0("thr2_dev_", censCols[k])
							if (isTRUE(thrFreeList[[k]][2L])) {
								devLbMat[2L, k] = 1e-4
							}
						}
					}
					mLowOnes = OpenMx::mxMatrix(
						"Lower", nrow = 2L, ncol = 2L, free = FALSE, values = 1,
						name = "lowerOnes_for_thresh"
					)
					mDevThr = OpenMx::mxMatrix(
						"Full", nrow = 2L, ncol = nCens, free = devFreeMat,
						values = devValMat, labels = devLabMat, lbound = devLbMat,
						dimnames = list(c("thr1", "thr2_dev"), censCols),
						name = "deviations_for_thresh"
					)
					algThr = OpenMx::mxAlgebra(
						lowerOnes_for_thresh %*% deviations_for_thresh,
						dimnames = list(c("thr1", "thr2"), censCols),
						name = "Thr"
					)
					compItems[[length(compItems) + 1L]] = mLowOnes
					compItems[[length(compItems) + 1L]] = mDevThr
					compItems[[length(compItems) + 1L]] = algThr
				} else {
					thrValMat = matrix(NA_real_, nrow = maxThresh, ncol = nCens)
					thrFreeMat = matrix(FALSE, nrow = maxThresh, ncol = nCens)
					thrLabMat = matrix(NA_character_, nrow = maxThresh, ncol = nCens)
					for (k in seq_len(nCens)) {
						thrValMat[1L, k] = thrValsList[[k]][1L]
						thrFreeMat[1L, k] = thrFreeList[[k]][1L]
						thrLabMat[1L, k] = paste0(if (maxThresh == 1L) "thr_" else "thr1_", censCols[k])
						if (maxThresh == 2L && nThreshByCens[k] == 2L) {
							thrValMat[2L, k] = thrValsList[[k]][2L]
							thrFreeMat[2L, k] = FALSE
							thrLabMat[2L, k] = paste0("thr2_", censCols[k])
						}
					}
					mThr = OpenMx::mxMatrix(
						"Full", nrow = maxThresh, ncol = nCens, free = thrFreeMat,
						values = thrValMat, labels = thrLabMat,
						dimnames = list(paste0("thr", seq_len(maxThresh)), censCols),
						name = "Thr"
					)
					compItems[[length(compItems) + 1L]] = mThr
				}
				expQ = OpenMx::mxExpectationNormal(
					covariance = "Sigma", means = "Mu",
					thresholds = "Thr", threshnames = censCols,
					dimnames = allManifests
				)
			} else {
				expQ = OpenMx::mxExpectationNormal(
					covariance = "Sigma", means = "Mu",
					dimnames = allManifests
				)
			}
			compItems[[length(compItems) + 1L]] = expQ
			compItems[[length(compItems) + 1L]] = OpenMx::mxFitFunctionML(vector = TRUE)

			compQ = OpenMx::mxModel(compNames[q], compItems)
			model = OpenMx::mxModel(model, compQ)
		}

		model = OpenMx::mxModel(
			model,
			OpenMx::mxExpectationMixture(components = compNames, weights = "W", scale = "sum"),
			OpenMx::mxFitFunctionML()
		)
	}

	model = methods::as(model, "MxModelNLCFA")
	model = OpenMx::omxAssignFirstParameters(model)

	if (isTRUE(verbose)) {
		nCensInd = if (identical(useEngine, "nlcfa")) sum(is.finite(nativeLower) | is.finite(nativeUpper)) else nCens
		message("umxNLCFA '", name, "': engine=", useEngine, ", J=", nVar, " indicators (", nCensInd,
			" censored), covs=", nCov, ", density=", latentDensity, " (freeSkewG=", freeSkewG,
			"), freeLam2=", freeLam2, ", heteroscedastic=", heteroscedastic, ", Q=", Q, ".")
	}

	model = xmu_safe_run_summary(model, autoRun = autoRun, tryHard = tryHard, std = NULL, refModels = FALSE)
	return(model)
}

#' Summarize a Nonlinear Confirmatory Factor Analysis model
#'
#' @description
#' Prints fit indices, latent factor distribution moments (including `SHASH`
#' skewness when estimated), per-indicator linear and quadratic loadings
#' (raw and standardized), residual variances, implied variance explained by
#' \eqn{g} at \eqn{g = -2, 0, +2} (IQ 70, 100, 130), and raw indicator
#' skewness/kurtosis/ceiling diagnostics for a fitted [umxNLCFA()] model.
#'
#' @aliases umxSummary.MxModelNLCFA
#' @param model A fitted [umxNLCFA()] model (`MxModelNLCFA`).
#' @param digits Number of decimal places to print (default `3`).
#' @param showDiagnostics Logical; print per-indicator skewness, kurtosis, `%Min`, `%Max`, and `%Cens` (default `TRUE`).
#' @param ... Ignored.
#' @return Invisibly, a list containing `fit`, `latent`, `parameters`, and `diagnostics`.
#' @export
#' @family Reporting functions
#' @seealso [umxNLCFA()], [umxPlotNLCFA()], [umxSLODR()], [umxSummary()]
umxSummaryNLCFA <- function(model, digits = 3, showDiagnostics = TRUE, ...) {
	umx_check_model(model, "MxModelNLCFA", beenRun = TRUE, callingFn = "umxSummaryNLCFA")

	selDVs = colnames(model$nu$values)
	nVar = length(selDVs)
	nuVals = as.numeric(model$nu$values)
	lam1Vals = as.numeric(model$lam1$values)
	lam2Vals = as.numeric(model$lam2$values)
	logPsiVals = as.numeric(model$logPsi$values)
	tau1Vals = as.numeric(model$tau1$values)

	seMat = model$output$standardErrors
	getSe = function(lab) {
		if (!is.null(seMat) && (lab %in% rownames(seMat))) {
			return(as.numeric(seMat[lab, 1L]))
		}
		NA_real_
	}

	latMom = xmu_nlcfa_latent_moments(model)
	w = latMom$weights
	z = latMom$nodes

	# Compute scale-invariant standardized loadings and local R^2(g) at g = -2, 0, +2
	lam1Se = numeric(nVar)
	lam2Se = numeric(nVar)
	lam2P = numeric(nVar)
	lam1Std = numeric(nVar)
	lam2Std = numeric(nVar)
	tau1Se = numeric(nVar)
	r2Low = numeric(nVar)
	r2Mid = numeric(nVar)
	r2High = numeric(nVar)

	for (j in seq_len(nVar)) {
		lam1Se[j] = getSe(paste0("lam1_", selDVs[j]))
		lam2Se[j] = getSe(paste0("lam2_", selDVs[j]))
		tau1Se[j] = getSe(paste0("tau1_", selDVs[j]))
		if (is.finite(lam2Se[j]) && lam2Se[j] > 0) {
			lam2P[j] = 2 * stats::pnorm(-abs(lam2Vals[j] / lam2Se[j]))
		} else {
			lam2P[j] = NA_real_
		}

		muQ = nuVals[j] + lam1Vals[j] * z + lam2Vals[j] * (z^2 - 1)
		muBar = sum(w * muQ)
		varMu = sum(w * (muQ - muBar)^2)
		expPsi = sum(w * exp(logPsiVals[j] + tau1Vals[j] * z))
		sdImp = sqrt(max(varMu + expPsi, 1e-12))
		lam1Std[j] = lam1Vals[j] / sdImp
		lam2Std[j] = lam2Vals[j] / sdImp

		slopeLow = lam1Vals[j] + 2 * lam2Vals[j] * (-2)
		slopeMid = lam1Vals[j]
		slopeHigh = lam1Vals[j] + 2 * lam2Vals[j] * (2)
		psiLow = exp(logPsiVals[j] + tau1Vals[j] * (-2))
		psiMid = exp(logPsiVals[j])
		psiHigh = exp(logPsiVals[j] + tau1Vals[j] * (2))
		r2Low[j] = (slopeLow^2) / (slopeLow^2 + psiLow)
		r2Mid[j] = (slopeMid^2) / (slopeMid^2 + psiMid)
		r2High[j] = (slopeHigh^2) / (slopeHigh^2 + psiHigh)
	}

	sModel = summary(model)
	nEp = length(OpenMx::omxGetParameters(model))
	m2ll = as.numeric(model$output$Minus2LogLikelihood)
	aicVal = m2ll + 2 * nEp
	nObs = nrow(model$data$observed)
	bicVal = m2ll + log(max(nObs, 1L)) * nEp
	densityType = if (is.null(model$epsG)) "gaussian" else "shash"
	isFreeSkew = !is.null(model$epsG) && isTRUE(model$epsG$free[1L, 1L])
	isHetero = any(model$tau1$free)
	engineName = if (inherits(model$fitfunction, "MxFitFunctionNLCFA")) "nlcfa" else "mixture"

	fitRow = data.frame(
		Model    = model$name,
		Engine   = engineName,
		N        = nObs,
		Q        = length(z),
		Density  = if (identical(densityType, "shash") && !isFreeSkew) "shash(fixed=0)" else densityType,
		EP       = nEp,
		minus2LL = m2ll,
		AIC      = aicVal,
		BIC      = bicVal,
		Status   = model$output$status$code,
		stringsAsFactors = FALSE
	)
	umx_print(fitRow, digits = digits, caption = paste0("Model Fit Summary for '", model$name, "'"))

	if (isFreeSkew) {
		latRow = data.frame(
			epsG    = latMom$epsG,
			epsG_SE = latMom$epsG_SE,
			g_Skew  = latMom$skew,
			g_Kurt  = latMom$kurt,
			stringsAsFactors = FALSE
		)
		umx_print(latRow, digits = digits, caption = "Standardized SHASH Latent Factor (g) Distribution")
	}

	parTab = data.frame(
		Indicator = selDVs,
		nu        = nuVals,
		lam1      = lam1Vals,
		lam1_SE   = lam1Se,
		lam2      = lam2Vals,
		lam2_SE   = lam2Se,
		lam2_p    = lam2P,
		lam1_std  = lam1Std,
		lam2_std  = lam2Std,
		R2_gM2    = r2Low,
		R2_g0     = r2Mid,
		R2_gP2    = r2High,
		stringsAsFactors = FALSE
	)
	if (isHetero) {
		parTab$tau1 = tau1Vals
		parTab$tau1_SE = tau1Se
	}
	parDisp = parTab
	parDisp$lam2_p = umx_APA_pval(parDisp$lam2_p, min = 1 / 10^digits, digits = digits, addComparison = NA)
	umx_print(parDisp, digits = digits, caption = "Indicator Parameters and Implied g Variance Share (g = -2, 0, +2 SD)")

	# Reconstruct censoring diagnostics for either native bounds or DE dupMat
	if (inherits(model$fitfunction, "MxFitFunctionNLCFA")) {
		diagTab = xmu_nlcfa_diagnostics(
			model$data$observed,
			selDVs = selDVs,
			DEvars = character(0),
			lower = model$fitfunction@lower,
			upper = model$fitfunction@upper
		)
	} else {
		deBase = character(0)
		deSuffix = c("_cont", "_cens")
		if (!is.null(model$dupMat)) {
			rowCounts = rowSums(model$dupMat$values)
			deBase = selDVs[rowCounts > 1.5]
			if (length(deBase) > 0L) {
				firstBase = deBase[1L]
				pairCols = colnames(model$dupMat$values)[model$dupMat$values[firstBase, ] > 0.5]
				if (length(pairCols) == 2L) {
					deSuffix = c(
						sub(paste0("^", firstBase), "", pairCols[1L]),
						sub(paste0("^", firstBase), "", pairCols[2L])
					)
				}
			}
		}
		diagTab = xmu_nlcfa_diagnostics(model$data$observed, selDVs = selDVs, DEvars = deBase, doubleEntrySuffix = deSuffix)
	}

	if (isTRUE(showDiagnostics)) {
		umx_print(diagTab, digits = digits, caption = "Observed Indicator Distributional & Censoring Diagnostics")
		uncensCeiling = (diagTab$PctCens == 0) & is.finite(diagTab$PctMax) & (diagTab$PctMax >= 5)
		if (any(uncensCeiling)) {
			message("Note: uncensored indicator(s) with >= 5% at maximum score: ",
				paste(diagTab$Indicator[uncensCeiling], collapse = ", "),
				". Consider Tobit censoring via lower/upper bounds or umx_make_double_entry_data() and DEvars.")
		}
	}

	invisible(list(fit = fitRow, latent = latMom, parameters = parTab, diagnostics = diagTab, summary = sModel))
}

#' @export
umxSummary.MxModelNLCFA <- umxSummaryNLCFA

#' Plot ability-differentiation curves or latent factor density for umxNLCFA
#'
#' @description
#' Produces a `ggplot2` figure for a fitted [umxNLCFA()] model: either
#' model-implied \eqn{g} variance share (\eqn{R^2(g)}), local standardized
#' factor loadings across latent ability \eqn{g}, or the estimated `SHASH`
#' latent factor density compared with standard normal \eqn{N(0, 1)}.
#'
#' @aliases plot.MxModelNLCFA
#' @param x A fitted [umxNLCFA()] model (`MxModelNLCFA`).
#' @param what Plot type: `"R2"` (default; implied \eqn{g} variance share across \eqn{g}), `"loadings"` (local standardized \eqn{g} loadings), or `"density"` (estimated latent \eqn{g} density vs. \eqn{N(0, 1)}).
#' @param gLim Symmetric range of latent \eqn{g} in SD units for curve plots (default `2.5`).
#' @param n Number of grid points for smooth curves (default `121L`).
#' @param ... Ignored.
#' @return A `ggplot2` object (returned directly without calling `print()`).
#' @export
#' @family Plotting functions
#' @seealso [umxNLCFA()], [umxSummaryNLCFA()], [umxSLODR()]
umxPlotNLCFA <- function(x = NA, what = c("R2", "loadings", "density"), gLim = 2.5, n = 121L, ...) {
	umx_check_model(x, "MxModelNLCFA", beenRun = TRUE, callingFn = "umxPlotNLCFA")
	what = match.arg(what)
	model = x

	if (identical(what, "density")) {
		latMom = xmu_nlcfa_latent_moments(model)
		gNodes = latMom$nodes
		wNorm = latMom$weights
		# Convert quadrature point mass to approximate PDF height on grid spacing
		if (length(gNodes) >= 2L) {
			dg = numeric(length(gNodes))
			dg[1L] = gNodes[2L] - gNodes[1L]
			dg[length(gNodes)] = gNodes[length(gNodes)] - gNodes[length(gNodes) - 1L]
			if (length(gNodes) >= 3L) {
				for (k in 2L:(length(gNodes) - 1L)) {
					dg[k] = 0.5 * (gNodes[k + 1L] - gNodes[k - 1L])
				}
			}
			estPdf = wNorm / pmax(dg, 1e-8)
		} else {
			estPdf = wNorm
		}
		refPdf = stats::dnorm(gNodes)
		densDf = data.frame(
			gVal = c(gNodes, gNodes),
			yVal = c(estPdf, refPdf),
			curveType = c(rep("Estimated latent g", length(gNodes)), rep("Standard normal N(0,1)", length(gNodes))),
			stringsAsFactors = FALSE
		)
		p = ggplot2::ggplot(densDf, ggplot2::aes(x = gVal, y = yVal, linetype = curveType, color = curveType))
		p = p + ggplot2::geom_line(linewidth = 0.9)
		p = p + ggplot2::labs(
			x = "Latent g (SD units)",
			y = "Density",
			color = NULL,
			linetype = NULL,
			title = sprintf("%s: Latent g Density (skew = %+.3f)", model$name, latMom$skew)
		)
		p = p + ggplot2::theme_minimal()
		return(p)
	}

	selDVs = colnames(model$nu$values)
	nVar = length(selDVs)
	lam1Vals = as.numeric(model$lam1$values)
	lam2Vals = as.numeric(model$lam2$values)
	logPsiVals = as.numeric(model$logPsi$values)
	tau1Vals = as.numeric(model$tau1$values)
	gSeq = seq(-abs(gLim), abs(gLim), length.out = as.integer(n))
	nPts = length(gSeq)

	curveList = vector("list", nVar)
	valMat = matrix(0, nrow = nPts, ncol = nVar)
	for (j in seq_len(nVar)) {
		slopeG = lam1Vals[j] + 2 * lam2Vals[j] * gSeq
		psiG = exp(logPsiVals[j] + tau1Vals[j] * gSeq)
		r2G = (slopeG^2) / (slopeG^2 + psiG)
		yG = if (identical(what, "R2")) r2G else sign(slopeG) * sqrt(r2G)
		valMat[, j] = yG
		curveList[[j]] = data.frame(
			gVal = gSeq,
			yVal = yG,
			indicator = rep(selDVs[j], nPts),
			stringsAsFactors = FALSE
		)
	}
	plotDf = curveList[[1L]]
	if (nVar > 1L) {
		for (j in 2L:nVar) {
			plotDf = rbind(plotDf, curveList[[j]])
		}
	}
	meanDf = data.frame(gVal = gSeq, yVal = rowMeans(valMat), stringsAsFactors = FALSE)

	yLab = if (identical(what, "R2")) "Implied g Variance Share (R^2)" else "Local Standardized g Loading"
	p = ggplot2::ggplot(plotDf, ggplot2::aes(x = gVal, y = yVal, color = indicator))
	p = p + ggplot2::geom_line(linewidth = 0.7, alpha = 0.85)
	p = p + ggplot2::geom_line(data = meanDf, ggplot2::aes(x = gVal, y = yVal), color = "black", linewidth = 1.2, linetype = "dashed", inherit.aes = FALSE)
	p = p + ggplot2::geom_vline(xintercept = c(-2, 0, 2), linetype = "dotted", color = "grey60")
	p = p + ggplot2::labs(
		x = "Latent g (SD units; -2 = IQ 70, 0 = IQ 100, +2 = IQ 130)",
		y = yLab,
		color = "Indicator",
		title = paste0(model$name, ": ", if (identical(what, "R2")) "Ability Differentiation (R^2)" else "Local g Loadings")
	)
	if (identical(what, "R2")) {
		p = p + ggplot2::coord_cartesian(ylim = c(0, 1))
	}
	p = p + ggplot2::theme_minimal()
	return(p)
}

#' @export
plot.MxModelNLCFA <- umxPlotNLCFA

#' Four-model nested SLODR falsification battery (Gaussian vs. SHASH, with optional Tobit censoring)
#'
#' @description
#' `umxSLODR` runs the four strictly nested subject-level differentiation models
#' on a single shared quadrature grid (`Q` nodes, default `25L`) so every
#' pairwise likelihood-ratio test is exact:
#' 1. `linear_gauss`: Linear Gaussian \eqn{g} null (`freeLam2 = FALSE, freeSkewG = FALSE`).
#' 2. `nlcfa_gauss`: Standard Gaussian NLCFA (`freeLam2 = TRUE, freeSkewG = FALSE`).
#' 3. `linear_shash`: Skewed linear \eqn{g} (`freeLam2 = FALSE, freeSkewG = TRUE`).
#' 4. `nlcfa_shash`: Full `SHASH` NLCFA (`freeLam2 = TRUE, freeSkewG = TRUE`).
#'
#' Nested models are warm-started from their parent submodels, and `nlcfa_shash`
#' is evaluated from both the `linear_shash` and `nlcfa_gauss` warm starts
#' (retaining the lower `-2LL` converged solution) to guard against local minima.
#'
#' Comparing `nlcfa_gauss` against `linear_gauss` reproduces the standard SLODR
#' test; comparing `linear_shash` against `linear_gauss` tests latent \eqn{g}
#' skewness; and comparing `nlcfa_shash` against `linear_shash` tests whether
#' nonlinear differentiation persists once latent \eqn{g} skewness (and any
#' floor/ceiling censoring in `lower`/`upper` or `DEvars`) is modeled.
#'
#' @param selDVs Character vector of base indicator names (at least 3).
#' @param data A raw `data.frame` (or `umx_double_entry_data` from [umx_make_double_entry_data()]).
#' @param name Prefix for model names (default `"SLODR"`).
#' @param DEvars Optional character vector of double-entry censored base names (passed to [umxNLCFA()]).
#' @param doubleEntrySuffix Length-2 suffix vector (default `c("_cont", "_cens")`).
#' @param fixCensorThresholds One of `c("yes", "auto", "no")` (passed to [umxNLCFA()]).
#' @param censorCuts Optional named numeric vector of known censoring cuts.
#' @param lower Optional numeric vector of direct left (floor) censoring bounds (passed to [umxNLCFA()]).
#' @param upper Optional numeric vector of direct right (ceiling) censoring bounds (passed to [umxNLCFA()]).
#' @param covs Optional character vector of complete numeric covariates.
#' @param heteroscedastic Logical; allow log-linear residual heteroscedasticity `tau1` in all 4 models (default `FALSE`).
#' @param Q Integer number of shared quadrature nodes (default `25L`).
#' @param anchor Indicator index or name for positive loading sign identification (default `1L`).
#' @param engine Backend estimation engine passed to [umxNLCFA()]: `"auto"` (default), `"nlcfa"`, or `"mixture"`.
#' @param tryHard Passed to [umxNLCFA()] (default `"no"`).
#' @param optimizer Optional OpenMx optimizer name (restored on exit).
#' @param digits Decimal places for printed comparison table (default `3`).
#' @param verbose Logical; print model-building messages (default `FALSE`).
#' @return An S3 list of class `"umxSLODR"` with elements `name` (model label prefix), `models` (the 4 fitted `MxModelNLCFA` objects), `comparison` (fit and summary table), `tests` (the 3 decisive LRT rows), `diagnostics` (observed skew/kurtosis/ceiling table), and `digits` (default display precision).
#' @export
#' @family Core Model Building Functions
#' @seealso [umxNLCFA()], [umxSummaryNLCFA()], [umxPlotNLCFA()], [umx_make_double_entry_data()]
#' @examples
#' \dontrun{
#' set.seed(123)
#' n = 600
#' g = rnorm(n)
#' df = data.frame(
#' 	y1 = 0.7 * g + rnorm(n, 0, sqrt(0.51)),
#' 	y2 = 0.7 * g + rnorm(n, 0, sqrt(0.51)),
#' 	y3 = 0.7 * g + rnorm(n, 0, sqrt(0.51)),
#' 	y4 = 0.7 * g + rnorm(n, 0, sqrt(0.51))
#' )
#' res = umxSLODR(selDVs = c("y1", "y2", "y3", "y4"), data = df)
#' print(res)
#' plot(res)
#' }
umxSLODR <- function(selDVs, data, name = "SLODR",
	DEvars = NULL, doubleEntrySuffix = c("_cont", "_cens"),
	fixCensorThresholds = c("yes", "auto", "no"), censorCuts = NULL,
	lower = NULL, upper = NULL,
	covs = NULL, heteroscedastic = FALSE, Q = 25L, anchor = 1L,
	engine = c("auto", "nlcfa", "mixture"),
	tryHard = c("no", "yes", "ordinal", "search", "auto"),
	optimizer = NULL, digits = 3, verbose = FALSE) {

	fixCensorThresholds = match.arg(fixCensorThresholds)
	engine = match.arg(engine)
	tryHard = match.arg(tryHard)
	Q = as.integer(Q)

	oldOptimizer = NULL
	if (!is.null(optimizer)) {
		oldOptimizer = umx_set_optimizer(silent = TRUE)
		umx_set_optimizer(optimizer)
		on.exit(umx_set_optimizer(oldOptimizer, silent = TRUE), add = TRUE)
	}

	runSubmodel = function(m) {
		xmu_safe_run_summary(m, autoRun = TRUE, tryHard = tryHard, summary = FALSE, std = NULL, refModels = FALSE)
	}

	mLinGauss = umxNLCFA(
		name = paste0(name, "_LinGauss"), selDVs = selDVs, data = data,
		DEvars = DEvars, doubleEntrySuffix = doubleEntrySuffix,
		fixCensorThresholds = fixCensorThresholds, censorCuts = censorCuts,
		lower = lower, upper = upper,
		covs = covs, freeLam2 = FALSE, heteroscedastic = heteroscedastic,
		latentDensity = "shash", freeSkewG = FALSE, Q = Q, anchor = anchor,
		engine = engine, autoRun = FALSE, tryHard = tryHard, verbose = verbose
	)
	mLinGauss = runSubmodel(mLinGauss)

	mNlcfaGauss = umxNLCFA(
		name = paste0(name, "_NlcfaGauss"), selDVs = selDVs, data = data,
		DEvars = DEvars, doubleEntrySuffix = doubleEntrySuffix,
		fixCensorThresholds = fixCensorThresholds, censorCuts = censorCuts,
		lower = lower, upper = upper,
		covs = covs, freeLam2 = TRUE, heteroscedastic = heteroscedastic,
		latentDensity = "shash", freeSkewG = FALSE, Q = Q, anchor = anchor,
		engine = engine, autoRun = FALSE, tryHard = tryHard, verbose = verbose
	)
	mNlcfaGauss = xmu_nlcfa_copy_starts(mNlcfaGauss, mLinGauss, copyLam2 = FALSE, copyEpsG = FALSE)
	mNlcfaGauss = runSubmodel(mNlcfaGauss)

	mLinShash = umxNLCFA(
		name = paste0(name, "_LinShash"), selDVs = selDVs, data = data,
		DEvars = DEvars, doubleEntrySuffix = doubleEntrySuffix,
		fixCensorThresholds = fixCensorThresholds, censorCuts = censorCuts,
		lower = lower, upper = upper,
		covs = covs, freeLam2 = FALSE, heteroscedastic = heteroscedastic,
		latentDensity = "shash", freeSkewG = TRUE, Q = Q, anchor = anchor,
		engine = engine, autoRun = FALSE, tryHard = tryHard, verbose = verbose
	)
	mLinShash = xmu_nlcfa_copy_starts(mLinShash, mLinGauss, copyLam2 = FALSE, copyEpsG = FALSE)
	mLinShash = runSubmodel(mLinShash)

	mNlcfaShashBase = umxNLCFA(
		name = paste0(name, "_NlcfaShash"), selDVs = selDVs, data = data,
		DEvars = DEvars, doubleEntrySuffix = doubleEntrySuffix,
		fixCensorThresholds = fixCensorThresholds, censorCuts = censorCuts,
		lower = lower, upper = upper,
		covs = covs, freeLam2 = TRUE, heteroscedastic = heteroscedastic,
		latentDensity = "shash", freeSkewG = TRUE, Q = Q, anchor = anchor,
		engine = engine, autoRun = FALSE, tryHard = tryHard, verbose = verbose
	)
	mStartFromShash = xmu_nlcfa_copy_starts(mNlcfaShashBase, mLinShash, copyLam2 = FALSE, copyEpsG = TRUE)
	mCandA = runSubmodel(mStartFromShash)
	mStartFromNlcfa = xmu_nlcfa_copy_starts(mNlcfaShashBase, mNlcfaGauss, copyLam2 = TRUE, copyEpsG = FALSE)
	mCandB = runSubmodel(mStartFromNlcfa)
	mNlcfaShash = xmu_nlcfa_pick_better(mCandA, mCandB)

	modelList = list(
		linear_gauss = mLinGauss,
		nlcfa_gauss  = mNlcfaGauss,
		linear_shash = mLinShash,
		nlcfa_shash  = mNlcfaShash
	)
	modelLabels = c("Linear-Gauss", "NLCFA-Gauss", "Linear-SHASH", "NLCFA-SHASH")

	nMod = length(modelList)
	nObs = nrow(mLinGauss$data$observed)
	compTab = data.frame(
		Model       = modelLabels,
		EP          = integer(nMod),
		minus2LL    = numeric(nMod),
		AIC         = numeric(nMod),
		BIC         = numeric(nMod),
		mean_L2_std = numeric(nMod),
		R2_gM2      = numeric(nMod),
		R2_gP2      = numeric(nMod),
		g_Skew      = numeric(nMod),
		Status      = integer(nMod),
		stringsAsFactors = FALSE
	)

	for (i in seq_len(nMod)) {
		mi = modelList[[i]]
		ep = length(OpenMx::omxGetParameters(mi))
		ll = as.numeric(mi$output$Minus2LogLikelihood)
		lat = xmu_nlcfa_latent_moments(mi)
		w = lat$weights
		z = lat$nodes
		nuV = as.numeric(mi$nu$values)
		l1V = as.numeric(mi$lam1$values)
		l2V = as.numeric(mi$lam2$values)
		lpV = as.numeric(mi$logPsi$values)
		t1V = as.numeric(mi$tau1$values)
		nV = length(l1V)
		l2Std = numeric(nV)
		r2L = numeric(nV)
		r2H = numeric(nV)
		for (j in seq_len(nV)) {
			muQ = nuV[j] + l1V[j] * z + l2V[j] * (z^2 - 1)
			muBar = sum(w * muQ)
			sdImp = sqrt(max(sum(w * (muQ - muBar)^2) + sum(w * exp(lpV[j] + t1V[j] * z)), 1e-12))
			l2Std[j] = l2V[j] / sdImp
			sL = l1V[j] + 2 * l2V[j] * (-2)
			sH = l1V[j] + 2 * l2V[j] * (2)
			r2L[j] = (sL^2) / (sL^2 + exp(lpV[j] + t1V[j] * (-2)))
			r2H[j] = (sH^2) / (sH^2 + exp(lpV[j] + t1V[j] * (2)))
		}
		compTab$EP[i]          = as.integer(ep)
		compTab$minus2LL[i]    = ll
		compTab$AIC[i]         = ll + 2 * ep
		compTab$BIC[i]         = ll + log(max(nObs, 1L)) * ep
		compTab$mean_L2_std[i] = mean(l2Std)
		compTab$R2_gM2[i]      = mean(r2L)
		compTab$R2_gP2[i]      = mean(r2H)
		compTab$g_Skew[i]      = lat$skew
		compTab$Status[i]      = as.integer(mi$output$status$code)
	}

	makeLrtRow = function(label, mBase, mFull) {
		dLL = as.numeric(mBase$output$Minus2LogLikelihood) - as.numeric(mFull$output$Minus2LogLikelihood)
		dDf = length(OpenMx::omxGetParameters(mFull)) - length(OpenMx::omxGetParameters(mBase))
		pVal = if (dDf > 0L) stats::pchisq(max(0, dLL), df = dDf, lower.tail = FALSE) else NA_real_
		data.frame(Test = label, dMinus2LL = dLL, dDF = as.integer(dDf), p = pVal, stringsAsFactors = FALSE)
	}
	lrtTab = rbind(
		makeLrtRow("Standard SLODR (NLCFA-Gauss vs Linear-Gauss)", mLinGauss, mNlcfaGauss),
		makeLrtRow("Latent g Skewness (Linear-SHASH vs Linear-Gauss)", mLinGauss, mLinShash),
		makeLrtRow("SLODR Beyond Skew (NLCFA-SHASH vs Linear-SHASH)", mLinShash, mNlcfaShash)
	)

	if (inherits(mLinGauss$fitfunction, "MxFitFunctionNLCFA")) {
		diagTab = xmu_nlcfa_diagnostics(
			mLinGauss$data$observed,
			selDVs = colnames(mLinGauss$nu$values),
			DEvars = character(0),
			lower = mLinGauss$fitfunction@lower,
			upper = mLinGauss$fitfunction@upper
		)
	} else {
		deBase = character(0)
		if (!is.null(mLinGauss$dupMat)) {
			deBase = colnames(mLinGauss$nu$values)[rowSums(mLinGauss$dupMat$values) > 1.5]
		}
		diagTab = xmu_nlcfa_diagnostics(mLinGauss$data$observed, selDVs = colnames(mLinGauss$nu$values), DEvars = deBase, doubleEntrySuffix = doubleEntrySuffix)
	}

	res = list(
		name        = name,
		models      = modelList,
		comparison  = compTab,
		tests       = lrtTab,
		diagnostics = diagTab,
		digits      = digits
	)
	class(res) = "umxSLODR"
	print(res, digits = digits)
	invisible(res)
}

#' Print a umxSLODR four-model comparison object
#'
#' @param x A `umxSLODR` object returned by [umxSLODR()].
#' @param digits Decimal places (default `x$digits` or `3`).
#' @param ... Ignored.
#' @return Invisibly returns `x`.
#' @export
#' @method print umxSLODR
print.umxSLODR <- function(x, digits = NULL, ...) {
	if (is.null(digits)) {
		digits = if (!is.null(x$digits)) x$digits else 3
	}
	compCaption = if (!is.null(x$name) && length(x$name) == 1L && nzchar(x$name)) {
		paste0("Four-Model Nested SLODR Comparison: '", x$name, "'")
	} else {
		"Four-Model Nested SLODR Comparison (Shared Quadrature Grid)"
	}
	testsDisp = x$tests
	testsDisp$p = umx_APA_pval(testsDisp$p, min = 1 / 10^digits, digits = digits, addComparison = NA)
	umx_print(x$comparison, digits = digits, caption = compCaption)
	umx_print(testsDisp, digits = digits, caption = "Nested Likelihood-Ratio Tests")
	invisible(x)
}

#' Combine umxSLODR objects into a list
#'
#' @description
#' Prevents base [c()] from flattening the internal list slots of `"umxSLODR"` objects
#' so calls such as `umxCompare(m1, c(m2, m3))` work identically to `MxModel` comparisons.
#'
#' @param ... One or more `"umxSLODR"` objects (or lists of `"umxSLODR"` objects).
#' @return A plain `list` of `"umxSLODR"` objects.
#' @export
#' @method c umxSLODR
#' @family Model Summary and Comparison
#' @seealso [umxSLODR()], [umxCompare()], [umxSummary.umxSLODR()]
c.umxSLODR <- function(...) {
	args = list(...)
	out = list()
	collectInto = function(item) {
		if (is.null(item)) {
			return(invisible(NULL))
		}
		if (inherits(item, "umxSLODR")) {
			out[[length(out) + 1L]] <<- item
			return(invisible(NULL))
		}
		if (is.list(item)) {
			for (subItem in item) {
				collectInto(subItem)
			}
			return(invisible(NULL))
		}
		stop("All arguments to c() for umxSLODR objects must be umxSLODR objects (or lists of umxSLODR objects).")
	}
	for (arg in args) {
		collectInto(arg)
	}
	out
}

#' Build one canonical summary row for a umxSLODR object
#'
#' @description
#' Extracts the standardized quadratic loadings, implied \eqn{g} variance shares,
#' latent skewness, nested likelihood-ratio tests, and optimizer status from a
#' single `"umxSLODR"` object into a one-row `data.frame` for [umxCompare()] and
#' [umxSummary.umxSLODR()].
#'
#' @param x A `"umxSLODR"` object returned by [umxSLODR()].
#' @param digits Decimal places for APA-formatted *p*-values (default `3`).
#' @return A one-row `data.frame` with columns `Model`, `N`, `Gauss_L2`, `SHASH_L2`,
#' `R2_gM2`, `R2_gP2`, `g_Skew`, `d2LL_SLODR`, `p_SLODR`, `p_Skew`, and `Status`.
#' @keywords internal
#' @family xmu internal not for end user
#' @seealso [umxSLODR()], [umxCompare()], [umxSummary.umxSLODR()]
xmu_slodr_summary_row <- function(x, digits = 3) {
	if (!inherits(x, "umxSLODR")) {
		stop("x must be a 'umxSLODR' object returned by umxSLODR().")
	}
	modelName = NA_character_
	if (!is.null(x$name) && length(x$name) == 1L && !is.na(x$name) && nzchar(x$name)) {
		modelName = as.character(x$name)
	} else if (!is.null(x$models$linear_gauss$name) && nzchar(x$models$linear_gauss$name)) {
		modelName = sub("_LinGauss$", "", as.character(x$models$linear_gauss$name))
	} else {
		modelName = "SLODR"
	}

	nObs = NA_integer_
	if (!is.null(x$models$linear_gauss)) {
		sLin = summary(x$models$linear_gauss)
		if (!is.null(sLin$numObs) && length(sLin$numObs) == 1L && is.finite(sLin$numObs)) {
			nObs = as.integer(sLin$numObs)
		} else if (!is.null(x$models$linear_gauss$data$observed)) {
			nObs = as.integer(nrow(x$models$linear_gauss$data$observed))
		}
	}

	comp = x$comparison
	iGauss = which(comp$Model == "NLCFA-Gauss")
	iShash = which(comp$Model == "NLCFA-SHASH")
	gaussL2 = if (length(iGauss) == 1L) comp$mean_L2_std[iGauss] else NA_real_
	shashL2 = if (length(iShash) == 1L) comp$mean_L2_std[iShash] else NA_real_
	r2Low   = if (length(iShash) == 1L) comp$R2_gM2[iShash]      else NA_real_
	r2High  = if (length(iShash) == 1L) comp$R2_gP2[iShash]      else NA_real_
	gSkew   = if (length(iShash) == 1L) comp$g_Skew[iShash]      else NA_real_

	tests = x$tests
	iSlodr = which(tests$Test == "SLODR Beyond Skew (NLCFA-SHASH vs Linear-SHASH)")
	iSkew  = which(tests$Test == "Latent g Skewness (Linear-SHASH vs Linear-Gauss)")
	d2llSlodr = if (length(iSlodr) == 1L) tests$dMinus2LL[iSlodr] else NA_real_
	pSlodrRaw = if (length(iSlodr) == 1L) tests$p[iSlodr]         else NA_real_
	pSkewRaw  = if (length(iSkew)  == 1L) tests$p[iSkew]          else NA_real_
	pSlodr = umx_APA_pval(pSlodrRaw, min = 1 / 10^digits, digits = digits, addComparison = NA)
	pSkew  = umx_APA_pval(pSkewRaw,  min = 1 / 10^digits, digits = digits, addComparison = NA)

	statusVals = comp$Status[is.finite(comp$Status)]
	maxStatus = if (length(statusVals) > 0L) as.integer(max(statusVals)) else NA_integer_

	data.frame(
		Model      = modelName,
		N          = nObs,
		Gauss_L2   = gaussL2,
		SHASH_L2   = shashL2,
		R2_gM2     = r2Low,
		R2_gP2     = r2High,
		g_Skew     = gSkew,
		d2LL_SLODR = d2llSlodr,
		p_SLODR    = pSlodr,
		p_Skew     = pSkew,
		Status     = maxStatus,
		stringsAsFactors = FALSE
	)
}

#' Summarize one or more umxSLODR objects
#'
#' @description
#' Summarizes a single `"umxSLODR"` object (either its four-model nested comparison
#' and APA-formatted likelihood-ratio tests, or one specific submodel via `which`),
#' or stacks multiple `"umxSLODR"` objects into a publication comparison table via
#' [umxCompare()].
#'
#' @param model A `"umxSLODR"` object returned by [umxSLODR()].
#' @param ... Optional additional `"umxSLODR"` objects (or lists of `"umxSLODR"` objects)
#' to summarize side by side via [umxCompare()]. Also accepts `showNote = FALSE` when
#' called through [umxSummary()].
#' @param which Optional submodel name (`"nlcfa_shash"`, `"nlcfa_gauss"`, `"linear_shash"`,
#' or `"linear_gauss"`) to pass directly to [umxSummaryNLCFA()] when summarizing a single
#' `"umxSLODR"` object (default `NULL`).
#' @param digits Decimal places for display and APA *p*-values (default `model$digits` or `3`).
#' @param report Output format passed to [umx_print()] or [umxCompare()]: `"markdown"` (default) or `"html"`.
#' @param silent Logical; suppress printing when `TRUE` (default `FALSE`).
#' @param file Output HTML filename when `report = "html"` (default `"tmp.html"`).
#' @return For a single `"umxSLODR"` with `which = NULL`, invisibly returns `model`.
#' When `which` is specified, invisibly returns the list from [umxSummaryNLCFA()].
#' When additional `"umxSLODR"` objects are supplied via `...`, invisibly returns the
#' stacked comparison `data.frame` from [umxCompare()].
#' @export
#' @method umxSummary umxSLODR
#' @family Model Summary and Comparison
#' @seealso [umxSLODR()], [umxSummaryNLCFA()], [umxCompare()], [umxSummary()]
umxSummary.umxSLODR <- function(model, ..., which = NULL, digits = NULL, report = c("markdown", "html"), silent = FALSE, file = "tmp.html") {
	report = match.arg(report)
	if (is.null(digits)) {
		digits = if (!is.null(model$digits)) model$digits else 3
	}

	dots = list(...)
	if ("showNote" %in% names(dots)) {
		dots$showNote = NULL
	}
	extraModels = list()
	for (dItem in dots) {
		if (is.null(dItem)) next
		if (inherits(dItem, "umxSLODR")) {
			extraModels[[length(extraModels) + 1L]] = dItem
		} else if (is.list(dItem)) {
			for (subItem in dItem) {
				if (inherits(subItem, "umxSLODR")) {
					extraModels[[length(extraModels) + 1L]] = subItem
				} else {
					stop("All additional models passed to umxSummary.umxSLODR() must be umxSLODR objects.")
				}
			}
		} else {
			stop("All additional models passed to umxSummary.umxSLODR() must be umxSLODR objects.")
		}
	}

	if (length(extraModels) > 0L) {
		if (!is.null(which)) {
			stop("Cannot specify 'which' when summarizing multiple umxSLODR objects.")
		}
		return(umxCompare(base = model, comparison = extraModels, digits = digits, report = report, silent = silent, file = file))
	}

	if (!is.null(which)) {
		which = match.arg(which, c("nlcfa_shash", "nlcfa_gauss", "linear_shash", "linear_gauss"))
		return(umxSummaryNLCFA(model$models[[which]], digits = digits))
	}

	if (!isTRUE(silent)) {
		compCaption = if (!is.null(model$name) && length(model$name) == 1L && nzchar(model$name)) {
			paste0("Four-Model Nested SLODR Comparison: '", model$name, "'")
		} else {
			"Four-Model Nested SLODR Comparison (Shared Quadrature Grid)"
		}
		testsDisp = model$tests
		testsDisp$p = umx_APA_pval(testsDisp$p, min = 1 / 10^digits, digits = digits, addComparison = NA)
		umx_print(model$comparison, digits = digits, caption = compCaption, report = report, file = file)
		umx_print(testsDisp, digits = digits, caption = "Nested Likelihood-Ratio Tests", report = report, file = file)
	}
	invisible(model)
}

#' Plot a umxSLODR object
#'
#' @param x A `umxSLODR` object returned by [umxSLODR()].
#' @param model Which fitted model in `x$models` to plot: `"nlcfa_shash"` (default), `"nlcfa_gauss"`, `"linear_shash"`, or `"linear_gauss"`.
#' @param what Passed to [umxPlotNLCFA()]: `"R2"`, `"loadings"`, or `"density"`.
#' @param ... Additional arguments passed to [umxPlotNLCFA()].
#' @return A `ggplot2` object.
#' @export
#' @method plot umxSLODR
plot.umxSLODR <- function(x, model = c("nlcfa_shash", "nlcfa_gauss", "linear_shash", "linear_gauss"), what = c("R2", "loadings", "density"), ...) {
	model = match.arg(model)
	what = match.arg(what)
	umxPlotNLCFA(x$models[[model]], what = what, ...)
}
