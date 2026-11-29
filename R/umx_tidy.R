#' Tidy table of parameter estimates for an OpenMx model
#'
#' @description
#' Returns the free parameters of an [OpenMx::mxModel()] as a data.frame, one row
#' per parameter. Optionally returns standardized RAM paths with Wald CIs, and/or
#' cluster-robust (sandwich) standard errors.
#'
#' @details
#' With `std = FALSE` the table has `term`, `est`, `se`, `matrix`, `row`, and `col`.
#'
#' With `std = TRUE` estimates are standardized via [OpenMx::mxStandardizeRAMpaths()],
#' and the table has `term`, `std.est`, `std.se`, and `ci`, where `ci` is the
#' formatted Wald interval `estimate +/- z(1 - (1 - level)/2) * SE`. If
#' standardized SEs cannot be computed, a warning is given and SEs are omitted.
#'
#' When `cluster` names a column of the raw data, standard errors are replaced
#' by a cluster-robust sandwich (CR0 bread from [vcov()], meat from cluster sums of
#' row gradients via [OpenMx::imxRowGradients()]; with `small = TRUE` the meat
#' gets a CR1 `G/(G - 1)` correction, where G is the number of clusters). The
#' robust covariance is also passed to [OpenMx::mxStandardizeRAMpaths()] when `std = TRUE`.
#'
#' @param x An [OpenMx::mxModel()] that has been run.
#' @param std Whether to return standardized estimates with CIs (default FALSE).
#' @param digits Decimals for the formatted `ci` string (default 2).
#' @param level Confidence level for CIs (default .95).
#' @param cluster Optional name of a data column identifying clusters (e.g. family ID) for robust SEs.
#' @param small Whether to apply the CR1 small-sample correction to cluster-robust SEs (default TRUE).
#' @param ... Ignored.
#' @return A data.frame of parameter estimates.
#' @export
#' @family Reporting functions
#' @seealso - [umxFitIndices()], [umxSummary()], [umxCI()], [OpenMx::mxStandardizeRAMpaths()]
#' @examples
#' \dontrun{
#' data(demoOneFactor)
#' manifests = names(demoOneFactor)
#' m1 = umxRAM("One Factor", data = demoOneFactor, type = "cov",
#' 	umxPath("G", to = manifests),
#' 	umxPath(var = manifests),
#' 	umxPath(var = "G", fixedAt = 1)
#' )
#' umx_tidy(m1)
#' umx_tidy(m1, std = TRUE)
#' }
umx_tidy <- function(x, std = FALSE, digits = 2, level = 0.95, cluster = NULL, small = TRUE, ...) {
	if(!umx_is_MxModel(x)) stop("umx_tidy needs an MxModel. You gave me a ", class(x)[1])
	if(!is.logical(std) || length(std) != 1L) stop("`std` must be TRUE or FALSE")

	# Cluster-robust covariance if requested
	Vcr = NULL
	if(!is.null(cluster)) {
		obs = x@data@observed
		if(!(cluster %in% colnames(obs))) stop(sprintf("Cluster '%s' not found.", cluster))

		# Ensure vcov exists
		if(is.null(tryCatch(vcov(x), error = function(e) NULL))) {
			x = mxModel(x, mxComputeSequence(list(
				mxComputeNumericDeriv(checkGradient = FALSE, hessian = TRUE),
				mxComputeStandardError()
			)))
			x = mxRun(x, silent = TRUE)
		}

		# Free-parameter names in the model (canonical order)
		pnames = names(omxGetParameters(x))

		# Row gradients (may have no colnames: then they are in free-parameter order)
		G = imxRowGradients(x, robustSE = TRUE)
		stopifnot(nrow(G) == nrow(obs))
		if(is.null(colnames(G))) {
			colnames(G) = pnames
		} else {
			G = G[, pnames, drop = FALSE]
		}
		p = ncol(G)

		# Bread: naive covariance in the same order
		B = vcov(x)
		if(!is.null(rownames(B)) && !is.null(colnames(B))) {
			B = B[pnames, pnames, drop = FALSE]
		}
		stopifnot(nrow(B) == p, ncol(B) == p)

		# Meat: cluster sums of row gradients (on -2 log L scale, hence * 0.25)
		S_by_cluster = rowsum(G, obs[[cluster]])
		Gc = nrow(S_by_cluster)
		M  = 0.25 * crossprod(S_by_cluster)
		# CR1 small-sample correction (cluster count)
		if(small && Gc > 1) M = M * (Gc / (Gc - 1))

		Vcr = B %*% M %*% B
		dimnames(Vcr) = list(pnames, pnames)
	}

	# ---------- Unstandardized ----------
	if(!isTRUE(std)) {
		pars = summary(x)$parameters
		out = data.frame(term = pars$name, est = pars$Estimate, se = pars$Std.Error,
			matrix = pars$matrix, row = pars$row, col = pars$col, stringsAsFactors = FALSE)
		if(!is.null(Vcr)) {
			se_cr = sqrt(diag(Vcr))[out$term]
			out$se = ifelse(!is.na(se_cr), se_cr, out$se)
		}
		rownames(out) = NULL
		return(out)
	}

	# ---------- Standardized ----------
	empty = data.frame(term = character(), std.est = numeric(), std.se = numeric(), ci = character())
	std_raw = tryCatch({
		if(!is.null(Vcr)) {
			mxStandardizeRAMpaths(x, SE = TRUE, cov = Vcr)
		} else {
			mxStandardizeRAMpaths(x, SE = TRUE)
		}
	}, error = function(e) NULL)

	if(is.null(std_raw) || (is.data.frame(std_raw) && !nrow(std_raw))) {
		warning("mxStandardizeRAMpaths(SE=TRUE) failed; falling back to SE=FALSE.")
		std_raw = tryCatch(mxStandardizeRAMpaths(x, SE = FALSE), error = function(e) NULL)
		if(is.null(std_raw)) return(empty)
	}

	# Multigroup models return a list of data.frames: stack them
	std_df = if(is.data.frame(std_raw)) {
		std_raw
	} else if(is.list(std_raw)) {
		do.call(rbind, lapply(std_raw, function(d) d[, intersect(c("label", "row", "col", "Std.Value", "Std.SE"), names(d)), drop = FALSE]))
	} else {
		NULL
	}
	if(is.null(std_df) || !nrow(std_df)) return(empty)

	z_mult  = stats::qnorm(1 - (1 - level)/2)
	std.est = suppressWarnings(as.numeric(std_df$Std.Value))
	std.se  = if(is.null(std_df$Std.SE)) rep(NA_real_, nrow(std_df)) else suppressWarnings(as.numeric(std_df$Std.SE))
	label   = as.character(std_df$label)
	term    = ifelse(!is.na(label) & nzchar(label), label, paste0(std_df$row, "__", std_df$col))
	fmt     = function(v) formatC(round(v, digits), format = "f", digits = digits)
	ci      = ifelse(is.finite(std.se),
		paste0(fmt(std.est), " [", fmt(std.est - z_mult * std.se), ", ", fmt(std.est + z_mult * std.se), "]"),
		NA_character_)

	out = data.frame(term = term, std.est = std.est, std.se = std.se, ci = ci, stringsAsFactors = FALSE)
	out = out[order(out$term), , drop = FALSE]
	rownames(out) = NULL
	out
}
