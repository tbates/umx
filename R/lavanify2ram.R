# Any goal of which you are capable of each tiny step, you can attain.

xmu_lav_add_regression <- function(spec, Amat, op, m1, m2) {
	if (op == "=~") {  # e.g. "L =~ m1" is like "L -> m1"
	  p1 = m2; p2 = m1
	} else {
	  # assume m1 to m2
	  p1 = m1; p2 = m2
	}
	if (Amat$free[m2, m1]) {
		label = Amat$labels[m2, m1]
		hasLabel = !is.na(label)
		is_default = hasLabel && (label == paste0(m1, "_to_", m2))
		is_autogen = hasLabel && (grepl("^p[0-9]+_$", label) || grepl("^_p[0-9]+_$", label))
		if (hasLabel && !is_default && !is_autogen) {
			spec = c(spec, paste(p2, op, label, "*", p1))
		} else {
			spec = c(spec, paste(p2, op, p1))
		}
	} else if (Amat$values[m2,m1] != 0) {
		spec = c(spec, paste(p2, op, Amat$values[m2,m1], "*", p1))
	}
	spec  
}

# Collect one row per modeled A/S/M path from a single RAM model.
# Algebras and constraints have no rows.
xmu_ram_path_rows <- function(model, group) {
	ex = model$expectation
	Fmat = model[[ex$F]]
	Amat = model[[ex$A]]
	Smat = model[[ex$S]]
	Mmat = NULL
	if (!is.na(ex$M)) {
		Mmat = model[[ex$M]]
	}
	fdn = dimnames(Fmat)
	manifests = fdn[[1]]
	latents = setdiff(fdn[[2]], fdn[[1]])
	pars = fdn[[2]]
	lhs = character(0)
	op = character(0)
	rhs = character(0)
	freeFlag = logical(0)
	ustart = numeric(0)
	plab = character(0)
	rawlab = character(0)
	addRow = function(l, o, r, f, u, lab, raw) {
		lhs <<- c(lhs, l)
		op <<- c(op, o)
		rhs <<- c(rhs, r)
		freeFlag <<- c(freeFlag, f)
		ustart <<- c(ustart, u)
		plab <<- c(plab, lab)
		rawlab <<- c(rawlab, raw)
	}
	isExplicitLabel = function(lab, defaultLab) {
		if (is.na(lab)) {
			return(FALSE)
		}
		if (grepl("^_?p[0-9]+_$", lab)) {
			return(FALSE)
		}
		if (!is.na(defaultLab) && lab == defaultLab) {
			return(FALSE)
		}
		return(TRUE)
	}
	labelOrEmpty = function(lab, defaultLab) {
		if (isExplicitLabel(lab, defaultLab)) {
			return(lab)
		}
		return("")
	}
	# Loadings: latent IV -> manifest DV (lavaan form is factor =~ indicator)
	for (dv in manifests) {
		for (iv in latents) {
			if (!Amat$free[dv, iv] && Amat$values[dv, iv] == 0) next
			addRow(iv, "=~", dv, Amat$free[dv, iv], Amat$values[dv, iv],
				labelOrEmpty(Amat$labels[dv, iv], paste0(iv, "_to_", dv)), Amat$labels[dv, iv])
		}
	}
	# Regressions: every other modeled A path
	for (dv in pars) {
		for (iv in pars) {
			if (dv == iv) next
			if (iv %in% latents && dv %in% manifests) next # loadings done above
			if (!Amat$free[dv, iv] && Amat$values[dv, iv] == 0) next
			addRow(dv, "~", iv, Amat$free[dv, iv], Amat$values[dv, iv],
				labelOrEmpty(Amat$labels[dv, iv], paste0(iv, "_to_", dv)), Amat$labels[dv, iv])
		}
	}
	# Intercepts
	if (!is.null(Mmat)) {
		mcols = colnames(Mmat)
		mcols = mcols[!is.na(mcols)]
		for (m1 in mcols) {
			if (!Mmat$free[1, m1] && Mmat$values[1, m1] == 0) next
			addRow(m1, "~1", "", Mmat$free[1, m1], Mmat$values[1, m1],
				labelOrEmpty(Mmat$labels[1, m1], NA), Mmat$labels[1, m1])
		}
	}
	# Covariances, then variances
	if (length(pars) >= 2) {
		for (m1x in 2:length(pars)) {
			for (m2x in 1:(m1x-1)) {
				m1 = pars[m1x]
				m2 = pars[m2x]
				if (!Smat$free[m2, m1] && Smat$values[m2, m1] == 0) next
				addRow(m2, "~~", m1, Smat$free[m2, m1], Smat$values[m2, m1],
					labelOrEmpty(Smat$labels[m2, m1], paste0(sort(c(m1, m2)), collapse = "_with_")), Smat$labels[m2, m1])
			}
		}
	}
	for (v1 in pars) {
		if (!Smat$free[v1, v1] && Smat$values[v1, v1] == 0) next
		addRow(v1, "~~", v1, Smat$free[v1, v1], Smat$values[v1, v1],
			labelOrEmpty(Smat$labels[v1, v1], paste0(sort(c(v1, v1)), collapse = "_with_")), Smat$labels[v1, v1])
	}
	return(list(lhs = lhs, op = op, rhs = rhs, freeFlag = freeFlag,
		ustart = ustart, plab = plab, rawlab = rawlab, group = rep(group, length(lhs))))
}

# Assemble row lists from one group (single model) or several (multigroup)
# into a parameter table. Free ids share one namespace: the same explicit
# label gets the same id even across groups, mirroring lavaan.
xmu_assemble_par_table <- function(rowList) {
	lhs = character(0)
	op = character(0)
	rhs = character(0)
	freeFlag = logical(0)
	ustart = numeric(0)
	plab = character(0)
	rawlab = character(0)
	grp = integer(0)
	for (r in rowList) {
		lhs = c(lhs, r$lhs)
		op = c(op, r$op)
		rhs = c(rhs, r$rhs)
		freeFlag = c(freeFlag, r$freeFlag)
		ustart = c(ustart, r$ustart)
		plab = c(plab, r$plab)
		rawlab = c(rawlab, r$rawlab)
		grp = c(grp, r$group)
	}
	n = length(lhs)
	freeId = integer(n)
	nextId = 1L
	idByLabel = list()
	for (i in seq_len(n)) {
		if (!freeFlag[i]) {
			freeId[i] = 0L
		} else if (!is.na(rawlab[i]) && rawlab[i] != "") {
			# OpenMx truth: identical labels are one parameter, even across
			# groups (defaults/autogen included); only NA/"" stay distinct.
			if (is.null(idByLabel[[rawlab[i]]])) {
				idByLabel[[rawlab[i]]] = nextId
				nextId = nextId + 1L
			}
			freeId[i] = idByLabel[[rawlab[i]]]
		} else {
			freeId[i] = nextId
			nextId = nextId + 1L
		}
	}
	data.frame(id = seq_len(n), lhs = lhs, op = op, rhs = rhs, group = grp,
		free = freeId, ustart = ustart, exo = rep(0L, n), label = plab,
		stringsAsFactors = FALSE)
}

# Parameter table for one RAM model.
xmu_ram_par_table <- function(model) {
	xmu_assemble_par_table(list(xmu_ram_path_rows(model, 1L)))
}

# Parameter table for a multigroup RAM model (one row set per group).
xmu_mg_par_table <- function(model) {
	groupNames = model$fitfunction$groups
	if (length(groupNames) < 1) {
		stop("Polite note: multigroup model has no groups to export.")
	}
	rowList = list()
	for (g in seq_along(groupNames)) {
		sub = model[[groupNames[g]]]
		if (is.null(sub)) {
			stop("Polite note: group '", groupNames[g], "' has no submodel in this multigroup model.")
		}
		if (is.null(sub$expectation) || !is(sub$expectation, "MxExpectationRAM")) {
			stop("Polite note: group '", groupNames[g], "' is not a RAM model; multigroup export needs RAM in every group.")
		}
		rowList[[length(rowList) + 1]] = xmu_ram_path_rows(sub, g)
	}
	xmu_assemble_par_table(rowList)
}

#' Convert a RAM model to lavaan syntax or a parameter table
#'
#' @description
#' Takes an OpenMx RAM model and returns either the corresponding lavaan
#' syntax string (`result = "lavaan"`) or a lavaan-style parameter table
#' (`result = "parTable"`), per OpenMx issue #177
#' (<https://github.com/OpenMx/OpenMx/issues/177>).
#'
#' Limits in this version: lavaan-string output is single-group only;
#' thresholds, ordinal variables, and definition variables are not
#' exported; algebras and constraints appear in lavaan-string output but
#' have no rows in parTable output. Fixed-zero covariances are omitted
#' throughout; note lavaan freely estimates exogenous covariances by
#' default where umx fixes them at zero, so re-fits from exported
#' output can differ there.
#'
#' @param model an OpenMx RAM model, or, for `result = "parTable"`, a multigroup model (`MxFitFunctionMultigroup` over RAM submodels, e.g. from `umxSuperModel()` or `umxTwinMaker()`)
#' @param result What to return: "lavaan" (default) for a lavaan syntax
#'   string, or "parTable" for a parameter data.frame with columns
#'   `id`, `lhs`, `op`, `rhs`, `group`, `free`, `ustart`, `exo`, `label`.
#'   `free` holds sequential parameter ids (0 = fixed, shared id per
#'   shared label); `ustart` holds model start values (lavaan leaves these
#'   `NA` where unspecified, but umx models always have starts); `exo` is
#'   0 (RAM models have no fixed-xogenous concept, matching
#'   `lavaan::lavaanify()` output).
#' @return A lavaan syntax string (e.g. "A~~B"), or, for
#'   `result = "parTable"`, a data.frame with one row per modeled path.
#' @export
#' @family Miscellaneous Utility Functions
#' @seealso - [umxLav2RAM()], [umxRAM()], [lavaan::lavaanify()]
#' @examples
#' m = umxLav2RAM("y ~ x", autoRun = FALSE, printTab = FALSE, lavaanMode = "lavaan")
#' umxRAM2Lav(m, result = "parTable")
#' m2 = mxRename(m, "m2")
#' mg = mxModel("mg", m, m2, mxFitFunctionMultigroup(c(m$name, m2$name)))
#' umxRAM2Lav(mg, result = "parTable")
#' \dontrun{
#' umxRAM2Lav(umxLav2RAM("x ~ y", autoRun = FALSE, printTab = FALSE, lavaanMode = "lavaan"))
#' }
umxRAM2Lav <- function(model, result = c("lavaan", "parTable")) {
	result = match.arg(result)
	if (!is.null(model$fitfunction) && is(model$fitfunction, "MxFitFunctionMultigroup")) {
		if (result == "parTable") {
			return(xmu_mg_par_table(model))
		}
		stop("Polite note: multigroup models need result = 'parTable' in this version (lavaan strings support single-group RAM only).")
	}
	# umx_is_RAM()
	ex = model$expectation
	if (!is(ex, "MxExpectationRAM")) {
		stop("Model was not a RAM model (expectation not type 'MxExpectationRAM'). Instead it was a: ", omxQuotes(class(ex)))
	}
	if (result == "parTable") {
		return(xmu_ram_par_table(model))
	}
	Fmat = model[[ex$F]]
	Amat = model[[ex$A]]
	Smat = model[[ex$S]]
	Mmat = NULL
	if (!is.na(ex$M)){
	  Mmat = model[[ex$M]]
	}

	fdn       = dimnames(Fmat)
	manifests = fdn[[1]]
	latents   = setdiff(fdn[[2]], fdn[[1]])
	pars      = fdn[[2]]
	spec      = c()
	for (l1 in latents){
		# Find the fixed-to-1 indicator, if any, to write it first.
		# This ensures lavaan's auto.fix.first matches the original model's fixed indicator.
		fixedIndicator = NULL
		otherIndicators = c()
		for (m1 in manifests){
			hasPath = Amat$free[m1, l1] || (Amat$values[m1, l1] != 0)
			if (hasPath) {
				isFixedToOne = (!Amat$free[m1, l1]) && (Amat$values[m1, l1] == 1)
				if (isFixedToOne && is.null(fixedIndicator)) {
					fixedIndicator = m1
				} else {
					otherIndicators = c(otherIndicators, m1)
				}
			}
		}
		
		allIndicators = c(fixedIndicator, otherIndicators)
		for (m1 in allIndicators){
			spec = xmu_lav_add_regression(spec, Amat, "=~", l1, m1)
		}
	}
	for (m1 in manifests) {
		for (m2 in pars) {
			if (m1 == m2) next
				spec = xmu_lav_add_regression(spec, Amat, "~", m1, m2)
		}
	}
	for (m1 in latents) {
		for (m2 in latents) {
			if (m1 == m2) next
			spec = xmu_lav_add_regression(spec, Amat, "~", m1, m2)
		}
	}
	if (!is.null(Mmat)) {
		meanCols = colnames(Mmat)
		meanCols = meanCols[!is.na(meanCols)]
		for (m1 in meanCols) {
			if (!Mmat$free[1, m1] && Mmat$values[1, m1] == 0) next
			lab = Mmat$labels[1, m1]
			emitLab = ""
			if (!is.na(lab) && !grepl("^_?p[0-9]+_$", lab)) {
				emitLab = lab
			}
			if (Mmat$free[1, m1]) {
				if (emitLab != "") {
					spec = c(spec, paste(m1, "~", paste0(emitLab, "*1")))
				} else {
					spec = c(spec, paste(m1, "~", 1))
				}
			} else {
				spec = c(spec, paste(m1, "~", paste0(Mmat$values[1, m1], "*1")))
			}
		}
	}
	if (length(pars) >= 2) {
		for (m1x in 2:length(pars)) {
			for (m2x in 1:(m1x-1)) {
				m1 = pars[m1x]
				m2 = pars[m2x]
				if (!Smat$free[m2, m1] && Smat$values[m2, m1] == 0) next
				lab = Smat$labels[m2, m1]
				emitLab = ""
				defaultLab = paste0(sort(c(m1, m2)), collapse = "_with_")
				if (!is.na(lab) && !grepl("^_?p[0-9]+_$", lab) && lab != defaultLab) {
					emitLab = lab
				}
				if (Smat$free[m2, m1]) {
					if (emitLab != "") {
						spec = c(spec, paste(m2, "~~", paste0(emitLab, "*", m1)))
					} else {
						spec = c(spec, paste(m2, "~~", m1))
					}
				} else {
					spec = c(spec, paste(m2, "~~", paste0(Smat$values[m2, m1], "*", m1)))
				}
			}
		}
	}
	for (a1 in names(model$algebras)) {
		spec = c(spec, paste(a1, ":=", deparse(model[[a1]]$formula)))
	}
	for (c1 in names(model$constraints)) {
		spec = c(spec, deparse(model[[c1]]$formula))
	}
	for (v1 in pars) {
		if (!Smat$free[v1, v1] && Smat$values[v1, v1] == 0) next
		lab = Smat$labels[v1, v1]
		emitLab = ""
		defaultLab = paste0(sort(c(v1, v1)), collapse = "_with_")
		if (!is.na(lab) && !grepl("^_?p[0-9]+_$", lab) && lab != defaultLab) {
			emitLab = lab
		}
		if (Smat$free[v1, v1]) {
			if (emitLab != "") {
				spec = c(spec, paste(v1, "~~", paste0(emitLab, "*", v1)))
			} else {
				spec = c(spec, paste(v1, "~~", v1))
			}
		} else {
			spec = c(spec, paste(v1, "~~", paste0(Smat$values[v1, v1], "*", v1)))
		}
	}
	paste0(spec, collapse = "\n")
}

#' Convert lavaan string to a umxRAM model
#'
#' @description
#' Takes a lavaan syntax string and creates the matching one or more [umxRAM()] models.
#' 
#' If data are provided, a [umxRAM()] model is returned. 
#' 
#' If more than one group is found, a [umxSuperModel()] is returned.
#' 
#' This function is at the alpha quality stage, and **should be expected to have bugs**.
#' Several features are not yet supported. Let me know if you would like them.
#'
#' @details
#'
#' Uses the defaults of `lavaan::sem`
#' 
#' * int.ov.free     = TRUE
#' * int.lv.free     = FALSE
#' * auto.fix.first  = TRUE (unless std.lv = TRUE)
#' * auto.fix.single = TRUE
#' * auto.var        = TRUE
#' * auto.cov.lv.x   = TRUE
#' * auto.th         = TRUE
#' * auto.delta      = TRUE
#' * auto.cov.y      = TRUE
#' * fixed.x         = FALSE (not standard in `lavaan::sem`, but needed for RAM)
#'
#' Lavaan is well documented. For quick reference, some common symbols in lavaan strings are:
#'
#'
#' \tabular{rllll}{
#'	\tab lav     \tab Mplus   \tab sem   \tab Action                          	                      \cr
#'	\tab  A =~ B \tab A by B  \tab       \tab A (Latent) is measured by B	                          \cr
#'	\tab  A ~  B \tab A on B  \tab A<- B \tab A "is regressed on" (<- ) B   	                      \cr
#'	\tab  A ~~ B \tab A with B\tab A<->B \tab A covaries with B	                                      \cr
#'	\tab  A ~  1 \tab \[A\]    \tab       \tab A has mean	                                          \cr
#'	\tab  A := B \tab         \tab       \tab A is defined by B (see [OpenMx::mxAlgebra()])	          \cr
#'	\tab  A == B \tab         \tab       \tab A is constrained == to B (see [OpenMx::mxConstraint()] )
#' }
#'
#'
#' \tabular{rlll}{
#'   \tab `=~`   \tab lhs (Latent) is manifested by rhs                   \cr
#'   \tab `~`    \tab lhs "is regressed on" (<- ) rhs                     \cr
#'   \tab `~~`   \tab lhs covaries with rhs                               \cr
#'   \tab `~ 1`  \tab lhs has mean                                        \cr
#'   \tab `:=`   \tab lhs is defined by rhs (see [OpenMx::mxAlgebra()])   \cr
#'   \tab `==`   \tab lhs is constrained == to rhs (see [OpenMx::mxConstraint()] )
#' }
#'
#' **Naming of multiple groups**
#' 
#' When multiple groups are found the groups are named `name_grouplevel`
#' White space is replaced with "_" and illegal characters are replaced with "x"
#' 
#' *note*: Options for  group.equal. In future, we might implement (but have not as yet):
#' 1. c("loadings"
#' 1. "intercepts"
#' 1. "means"
#' 1. "regressions"
#' 1. "residuals"
#' 1. "covariances"
#' 
#' @param model A lavaan syntax string, e.g. "A~~B"
#' @param data Data to add to model (defaults to auto, which is just sketch mode). NOTE: single-group models get no automatic means; with raw data, include intercepts (e.g. `y ~ 1`) or fitting will fail for lack of a means model.
#' @param lavaanMode Auto-magical path settings for cfa/sem (default) or no-defaults ("lavaan")
#' @param std.lv = FALSE Whether to set var of latents to 1 (default FALSE). nb. Toggles fix first.
#' @param group = Column to use for multi-group (default = NULL)
#' @param group.equal = what to equate across groups. Default (NULL) means no equates. NOTE: cross-group equality is not enforced yet (warns); groups fit configural.
#' @param std Whether to print estimates. Defaults to FALSE ("raw"), TRUE = "std", for no parameter table use NULL.
#' @param comparison Compare the new model to the old (if updating an existing model: default = TRUE)
#' @param type One of "Auto", "FIML", "cov", "cor", "WLS", "DWLS", "ULS"
#' @param suffix String to append to each label (useful if model will be used in a multi-group model)
#' @param optimizer optionally set the optimizer (default NULL does nothing)
#' @param allContinuousMethod "cumulants" or "marginals". Used in all-continuous WLS data to determine if a means model needed.
#' @param name Model name (can also add name in # commented first line)
#' @param tryHard Default ('no') uses normal mxRun. "yes" uses mxTryHard. Other options: "ordinal", "search", "auto" (picks to suit the model)
#' @param autoRun Whether to run the model (default), or just to create it and return without running.
#' @param verbose Whether to tell the user what latents and manifests were created etc. (Default = FALSE)
#' @param printTab = TRUE (more for debugging)
#' @return - list of [umxPath()]s
#' @export
#' @family Miscellaneous Utility Functions
#' @seealso [umxRAM2Lav()], [umxRAM()]
#' @examples
#' \dontrun{
#' 
#' # auto-data, print table, return umxRAM model
#' m1 = umxLav2RAM("y ~ x", printTab= TRUE)
#' 
#' lav = "y ~ x1 + 2.4*x2 + x3"
#' tmp = umxLav2RAM(lav, data = "auto", printTab= FALSE)
#'
#' # Add labels to parameters, e.g. "x3_loading" as a loading for x3->x1
#' tmp = umxLav2RAM("x1 ~ x3_loading*x3")
#' umx_print(tmp$A$labels)
#' # |   |x1       |x3         |
#' # |:--|:--------|:----------|
#' # |x1 |x1_to_x1 |x3_loading |
#' # |x3 |x1_to_x3 |x3_to_x3   |
#'
#' # Fix values, e.g. x2 -> y fixed at 2.4
#' tmp = umxLav2RAM("y ~ x1 + 2.4*x2; s =~ 0*y11 + 1*y12 + 2*y13 + 3*y14")
#' 
#' tmp = umxLav2RAM("L =~ X1 + X2; L ~ Y")
#' plot(tmp, min=c("L", "Y"))
#'
#' # Factor model showing auto-addition of correlations among exogenous latents
#' # and auto-residuals on manifests
#' data("HS.ability.data", package = "OpenMx")
#'
#' cov(HS.ability.data[, c("visual"  , "cubes"   , "flags")])
#' cov(HS.ability.data[, c("paragrap", "sentence", "wordm")])
#' cov(HS.ability.data[, c("addition", "counting", "straight")])
#'
#' HS = "spatial =~ visual   + cubes    + flags
#'       verbal  =~ paragrap + sentence + wordm
#'       speed   =~ addition + counting + straight"
#'
#' m1 = umxRAM(HS, data = umx_scale(HS.ability.data))
#'
#' # Multiple groups
#' m1 = umxRAM(HS, data = umx_scale(HS.ability.data), group = "school")
#'
#' # More examples
#'
#' lav = " # Moderated mediation
#' gnt ~ a*cb
#' INT ~ b1*gnt + b2*cn + b3*cngn + c*cb
#' 
#' indirect := a*b1
#' direct := c
#' 
#' ab3 := a * b3
#' loCN := a * b1 + ab3 * -0.5
#' hiCN := a * b1 + ab3 * 0.5
#' "
#' tmp = umxRAM(lav)
#' # plot showing ability to influence layout with max min same groupings
#' plot(tmp, max = c("cb", "cn", "cngn"), same = "gnt", min= "INT")
#' 
#' # Algebra: e.g. b1^2
#' m1 = umxRAM("x1~b1*x2; B1_sq := b1^2", data = demoOneFactor)
#' m1$B1_sq$result # = 0.47
#'
#' # Model with constraints and labeled parameters
#' lav = "
#'	y ~ b1*x1 + b2*x2 + b3*x3
#'	# constraints
#'	b1 == (b2 + b3)^2
#'	b1 > exp(b2 + b3)"
#'
#' tmp = umxLav2RAM(lav)
#'
#' namedModel = " 	# my name
#' 	y ~x"
#' m1 = umxRAM(namedModel) 
#'
#' # Formative factor
#' # lavaanify("f5 <~ z1 + z2 + z3 + z4")
#' }
#'
umxLav2RAM <- function(model = NA, data = "auto", group = NULL, group.equal= NULL, name = NA, 
	lavaanMode = c("sem", "lavaan"), std.lv = FALSE, suffix = "", comparison = TRUE, 
	type = c("Auto", "FIML", "cov", "cor", "WLS", "DWLS", "ULS"), 
	allContinuousMethod = c("cumulants", "marginals"), 
	autoRun = getOption("umx_auto_run"), tryHard = c("no", "yes", "ordinal", "search", "auto"), 
	verbose = FALSE, optimizer = NULL, std = FALSE, printTab = TRUE){

	# TODO: make groups independent
	# TODO: support group.equal Equality constraints across multiple
	# groups: "loadings", "intercepts", "means", "regressions", "residuals", "covariances"
	# 
	type                = match.arg(type)
	tryHard             = match.arg(tryHard)
	allContinuousMethod = match.arg(allContinuousMethod)
	lavaanMode          = match.arg(lavaanMode)
	umx_check(is.character(model), "stop", "model should be a lavaan model string. You gave me a ", omxQuotes(class(model)))
	# =~  =  L  -> A
	# ~   =  y <-  x
	# ~~  =  A <-> B
	# ~-  =  man -> Latent ((formative factor (+ biv?))
	# lav = ("A ~ B")
	# lav = ("y ~ x1 + 2.4*x2 + x3)
	# lavaanify("y ~ x")
	# TODO accept a list of these properties as lavaan="sem"
	# TODO plot color residuals gray; biv blue; one-way green?
	
	# tmp = umxRAM2("e1~~n1; e2~~n2; e2+n2 ~ e1; n2 ~ n1");
	
	# Process lavaanString
	lavaanString = umx_trim(model)
	
	if(is.null(data)){
		data = "auto"
		# TODO could use a list of group names??
		ngroups = 1
		groupLevels = NA # ??
	}else{
		if(!is.null(group)){
			if (is.character(data)) {
				stop("Polite note: 'group' needs a data.frame to split: pass data = yourDataFrame (with a grouping column) or omit 'group'.")
			}
			groupLevels = as.character(unique(data[,group]))
			ngroups = length(groupLevels)
		} else {
			ngroups = 1
			groupLevels = NA # ??
		}
	}

	# Use `name` if provided, otherwise look for #name in line 1, else use "m1"
	name = xmu_name_from_lavaan_str(lavaanString = lavaanString, name = name, default = "m1")

	# TODO umxLav2RAM: detect additional legal options (like auto.var) in the ... list and filter into lavaanify call
	if(lavaanMode == "sem"){
		# model = "x1~b1*x2; B1_sq := b1^2"; std.lv=FALSE
		tab = lavaan::lavaanify(model = model, ngroups = ngroups,
			meanstructure   = (ngroups > 1),
			int.ov.free     = TRUE,
			int.lv.free     = FALSE,
			std.lv          = std.lv,
			auto.fix.first  = !std.lv, # (so will default to TRUE)
			auto.fix.single = TRUE,
			auto.var        = TRUE,
			auto.cov.lv.x   = TRUE, 
			auto.th         = TRUE,
			auto.delta      = TRUE,
			auto.cov.y      = TRUE, 
			group.equal     = group.equal,
			fixed.x         = FALSE # Not standard in lavaan::sem, but needed for RAM
			# If TRUE, would fix mean, var, cov, of exogenous covariates to their sample values.			
		)
	}else	if(lavaanMode == "lavaan"){
		tab = lavaan::lavaanify(model = model, ngroups = ngroups, group.equal = group.equal, meanstructure = (ngroups > 1), std.lv = std.lv, auto.fix.first = !std.lv, fixed.x = FALSE)
	}else{
		message("Only sem and lavaan (only what the user explicitly requests) are implemented as yet: What other modes would be useful?")		
	}

	if(printTab){
		umx_print(tab)
	}

	# tab = lavaanify(model = lav, meanstructure = FALSE, 
	#     orthogonal = FALSE,
	#     conditional.x = FALSE, fixed.x = TRUE, parameterization = "delta",
	#     constraints = NULL, auto = FALSE, model.type = "sem",
	#     varTable = NULL, ngroups = 1L, group.equal = NULL,
	#     group.partial = NULL, group.w.free = FALSE,
	#     debug = FALSE, warn = TRUE, as.data.frame. = TRUE)

	# auto.var=TRUE, auto.fix.first=TRUE, auto.cov.lv.x=TRUE
	#   id lhs op rhs user block group free ustart exo label plabel
	# 1  1   A  ~   B    1     1     1    1     NA   0         .p1.
	# 2  2   A ~~   A    0     1     1    0      0   0         .p2.
	# 3  3   B ~~   B    0     1     1    0     NA   1         .p3.

	# Pull out group 0 (algebras) if found : might need to create in supergroup.
	# Filter out user == 2 rows (auto-generated equality constraints from lavaanify)
	algebraRows = tab[tab$group == 0 & tab$user != 2, ]
	nAlg = nrow(algebraRows)
	droppedEq = tab[tab$group == 0 & tab$user == 2, ]
	if (nrow(droppedEq) > 0) {
		warning("Polite note: umxLav2RAM does not enforce cross-group equality constraints (group.equal) yet; groups are currently fit configural (nothing equated across groups).")
	}

	# Already have
	# groupLevels = as.character(unique(data[,group]))
	# ngroups = length(groupLevels)

	# Remove group 0 from the big table
	tab     = tab[tab$group != 0, ]
	tabGroups  = unique(tab[, "group"]) # numeric
	if(ngroups != length(tabGroups)){
		message("I found ", ngroups, " in the data column ", omxQuotes(group), " but lavaanify found", length(tabGroups))
	}

	# if(ngroups){ message("Found ", ngroups, " groups") }
	# if(nAlg)   { message("Found ", nAlg   , " algebras (:=) or group-0 items")}

	if(is.null(data)){
		sketchMode = TRUE
	} else if( is.character(data) && length(data) == 1 && data == "auto"){
		# auto
		sketchMode = TRUE
	}else{
		sketchMode = FALSE
	}

	modelList = list()
	for (groupNum in tabGroups) {
		# Process a group/Model
		tmp = xmu_lavaan_process_group(tab, groupNum = groupNum)
		latents   = tmp$latents
		manifests = tmp$manifests
		plist     = tmp$plist
		# All model paths in plist: time to make the RAM model

		# Figure out data
		if(sketchMode){
			theseData = manifests
		}else if (ngroups > 1){
			filter = data[, group] == groupLevels[groupNum]
			theseData = data[filter, ]
		}else{
			theseData = data
		}
		if(ngroups > 1){
			modelName = paste0(name, "_", groupLevels[groupNum])
			modelName = gsub("(\\h+)", "_", modelName, perl = TRUE)
			# Delete illegal characters
			modelName = as.character(mxMakeNames(modelName))			
			groupSuffix = paste0("_", groupLevels[groupNum])
		}else{
			modelName = name
			groupSuffix = ""
		}
		m1 = umxRAM(modelName, plist, data = theseData, autoRun = FALSE, type = type, allContinuousMethod = allContinuousMethod, suffix = groupSuffix)
		# Free variances left at placeholder zero starts (sketch builds with no
		# data for setValues) get a sane default of 1; data-driven starts and
		# fixed cells are left alone.
		vd = diag(m1$S$values)
		vf = diag(m1$S$free)
		for (k in seq_along(vd)) {
			if (isTRUE(vf[k]) && isTRUE(vd[k] == 0)) {
				m1$S$values[k, k] = 1
			}
		}
		modelList = append(modelList, m1)
	}

	# ModelList contains a list of models (groups)
	if(ngroups > 1){
		# If more than one, make a superModel
		model = umxSuperModel("top", modelList, autoRun = FALSE)
	} else {
		# Just one model
		model = modelList[[1]] # (should be just a model)
	}
	# Add algebras	(if any)
	tmp   = xmu_lavaan_process_group(algebraRows, groupNum = 0)
	model = mxModel(model, tmp$plist)

	if (class(data)[[1]] == "character"){
		# User is just running a trial model, with no data, but provided names for sketch mode
		return(model)
	}else{
		model = omxAssignFirstParameters(model)
		model = xmu_safe_run_summary(model, autoRun = autoRun, tryHard = tryHard, std= std)
		return(model)
	}
}

#' Process table of paths to model
#'
#' @description
#' Process a set of lavaan tables rows forming a group (Model).
#' Returns empty arrays if no rows matching the requested group are found.
#' 
#' @param tab a parameter table
#' @param groupNum group number to filter table on
#' @return - list(plist=plist, latents = latents, manifests = manifests)
#' @export
#' @family xmu internal not for end user
#' @seealso - [umxLav2RAM()]
#' @examples
#' \dontrun{
#' tab = lavaan::lavaanify("y~x")
#' xmu_lavaan_process_group(tab, groupNum = 1)
#' xmu_lavaan_process_group(tab, groupNum = 0)
#' 
#' }
xmu_lavaan_process_group <- function(tab, groupNum){
	constraintOps = c("==", "<", ">")
	handledOps = c("=~", "~", "~1", "~~", ":=", constraintOps)

	# groupNum = 1
	grpRows = tab[tab$group == groupNum, ]

	# handle none exist
	if(nrow(grpRows) == 0){
		return(list(plist = list(), latents = c(), manifests = c()))
	}
	latents = unique(grpRows$lhs[grpRows$op == "=~" | grpRows$op == "<~"])
	all = unique(c(grpRows$lhs[! (grpRows$op %in% constraintOps)], grpRows$rhs[! (grpRows$op %in% constraintOps)]))
	manifests = setdiff(all, latents)
	manifests = setdiff(manifests, '') # Operations with no rhs can generate empty labels...

	# Process rows
	plist = list()
	for (r in 1:nrow(grpRows)) {
		# r= 1
		thisRow = grpRows[r, ]

		lhs   = thisRow$lhs
		op    = thisRow$op
		rhs   = thisRow$rhs
		free  = thisRow$free > 0 # lavaan free holds parameter ids: 0 = fixed, same id = equated
		value = thisRow$ustart # often NA
		label = thisRow$label  # likely ""
		if(label == '') {
			label = thisRow$plabel
		}
		label = xmu_clean_label(label, replace = "_")			
		if(label == '') {label = NA}

		if(op %in% handledOps){
			if(op == "~"){
				# Regressions, x on y, 1-headed arrow, rhs = from
					new = umxPath(rhs, to = lhs, free = free, values = value, labels = label)
			} else if(op == "~1"){
				# Intercepts (mean) lhs = variable name rhs == "1"
				new = umxPath(means = lhs, free = free, values = value, labels = label)
			} else if(op == "=~"){
				# Latent variable definitions: "=~", 1-headed arrow, lhs is latent
				new = umxPath(lhs, to = rhs, free = free, values = value, labels = label)
			} else if(op == "~~"){
				# Variance/covariance: "~~", 2-headed arrow
				# Auto-added variances arrive as free=0/ustart=0 placeholders;
				# lavaan frees them at fit, so free them here with auto starts.
				rowFree = free
				rowValue = value
				if (!is.na(thisRow$user) && thisRow$user == 0 && lhs == rhs) {
					rowFree = TRUE
					rowValue = NA
				}
				new = umxPath(lhs, with = rhs, free = rowFree, values = rowValue, labels = label)
			}else if(op==":="){
				# OpenMx Algebra (lavaan calls this "defined as", op ":="
				new = mxAlgebraFromString(name=lhs, algString = rhs)
			}else if(op %in% constraintOps){
				# constraint
				new = mxConstraintFromString(paste(lhs,op, rhs))
			}
			plist = append(plist, new)
		} else {
			if(op=="|"){
				message("Thresholds ('|') not yet implemented for lavaan-2-umx translation")
			}else if(op=="~*~"){
				message("Scaling factors ('~*~' for Delta parameterized multi-group models with categorical indicators) not yet implemented for lavaan-2-umx translation")
			}else{
				# e.g. formative op = "<-" latent on rhs
				stop("Haven't implemented op = ", omxQuotes(op), " yet. email maintainer('umx')")
			}
		}
		# path processed
	}
	return(list(plist= plist, latents = latents, manifests = manifests))
}
