library(umx)
library(testthat)

test_that("umxLav2RAM and umxRAM2Lav work", {
	oldSilent = umx_set_silent(TRUE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	umxRAM2Lav(umxLav2RAM("x ~ y", autoRun = FALSE, printTab = FALSE, lavaanMode = "lavaan"))
	tab = lavaan::lavaanify("y~x")
	xmu_lavaan_process_group(tab, groupNum = 1)
	xmu_lavaan_process_group(tab, groupNum = 0)
	
	sanitize_labels <- function(model) {
		if (!is.null(model$A)) {
			a_labs = model$A$labels
			a_labs[grepl("^p[0-9]+_$", a_labs) | grepl("^_p[0-9]+_$", a_labs)] = NA
			model$A$labels = a_labs
		}
		if (!is.null(model$S)) {
			s_labs = model$S$labels
			s_labs[grepl("^p[0-9]+_$", s_labs) | grepl("^_p[0-9]+_$", s_labs)] = NA
			model$S$labels = s_labs
		}
		if (!is.null(model$M)) {
			m_labs = model$M$labels
			m_labs[grepl("^p[0-9]+_$", m_labs) | grepl("^_p[0-9]+_$", m_labs)] = NA
			model$M$labels = m_labs
		}
		return(model)
	}

	roundtrip <- function(modelStr, verbose=FALSE) {
		m1 = umxLav2RAM(modelStr, autoRun=FALSE, printTab=FALSE, lavaanMode="lavaan")
		lav = umxRAM2Lav(m1)
		if (verbose) cat(lav)
			m2 = umxLav2RAM(lav, autoRun=FALSE, printTab=FALSE, lavaanMode="lavaan")
			m1 = sanitize_labels(m1)
			m2 = sanitize_labels(m2)
			expect_setequal(colnames(m1$F), colnames(m2$F))
			expect_setequal(rownames(m1$F), rownames(m2$F))
			perm = match(colnames(m1$F), colnames(m2$F))
			expect_equivalent(m1$F$values[,rownames(m1$F)], diag(nrow(m1$F)))
			expect_equivalent(m2$F$values[,rownames(m2$F)], diag(nrow(m2$F)))
			expect_equal(is.null(m1[['M']]), is.null(m2[['M']]))
			expect_equal(m1$A$free, m2$A$free[perm,perm,drop=FALSE])
			expect_equal(m1$A$values, m2$A$values[perm,perm,drop=FALSE])
			expect_equal(m1$A$labels, m2$A$labels[perm,perm,drop=FALSE])
			expect_equal(m1$S$free, m2$S$free[perm,perm,drop=FALSE])
			expect_equal(m1$S$values, m2$S$values[perm,perm,drop=FALSE])
			expect_equal(m1$S$labels, m2$S$labels[perm,perm,drop=FALSE])
			if (!is.null(m1[['M']])) {
				expect_equal(m1$M$free, m2$M$free[,perm,drop=FALSE])
				expect_equal(m1$M$values, m2$M$values[,perm,drop=FALSE])
				expect_equal(m1$M$labels, m2$M$labels[,perm,drop=FALSE])
			}
		expect_equal(length(m1$algebra), length(m2$algebra))
		if(length(m1$algebra)) {
			expect_setequal(names(m1$algebra), names(m2$algebra))
			for(a1 in names(m1$algebra)) {
				expect_equal(deparse(m1[[a1]]$formula), deparse(m2[[a1]]$formula))
			}
		}
		expect_equal(length(m1$constraints), length(m2$constraints))
		if (length(m1$constraints)) {
			c1 = sort(unname(sapply(m1$constraints, function(x) deparse(x$formula))))
			c2 = sort(unname(sapply(m2$constraints, function(x) deparse(x$formula))))
			expect_equal(c1, c2)
		}
	}

	roundtrip("y~x")
	roundtrip("y~1
	          x~1")
	roundtrip("#mytest
	y~1
	x~1")

	roundtrip("y~~x")
	roundtrip("y =~ a + b + c")
	roundtrip("y =~ a + b + c
	          x =~ d + e + f
	          x~y")

	roundtrip("y ~ x1 + 2.4*x2 + x3")

	roundtrip("x1 ~ x3_loading*x3")

	roundtrip("y ~ x1 + 2.4*x2; s =~ 1*y12 + 2*y13 + 3*y14")

	roundtrip("L =~ X1 + X2; L ~ Y")

	roundtrip("spatial =~ visual   + cubes    + flags
	       verbal  =~ paragrap + sentence + wordm
	       speed   =~ addition + counting + straight")

	roundtrip(" # Moderated mediation
	 gnt ~ a*cb
	 INT ~ b1*gnt + b2*cn + b3*cngn + c*cb
 
	 indirect := a*b1
	 direct := c
 
	 ab3 := a * b3
	 loCN := a * b1 + ab3 * -0.5
	 hiCN := a * b1 + ab3 * 0.5")
	 
	roundtrip("x1~b1*x2; B1_sq := b1^2")

	roundtrip("
		y ~ b1*x1 + b2*x2 + b3*x3
		# constraints
		b1 == (b2 + b3)^2
		b1 > exp(b2 + b3)"
	)

	roundtrip("e1~~n1; e2~~n2; e2+n2 ~ e1; n2 ~ n1")

	roundtrip("L =~ X1 + X2; M =~ Y1 + Y2; M ~ b*L")
	roundtrip("y ~ x; y ~ int*1")
	roundtrip("y ~ x; y ~ 5*1")
	roundtrip("y ~~ 0.3*x")
	roundtrip("y ~~ 0.5*y")
	roundtrip("y ~~ v12*x")
	roundtrip("y ~~ v*y")
	roundtrip("y ~ 5*1")
	roundtrip("y ~ int*1")
	roundtrip("x ~~ x")

	if (0) {
		#debugging
		modelStr = "
		y ~ b1*x1 + b2*x2 + b3*x3
		# constraints
		b1 == (b2 + b3)^2
		b1 > exp(b2 + b3)"

		m1 = umxLav2RAM(modelStr, autoRun=FALSE, printTab=FALSE, lavaanMode= "lavaan")
		lavaan::lavaanify(modelStr, ngroups = 1, group.equal = NULL, std.lv = FALSE, auto.fix.first = TRUE, fixed.x = FALSE)
		debug(umxRAM2Lav)
		debug(roundtrip)
  	}
})

test_that("umxRAM2Lav tolerates NA labels", {
	oldSilent = umx_set_silent(TRUE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	m1 = umxLav2RAM("y ~ x", autoRun = FALSE, printTab = FALSE, lavaanMode = "lavaan")
	m1$A$labels["y", "x"] = NA
	lav = umxRAM2Lav(m1)
	expect_true(any(grepl("y ~ x", lav, fixed = TRUE)))
	m2 = umxLav2RAM("y ~~ x", autoRun = FALSE, printTab = FALSE, lavaanMode = "lavaan")
	m2$S$labels["y", "x"] = NA
	m2$S$labels["x", "y"] = NA
	lav2 = umxRAM2Lav(m2)
	expect_true(any(grepl("y ~~ x", lav2, fixed = TRUE)))
	m3 = umxLav2RAM("y ~ x; y ~ 1", autoRun = FALSE, printTab = FALSE, lavaanMode = "lavaan")
	m3$M$labels[1, "y"] = NA
	lav3 = umxRAM2Lav(m3)
	expect_true(any(grepl("y ~ 1", lav3, fixed = TRUE)))
})

test_that("umxRAM2Lav rejects non-RAM models", {
	m1 = mxModel("notRAM", mxMatrix("Full", 1, 1, values = 1, name = "A"))
	expect_error(umxRAM2Lav(m1), "not a RAM model")
	expect_error(umxRAM2Lav(m1, result = "parTable"), "not a RAM model")
})

test_that("umxRAM2Lav result='parTable' matches lavaan parTable shape", {
	oldSilent = umx_set_silent(TRUE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	m1 = umxLav2RAM("L =~ X1 + X2; y ~ b*x; X1 ~~ X2; y ~ 1", autoRun = FALSE, printTab = FALSE, lavaanMode = "lavaan")
	tab = umxRAM2Lav(m1, result = "parTable")
	# Columns exactly per OpenMx#177 (minus user/block, as prescribed there)
	expect_equal(colnames(tab), c("id", "lhs", "op", "rhs", "group", "free", "ustart", "exo", "label"))
	expect_true(is.integer(tab$id))
	expect_true(is.integer(tab$free))
	expect_true(is.integer(tab$group))
	expect_true(is.integer(tab$exo))
	expect_true(is.numeric(tab$ustart))
	expect_true(is.character(tab$label))
	expect_true(all(tab$group == 1L))
	expect_true(all(tab$exo == 0L))
	# Same rows (as sets) as lavaan itself reports. Non-~~ rows compare
	# against user-specified lavaan rows; ~~ rows compare against the full
	# table (variances live both sides: free in ours, placeholders in
	# lavaan's). Fixed auto intercepts exist only on the lavaan side.
	pt = lavaan::lavaanify("L =~ X1 + X2; y ~ b*x; X1 ~~ X2; y ~ 1")
	ptUser = pt[pt$user == 1, ]
	mkKey = function(d) { sort(paste(d$lhs, d$op, d$rhs)) }
	expect_equal(mkKey(tab[tab$op != "~~", ]), mkKey(ptUser[ptUser$op != "~~", ]))
	tabKeys = character(0)
	tabCov = tab[tab$op == "~~", ]
	for (i in seq_len(nrow(tabCov))) {
		tabKeys = c(tabKeys, paste(sort(c(tabCov$lhs[i], tabCov$rhs[i])), collapse = "|"))
	}
	ptKeys = character(0)
	ptCov = pt[pt$op == "~~", ]
	for (i in seq_len(nrow(ptCov))) {
		ptKeys = c(ptKeys, paste(sort(c(ptCov$lhs[i], ptCov$rhs[i])), collapse = "|"))
	}
	expect_equal(sort(tabKeys), sort(ptKeys))
	# Labels match lavaan's on user rows (both use "" for unlabeled)
	nonCov = tab[tab$op != "~~", ]
	for (i in seq_len(nrow(nonCov))) {
		hit = which(ptUser$lhs == nonCov$lhs[i] & ptUser$op == nonCov$op[i] & ptUser$rhs == nonCov$rhs[i])
		expect_equal(length(hit), 1L)
		expect_equal(nonCov$label[i], ptUser$label[hit])
	}
	# Free flags and starts mirror the model matrices (not lavaan pre-fit conventions)
	Amat = m1$A
	Smat = m1$S
	Mmat = m1$M
	for (i in seq_len(nrow(tab))) {
		r = tab[i, ]
		if (r$op == "=~") {
			expect_equal(r$free != 0L, isTRUE(Amat$free[r$rhs, r$lhs]))
			expect_equal(r$ustart, Amat$values[r$rhs, r$lhs])
		} else if (r$op == "~") {
			expect_equal(r$free != 0L, isTRUE(Amat$free[r$lhs, r$rhs]))
			expect_equal(r$ustart, Amat$values[r$lhs, r$rhs])
		} else if (r$op == "~~") {
			expect_equal(r$free != 0L, isTRUE(Smat$free[r$lhs, r$rhs]))
			expect_equal(r$ustart, Smat$values[r$lhs, r$rhs])
		} else if (r$op == "~1") {
			expect_equal(r$free != 0L, isTRUE(Mmat$free[1, r$lhs]))
			expect_equal(unname(r$ustart), unname(Mmat$values[1, r$lhs]))
		}
	}
	# Shared label shares one nonzero free id
	m2 = umxLav2RAM("y ~ a*x1 + a*x2", autoRun = FALSE, printTab = FALSE, lavaanMode = "lavaan")
	tab2 = umxRAM2Lav(m2, result = "parTable")
	aRows = tab2[tab2$label == "a", ]
	expect_equal(nrow(aRows), 2L)
	expect_equal(aRows$free[1], aRows$free[2])
	expect_true(aRows$free[1] != 0L)
	# Default result stays the lavaan string; bogus result errors
	expect_identical(umxRAM2Lav(m1), umxRAM2Lav(m1, result = "lavaan"))
	expect_true(is.character(umxRAM2Lav(m1)))
	expect_error(umxRAM2Lav(m1, result = "bogus"), "should be one of")
})

test_that("umxRAM2Lav parTable handles multigroup models", {
	oldSilent = umx_set_silent(TRUE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	data(demoOneFactor)
	v = names(demoOneFactor)[1:3]
	mkOne = function(nm) {
		umxRAM(nm, data = demoOneFactor[, v], type = "cov", autoRun = FALSE,
			umxPath("G", to = v),
			umxPath(var = v),
			umxPath(var = "G", fixedAt = 1))
	}
	g1 = mkOne("g1")
	g2 = mkOne("g2")
	# Diverge one label and two start values in group 2 (all else shared)
	labIdx = which(g2$A$labels == "G_to_x1", arr.ind = TRUE)
	g2$A$labels[labIdx] = "Gx1free"
	g2$A$values["x2", "G"] = 0.77
	g2$S$values["x3", "x3"] = 0.66
	mg = mxModel("mg2", g1, g2, mxFitFunctionMultigroup(c("g1", "g2")))
	tab = umxRAM2Lav(mg, result = "parTable")
	expect_equal(colnames(tab), c("id", "lhs", "op", "rhs", "group", "free", "ustart", "exo", "label"))
	expect_equal(sort(unique(tab$group)), c(1L, 2L))
	# Same structure both groups: identical row keys per group
	mkKey = function(d) { sort(paste(d$lhs, d$op, d$rhs)) }
	expect_equal(mkKey(tab[tab$group == 1L, ]), mkKey(tab[tab$group == 2L, ]))
	# Shared labels share free ids across groups; relabeled row stands alone
	g1x1 = tab[tab$group == 1L & tab$lhs == "G" & tab$rhs == "x1", ]
	g2x1 = tab[tab$group == 2L & tab$lhs == "G" & tab$rhs == "x1", ]
	expect_equal(nrow(g1x1), 1L)
	expect_equal(nrow(g2x1), 1L)
	expect_true(g1x1$free != 0L)
	expect_true(g2x1$free != 0L)
	expect_false(g1x1$free == g2x1$free)
	expect_equal(g1x1$label, "")
	expect_equal(g2x1$label, "Gx1free")
	g1x2 = tab[tab$group == 1L & tab$lhs == "G" & tab$rhs == "x2", ]
	g2x2 = tab[tab$group == 2L & tab$lhs == "G" & tab$rhs == "x2", ]
	expect_equal(g1x2$free, g2x2$free)
	# Starts mirror each group's own matrices (proves per-group correctness)
	expect_equal(g2x1$ustart, g2$A$values["x1", "G"])
	expect_equal(tab$ustart[tab$group == 2L & tab$lhs == "G" & tab$rhs == "x2"], 0.77)
	expect_equal(tab$ustart[tab$group == 2L & tab$lhs == "x3" & tab$rhs == "x3"], 0.66)
	expect_false(any(tab$ustart[tab$group == 1L & tab$lhs == "G"] == 0.77))
})

test_that("umxRAM2Lav parTable handles TwinMaker models", {
	oldSilent = umx_set_silent(TRUE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	data(twinData)
	tmp = umx_make_twin_data_nice(data = twinData, sep = "", zygosity = "zygosity", numbering = 1:2)
	tmp = umx_scale_wide_twin_data(varsToScale = c("wt", "ht"), sep = "_T", data = tmp)
	mzData = subset(tmp, zygosity %in% c("MZFF", "MZMM"))
	dzData = subset(tmp, zygosity %in% c("DZFF", "DZMM"))
	paths = c(
		umxPath(v1m0 = c("a1", "c1", "e1")),
		umxPath(means = c("wt")),
		umxPath(c("a1", "c1", "e1"), to = "wt", values = .2)
	)
	tm = umxTwinMaker("test", paths, mzData = mzData, dzData = dzData, autoRun = FALSE)
	tab = umxRAM2Lav(tm, result = "parTable")
	expect_equal(sort(unique(tab$group)), c(1L, 2L))
	mkKey = function(d) { sort(paste(d$lhs, d$op, d$rhs)) }
	expect_equal(mkKey(tab[tab$group == 1L, ]), mkKey(tab[tab$group == 2L, ]))
	expect_equal(nrow(tab[tab$group == 1L & tab$op == "=~", ]), 6L)
	expect_equal(nrow(tab[tab$group == 2L & tab$op == "=~", ]), 6L)
})

test_that("umxRAM2Lav parTable matches fitted multigroup lavaan", {
	oldSilent = umx_set_silent(TRUE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	data(demoOneFactor)
	v = names(demoOneFactor)[1:3]
	mkOne = function(nm, dat) {
		umxRAM(nm, data = mxData(dat, type = "cov", numObs = nrow(gd) %/% 2L), autoRun = FALSE,
			umxPath("G", to = v),
			umxPath(var = v),
			umxPath(var = "G", fixedAt = 1),
			umxPath(means = v))
	}
	gd = demoOneFactor[, v]
	gd$grp = rep(c("a", "b"), length.out = nrow(gd))
	mg = mxModel("mgL", mkOne("g1", cov(gd[gd$grp == "a", v])), mkOne("g2", cov(gd[gd$grp == "b", v])), mxFitFunctionMultigroup(c("g1", "g2")))
	tab = umxRAM2Lav(mg, result = "parTable")
	spec = paste0("G =~ ", paste(v, collapse = " + "))
	fit = lavaan::sem(spec, data = gd, group = "grp", std.lv = TRUE)
	pt = lavaan::parTable(fit)
	# lavaan auto-adds fixed-zero latent means (e.g. G~1) that no umxRAM
	# M column models; drop those no-op rows (fixed-zero intercepts carry
	# no information) before comparing.
	drop = which(pt$op == "~1" & pt$free == 0 & !is.na(pt$ustart) & pt$ustart == 0)
	if (length(drop) > 0) {
		pt = pt[-drop, ]
	}
	canonKey = function(d) {
		keys = character(0)
		for (i in seq_len(nrow(d))) {
			l = d$lhs[i]
			o = d$op[i]
			r = d$rhs[i]
			if (o == "~~") {
				srt = sort(c(l, r))
				l = srt[1]
				r = srt[2]
			}
			keys = c(keys, paste(l, o, r, as.integer(d$free[i] != 0)))
		}
		sort(keys)
	}
	for (g in 1:2) {
		ot = tab[tab$group == g, ]
		lv = pt[pt$group == g, ]
		expect_equal(canonKey(ot), canonKey(lv))
	}
})

test_that("umxRAM2Lav multigroup errors are clean", {
	oldSilent = umx_set_silent(TRUE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	data(demoOneFactor)
	v = names(demoOneFactor)[1:2]
	g1 = umxRAM("g1", data = demoOneFactor[, v], type = "cov", autoRun = FALSE,
		umxPath("G", to = v), umxPath(var = v), umxPath(var = "G", fixedAt = 1))
	g2 = umxRAM("g2", data = demoOneFactor[, v], type = "cov", autoRun = FALSE,
		umxPath("G", to = v), umxPath(var = v), umxPath(var = "G", fixedAt = 1))
	mg = mxModel("mg2", g1, g2, mxFitFunctionMultigroup(c("g1", "g2")))
	expect_error(umxRAM2Lav(mg), "parTable")
	expect_error(umxRAM2Lav(mg, result = "lavaan"), "parTable")
	bad = mxModel("bad", g1, mxModel("junk", mxMatrix("Full", 1, 1, values = 1, name = "A")), mxFitFunctionMultigroup(c("g1", "junk")))
	expect_error(umxRAM2Lav(bad, result = "parTable"), "junk")
})

test_that("umxLav2RAM frees auto-added variances", {
	oldSilent = umx_set_silent(TRUE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	for (md in c("lavaan", "sem")) {
		m1 = umxLav2RAM("L =~ X1 + X2", autoRun = FALSE, printTab = FALSE, lavaanMode = md)
		expect_true(all(diag(m1$S$free)))
		expect_true(all(diag(m1$S$values) != 0))
		expect_true(all(is.finite(diag(m1$S$values))))
	}
})

test_that("umxLav2RAM warns that group.equal is not enforced", {
	oldSilent = umx_set_silent(TRUE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	data(demoOneFactor)
	dd = demoOneFactor[, 1:2]
	dd$grp = rep(c("a", "b"), length.out = nrow(dd))
	expect_warning(
		umxLav2RAM("G =~ x1 + x2", data = dd, group = "grp", group.equal = "loadings",
			autoRun = FALSE, printTab = FALSE, lavaanMode = "lavaan"),
		"does not enforce"
	)
})

test_that("umxLav2RAM output runs", {
	oldSilent = umx_set_silent(TRUE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	data(demoOneFactor)
	v = names(demoOneFactor)[1:3]
	obCov = cov(demoOneFactor[, v])
	for (md in c("lavaan", "sem")) {
		m1 = umxLav2RAM("G =~ x1 + x2 + x3", data = mxData(obCov, type = "cov", numObs = 500),
			autoRun = FALSE, printTab = FALSE, lavaanMode = md)
		fit = mxRun(m1, silent = TRUE)
		expect_equal(fit$output$status$code, 0L)
		expect_true(is.finite(fit$output$Minus2LogLikelihood))
	}
})

test_that("umxLav2RAM group without data errors cleanly", {
	expect_error(umxLav2RAM("y ~ x", group = "g", autoRun = FALSE, printTab = FALSE), "needs a data.frame")
})
