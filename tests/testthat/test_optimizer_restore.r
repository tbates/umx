library(testthat)
library(umx)
library(OpenMx)

# Feature: builder optimizer= arguments restore the global default optimizer
# on exit instead of leaking it into later fits. Each test sets a known
# global, builds with the other optimizer, and asserts the restore plus a
# built model (proving traversal past the set). Builds only, except umxRun.
test_that("umxRAM_DE restores the global optimizer", {
	oldDefault = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldDefault, silent = TRUE), add = TRUE)
	umx_set_optimizer("SLSQP", silent = TRUE)
	data(mtcars)
	tmp = mtcars
	tmp$litres = tmp$disp / 61.02
	tmp = umx_make_double_entry_data(tmp, cols = list(litres = 2), sep = "", nSib = 1)
	m = umxRAM_DE("test", data = tmp, DEvars = c("litres"),
		umxPath("litres", to = "mpg"),
		umxPath("wt", to = "mpg"),
		umxPath("wt", with = "litres"),
		umxPath(v.m. = c("litres", "wt", "mpg")),
		autoRun = FALSE, optimizer = "CSOLNP")
	expect_equal(umx_set_optimizer(silent = TRUE), "SLSQP")
	expect_true(inherits(m, "MxModel"))
})

test_that("umxLISREL restores the global optimizer", {
	oldDefault = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldDefault, silent = TRUE), add = TRUE)
	umx_set_optimizer("SLSQP", silent = TRUE)
	data(demoOneFactor)
	manifests = names(demoOneFactor)
	m = umxLISREL("test", data = demoOneFactor,
		umxPath("G", to = manifests),
		umxPath(var = manifests),
		umxPath(var = "G", fixedAt = 1),
		autoRun = FALSE, optimizer = "CSOLNP")
	expect_equal(umx_set_optimizer(silent = TRUE), "SLSQP")
	expect_true(inherits(m, "MxModel"))
})

test_that("umxGxEbiv restores the global optimizer", {
	oldDefault = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldDefault, silent = TRUE), add = TRUE)
	umx_set_optimizer("SLSQP", silent = TRUE)
	set.seed(31)
	nFam = 60
	zygosity = sample(c("MZFF", "MZMM", "DZFF", "DZMM"), nFam, replace = TRUE)
	ht1 = rnorm(nFam, mean = 50, sd = 10)
	ht2 = rnorm(nFam, mean = 50, sd = 10)
	wt1 = rnorm(nFam, mean = 20, sd = 8)
	wt2 = rnorm(nFam, mean = 20, sd = 8)
	data = data.frame(zygosity = zygosity, ht1 = ht1, ht2 = ht2, wt1 = wt1, wt2 = wt2)
	mz = subset(data, zygosity %in% c("MZFF", "MZMM"))
	dz = subset(data, zygosity %in% c("DZFF", "DZMM"))
	m = umxGxEbiv(selDVs = "wt", selDefs = "ht", dzData = dz, mzData = mz,
		sep = "", dropMissingDef = TRUE, autoRun = FALSE, optimizer = "CSOLNP")
	expect_equal(umx_set_optimizer(silent = TRUE), "SLSQP")
	expect_true(inherits(m, "MxModel"))
})

test_that("umxACEcov restores the global optimizer", {
	oldDefault = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldDefault, silent = TRUE), add = TRUE)
	umx_set_optimizer("SLSQP", silent = TRUE)
	data(twinData)
	selDVs = c("bmi")
	selCovs = c("ht")
	selVars = umx_paste_names(c(selDVs, selCovs), sep = "", suffixes = 1:2)
	mzData = subset(twinData, zyg == 1, selVars)[1:80, ]
	dzData = subset(twinData, zyg == 3, selVars)[1:80, ]
	m = umxACEcov(selDVs = selDVs, selCovs = selCovs, dzData = dzData,
		mzData = mzData, sep = "", autoRun = FALSE, optimizer = "CSOLNP")
	expect_equal(umx_set_optimizer(silent = TRUE), "SLSQP")
	expect_true(inherits(m, "MxModel"))
})

test_that("umxACE restores the global optimizer", {
	oldDefault = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldDefault, silent = TRUE), add = TRUE)
	umx_set_optimizer("SLSQP", silent = TRUE)
	data(GFF)
	m = umxACE(selDVs = c("gff", "fc"), data = GFF, zyg = "zyg_2grp",
		autoRun = FALSE, optimizer = "CSOLNP")
	expect_equal(umx_set_optimizer(silent = TRUE), "SLSQP")
	expect_true(inherits(m, "MxModel"))
})

test_that("umxCP restores the global optimizer", {
	oldDefault = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldDefault, silent = TRUE), add = TRUE)
	umx_set_optimizer("SLSQP", silent = TRUE)
	data(GFF)
	m = umxCP(selDVs = c("gff", "fc"), nFac = 1, data = GFF, zyg = "zyg_2grp",
		autoRun = FALSE, optimizer = "CSOLNP")
	expect_equal(umx_set_optimizer(silent = TRUE), "SLSQP")
	expect_true(inherits(m, "MxModel"))
})

test_that("umxIP restores the global optimizer", {
	oldDefault = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldDefault, silent = TRUE), add = TRUE)
	umx_set_optimizer("SLSQP", silent = TRUE)
	data(GFF)
	mzData = subset(GFF, zyg_2grp == "MZ")
	dzData = subset(GFF, zyg_2grp == "DZ")
	m = umxIP(selDVs = c("gff", "fc"), sep = "_T", dzData = dzData, mzData = mzData,
		autoRun = FALSE, optimizer = "CSOLNP")
	expect_equal(umx_set_optimizer(silent = TRUE), "SLSQP")
	expect_true(inherits(m, "MxModel"))
})

test_that("umxDoC restores the global optimizer", {
	oldDefault = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldDefault, silent = TRUE), add = TRUE)
	umx_set_optimizer("SLSQP", silent = TRUE)
	data(docData)
	mzData = subset(docData, zygosity %in% c("MZFF", "MZMM"))
	dzData = subset(docData, zygosity %in% c("DZFF", "DZMM"))
	m = umxDoC(var1Indicators = paste0("varA", 1:3), var2Indicators = paste0("varB", 1:3),
		mzData = mzData, dzData = dzData, autoRun = FALSE, optimizer = "CSOLNP")
	expect_equal(umx_set_optimizer(silent = TRUE), "SLSQP")
	expect_true(inherits(m, "MxModel"))
})

test_that("umxDoC2 restores the global optimizer", {
	oldDefault = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldDefault, silent = TRUE), add = TRUE)
	umx_set_optimizer("SLSQP", silent = TRUE)
	data(docData)
	mzData = subset(docData, zygosity %in% c("MZFF", "MZMM"))
	dzData = subset(docData, zygosity %in% c("DZFF", "DZMM"))
	m = umxDoC2(var1Indicators = paste0("varA", 1:3), var2Indicators = paste0("varB", 1:3),
		mzData = mzData, dzData = dzData, autoRun = FALSE, optimizer = "CSOLNP")
	expect_equal(umx_set_optimizer(silent = TRUE), "SLSQP")
	expect_true(inherits(m, "MxModel"))
})

test_that("umxSexLim restores the global optimizer", {
	oldDefault = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldDefault, silent = TRUE), add = TRUE)
	umx_set_optimizer("SLSQP", silent = TRUE)
	data("us_skinfold_data")
	mzmData = subset(us_skinfold_data, zyg == 1)
	mzfData = subset(us_skinfold_data, zyg == 2)
	dzmData = subset(us_skinfold_data, zyg == 3)
	dzfData = subset(us_skinfold_data, zyg == 4)
	dzoData = subset(us_skinfold_data, zyg == 5)
	m = umxSexLim(selDVs = "bic", sep = "_T", A_or_C = "A", sexlim = "Homogeneity",
		mzmData = mzmData, dzmData = dzmData, mzfData = mzfData, dzfData = dzfData,
		dzoData = dzoData, autoRun = FALSE, optimizer = "CSOLNP")
	expect_equal(umx_set_optimizer(silent = TRUE), "SLSQP")
	expect_true(inherits(m, "MxModel"))
})

test_that("umxGxE restores the global optimizer", {
	oldDefault = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldDefault, silent = TRUE), add = TRUE)
	umx_set_optimizer("SLSQP", silent = TRUE)
	data(twinData)
	twinData$age1 = twinData$age2 = twinData$age
	mzData = subset(twinData, zygosity == "MZFF")[1:100, ]
	dzData = subset(twinData, zygosity == "DZFF")[1:100, ]
	m = umxGxE(selDVs = "bmi", selDefs = "age", sep = "", dzData = dzData,
		mzData = mzData, autoRun = FALSE, optimizer = "CSOLNP")
	expect_equal(umx_set_optimizer(silent = TRUE), "SLSQP")
	expect_true(inherits(m, "MxModel"))
})

test_that("umxDoCp restores the global optimizer", {
	oldDefault = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldDefault, silent = TRUE), add = TRUE)
	umx_set_optimizer("SLSQP", silent = TRUE)
	data(docData)
	mzData = subset(docData, zygosity %in% c("MZFF", "MZMM"))
	dzData = subset(docData, zygosity %in% c("DZFF", "DZMM"))
	m = umxDoCp(var1Indicators = paste0("varA", 1:3), var2Indicators = paste0("varB", 1:3),
		mzData = mzData, dzData = dzData, autoRun = FALSE, optimizer = "CSOLNP")
	expect_equal(umx_set_optimizer(silent = TRUE), "SLSQP")
	expect_true(inherits(m, "MxModel"))
})

test_that("umxACEv restores the global optimizer", {
	oldDefault = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldDefault, silent = TRUE), add = TRUE)
	umx_set_optimizer("SLSQP", silent = TRUE)
	data(twinData)
	mzData = twinData[twinData$zygosity %in% "MZFF", ]
	dzData = twinData[twinData$zygosity %in% "DZFF", ]
	m = umxACEv(selDVs = "bmi", sep = "", dzData = dzData, mzData = mzData,
		autoRun = FALSE, optimizer = "CSOLNP")
	expect_equal(umx_set_optimizer(silent = TRUE), "SLSQP")
	expect_true(inherits(m, "MxModel"))
})

test_that("umxACE_DE restores the global optimizer", {
	oldDefault = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldDefault, silent = TRUE), add = TRUE)
	umx_set_optimizer("SLSQP", silent = TRUE)
	data(twinData)
	htCut = as.numeric(quantile(c(twinData$ht1, twinData$ht2), 0.2, na.rm = TRUE))
	wtCut = as.numeric(quantile(c(twinData$wt1, twinData$wt2), 0.2, na.rm = TRUE))
	clinic = twinData
	clinic$ht1[!is.na(clinic$ht1) & clinic$ht1 < htCut] = htCut
	clinic$ht2[!is.na(clinic$ht2) & clinic$ht2 < htCut] = htCut
	clinic$wt1[!is.na(clinic$wt1) & clinic$wt1 < wtCut] = wtCut
	clinic$wt2[!is.na(clinic$wt2) & clinic$wt2 < wtCut] = wtCut
	prep = umx_make_double_entry_data(clinic, cols = list(ht = htCut, wt = wtCut), sep = "")
	mzData = prep[prep$zygosity %in% "MZFF", ]
	dzData = prep[prep$zygosity %in% "DZFF", ]
	m = umxACE_DE(selDVs = c("ht_cont", "ht_cens", "wt_cont", "wt_cens"),
		sep = "", mzData = mzData, dzData = dzData, autoRun = FALSE,
		fixCensorThresholds = "yes", censorCuts = c(ht = htCut, wt = wtCut),
		optimizer = "CSOLNP")
	expect_equal(umx_set_optimizer(silent = TRUE), "SLSQP")
	expect_true(inherits(m, "MxModel"))
})

test_that("umxSimplex restores the global optimizer", {
	oldDefault = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldDefault, silent = TRUE), add = TRUE)
	umx_set_optimizer("SLSQP", silent = TRUE)
	data(iqdat)
	mzData = subset(iqdat, zygosity == "MZ")
	dzData = subset(iqdat, zygosity == "DZ")
	m = umxSimplex(selDVs = paste0("IQ_age", 1:3), dzData = dzData, mzData = mzData,
		sep = "_T", autoRun = FALSE, optimizer = "CSOLNP")
	expect_equal(umx_set_optimizer(silent = TRUE), "SLSQP")
	expect_true(inherits(m, "MxModel"))
})

test_that("umxMRDoC restores the global optimizer", {
	oldDefault = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldDefault, silent = TRUE), add = TRUE)
	umx_set_optimizer("SLSQP", silent = TRUE)
	data(docData)
	pheno = c("varA1", "varA2")
	set.seed(1)
	mzTrio = subset(docData, zygosity %in% c("MZFF", "MZMM"))
	dzTrio = subset(docData, zygosity %in% c("DZFF", "DZMM"))
	for (v in c("varA1", "varA2", "varB1", "varB2", "age")) {
		mzTrio[[paste0(v, "_T3")]] = rnorm(nrow(mzTrio))
		dzTrio[[paste0(v, "_T3")]] = rnorm(nrow(dzTrio))
	}
	m = umxMRDoC(mzData = mzTrio, dzData = dzTrio, pheno = pheno, prss = "varB1",
		autoRun = FALSE, optimizer = "CSOLNP")
	expect_equal(umx_set_optimizer(silent = TRUE), "SLSQP")
	expect_true(inherits(m, "MxModel"))
})

test_that("umxRun restores the global optimizer", {
	oldDefault = umx_set_optimizer(silent = TRUE)
	on.exit(umx_set_optimizer(oldDefault, silent = TRUE), add = TRUE)
	umx_set_optimizer("SLSQP", silent = TRUE)
	data(demoOneFactor)
	m = umxRAM("t", data = demoOneFactor[, 1:2],
		umxPath("g", to = c("x1", "x2")),
		umxPath(v.m. = c("x1", "x2")),
		umxPath(v1m0 = "g"), autoRun = FALSE)
	m = umxRun(m, optimizer = "CSOLNP")
	expect_equal(umx_set_optimizer(silent = TRUE), "SLSQP")
	expect_true(inherits(m, "MxModel"))
})
