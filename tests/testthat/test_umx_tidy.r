library(testthat)
library(umx)
library(OpenMx)

# Feature: umx_tidy() parameter tables (raw, standardized with Wald CIs,
# cluster-robust SEs, multigroup). Ported from Luis De Araujo's PR #278.
test_that("umx_tidy returns raw and standardized estimates", {
	data(demoOneFactor)
	manifests = names(demoOneFactor)
	m1 = umxRAM("One Factor", data = demoOneFactor,
		umxPath("G", to = manifests),
		umxPath(v.m. = manifests),
		umxPath(v1m0 = "G")
	)
	td = umx_tidy(m1)
	expect_s3_class(td, "data.frame")
	expect_equal(names(td), c("term", "est", "se", "matrix", "row", "col"))
	expect_equal(nrow(td), length(omxGetParameters(m1)))
	expect_equal(td$est, unname(omxGetParameters(m1)[td$term]))

	ts = umx_tidy(m1, std = TRUE)
	expect_equal(names(ts), c("term", "std.est", "std.se", "ci"))
	expect_true(all(abs(ts$std.est) <= 1 + 1e-8))
	expect_true(all(grepl("^-?[0-9.]+ \\[", ts$ci)))
	expect_error(umx_tidy(1:3), "MxModel")
})

test_that("umx_tidy cluster-robust SEs", {
	data(demoOneFactor)
	manifests = names(demoOneFactor)
	set.seed(1)
	dd = demoOneFactor
	dd$age = rnorm(nrow(dd))
	dd$x1 = dd$x1 + 0.3 * dd$age
	dd$fam = rep(seq_len(nrow(dd) / 2), each = 2)
	m_def = umxRAM("defvar", data = dd, autoRun = FALSE,
		umxPath("G", to = manifests),
		umxPath(v.m. = manifests),
		umxPath(v1m0 = "G"),
		umxPath(defn = "def", labels = "data.age"),
		umxPath("def", to = "x1", labels = "b_age")
	)
	# umxRAM drops unused data columns, so re-attach the data with the cluster ID
	m_fit = mxRun(umxAutoStart(mxModel(m_def, mxData(dd, type = "raw"))), silent = TRUE)
	naive = umx_tidy(m_fit)
	robust = umx_tidy(m_fit, cluster = "fam")
	expect_equal(robust$est, naive$est)
	expect_false(isTRUE(all.equal(robust$se, naive$se)))
	expect_true(all(is.finite(robust$se)))
	expect_error(umx_tidy(m_fit, cluster = "nope"), "not found")
})

test_that("umx_tidy handles multigroup models", {
	data(demoOneFactor)
	manifests = names(demoOneFactor)
	mA = umxRAM("g1", data = demoOneFactor[1:250, ], autoRun = FALSE,
		umxPath("G", to = manifests), umxPath(v.m. = manifests), umxPath(v1m0 = "G"))
	mB = umxRAM("g2", data = demoOneFactor[251:500, ], autoRun = FALSE,
		umxPath("G", to = manifests), umxPath(v.m. = manifests), umxPath(v1m0 = "G"))
	mg = umxSuperModel("mg", mA, mB)
	ts = umx_tidy(mg, std = TRUE)
	expect_gt(nrow(ts), 0)
})
