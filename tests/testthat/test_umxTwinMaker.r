library(umx)
library(testthat)

# TwinMaker builder tests: S links without spurious overwrite warnings,
# honored autoRun/tryHard.

test_that("umxTwinMaker builds without overwrite warnings", {
	data(docData)
	mzData = subset(docData, zygosity %in% c("MZFF", "MZMM"))
	dzData = subset(docData, zygosity %in% c("DZFF", "DZMM"))
	warns = character()
	withCallingHandlers(
		m1 <- umxDoCp(var1Indicators = paste0("varA", 1:3), var2Indicators = paste0("varB", 1:3),
			mzData = mzData, dzData = dzData, autoRun = FALSE),
		warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") }
	)
	hits = warns[grepl("overwritten", warns, fixed = TRUE)]
	expect_equal(length(hits), 0L)
})

test_that("umxTwinMaker S links intact, A counterparts truly absent", {
	data(docData)
	mzData = subset(docData, zygosity %in% c("MZFF", "MZMM"))
	dzData = subset(docData, zygosity %in% c("DZFF", "DZMM"))
	m1 = umxDoCp(var1Indicators = paste0("varA", 1:3), var2Indicators = paste0("varB", 1:3),
		mzData = mzData, dzData = dzData, autoRun = FALSE)
	pairNames = c("as3", "cs1", "e2")
	mzWant = c(1, 1, 0)
	dzWant = c(0.5, 1, 0)
	for (k in seq_along(pairNames)) {
		a = paste0(pairNames[k], "_T1")
		b = paste0(pairNames[k], "_T2")
		expect_false(m1$MZ$S$free[a, b])
		expect_equal(as.numeric(m1$MZ$S$values[a, b]), mzWant[k])
		expect_false(m1$DZ$S$free[a, b])
		expect_equal(as.numeric(m1$DZ$S$values[a, b]), dzWant[k])
		expect_false(m1$MZ$A$free[b, a])
		expect_equal(as.numeric(m1$MZ$A$values[b, a]), 0)
		expect_true(is.na(m1$MZ$A$labels[b, a]))
		expect_false(m1$DZ$A$free[b, a])
		expect_equal(as.numeric(m1$DZ$A$values[b, a]), 0)
		expect_true(is.na(m1$DZ$A$labels[b, a]))
	}
})

test_that("umxDoCp honors autoRun", {
	data(docData)
	mzData = subset(docData, zygosity %in% c("MZFF", "MZMM"))
	dzData = subset(docData, zygosity %in% c("DZFF", "DZMM"))
	m1 = umxDoCp(var1Indicators = paste0("varA", 1:3), var2Indicators = paste0("varB", 1:3),
		mzData = mzData, dzData = dzData, autoRun = FALSE)
	expect_false(umx_has_been_run(m1))
})

test_that("umxTwinMaker exposes tryHard", {
	expect_true("tryHard" %in% names(formals(umxTwinMaker)))
})

test_that("umxTwinMaker validates every path, not just the last", {
	expect_error(umxTwinMaker("t", paths = list("nope", umxPath("a1")), autoRun = FALSE), "must be a umxPath")
	expect_error(umxTwinMaker("t", paths = list(umxPath("a1"), "nope"), autoRun = FALSE), "must be a umxPath")
})
