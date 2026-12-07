library(testthat)
library(umx)
library(OpenMx)

test_that("umxDoC prints fit only with pointer note", {
	oldSilent = umx_set_silent(FALSE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	data(docData)
	mzData = subset(docData, zygosity %in% c("MZFF", "MZMM"))
	dzData = subset(docData, zygosity %in% c("DZFF", "DZMM"))
	var1 = paste0("varA", 1:3)
	var2 = paste0("varB", 1:3)
	msgs = character(0)
	out = capture.output(d1 <- withCallingHandlers(umxDoC(var1 = var1, var2 = var2, mzData = mzData, dzData = dzData, causal = TRUE), message = function(m) {
		msgs <<- c(msgs, conditionMessage(m))
		invokeRestart("muffleMessage")
	}), type = "output")
	all = c(out, msgs)
	expect_true(any(grepl("Model Fit Summary", all, fixed = TRUE)))
	expect_true(any(grepl("call umxSummary() or plot()", all, fixed = TRUE)))
	expect_false(any(grepl("FacLoad", all, fixed = TRUE)))
	expect_false(any(grepl("Table: Means", all, fixed = TRUE)))
	expect_false(any(grepl("Table: Causal paths", all, fixed = TRUE)))
	expect_true(isS4(d1))
	dmsgs = character(0)
	directOut = capture.output(vis <- withVisible(s <- withCallingHandlers(umxSummaryDoC(d1), message = function(m) {
		dmsgs <<- c(dmsgs, conditionMessage(m))
		invokeRestart("muffleMessage")
	})), type = "output")
	directAll = c(directOut, dmsgs)
	expect_false(any(grepl("not complete yet", directAll, fixed = TRUE)))
	expect_true(any(grepl("Table: Means", directAll, fixed = TRUE)))
	expect_true(any(grepl("FacLoad", directAll, fixed = TRUE)))
	expect_false(vis$visible)
	expect_true(isS4(vis$value))
})

test_that("umxSummaryDoC list mode forwards args", {
	oldSilent = umx_set_silent(FALSE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	data(docData)
	mzData = subset(docData, zygosity %in% c("MZFF", "MZMM"))
	dzData = subset(docData, zygosity %in% c("DZFF", "DZMM"))
	var1 = paste0("varA", 1:3)
	var2 = paste0("varB", 1:3)
	d1 = umxDoC(var1 = var1, var2 = var2, mzData = mzData, dzData = dzData, causal = TRUE)
	lmsgs = character(0)
	lout = capture.output(withCallingHandlers(umxSummaryDoC(list(d1), zero.print = "ZERO"), message = function(m) {
		lmsgs <<- c(lmsgs, conditionMessage(m))
		invokeRestart("muffleMessage")
	}), type = "output")
	expect_true(any(grepl("Output for Model:", c(lout, lmsgs), fixed = TRUE)))
})

test_that("umxSummaryDoC shows stored intervals", {
	oldSilent = umx_set_silent(FALSE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	data(docData)
	mzData = subset(docData, zygosity %in% c("MZFF", "MZMM"))
	dzData = subset(docData, zygosity %in% c("DZFF", "DZMM"))
	var1 = paste0("varA", 1:3)
	var2 = paste0("varB", 1:3)
	d1 = umxDoC(var1 = var1, var2 = var2, mzData = mzData, dzData = dzData, causal = TRUE)
	tmsgs = character(0)
	tout = capture.output(withCallingHandlers(umxSummaryDoC(d1), message = function(m) {
		tmsgs <<- c(tmsgs, conditionMessage(m))
		invokeRestart("muffleMessage")
	}), type = "output")
	expect_true(any(grepl("no stored intervals", c(tout, tmsgs), fixed = TRUE)))
	out = d1@output
	out$confidenceIntervals = matrix(c(0.11, 0.42, 0.73, 1.11, 1.42, 1.73), nrow = 2, byrow = TRUE,
		dimnames = list(c("a2b", "as_r1c1"), c("lbound", "estimate", "ubound")))
	d1@output = out
	smsgs = character(0)
	sout = capture.output(withCallingHandlers(umxSummaryDoC(d1), message = function(m) {
		smsgs <<- c(smsgs, conditionMessage(m))
		invokeRestart("muffleMessage")
	}), type = "output")
	sall = c(sout, smsgs)
	expect_true(any(grepl("[0.11, 0.73]", sall, fixed = TRUE)))
	expect_true(any(grepl("[1.11, 1.73]", sall, fixed = TRUE)))
	expect_false(any(grepl("no stored intervals", sall, fixed = TRUE)))
	d1w = umxConfint(d1, parm = "as_r1c1", type = "wald")
	sp = summary(d1w)$parameters
	sprow = sp[sp$name == "as_r1c1", ]
	want = paste0("[", round(sprow$Estimate - qnorm(0.975) * sprow$Std.Error, 2), ", ", round(sprow$Estimate + qnorm(0.975) * sprow$Std.Error, 2), "]")
	wmsgs = character(0)
	wout = capture.output(withCallingHandlers(umxSummaryDoC(d1w), message = function(m) {
		wmsgs <<- c(wmsgs, conditionMessage(m))
		invokeRestart("muffleMessage")
	}), type = "output")
	expect_true(any(grepl(want, c(wout, wmsgs), fixed = TRUE)))
})

test_that("umxDoC bounds specifics at zero by default", {
	data(docData)
	mzData = subset(docData, zygosity %in% c("MZFF", "MZMM"))
	dzData = subset(docData, zygosity %in% c("DZFF", "DZMM"))
	m1 = umxDoC(var1Indicators = paste0("varA", 1:3), var2Indicators = paste0("varB", 1:3),
		mzData = mzData, dzData = dzData, causal = TRUE, autoRun = FALSE)
	for (m in list(m1$top$as, m1$top$cs, m1$top$es)) {
		expect_equal(diag(m$lbound), rep(0, 6))
	}
})

test_that("umxDoC boundDiag NULL restores unbounded specifics", {
	data(docData)
	mzData = subset(docData, zygosity %in% c("MZFF", "MZMM"))
	dzData = subset(docData, zygosity %in% c("DZFF", "DZMM"))
	m1 = umxDoC(var1Indicators = paste0("varA", 1:3), var2Indicators = paste0("varB", 1:3),
		mzData = mzData, dzData = dzData, causal = TRUE, autoRun = FALSE, boundDiag = NULL)
	for (m in list(m1$top$as, m1$top$cs)) {
		expect_true(all(is.na(diag(m$lbound))))
	}
	expect_equal(diag(m1$top$es$lbound), rep(1e-5, 6))
})

test_that("umxDoC default fit is admissible and matches the bounded optimum", {
	oldSilent = umx_set_silent(TRUE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	data(docData)
	docData = umx_scale_wide_twin_data(varsToScale = c(paste0("varA", 1:3), paste0("varB", 1:3)), data = docData, sep = "_T")
	mzData = subset(docData, zygosity %in% c("MZFF", "MZMM"))
	dzData = subset(docData, zygosity %in% c("DZFF", "DZMM"))
	m1 = umxDoC(var1Indicators = paste0("varA", 1:3), var2Indicators = paste0("varB", 1:3),
		mzData = mzData, dzData = dzData, causal = TRUE, autoRun = TRUE, tryHard = "no", optimizer = "SLSQP")
	specMin = min(diag(m1$top$as$values), diag(m1$top$cs$values), diag(m1$top$es$values))
	expect_gte(specMin, -1e-6)
	expect_equal(m1$output$Minus2LogLikelihood, 37542.38, tolerance = 0.5)
})

test_that("umxDoC notes specifics at the bound", {
	oldSilent = umx_set_silent(FALSE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	data(docData)
	docData = umx_scale_wide_twin_data(varsToScale = c(paste0("varA", 1:3), paste0("varB", 1:3)), data = docData, sep = "_T")
	mzData = subset(docData, zygosity %in% c("MZFF", "MZMM"))
	dzData = subset(docData, zygosity %in% c("DZFF", "DZMM"))
	expect_message(umxDoC(var1Indicators = paste0("varA", 1:3), var2Indicators = paste0("varB", 1:3),
		mzData = mzData, dzData = dzData, causal = TRUE, autoRun = TRUE, tryHard = "no", optimizer = "SLSQP"), "Heywood")
})
