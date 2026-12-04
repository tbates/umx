# library(testthat)
# library(umx)
# test_file("~/bin/umx/tests/testthat/test_umxFitAndReporting.r") 
# test_package("umx")

test_that("umxDiagnose works", {
	require(umx)
	data(demoOneFactor)
	manifests = names(demoOneFactor)

	m1 = umxRAM("One Factor", data = demoOneFactor, type = "cov",
		umxPath("G", to = manifests),
		umxPath(var = manifests),
		umxPath(var = "G", fixedAt = 1)
	)

	expect_error(umxDiagnose(m1), NA)
})

test_that("umxCompare works", {
	require(umx)
	data(demoOneFactor)
	manifests = names(demoOneFactor)

	m1 = umxRAM("One Factor", data = demoOneFactor, type = "cov",
		umxPath("G", to = manifests),
		umxPath(var = manifests),
		umxPath(var = "G", fixedAt = 1)
	)

	m2 = umxModify(m1, update = "G_to_x2", name = "drop_path_2_x2")
	expect_output(umxCompare(m1, m2))
	expect_error(umxCompare(m1, m2, report = "inline"), NA) # Add English-sentence descriptions
	expect_error(umxCompare(m1, m2, report = "html"), NA) # Open table in browser

	# Two comparison models
	m3 = umxModify(m2, update = "G_to_x3", name = "drop_path_2_x2_and_3")

	umxCompare(m1, c(m2, m3))
	umxCompare(m1, c(m2, m3), compareWeightedAIC = TRUE)
	expect_error(umxCompare(c(m1, m2), c(m2, m3), all = TRUE), NA)
})

test_that("umxEFA works", {
	require(umx)
	myVars = c("mpg", "disp", "hp", "wt", "qsec")
	m1 = umxEFA(name = "test", factors = 2, data = mtcars[, myVars])
	loadings(m1)
	expect_true(dim(loadings(m1))[1]==5)
})

test_that("umxSummary works", {
	require(umx)
	data(demoOneFactor)
	manifests = names(demoOneFactor)
	m1 = umxRAM("One Factor", data = demoOneFactor, type = "cov",
		umxPath("G", to = manifests),
		umxPath(var = manifests),
		umxPath(var = "G", fixedAt = 1)
	)
	umxSummary(m1, std = TRUE)
	# output as latex
	umx_set_table_format("latex")
	umxSummary(m1, std = TRUE)
	umx_set_table_format("markdown")
	# output as raw
	umxSummary(m1, std = FALSE)
	# switch to a raw data model
	m1 = umxRAM("One Factor", data = demoOneFactor[1:100, ],
		umxPath("G", to = manifests),
		umxPath(v.m. = manifests),
		umxPath(v1m0 = "G")
	)
	expect_error(regex= NA, {umxSummary(m1, std = TRUE, filter = "NS")})

	# Test fallback logic in umxSummary when reference models/fit indices are not available
	m2 = mxModel("fact", type="RAM", manifestVars=manifests, latentVars="G",
		mxPath("G", to = manifests),
		mxPath(manifests, arrows = 2),
		mxPath("G", arrows = 2, free = FALSE, values = 1),
		mxData(cov(demoOneFactor), type = "cov", numObs=500)
	)
	m2 = suppressWarnings(mxRun(m2, silent = TRUE))
	expect_error(umxSummary(m2), NA)
})

test_that("umxSummaryACE works", {
	require(umx)
	data(twinData)
	selDVs = c("bmi1", "bmi2")
	mzData = subset(twinData, zygosity == "MZFF")
	dzData = subset(twinData, zygosity == "DZFF")
	m1 = umxACE(selDVs = "bmi", sep="", dzData = dzData, mzData = mzData)
	out = capture.output(umxSummary(m1))
	expect_true(any(grepl("Model Fit Summary", out)))
	expect_true(any(grepl("-2LL", out)))
	expect_true(any(grepl("AIC", out)))
	expect_true(any(grepl("BIC", out)))
	expect_true(any(grepl("EP", out)))
	umxSummaryACE(m1, file = NA);
	umxSummaryACE(m1, file = "name", std = TRUE)
	expect_error(regex = NA, {umxSummaryACE(m1, returnStd = TRUE)})
})

test_that("umxSummaryACE uncertainty shows stored, computed, and SE intervals", {
	require(umx)
	data(twinData)
	mzData = twinData[twinData$zygosity %in% "MZFF", ][1:40, ]
	dzData = twinData[twinData$zygosity %in% "DZFF", ][1:40, ]
	# Silent mode leaks across files in full-suite runs; force it off (restored on exit)
	oldSilent = umx_set_silent(FALSE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	fitMsg = testthat::capture_messages(m1 <- umxACE(selDVs = "ht", sep = "", dzData = dzData, mzData = mzData))
	# fit-time summary tips but never computes
	expect_true(any(grepl("no stored intervals", fitMsg, fixed = TRUE)))
	# default with no stored intervals: bare tables plus a tip, nothing computed
	defaultMsg = testthat::capture_messages(defaultOut <- capture.output(umxSummaryACE(m1, file = NA)))
	expect_true(any(grepl("no stored intervals", defaultMsg, fixed = TRUE)))
	expect_false(any(grepl("[", defaultOut, fixed = TRUE)))
	# stored intervals paste into the main table without recomputing
	CIlist = matrix(c(0.54, 0.70, 0.96), nrow = 1, dimnames = list("top.a_std[1,1]", c("lbound", "estimate", "ubound")))
	m1@output$confidenceIntervals = CIlist
	storedMsg = testthat::capture_messages(storedOut <- capture.output(umxSummaryACE(m1, file = NA)))
	expect_false(any(grepl("on the fly", storedMsg, fixed = TRUE)))
	expect_true(any(grepl("0.7 [0.54, 0.96]", storedOut, fixed = TRUE)))
	# none shows bare estimates, as does the deprecated alias
	bareOut = capture.output(umxSummaryACE(m1, file = NA, uncertainty = "none"))
	expect_false(any(grepl("[", bareOut, fixed = TRUE)))
	aliasOut = capture.output(umxSummaryACE(m1, file = NA, CIs = FALSE))
	expect_false(any(grepl("[", aliasOut, fixed = TRUE)))
	# foreign stored rows are ignored, not fatal
	CIlist = rbind(CIlist, matrix(c(0, 0, 0), nrow = 1, dimnames = list("top.expMean[1,1]", c("lbound", "estimate", "ubound"))))
	m1@output$confidenceIntervals = CIlist
	expect_error(umxSummaryACE(m1, file = NA), regex = NA)
	# SE shows est (se)
	seMsg = testthat::capture_messages(seOut <- capture.output(umxSummaryACE(m1, file = NA, uncertainty = "SE")))
	seShown = any(grepl("[0-9] \\([0-9]", seOut))
	seExplained = any(grepl("umxSummary note", seMsg, fixed = TRUE))
	expect_true(seShown || seExplained)
})

test_that("xmu_dot_maker coerces logical/NULL file (options umx_auto_plot = FALSE)", {
	require(umx)
	# Minimal model shell for model$name only
	m = mxModel("dotTest")
	dg = "digraph G {\n a;\n}\n"

	# FALSE / NULL must not hit cat(..., file = FALSE) or grViz
	expect_error(regex = NA, {
		out = umx:::xmu_dot_maker(m, file = FALSE, digraph = dg, strip_zero = FALSE)
	})
	expect_error(regex = NA, {
		out = umx:::xmu_dot_maker(m, file = NULL, digraph = dg, strip_zero = FALSE)
	})
	expect_error(regex = NA, {
		out = umx:::xmu_dot_maker(m, file = NA, digraph = dg, strip_zero = FALSE)
	})

	# Integration: summary with options(umx_auto_plot = FALSE)
	oldPlot = getOption("umx_auto_plot")
	on.exit(options(umx_auto_plot = oldPlot), add = TRUE)
	options(umx_auto_plot = FALSE)
	data(twinData)
	mzData = subset(twinData, zygosity == "MZFF")
	dzData = subset(twinData, zygosity == "DZFF")
	m1 = umxACE(selDVs = "bmi", sep = "", dzData = dzData, mzData = mzData, autoRun = TRUE)
	expect_error(umxSummaryACE(m1), regex = NA)
})

test_that("umxPlotACE works", {
	require(umx)
	data(twinData)
	selDVs = c("bmi1", "bmi2")
	mzData = subset(twinData, zygosity == "MZFF")
	dzData = subset(twinData, zygosity == "DZFF")
	m1 = umxACE("plotACE example", selDVs = "bmi", dzData = dzData, mzData = mzData, sep = "")
	 # don't standardize
	 expect_error(plot(m1, std = FALSE), regex = NA)
})

test_that("umxPlotACE uncertainty shows SE and CI without touching the model", {
	require(umx)
	data(twinData)
	mzData = subset(twinData, zygosity == "MZFF")
	dzData = subset(twinData, zygosity == "DZFF")
	# Silent mode leaks across files in full-suite runs; force it off (restored on exit)
	oldSilent = umx_set_silent(FALSE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	m1 = umxACE(selDVs = "bmi", sep = "", dzData = dzData, mzData = mzData)
	# default equals explicit none; junk level errors fast
	expect_identical(umxPlotACE(m1, file = NA), umxPlotACE(m1, file = NA, uncertainty = "none"))
	expect_error(umxPlotACE(m1, file = NA, uncertainty = "bogus"))
	# SE shows est (se); the model keeps no stored table (fresh lives on a plot-local copy)
	expect_false(grepl("\n(", umxPlotACE(m1, file = NA), fixed = TRUE))
	seMsg = testthat::capture_messages(digraphSE <- umxPlotACE(m1, file = NA, uncertainty = "SE"))
	seShown = grepl("\n(", digraphSE, fixed = TRUE)
	seExplained = any(grepl("umxPlotACE note", seMsg, fixed = TRUE))
	expect_true(seShown || seExplained)
	expect_null(m1$output$confidenceIntervals)
	# CI with nothing stored tips and stays bare
	ciBareMsg = testthat::capture_messages(digraphCIbare <- umxPlotACE(m1, file = NA, uncertainty = "CI"))
	expect_true(any(grepl("no stored intervals", ciBareMsg, fixed = TRUE)))
	expect_false(grepl("\n[", digraphCIbare, fixed = TRUE))
	# CI shows a stored row; SE never shows it as an interval (one type per plot)
	m1@output$confidenceIntervals = matrix(c(0.54, 0.70, 0.96), nrow = 1, dimnames = list("top.a_std[1,1]", c("lbound", "estimate", "ubound")))
	expect_match(umxPlotACE(m1, file = NA, uncertainty = "CI"), "0\\.70\\s*\n\\[0\\.54, 0\\.96\\]")
	# std = FALSE stays bare (reference behavior for the CP/IP gate)
	expect_false(grepl("\n[", umxPlotACE(m1, std = FALSE, file = NA), fixed = TRUE))
	seStoredMsg = testthat::capture_messages(digraphSE2 <- umxPlotACE(m1, file = NA, uncertainty = "SE"))
	expect_false(grepl("0\\.70\\s*\n\\[0\\.54, 0\\.96\\]", digraphSE2))
})

test_that("umxSummaryGxE works", {
	require(umx)
	data(twinData) 
	twinData$age1 = twinData$age2 = twinData$age
	selDVs  = c("bmi1", "bmi2")
	selDefs = c("age1", "age2")
	selVars = c(selDVs, selDefs)
	mzData  = subset(twinData, zygosity == "MZFF", selVars)
	dzData  = subset(twinData, zygosity == "DZMM", selVars)
	# Exclude cases with missing Def
	mzData = mzData[!is.na(mzData[selDefs[1]]) & !is.na(mzData[selDefs[2]]),]
	dzData = dzData[!is.na(dzData[selDefs[1]]) & !is.na(dzData[selDefs[2]]),]
	m1 = umxGxE(selDVs = "bmi", selDefs = "age", sep="", dzData = dzData, mzData = mzData, tryHard="yes")
	# Plot Moderation
	umxSummary(m1)
	umxSummaryGxE(m1, location = "topright", gg=FALSE)
	umxSummaryGxE(m1, location = "left")
	umxSummaryGxE(m1, location = c(.1, .9))
	# html report uses the standard styled table: console output, no files written
	beforeFiles = list.files()
	htmlOut = capture.output(umxSummaryGxE(m1, location = "topright", gg = FALSE, report = "html"))
	expect_true(any(grepl("<table", htmlOut, fixed = TRUE)))
	expect_false(any(c("GxEplot", "GxEplot.html", "GxE.html", "name") %in% list.files()))
	expect_identical(setdiff(list.files(), beforeFiles), character(0))
	expect_error(umxSummaryGxE(m1, separateGraphs = FALSE), regex = NA)
})

test_that("umxSummaryIP works", {
	require(umx)
	data(GFF) # family function and well-being data
	mzData = subset(GFF, zyg_2grp == "MZ")
	dzData = subset(GFF, zyg_2grp == "DZ")
	selDVs = c("hap", "sat", "AD") # These will be expanded into "hap_T1" "hap_T2" etc.
	m1 = umxIP(selDVs = selDVs, sep = "_T", dzData = dzData, mzData = mzData)
	expect_error(umxSummaryIP(m1), regex = NA)
	expect_warning(umxSummaryIP(m1, file = NA, std = FALSE), "always standardized")
	expect_error(plot(m1), regex = NA)
})

test_that("umxSummaryIP uncertainty shows stored, computed, and SE intervals", {
	require(umx)
	data(twinData)
	mzData = twinData[twinData$zygosity %in% "MZFF", ][1:40, ]
	dzData = twinData[twinData$zygosity %in% "DZFF", ][1:40, ]
	# Silent mode leaks across files in full-suite runs; force it off (restored on exit)
	oldSilent = umx_set_silent(FALSE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	fitMsg = testthat::capture_messages(m1 <- umxIP(selDVs = c("ht", "wt"), sep = "", dzData = dzData, mzData = mzData, tryHard="yes"))
	# fit-time summary tips but never computes
	expect_true(any(grepl("no stored intervals", fitMsg, fixed = TRUE)))
	# default with no stored intervals: bare tables plus a tip, nothing computed
	defaultMsg = testthat::capture_messages(defaultOut <- capture.output(umxSummaryIP(m1, file = NA)))
	expect_true(any(grepl("no stored intervals", defaultMsg, fixed = TRUE)))
	expect_false(any(grepl("[", defaultOut, fixed = TRUE)))
	# stored intervals paste into the tables without recomputing
	CIlist = matrix(c(0.54, 0.70, 0.96), nrow = 1, dimnames = list("top.ai_std[1,1]", c("lbound", "estimate", "ubound")))
	m1@output$confidenceIntervals = CIlist
	storedMsg = testthat::capture_messages(storedOut <- capture.output(umxSummaryIP(m1, file = NA)))
	expect_false(any(grepl("on the fly", storedMsg, fixed = TRUE)))
	expect_true(any(grepl("0.7 [0.54, 0.96]", storedOut, fixed = TRUE)))
	# none shows bare estimates, as does the deprecated alias
	bareOut = capture.output(umxSummaryIP(m1, file = NA, uncertainty = "none"))
	expect_false(any(grepl("[", bareOut, fixed = TRUE)))
	aliasOut = capture.output(umxSummaryIP(m1, file = NA, CIs = FALSE))
	expect_false(any(grepl("[", aliasOut, fixed = TRUE)))
	# SE shows est (se)
	seMsg = testthat::capture_messages(seOut <- capture.output(umxSummaryIP(m1, file = NA, uncertainty = "SE")))
	seShown = any(grepl("[0-9] \\([0-9]", seOut))
	seExplained = any(grepl("umxSummary note", seMsg, fixed = TRUE))
	expect_true(seShown || seExplained)
})

test_that("umxPlotIP uncertainty shows SE and CI matching the summary", {
	require(umx)
	data(twinData)
	mzData = twinData[twinData$zygosity %in% "MZFF", ][1:40, ]
	dzData = twinData[twinData$zygosity %in% "DZFF", ][1:40, ]
	# Silent mode leaks across files in full-suite runs; force it off (restored on exit)
	oldSilent = umx_set_silent(FALSE)
	on.exit(umx_set_silent(oldSilent), add = TRUE)
	m1 = umxIP(selDVs = c("ht", "wt"), sep = "", dzData = dzData, mzData = mzData, tryHard="yes")
	# default equals explicit none; junk level errors fast
	expect_identical(umxPlotIP(m1, file = NA), umxPlotIP(m1, file = NA, uncertainty = "none"))
	expect_error(umxPlotIP(m1, file = NA, uncertainty = "bogus"))
	expect_false(grepl("\n(", umxPlotIP(m1, file = NA), fixed = TRUE))
	expect_false(grepl("\n[", umxPlotIP(m1, file = NA), fixed = TRUE))
	# SE shows est (se); the model keeps no stored table (fresh lives on a plot-local copy)
	seMsg = testthat::capture_messages(digraphSE <- umxPlotIP(m1, file = NA, uncertainty = "SE"))
	seShown = grepl("\n(", digraphSE, fixed = TRUE)
	seExplained = any(grepl("umxPlotIP note", seMsg, fixed = TRUE))
	expect_true(seShown || seExplained)
	expect_null(m1$output$confidenceIntervals)
	# CI shows stored intervals only: with nothing stored, a tip and a bare diagram
	ciMsg = testthat::capture_messages(digraphCI <- umxPlotIP(m1, file = NA, uncertainty = "CI"))
	expect_true(any(grepl("no stored intervals", ciMsg, fixed = TRUE)))
	expect_false(grepl("\n[", digraphCI, fixed = TRUE))
	# plot and summary SEs agree (shared fresh table, same rounding)
	sumMsg = testthat::capture_messages(sumText <- paste(capture.output(umxSummaryIP(m1, file = NA, uncertainty = "SE")), collapse = "\n"))
	normDots = function(z){ gsub("(^|\\()\\.", "\\10.", z) }
	plotPairs = normDots(gsub("\n| ", "", regmatches(digraphSE, gregexpr("[0-9]*\\.[0-9]+\\n\\([0-9.]+\\)", digraphSE))[[1]]))
	sumPairs = normDots(gsub(" ", "", regmatches(sumText, gregexpr("[0-9]+\\.[0-9]+ \\([0-9.]+\\)", sumText))[[1]]))
	expect_true(length(intersect(plotPairs, sumPairs)) > 0 || seExplained)
	# CI shows a stored row
	m1@output$confidenceIntervals = matrix(c(0.15, 0.45, 0.75), nrow = 1, dimnames = list("top.ai_std[1,1]", c("lbound", "estimate", "ubound")))
	expect_match(umxPlotIP(m1, file = NA, uncertainty = "CI"), "0\\.45\\s*\n\\[0\\.15, 0\\.75\\]")
	# std = FALSE stays bare: standardized intervals are never pasted on raw diagrams
	expect_false(grepl("\n[", umxPlotIP(m1, std = FALSE, file = NA), fixed = TRUE))
	expect_false(grepl("\n[", umxPlotIP(m1, std = FALSE, file = NA, uncertainty = "CI"), fixed = TRUE))
	digRawSE = umxPlotIP(m1, std = FALSE, file = NA, uncertainty = "SE")
	expect_false(grepl("\n[", digRawSE, fixed = TRUE))
	expect_false(grepl("\n(", digRawSE, fixed = TRUE))
})

test_that("umxExpCov works", {
	require(umx)
	data(demoOneFactor)
	manifests = names(demoOneFactor)

	m1 = umxRAM("One Factor", data = demoOneFactor, type = "cov",
		umxPath("G", to = manifests),
		umxPath(var = manifests),
		umxPath(var = "G", fixedAt = 1)
	)
	vcov(m1) # supplied by OpenMx
	
	expect_error(umxExpCov(m1, digits = 3), regex = NA)

})

test_that("umxParameters works", {
	require(umx)
	data(demoOneFactor)
	manifests = names(demoOneFactor)

	m1 = umxRAM("One Factor", data = demoOneFactor, type = "cov",
		umxPath("G", to = manifests),
		umxPath(var = manifests),
		umxPath(var = "G", fixedAt = 1)
	)
	umxParameters(m1, "below", b= .1)
	# Parameters with values above .5
	umxParameters(m1, "above", b= .5)
	# Parameters with values below .1 and containing "_to_" in their label
	expect_message(umxParameters(m1, "below", b= .1, patt="_to_"), "Nothing found matching pattern")
})

test_that("umxExpMeans works", {
	require(umx)
	data(demoOneFactor)
	manifests = names(demoOneFactor)
	
	m1 = umxRAM("One Factor", data = demoOneFactor,
		umxPath("G", to = manifests),
		umxPath(v.m. = manifests),
		umxPath(v1m0 = "G")
	)
	
	umxExpMeans(m1)
	expect_error(umxExpMeans(m1, digits = 3), regex = NA)
})

test_that("umx_print works", {
	require(umx)
	data(mtcars)
	# warn to set report="html"                                   
	expect_output(umx_print(mtcars[1:10,], file = "html"), regexp="polite")
})

test_that("umxMI works", {
	require(umx)
	data(demoOneFactor)
	manifests = names(demoOneFactor)
	
	m1 = umxRAM("One Factor", data = demoOneFactor,
		umxPath("G", to = manifests),
		umxPath(v.m. = manifests),
		umxPath(v1m0 = "G")
	)
	
	# umxMI(m1, full=FALSE)
})

test_that("RMSEA works", {
	data(demoOneFactor)
	manifests = names(demoOneFactor)
	
	m1 = umxRAM("One Factor", data = demoOneFactor, type= "cov",
		umxPath("G", to = manifests),
		umxPath(var = manifests),
		umxPath(var = "G", fixedAt = 1.0)
	)
	tmp = summary(m1)
	# Qualified: psych::RMSEA (attached by earlier files in suite runs) masks umx::RMSEA and rejects model input
	expect_error(umx::RMSEA(tmp), regex = NA)
})

test_that("umxSummary works on supermodels", {
	require(umx)
	data(demoOneFactor)
	manifests = names(demoOneFactor)
	
	m1 = umxRAM("m1", data = demoOneFactor, type = "cov",
		umxPath("G", to = manifests),
		umxPath(var = manifests),
		umxPath(var = "G", fixedAt = 1)
	)
	m1 = umxModify(m1, regex = "*", newlabels = "m1_\\1", autoRun = FALSE)
	
	m2 = umxRAM("m2", data = demoOneFactor, type = "cov",
		umxPath("G", to = manifests),
		umxPath(var = manifests),
		umxPath(var = "G", fixedAt = 1)
	)
	m2 = umxModify(m2, regex = "*", newlabels = "m2_\\1", autoRun = FALSE)
	
	super = umxSuperModel("supermodel", m1, m2)
	expect_error(umxSummary(super), NA)
})

test_that("umx_aggregate works with multiple variables", {
	require(umx)
	# Single DV
	res_single = umx_aggregate(mpg ~ cyl, data = mtcars, report = "txt")
	expect_s3_class(res_single, "data.frame")
	expect_equal(ncol(res_single), 2)
	expect_true("4 (n = 11)" %in% res_single$cyl)
	
	# Multiple DVs via cbind (Table 1 style: transposed)
	res_multiple = umx_aggregate(cbind(mpg, qsec) ~ cyl, data = mtcars, report = "txt")
	expect_s3_class(res_multiple, "data.frame")
	expect_equal(ncol(res_multiple), 4) # Variable + 3 groups
	expect_named(res_multiple, c("Variable", "4 (n = 11)", "6 (n = 7)", "8 (n = 14)"))
	expect_equal(res_multiple$Variable, c("mpg", "qsec"))
	
	# Multiple DVs via addition (Table 1 style: transposed)
	res_add = umx_aggregate(mpg + qsec ~ cyl, data = mtcars, report = "txt")
	expect_s3_class(res_add, "data.frame")
	expect_equal(ncol(res_add), 4) # Variable + 3 groups
	expect_named(res_add, c("Variable", "4 (n = 11)", "6 (n = 7)", "8 (n = 14)"))
	expect_equal(res_add$Variable, c("mpg", "qsec"))
	
	# Markdown report format
	res_md = umx_aggregate(cbind(mpg, qsec) ~ cyl, data = mtcars, report = "markdown")
	expect_type(res_md, "character")
	
	# String output format
	res_str = umx_aggregate(mpg ~ cyl, data = mtcars, output = "string", report = "txt")
	expect_type(res_str, "character")
	expect_equal(length(res_str), 3)
	expect_true(grepl("4: mpg was \\(n = 11:", res_str[1]))
	
	res_str_multiple = umx_aggregate(cbind(mpg, qsec) ~ cyl, data = mtcars, output = "string", report = "txt")
	expect_type(res_str_multiple, "character")
	expect_equal(length(res_str_multiple), 6) # 3 cyl groups * 2 variables

	# Dynamic One column generation with multiple DVs (Table 1 style)
	res_one = umx_aggregate(cbind(mpg, qsec) ~ One, data = mtcars, report = "txt")
	expect_s3_class(res_one, "data.frame")
	expect_equal(ncol(res_one), 2) # Variable + 1 group
	expect_named(res_one, c("Variable", "1 (n = 32)"))
	expect_equal(res_one$Variable, c("mpg", "qsec"))
})

test_that("umxPlotPredict works", {
	require(umx)
	data(mtcars)
	tmp = lm(mpg ~ wt, data = mtcars)
	predVals = predict(tmp)
	obsVals = mtcars$mpg
	# NULL defaults guess upper-left and print the guess
	out = capture.output(umxPlotPredict(tmp))
	p = umxPlotPredict(tmp)
	expect_true(ggplot2::is_ggplot(p))
	expect_true(any(grepl("r2x= ", out, fixed = TRUE)))
	expect_true(any(grepl("r2y= ", out, fixed = TRUE)))
	grobLayer = p$layers[[3]]$geom_params
	expect_equal(grobLayer$xmin, min(predVals) + 0.05 * (max(predVals) - min(predVals)))
	expect_equal(grobLayer$ymin, max(obsVals) - 0.05 * (max(obsVals) - min(obsVals)))
	expect_true(grobLayer$xmin < median(predVals))
	expect_true(grobLayer$ymin > median(obsVals))
	# label is a draw_label expression carrying font and size
	expect_true(inherits(p$layers[[3]]$geom, "GeomCustomAnn"))
	expect_true(is.expression(grobLayer$grob$label))
	expect_equal(grobLayer$grob$gp$fontsize, 13)
	expect_equal(grobLayer$grob$gp$fontfamily, "Times")
	expect_match(deparse(grobLayer$grob$label), "italic(r)", fixed = TRUE)
	rVal = round(summary(tmp)$adj.r.squared^.5, 2)
	expect_match(deparse(grobLayer$grob$label), format(rVal), fixed = TRUE)
	# points borrow the visreg look: small and mid-dark gray
	expect_equal(p$layers[[1]]$aes_params$size, 0.8)
	expect_equal(p$layers[[1]]$aes_params$colour, "gray50")
	# rsq = TRUE labels R-squared instead of r
	p2 = umxPlotPredict(tmp, rsq = TRUE, r2x = 25, r2y = 15)
	expect_match(deparse(p2$layers[[3]]$geom_params$grob$label), "italic(R)", fixed = TRUE)
	# explicit coordinates are respected and stay silent
	outExplicit = capture.output(umxPlotPredict(tmp, r2x = 25, r2y = 15))
	p3 = umxPlotPredict(tmp, r2x = 25, r2y = 15)
	expect_equal(length(outExplicit), 0)
	expect_equal(p3$layers[[3]]$geom_params$xmin, 25)
	expect_equal(p3$layers[[3]]$geom_params$ymin, 15)
	# a single NULL is guessed while the explicit value is kept and echoed
	outMixed = capture.output(umxPlotPredict(tmp, r2x = 25))
	p4 = umxPlotPredict(tmp, r2x = 25)
	expect_true(any(grepl("r2x= 25", outMixed, fixed = TRUE)))
	expect_equal(p4$layers[[3]]$geom_params$xmin, 25)
	expect_true(p4$layers[[3]]$geom_params$ymin > median(obsVals))
	# the plot renders without error
	expect_error(ggplot2::ggplot_build(p), NA)
})

test_that("geometric_mean works", {
	require(umx)
	# formula identities from the statistical definition
	expect_equal(geometric_mean(c(50, 100)), sqrt(50 * 100))
	expect_equal(geometric_mean(c(50, 100)), exp(mean(log(c(50, 100)))))
	# documented goldens
	expect_equal(geometric_mean(c(1.02, 1.03, 1.1)), 1.049, tolerance = 1e-3)
	v = c(1, 149, 500)
	expect_equal(round(c(geometric_mean(v), mean(v), median(v)), 0), c(42, 217, 149))
	# reciprocal duality
	expect_equal(1 / geometric_mean(c(100, 50)), geometric_mean(c(1/100, 1/50)))
	# missing data: dropped by default, propagated with na.rm = FALSE
	expect_equal(geometric_mean(c(50, 100, NA)), geometric_mean(c(50, 100)))
	expect_true(is.na(geometric_mean(c(50, 100, NA), na.rm = FALSE)))
	# a 30% gain, a 20% gain, and a 30% loss
	expect_equal(geometric_mean(c(1.3, 1.2, 0.7)), exp(mean(log(c(1.3, 1.2, 0.7)))))
	# non-positive input is an error, even alongside NAs
	expect_error(geometric_mean(c(1.3, 1.2, -0.3)), "0.7, not -0.3")
	expect_error(geometric_mean(c(1.3, 1.2, -0.3)), "-0.3 at position 3")
	expect_error(geometric_mean(c(0, 1)), "zeros are not allowed")
	expect_error(geometric_mean(c(50, -100, NA)), "-100 at position 2")
})

test_that("harmonic_mean works", {
	require(umx)
	# formula identities from the statistical definition
	expect_equal(harmonic_mean(c(33, 23)), 2 / (1/33 + 1/23))
	expect_equal(harmonic_mean(c(33, 23)), 1 / mean(1 / c(33, 23)))
	# documented goldens
	expect_equal(harmonic_mean(c(1, 10)), 2 / (1/1 + 1/10))
	expect_equal(harmonic_mean(c(1, 10)), 1.818182, tolerance = 1e-6)
	w = c(.2, .8)
	expect_equal(harmonic_mean(c(33, 23), weights = w), sum(w) / sum(w / c(33, 23)))
	# missing data: dropped by default, propagated with na.rm = FALSE
	expect_equal(harmonic_mean(c(33, 23, NA)), harmonic_mean(c(33, 23)))
	expect_true(is.na(harmonic_mean(c(33, 23, NA), na.rm = FALSE)))
	expect_true(is.na(harmonic_mean(c(33, 23, NA), weights = c(.2, .3, .5), na.rm = FALSE)))
	# with weights, incomplete cases drop together so x and weights stay aligned
	expect_equal(harmonic_mean(c(33, NA, 23), weights = c(.2, .3, .5)), harmonic_mean(c(33, 23), weights = c(.2, .5)))
	expect_equal(harmonic_mean(c(33, NA, 23), weights = c(.2, .3, .5)), 25.18, tolerance = 1e-2)
	expect_equal(harmonic_mean(c(33, 23), weights = c(.2, NA)), 33)
	# a zero weight drops that one observation; the rest are unchanged
	expect_equal(harmonic_mean(c(10, 20), weights = c(1, 0)), 10)
	# error contract
	expect_error(harmonic_mean(c(33, -23)), "-23 at position 2")
	expect_error(harmonic_mean(c(33, -23, NA)), "positive rate or ratio")
	expect_error(harmonic_mean(c(33, 0)), "reciprocal of 0")
	expect_error(harmonic_mean(c(33, 23), weights = c(.2, .3, .5)), "length 3")
	expect_error(harmonic_mean(c(33, 23), weights = c(.2, .3, .5)), "length 2")
	expect_error(harmonic_mean(c(10, 20), weights = c(1, -0.5)), "negative weights")
	expect_error(harmonic_mean(c(10, 20), weights = c(0, 0)), "sum to 0")
	expect_warning(got <- harmonic_mean(c(NA_real_, NA_real_)), "no non-missing")
	expect_true(is.na(got))
})

test_that("umxPlot single-x picks bar or density, upgrades vectors", {
	p = umxPlot(data = runif(100))
	expect_equal(p$labels$x, "x")
	expect_equal(class(p$layers[[1]]$stat)[1], "StatDensity")
	d = ggplot2::ggplot_build(p)$data[[1]]
	expect_true(all(d$y >= 0))

	p = umxPlot(x = "cyl", data = mtcars)
	expect_equal(class(p$layers[[1]]$stat)[1], "StatCount")

	p = umxPlot(data = factor(c("a", "b", "a")))
	expect_equal(p$labels$x, "x")
	expect_equal(class(p$layers[[1]]$stat)[1], "StatCount")

	p = umxPlot(data = sample(1:5, 200, TRUE))
	expect_equal(class(p$layers[[1]]$stat)[1], "StatCount")

	p = umxPlot(data = 1:500)
	expect_equal(class(p$layers[[1]]$stat)[1], "StatDensity")

	p = umxPlot(data = rep(1:12, 5))
	expect_equal(class(p$layers[[1]]$stat)[1], "StatCount")
	p = umxPlot(data = rep(1:13, 5))
	expect_equal(class(p$layers[[1]]$stat)[1], "StatDensity")

	p = umxPlot(x = "mpg", data = mtcars, type = "histogram")
	expect_equal(class(p$layers[[1]]$stat)[1], "StatBin")
	p = umxPlot(x = "cyl", data = mtcars, type = "density")
	expect_equal(class(p$layers[[1]]$stat)[1], "StatDensity")

	p = umxPlot(mpg ~ wt, data = mtcars)
	expect_equal(class(p$layers[[1]]$stat)[1], "StatSmooth")
})

test_that("xmu_aic_weights_table reports weights as a markdown table", {
	lead = "Conditional AIC probability {Wagenmakers, 2004, 192-196} indicated relative model support as follows:"
	got = xmu_aic_weights_table(c("Nonscalar", "Scalar", "Homogeneity"), c(100, 100, 102.77))
	gotLines = strsplit(got, "\n", fixed = TRUE)[[1]]
	# lead line, then a 3-line pipe table
	expect_identical(gotLines[1], lead)
	expect_identical(length(gotLines), 4L)
	# header names in order, weights computed from the AICs
	expect_true(grepl("| Nonscalar| Scalar| Homogeneity|", gotLines[2], fixed = TRUE))
	expect_true(grepl("0.44", gotLines[4], fixed = TRUE))
	expect_true(grepl("0.11", gotLines[4], fixed = TRUE))
	# table body is what kable makes of the rounded weights
	wantFrame = data.frame(Nonscalar = 0.44, Scalar = 0.44, Homogeneity = 0.11, check.names = FALSE)
	expect_identical(gotLines[2:4], as.character(knitr::kable(wantFrame, format = "pipe")))
})

test_that("umxWeightedAIC reports weights as a markdown table", {
	l1 = lm(mpg ~ wt + disp, data = mtcars)
	l2 = lm(mpg ~ wt, data = mtcars)
	wMsg = testthat::capture_messages(best <- umxWeightedAIC(models = list(l1, l2)))
	expect_true(inherits(best, "lm"))
	expect_true(any(grepl("| Model 1| Model 2|", wMsg, fixed = TRUE)))
})
