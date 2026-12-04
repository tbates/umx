library(testthat)
library(umx)
library(OpenMx)

test_that("plot honors format for ACE models", {
	data(twinData)
	mzData = subset(twinData, zygosity == "MZFF")
	dzData = subset(twinData, zygosity == "DZFF")
	m1 = umxACE("plotfmt_ace", selDVs = "bmi", dzData = dzData, mzData = mzData, sep = "")
	oldFormat = umx_set_plot_format(silent = TRUE)
	on.exit(umx_set_plot_format(oldFormat), add = TRUE)
	umx_set_plot_format("DiagrammeR")
	d = plot(m1, format = "graphviz", file = NA)
	expect_true(startsWith(d, "digraph"))
	expect_equal(umx_set_plot_format(silent = TRUE), "DiagrammeR")
	expect_error(plot(m1, format = "bogus", file = NA), "should be one of")
})

test_that("plot honors format for RAM models", {
	data(demoOneFactor)
	v = names(demoOneFactor)[1:3]
	m1 = umxRAM("plotfmt_ram", data = demoOneFactor[, v], type = "cov", autoRun = FALSE,
		umxPath("G", to = v),
		umxPath(var = v),
		umxPath(var = "G", fixedAt = 1)
	)
	m1 = mxRun(m1, silent = TRUE)
	oldFormat = umx_set_plot_format(silent = TRUE)
	on.exit(umx_set_plot_format(oldFormat), add = TRUE)
	umx_set_plot_format("DiagrammeR")
	d = plot(m1, format = "graphviz", file = NA)
	expect_true(startsWith(d, "digraph"))
	expect_equal(umx_set_plot_format(silent = TRUE), "DiagrammeR")
	expect_error(plot(m1, format = "bogus", file = NA), "should be one of")
})

test_that("plot passes format through multigroup recursion", {
	data(demoOneFactor)
	v = names(demoOneFactor)[1:3]
	mkGroup = function(name, d) {
		umxRAM(name, data = d[, v], autoRun = FALSE,
			umxPath("G", to = v),
			umxPath(v.m. = v),
			umxPath(v1m0 = "G")
		)
	}
	mg = umxSuperModel("plotfmt_mg", mkGroup("g1", demoOneFactor[1:250, ]), mkGroup("g2", demoOneFactor[251:500, ]))
	oldFormat = umx_set_plot_format(silent = TRUE)
	on.exit(umx_set_plot_format(oldFormat), add = TRUE)
	umx_set_plot_format("DiagrammeR")
	plot(mg, format = "graphviz", file = NA)
	expect_equal(umx_set_plot_format(silent = TRUE), "DiagrammeR")
})

test_that("plot returns one widget per submodel for multigroup models", {
	# Defect: multigroup branch discarded each submodel widget, so R.app showed the help notes but no diagrams
	data(demoOneFactor)
	v = names(demoOneFactor)[1:3]
	mkGroup = function(name, d) {
		umxRAM(name, data = d[, v], autoRun = FALSE,
			umxPath("G", to = v),
			umxPath(v.m. = v),
			umxPath(v1m0 = "G")
		)
	}
	mg = umxSuperModel("plotmg_widgets", mkGroup("g1", demoOneFactor[1:250, ]), mkGroup("g2", demoOneFactor[251:500, ]))
	oldFormat = umx_set_plot_format(silent = TRUE)
	on.exit(umx_set_plot_format(oldFormat), add = TRUE)
	umx_set_plot_format("DiagrammeR")
	plots = plot(mg, format = "DiagrammeR")
	expect_equal(length(plots), 2)
	for(p in plots){
		expect_true(inherits(p, "htmlwidget"))
	}
})

test_that("multigroup plot emits one note naming plot.MxModel", {
	data(demoOneFactor)
	v = names(demoOneFactor)[1:3]
	mkGroup = function(name, d) {
		umxRAM(name, data = d[, v], autoRun = FALSE,
			umxPath("G", to = v),
			umxPath(v.m. = v),
			umxPath(v1m0 = "G")
		)
	}
	mg = umxSuperModel("plotmg_note", mkGroup("g1", demoOneFactor[1:250, ]), mkGroup("g2", demoOneFactor[251:500, ]))
	oldFormat = umx_set_plot_format(silent = TRUE)
	on.exit(umx_set_plot_format(oldFormat), add = TRUE)
	umx_set_plot_format("DiagrammeR")
	nNotes = 0
	noteText = ""
	plots = withCallingHandlers(plot(mg, format = "DiagrammeR"),
		message = function(m){ nNotes <<- nNotes + 1; noteText <<- paste0(noteText, conditionMessage(m)); invokeRestart("muffleMessage") })
	expect_equal(length(plots), 2)
	expect_equal(nNotes, 1)
	expect_true(grepl("plot.MxModel", noteText, fixed = TRUE))
	expect_true(grepl("plot.MxModel(mg)", noteText, fixed = TRUE))
})

test_that("plot note names plot.MxModel for classes without a dedicated plotter", {
	# MxModelGSEM has no plot.* method, so plot() falls through to plot.MxModel
	data(demoOneFactor)
	v = names(demoOneFactor)[1:3]
	mkGroup = function(name, d) {
		umxRAM(name, data = d[, v], autoRun = FALSE,
			umxPath("G", to = v),
			umxPath(v.m. = v),
			umxPath(v1m0 = "G")
		)
	}
	mg = umxSuperModel("plotmg_gsemnote", mkGroup("g1", demoOneFactor[1:250, ]), mkGroup("g2", demoOneFactor[251:500, ]))
	mg = as(mg, "MxModelGSEM")
	nNotes = 0
	noteText = ""
	plots = withCallingHandlers(plot(mg, format = "graphviz", file = NA),
		message = function(m){ nNotes <<- nNotes + 1; noteText <<- paste0(noteText, conditionMessage(m)); invokeRestart("muffleMessage") })
	expect_equal(length(plots), 2)
	expect_equal(nNotes, 1)
	expect_true(grepl("plot.MxModel", noteText, fixed = TRUE))
})

test_that("sketch builders return silently without auto-preview", {
	# Defect: sketch auto-preview plot()ed and discarded the widget (note but no diagram)
	oldAuto = umx_set_auto_plot(TRUE, silent = TRUE)
	on.exit(umx_set_auto_plot(oldAuto, silent = TRUE), add = TRUE)
	notes = character(0)
	m1 = withCallingHandlers(umxRAM("GDP ~ 0.7*N_billionaires"), message = function(m) {
		notes <<- c(notes, conditionMessage(m))
		invokeRestart("muffleMessage")
	})
	m2 = withCallingHandlers(umxRAM("sk", umxPath("G", to = c("x", "y")), umxPath(var = c("x", "y")), data = c("x", "y")), message = function(m) {
		notes <<- c(notes, conditionMessage(m))
		invokeRestart("muffleMessage")
	})
	expect_false(any(grepl("customise options", notes, fixed = TRUE)))
	expect_true(isS4(m1))
	expect_true(isS4(m2))
})

test_that("graphviz selection edge uses double quotes", {
	m = mxModel("selgv", type = "RAM", manifestVars = c("IQ", "C", "EA"),
		mxPath(c("IQ", "C", "EA"), arrows = 2),
		mxPath(from = "EA", arrows = 0, free = TRUE, values = 0.26, labels = "selEA"))
	d = plot(m, format = "graphviz", file = NA)
	lines = strsplit(d, "\n")[[1]]
	expect_true(any(grepl('dir="none"', lines, fixed = TRUE)))
	expect_false(any(grepl("dir='none'", lines, fixed = TRUE)))
	expect_true(any(grepl("EA -> EA [", lines, fixed = TRUE)))
})

test_that("plot honors format for ACEcov models", {
	data(twinData)
	selDVs = c("bmi")
	selCovs = c("ht")
	selVars = umx_paste_names(c(selDVs, selCovs), sep = "", suffixes = 1:2)
	mzData = subset(twinData, zyg == 1, selVars)[1:80, ]
	dzData = subset(twinData, zyg == 3, selVars)[1:80, ]
	m1 = umxACEcov(selDVs = selDVs, selCovs = selCovs, dzData = dzData,
		mzData = mzData, sep = "")
	oldFormat = umx_set_plot_format(silent = TRUE)
	on.exit(umx_set_plot_format(oldFormat), add = TRUE)
	umx_set_plot_format("DiagrammeR")
	d = plot(m1, format = "graphviz", file = NA)
	expect_true(startsWith(d, "digraph"))
	expect_equal(umx_set_plot_format(silent = TRUE), "DiagrammeR")
	expect_error(plot(m1, format = "bogus", file = NA), "should be one of")
})

test_that("plot honors format for ACEv models", {
	data(twinData)
	mzData = twinData[twinData$zygosity %in% "MZFF", ]
	dzData = twinData[twinData$zygosity %in% "DZFF", ]
	m1 = umxACEv(selDVs = "bmi", sep = "", dzData = dzData, mzData = mzData)
	oldFormat = umx_set_plot_format(silent = TRUE)
	on.exit(umx_set_plot_format(oldFormat), add = TRUE)
	umx_set_plot_format("DiagrammeR")
	d = plot(m1, format = "graphviz", file = NA)
	expect_true(startsWith(d, "digraph"))
	expect_equal(umx_set_plot_format(silent = TRUE), "DiagrammeR")
	expect_error(plot(m1, format = "bogus", file = NA), "should be one of")
})

test_that("plot honors format for ACE_DE models", {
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
	m1 = umxACE_DE(selDVs = c("ht_cont", "ht_cens", "wt_cont", "wt_cens"),
		sep = "", mzData = mzData, dzData = dzData,
		fixCensorThresholds = "yes", censorCuts = c(ht = htCut, wt = wtCut))
	oldFormat = umx_set_plot_format(silent = TRUE)
	on.exit(umx_set_plot_format(oldFormat), add = TRUE)
	umx_set_plot_format("DiagrammeR")
	d = plot(m1, format = "graphviz", file = NA)
	expect_true(startsWith(d, "digraph"))
	expect_equal(umx_set_plot_format(silent = TRUE), "DiagrammeR")
	expect_error(plot(m1, format = "bogus", file = NA), "should be one of")
})

test_that("plot honors format for IP models", {
	data(twinData)
	mzData = subset(twinData, zygosity == "MZFF")
	dzData = subset(twinData, zygosity == "DZFF")
	m1 = umxIP("plotfmt_ip", selDVs = c("ht", "wt"), sep = "", dzData = dzData, mzData = mzData, tryHard = "yes")
	oldFormat = umx_set_plot_format(silent = TRUE)
	on.exit(umx_set_plot_format(oldFormat), add = TRUE)
	umx_set_plot_format("DiagrammeR")
	d = plot(m1, format = "graphviz", file = NA)
	expect_true(startsWith(d, "digraph"))
	expect_equal(umx_set_plot_format(silent = TRUE), "DiagrammeR")
	expect_error(plot(m1, format = "bogus", file = NA), "should be one of")
})
