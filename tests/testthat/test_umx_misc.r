# library(testthat)
# library(umx)
# test_file("~/bin/umx/tests/testthat/test_umx_misc.r") 
# 
# testthat::test_package("umx")

test_that("umx_scale works for different inputs", {
	expect_equal(rad2deg(pi), 180)
	expect_equal(deg2rad(180),pi)
})

test_that("OpenMx type=summary capability helpers guard CRAN OpenMx", {
	expect_true(is.logical(xmu_has_summary_mxData()))
	# When capability is forced off, require/stop with install hint (no silent type='none' fallback)
	old = getOption("umx.xmu_has_summary_mxData")
	on.exit(options(umx.xmu_has_summary_mxData = old), add = TRUE)
	options(umx.xmu_has_summary_mxData = FALSE)
	expect_error(xmu_require_summary_mxData("umxGSEM"), regexp = "GenomicMx")
	expect_error(xmu_mxData_summary(1, list(cov = matrix(1))), regexp = "type = 'summary'")
	# Restore by re-probe
	options(umx.xmu_has_summary_mxData = NULL)
	if (xmu_has_summary_mxData(force = TRUE)) {
		expect_true(xmu_require_summary_mxData("test"))
		d = xmu_mxData_summary(5, list(cov = matrix(1, 1, 1, dimnames = list("a", "a"))))
		expect_equal(d$type, "summary")
	}
})

test_that("umx_scale works for different inputs", {
	# ==============================
	# = no error on expected input =
	# ==============================
	expect_error(umx_scale(mtcars), regex = NA) # NA = no error expected
		
	# ==================
	# = error expected =
	# ==================
	expect_error(umx_scale(mxData(mtcars, type = "raw")))

	# can ignore factors...
	mtcars$am = umxFactor(mtcars$am)
	expect_error(umx_scale(mtcars), regex = NA)
	
	err = "umx_scale takes a dataframe \\(or numeric vector\\) as its first argument\\.df isn't a dataframe, it's aMxDataStatic"  	
	expect_error(umx_scale(mxData(mtcars[, c("mpg" , "cyl" , "disp")], type = "raw")), regex = err)
})

test_that("umx_time", {
	require(umx)
	umx_time('stop') # alert user stop called when not yet started... 
	expect_named(umx_time('stop')) # elapsed time: 13.24 sec
	expect_named(umx_time('start'))
	data(demoOneFactor)
	latents   = c("G")
	manifests = names(demoOneFactor)
	myData    = mxData(cov(demoOneFactor), type = "cov", numObs = 500)
	m1 = umxRAM("umx_time_example", data = myData,
		umxPath(from = latents, to = manifests),
		umxPath(var  = manifests),
		umxPath(var  = latents, fixedAt = 1)
	)
	umx_time(m1) # report time from mxModel
	m2 = umxRun(m1)
	umx_time(c(m1, m2)) # print comparison table
	umx_time('stop') # report the time since timer last started, and restart
	umx_time('stop') # report the time since timer was restarted.
})

test_that("xmu_standardize_ACEcov", {
	require(umx)
	data(twinData)
	selDVs  = c("bmi")
	selCovs = c("ht") # silly example
	selVars = umx_paste_names(c(selDVs, selCovs), sep = "", suffixes= 1:2)
	mzData = subset(twinData, zyg == 1, selVars)[1:80, ]
	dzData = subset(twinData, zyg == 3, selVars)[1:80, ]
	m1 = umxACEcov(selDVs = selDVs, selCovs = selCovs, dzData = dzData, mzData = mzData, sep = "", autoRun = TRUE)
	fit = xmu_standardize_ACEcov(m1)
	expect_true(!is.null(fit))
})

test_that("umxPlotACEcov means labels keep row and column indexes past 9", {
	require(umx)
	data(twinData)
	selDVs  = c("bmi")
	selCovs = c("ht")
	selVars = umx_paste_names(c(selDVs, selCovs), sep = "", suffixes = 1:2)
	mzData = subset(twinData, zyg == 1, selVars)[1:80, ]
	dzData = subset(twinData, zyg == 3, selVars)[1:80, ]
	m1 = umxACEcov(selDVs = selDVs, selCovs = selCovs, dzData = dzData, mzData = mzData, sep = "", autoRun = FALSE)
	m1$top$expMean$labels[1, 1] = "expMean_r10c3"
	m1$top$expMean$labels[1, 2] = "expMean_r1c10"
	got = umxPlotACEcov(m1, std = FALSE, means = TRUE, file = NA)
	expect_match(got, "expMean_r10c3 -> expMean_var3", fixed = TRUE)
	expect_match(got, "expMean_r1c10 -> expMean_var10", fixed = TRUE)
})

test_that("test umx_check_names", {
	require(umx)
	data(demoOneFactor) # "x1" "x2" "x3" "x4" "x5"
	# Find variables that do exist
	expect_true(umx_check_names(namesNeeded = c("x1", "x2"), demoOneFactor))
	# Needed name missing
	expect_false(umx_check_names(namesNeeded = c("z1", "x2"), data = demoOneFactor, die = FALSE))
	# Test when no others are permitted
	expect_false(umx_check_names(namesNeeded = c("x1", "x2"), data = demoOneFactor, die = FALSE, no_others = TRUE))
	# No others doesn't break
	expect_true(umx_check_names(namesNeeded = paste0("x", 1:5), data = demoOneFactor, die = FALSE, no_others = TRUE))
	# Works with no names
	expect_true(umx_check_names(c(), data = demoOneFactor, die = FALSE, no_others = TRUE))
	# Error when var doesn't exist in the data and die = TRUE
	expect_error(umx_check_names(c("bad_var_name", "x2"), data = demoOneFactor, die = TRUE))

	# Error when illegal found and die = TRUE
	expect_error(umx_check_names("x2", illegal = "x3", data = demoOneFactor, die = TRUE))
	expect_false(umx_check_names("x2", illegal = "x3", data = demoOneFactor, die = FALSE))

	# Take a matrix
	expect_true(umx_check_names(namesNeeded = c("x1", "x2"), as.matrix(demoOneFactor)))
	# Take a cov
	expect_true(umx_check_names(namesNeeded = c("x1", "x2"), cov(demoOneFactor[, c("x1","x2")])))
	# Take an mxData
	expect_true(umx_check_names(namesNeeded = c("x1", "x2"), mxData(demoOneFactor, type="raw")))

})

test_that("umx_get_checkpoint", {
	require(umx)
	umx_get_checkpoint()
	data(demoOneFactor)
	manifests = names(demoOneFactor)
	twinData$age1 = twinData$age2 = twinData$age
   	
	m1 = umxRAM("check_model_ex", data = demoOneFactor, type = "cov",
		umxPath("G", to = manifests),
		umxPath(var     = manifests),
		umxPath(var     = "G", fixedAt = 1)
	)
	expect_error(umx_get_checkpoint(model = m1), regexp = NA)
})

test_that("standardize", {
	require(umx)
	data(demoOneFactor)
	manifests = names(demoOneFactor)
   	
	m1 = umxRAM("check_model_ex", data = demoOneFactor, type = "cov",
		umxPath("G", to = manifests),
		umxPath(var     = manifests),
		umxPath(var     = "G", fixedAt = 1)
	)
	expect_error(umxSummary(m1), regexp = NA)
})

test_that("umx_is_exogenous umx_is_endogenous", {
	require(umx)
	data(demoOneFactor)
	manifests = names(demoOneFactor)   	
	m1 = umxRAM("check_model_ex", data = demoOneFactor, type = "cov",
		umxPath("G", to = manifests),
		umxPath(var = manifests),
		umxPath(var = "G", fixedAt = 1)
	)
	expect_null(umx_is_exogenous(m1 , manifests_only = TRUE))
	expect_equal(umx_is_exogenous(m1 , manifests_only = FALSE), "G")
	expect_equal(sort(umx_is_endogenous(m1, manifests_only = TRUE)), paste0("x", 1:5) )
	expect_equal(sort(umx_is_endogenous(m1, manifests_only = FALSE)), paste0("x", 1:5) )
	expect_true(umx_has_been_run(m1))
})

test_that("umx_has_means", {
	require(umx)
	data(demoOneFactor)
	manifests = names(demoOneFactor)   	
	m1 = umxRAM("has_means_ex", data = demoOneFactor, type = "cov",
		umxPath("G", to = manifests),
		umxPath(var = manifests),
		umxPath(var = "G", fixedAt = 1)
	)
	expect_false(umx_has_means(m1))

	m1 = mxModel(m1, mxData(demoOneFactor[1:100,], type = "raw"),
		mxPath(from = "one", to = manifests)
	)
	expect_true(umx_has_means(m1))
	m1 = mxRun(m1)
	expect_true(umx_has_means(m1))
})

test_that("umx_explode_twin_names", {
	require(umx)
	data("twinData")
	umx_explode_twin_names(twinData, sep = "")
	umx_explode_twin_names(twinData, sep = NULL)
	
	# Single-character/single variable test case
	x = round(10 * rnorm(1000, mean = -.2))
	y = round(5 * rnorm(1000))
	x[x < 0] = 0; y[y < 0] = 0
	umx_explode_twin_names(data.frame(x_T1  = x, x_T2  = y), sep = "_T")
	umx_explode_twin_names(data.frame(x_T11 = x, x_T22 = y), sep = "_T")
	res = umx_explode_twin_names(c("x_T11", "x_T22"), sep = "_T")
	expect_true(!is.null(res))
})

test_that("umx_check", {
	require(umx)
	data(twinData) # ?twinData from Australian twins.
	twinData[, c("ht1", "ht2")] = 10 * twinData[, c("ht1", "ht2")]
	mzData = twinData[twinData$zygosity %in% "MZFF", ]
	dzData = twinData[twinData$zygosity %in% "DZFF", ]
	m1  = umxACE(selDVs= "ht", sep= "", dzData= dzData, mzData= mzData, autoRun= FALSE)
	tmp = umxRenameMatrix(m1$top, matrixName = "a", name="hello")
	expect_true(umx_check(tmp$hello$labels == "hello_r1c1") ) # new is there
	expect_true(umx_check(is.null(tmp$a)) ) # old is gone

})

test_that("xmu_cell_is_on", {
	a_cp = umxMatrix("a_cp", "Lower", 3, 3, free = TRUE, values = 1:6)
	expect_false(xmu_cell_is_on(r = 3, c = 3, "left", mat = a_cp))
	expect_error(xmu_cell_is_on(r=4,c = 3, "any", mat = a_cp))
})

test_that("libs loads packages via symbol and string", {
	# Detach parallel if already attached to test it fresh
	if ("package:parallel" %in% search()) {
		detach("package:parallel")
	}
	libs(parallel)
	expect_true("package:parallel" %in% search())
	
	detach("package:parallel")
	libs("parallel")
	expect_true("package:parallel" %in% search())
})

test_that("console autocompletion for argument values works", {
	# Assign dummy function to .GlobalEnv for completion lookup
	assign("dummy_make", function(what = c("load", "quickInst", "install", "spell"), equateMeans = TRUE) {}, envir = .GlobalEnv)
	on.exit(rm("dummy_make", envir = .GlobalEnv))
	
	utils_ns = asNamespace("utils")
	
	# Scenario 1: Inside quotes
	line = 'dummy_make(what = "q'
	utils_ns$.assignLinebuffer(line)
	utils_ns$.assignEnd(nchar(line))
	utils_ns$.guessTokenFromLine()
	
	# Register custom completer
	utils::rc.options(custom.completer = xmu_custom_completer)
	utils_ns$.completeToken(custom = TRUE)
	expect_equal(utils_ns$.CompletionEnv[["comps"]], 'quickInst"')
	
	# Scenario 2: Plain token
	line = 'dummy_make(what = q'
	utils_ns$.assignLinebuffer(line)
	utils_ns$.assignEnd(nchar(line))
	utils_ns$.guessTokenFromLine()
	utils_ns$.completeToken(custom = TRUE)
	expect_equal(utils_ns$.CompletionEnv[["comps"]], '"quickInst"')
	
	# Scenario 3: Empty token
	line = 'dummy_make(what = '
	utils_ns$.assignLinebuffer(line)
	utils_ns$.assignEnd(nchar(line))
	utils_ns$.guessTokenFromLine()
	utils_ns$.completeToken(custom = TRUE)
	expect_equal(utils_ns$.CompletionEnv[["comps"]], c('"load"', '"quickInst"', '"install"', '"spell"'))
	
	# Scenario 4: Logical argument
	line = 'dummy_make(equateMeans = T'
	utils_ns$.assignLinebuffer(line)
	utils_ns$.assignEnd(nchar(line))
	utils_ns$.guessTokenFromLine()
	utils_ns$.completeToken(custom = TRUE)
	expect_equal(utils_ns$.CompletionEnv[["comps"]], 'TRUE')
	
	# Scenario 5: Right after open parenthesis (empty inside)
	line = 'dummy_make('
	utils_ns$.assignLinebuffer(line)
	utils_ns$.assignEnd(nchar(line))
	utils_ns$.guessTokenFromLine()
	utils_ns$.completeToken(custom = TRUE)
	# Should fall back to standard argument completions
	expect_true("what=" %in% utils_ns$.CompletionEnv[["comps"]])
})

test_that("umxParan works with both data frames and covariance matrices", {
	require(umx)
	data(demoOneFactor)
	manifests = names(demoOneFactor)
	df = demoOneFactor[, manifests[1:3]]
	
	# 1. Test raw data
	res_df = umxParan(df, graph = FALSE)
	expect_true(res_df$Retained >= 0)
	
	# 2. Test covariance matrix with n specified
	cov_mat = cov(df)
	res_cov = umxParan(cov_mat, n = nrow(df), graph = FALSE)
	expect_true(res_cov$Retained >= 0)
	expect_equal(res_df$Ev, res_cov$Ev)
	
	# 3. Test covariance matrix with cols specified
	res_cov_cols = umxParan(cov_mat, cols = manifests[1:2], n = nrow(df), graph = FALSE)
	expect_equal(length(res_cov_cols$Ev), 2)
	
	# 4. Test error when n is not specified for a covariance matrix
	expect_error(umxParan(cov_mat, graph = FALSE), regexp = "You must specify the number of observations")
	
	# 5. Test covariance matrix with row/column name mismatch (numbers vs chars)
	cov_mismatch = cov_mat
	rownames(cov_mismatch) = as.character(1:nrow(cov_mismatch))
	res_mismatch = umxParan(cov_mismatch, cols = manifests[1:2], n = nrow(df), graph = FALSE)
	expect_equal(length(res_mismatch$Ev), 2)
})

test_that("umxVersion(min = 3) is accepted and teaches the string form", {
	# numeric min used to error in >= compare; coerce and note the current-version string
	expect_message(umxVersion(min = 3, verbose = FALSE), regexp = "version string")
	expect_message(umxVersion(min = 3, verbose = FALSE), regexp = as.character(packageVersion("umx")))
	expect_error(umxVersion(min = 99, verbose = FALSE), regexp = "not recent enough")
	expect_message(umxVersion(min = "1.0.0", verbose = FALSE), regexp = "recent enough")
})

test_that("umx_tail returns the requested extreme rows", {
	df = data.frame(
		id = c("a", "b", "c", "d", "e", "f"),
		score = c(1, 10, NA, -4, 3, 7),
		extra = 11:16,
		stringsAsFactors = FALSE
	)
	# non-NA scores: a=1, b=10, d=-4, e=3, f=7. Median is 3.

	high = umx_tail(df, wag = "score", face = "id", n = 2, what = "high")
	expect_equal(high$id, c("b", "f"))
	expect_equal(high$score, c(10, 7))
	expect_equal(names(high), c("id", "score"))

	low = umx_tail(df, wag = "score", face = "id", n = 2, what = "low")
	expect_equal(low$id, c("d", "a"))
	expect_equal(low$score, c(-4, 1))

	bothOdd = umx_tail(df, wag = "score", face = "id", n = 3, what = "both")
	expect_equal(bothOdd$id, c("b", "f", "d"))

	bothEven = umx_tail(df, wag = "score", face = "id", n = 4, what = "both")
	expect_equal(bothEven$id, c("b", "f", "d", "a"))

	absDev = umx_tail(df, wag = "score", face = "id", n = 2, what = "abs")
	expect_equal(absDev$id, c("b", "d"))

	already = umx_tail(df, wag = "score", face = c("id", "score"), n = 1, what = "high")
	expect_equal(names(already), c("id", "score"))
	expect_equal(already$id, "b")

	allRows = umx_tail(df, wag = "score", face = "id", n = 10, what = "high")
	expect_equal(allRows$id, c("b", "f", "e", "a", "d"))

	allMissing = df
	allMissing$score = NA_real_
	empty = umx_tail(allMissing, wag = "score", face = "id", n = 3, what = "high")
	expect_equal(nrow(empty), 0)
	expect_equal(names(empty), c("id", "score"))

	letters = df
	letters$score = c("a", "b", "c", "d", "e", "f")
	expect_error(umx_tail(letters, wag = "score", face = "id", what = "abs"), regexp = "numeric")

	expect_error(umx_tail(df, wag = "nope", face = "id", n = 1), regexp = "not in data")
	expect_error(umx_tail(df, wag = "score", face = "nope", n = 1), regexp = "not in data")
	expect_error(umx_tail(df, wag = "score", face = "id", n = 0), regexp = "positive integer")
	expect_error(umx_tail(1:5, wag = "score", face = "id"), regexp = "data.frame")
	expect_error(umx_tail(df, wag = "score", face = "id", n = 2, report = "markdown"), regexp = NA)
})

test_that("umxPlotFun recodes arbitrary symbols to x", {
	p = umxPlotFun("P = 100 - Q", min = 0, max = 10)
	expect_equal(p$labels$x, "Q")
	expect_equal(p$labels$y, "P")
	d = ggplot2::ggplot_build(p)$data[[1]]
	expect_equal(d$y, 100 - d$x)

	p = umxPlotFun("100 - Q", min = 0, max = 4)
	expect_equal(p$labels$x, "Q")
	d = ggplot2::ggplot_build(p)$data[[1]]
	expect_equal(d$y, 100 - d$x)

	p = umxPlotFun(list("P = 100 - Q"), min = 0, max = 4)
	expect_equal(p$labels$x, "Q")
	expect_equal(p$labels$y, "P")

	p = umxPlotFun("y = x^2", min = 0, max = 3)
	expect_equal(p$labels$y, "y")
	expect_equal(p$labels$x, "X value")
	d = ggplot2::ggplot_build(p)$data[[1]]
	expect_equal(d$y, d$x^2)

	expect_error(umxPlotFun("P = a*Q + b"), regexp = "x = 'Q'")
	assign("plotFun_a", 2, envir = .GlobalEnv)
	assign("plotFun_b", 10, envir = .GlobalEnv)
	on.exit(rm(list = c("plotFun_a", "plotFun_b"), envir = .GlobalEnv), add = TRUE)
	p = umxPlotFun("P = plotFun_a*Q + plotFun_b", x = "Q", min = 0, max = 5)
	expect_equal(p$labels$x, "Q")
	expect_equal(p$labels$y, "P")
	d = ggplot2::ggplot_build(p)$data[[1]]
	expect_equal(d$y, 2 * d$x + 10)

	p = umxPlotFun("P = 100 - Q", xlab = "time", ylab = "profit")
	expect_equal(p$labels$x, "time")
	expect_equal(p$labels$y, "profit")

	p = umxPlotFun(c("P = 100 - Q", "R = 50 - S"), min = 0, max = 5)
	expect_equal(p$labels$x, "X value")

	expect_error(umxPlotFun("P = 100 - Q", x = "Z"), regexp = "not in")

	p = umxPlotFun("alice = bob^2+c", x = "bob", c = 5, min = 0, max = 3)
	expect_equal(p$labels$x, "bob")
	expect_equal(p$labels$y, "alice")
	d = ggplot2::ggplot_build(p)$data[[1]]
	expect_equal(d$y, d$x^2 + 5)

	p = umxPlotFun(list("alice = bob^2+c"), x = "bob", c = 5, min = 0, max = 3)
	expect_equal(p$labels$y, "alice")
	d = ggplot2::ggplot_build(p)$data[[1]]
	expect_equal(d$y, d$x^2 + 5)

	expect_warning(umxPlotFun("alice = bob^2+c", x = "bob", c = 5, C = 6), "not used")
	expect_error(umxPlotFun("alice = bob^2+c", x = "bob", c = "hi"), "single numbers")

	# All-but-one bound: the free symbol takes the axis automatically
	p = umxPlotFun("alice = bob^2+c", c = 5, min = 0, max = 3)
	expect_equal(p$labels$x, "bob")
	expect_equal(p$labels$y, "alice")
	d = ggplot2::ggplot_build(p)$data[[1]]
	expect_equal(d$y, d$x^2 + 5)

	p = umxPlotFun(list("alice = bob^2+c"), c = 5, min = 0, max = 3)
	expect_equal(p$labels$x, "bob")
	d = ggplot2::ggplot_build(p)$data[[1]]
	expect_equal(d$y, d$x^2 + 5)

	# Still ambiguous without x: nothing free, or several free
	expect_error(umxPlotFun("alice = bob^2+c", bob = 2, c = 5), "can't tell")
	expect_error(umxPlotFun("P = a*Q + b", a = 1), "can't tell")
	expect_error(umxPlotFun("alice = bob^2+c", x = "nothere", c = 5), "can't tell")

	expect_error(umxPlotFun("margin ~ 1-(cogs/price)", x = "price", cogs = 8), "margin = 1-\\(cogs/price\\)")
	expect_error(umxPlotFun(list("margin ~ 1-(cogs/price)"), x = "price", cogs = 8), "vertical axis")
	expect_error(umxPlotFun("~ price", x = "price"), "Write the equation with '='")
	expect_error(umxPlotFun("margin = 1-(cogs/price)", x = "price", y = "margin", cogs = 8), "no need for y")
	expect_error(umxPlotFun("sin(x)", y = "margin"), "ylab")
	expect_error(umxPlotFun("margin ~ 1-(cogs/price)", x = "price", y = "margin", cogs = 8), "uses '~'")
})

test_that("umx_score_scale_get_base_names drops original names", {
	nms = c("Ryff36_T2", "Ryff37_T2", "Envy1_T2", "Envy2", "Compassion1_T2")
	dfScale = as.data.frame(matrix(1, nrow = 1, ncol = length(nms), dimnames = list(NULL, nms)))
	expect_equal(umx_score_scale_get_base_names(nms), c("Ryff", "Envy", "Compassion"))
	expect_equal(umx_score_scale_get_base_names(dfScale), c("Ryff", "Envy", "Compassion"))
	expect_equal(umx_score_scale_get_base_names(nms, c("Envy1_T2", "Envy2")), c("Ryff", "Compassion"))
	expect_equal(umx_score_scale_get_base_names(dfScale, c("Envy1_T2", "Envy2")), c("Ryff", "Compassion"))
	expect_equal(umx_score_scale_get_base_names(nms, "Envy1_T2"), c("Ryff", "Envy", "Compassion"))
	expect_equal(umx_score_scale_get_base_names(mtcars, c("wt")), setdiff(names(mtcars), "wt"))
	expect_equal(umx_score_scale_get_base_names(c("Scale1_t2", "Scale2_t2"), twinSuffix = "_t"), "Scale")
	expect_error(umx_score_scale_get_base_names(nms, c("Envy1_T2", "NoSuch")), regexp = "NoSuch")
	expect_error(umx_score_scale_get_base_names(nms, "Envy"), regexp = "Envy")
	expect_error(umx_score_scale_get_base_names(mtcars, "nope"), regexp = "nope")
	expect_error(umx_score_scale_get_base_names(matrix(1:4, 2, dimnames = list(c("r1", "r2"), c("wt1", "wt2")))))
})

test_that("umx_make_synthetic_dataframe handles numeric, matrix, mixed ordinal, n != nrow, and permuted missingness", {
	set.seed(404L)
	# All-numeric data.frame returns data.frame with proper column names
	fakeCars = umx_make_synthetic_dataframe(mtcars[, 1:4])
	expect_true(is.data.frame(fakeCars))
	expect_equal(dim(fakeCars), c(nrow(mtcars), 4L))
	expect_equal(names(fakeCars), names(mtcars)[1:4])

	# Matrix input preserves colnames and returns data.frame
	matIn = as.matrix(mtcars[, 1:3])
	fakeMat = umx_make_synthetic_dataframe(matIn, n = 50L)
	expect_true(is.data.frame(fakeMat))
	expect_equal(dim(fakeMat), c(50L, 3L))
	expect_equal(names(fakeMat), colnames(matIn))

	# Missingness mask preserves exact NA counts while permuting row order
	dfMiss = mtcars[, 1:4]
	dfMiss[1:8, 1] = NA_real_
	dfMiss[9:14, 3] = NA_real_
	fakeMiss = umx_make_synthetic_dataframe(dfMiss, use.miss = TRUE)
	expect_equal(colSums(is.na(fakeMiss)), colSums(is.na(dfMiss)))
	expect_false(identical(is.na(fakeMiss), is.na(dfMiss)))

	# Mixed single-numeric + ordered factor with n != nrow(dataset)
	nIn = 120L
	xLat = stats::rnorm(nIn)
	dfMix = data.frame(
		x = round(10 + 2 * xLat + stats::rnorm(nIn, sd = 0.5), 2),
		o1 = ordered(cut(xLat + stats::rnorm(nIn, sd = 0.5), breaks = c(-Inf, -0.5, 0.5, Inf), labels = c("low", "mid", "high"))),
		o2 = ordered(cut(-xLat + stats::rnorm(nIn, sd = 0.7), breaks = c(-Inf, 0, Inf), labels = c("no", "yes")))
	)
	dfMix[1:10, "x"] = NA_real_
	dfMix[11:18, "o1"] = NA

	fakeMix = umx_make_synthetic_dataframe(dfMix, n = 180L, use.miss = TRUE)
	expect_true(is.data.frame(fakeMix))
	expect_equal(dim(fakeMix), c(180L, 3L))
	expect_equal(names(fakeMix), names(dfMix))
	expect_true(is.numeric(fakeMix$x))
	expect_true(is.ordered(fakeMix$o1))
	expect_true(is.ordered(fakeMix$o2))
	expect_equal(levels(fakeMix$o1), c("low", "mid", "high"))
	expect_equal(levels(fakeMix$o2), c("no", "yes"))

	# All-ordered-factor dataset (zero numeric columns)
	fakeOrdOnly = umx_make_synthetic_dataframe(dfMix[, c("o1", "o2")], n = 90L, use.miss = FALSE)
	expect_true(is.data.frame(fakeOrdOnly))
	expect_equal(dim(fakeOrdOnly), c(90L, 2L))
	expect_true(is.ordered(fakeOrdOnly$o1))
	expect_true(is.ordered(fakeOrdOnly$o2))
	expect_equal(sum(is.na(fakeOrdOnly)), 0L)

	# Clean break: old name is not exported
	expect_false("umx_make_fake_data" %in% getNamespaceExports("umx"))
})
