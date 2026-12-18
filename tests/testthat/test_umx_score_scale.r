# library(testthat)
# library(umx)
# test_file("~/bin/umx/tests/testthat/test_umx_score_scale.r") 
# test_package("umx")
# TODO make tests for residuals!
# [] need to get the text output test working
# [] need to test suppress,
# [] digits
# [] Latents in RAM
# [] Latents non-RAM !

test_that("umx_score_scale works", {
	require(umx)
	library(psych)
	library(psychTools)
	data(bfi)
	# ==============================
	# = Score Agreeableness totals =
	# ==============================

	# Handscore subject 1
	# A1(R)+A2+A3+A4+A5 = (6+1)-2 +4+3+4+4  = 20
	tmp = umx_score_scale("A", pos = 2:5, rev = 1, max = 6, data= bfi, name = "A")
	expect_equal(tmp[1,"A"], 20)
	# ====================
	# = Request the mean =
	# ====================
	tmp = umx_score_scale("A", pos = 2:5, rev = 1, max = 6, data= bfi, name = "A", score = "mean")
	expect_equal(tmp[1,"A"], 4)

	# ================
	# = na.rm=TRUE ! =
	# ================
	tmpDF = bfi
	tmpDF[1, "A1"] = NA
	tmp = umx_score_scale("A", pos = 2:5, rev = 1, max = 6, data= tmpDF, score="mean")
	expect_equal(tmp$A_score[1], 3.75)

	tmp= umx_score_scale("A", pos= 2:5, rev= 1, max = 6, data = tmpDF, score="mean", na.rm=FALSE)
	expect_true( is.na(tmp$A_score[1]) )

	# ===============
	# = Score = max =
	# ===============
	# Subject 1 max = 5 (the reversed item 1)
	tmp = umx_score_scale("A", pos = 2:5, rev = 1, max = 6, score = "max", data=bfi)
	expect_equal(tmp$A_score[1], 5)

	# =======================
	# = MapStrings examples =
	# =======================
	data(bfi)
	
	bfi= umx_score_scale(name="A" , base="A", pos=2:5, rev=1, max=6, data=bfi)
	mapStrings = c(
	   "Very Inaccurate", "Moderately Inaccurate", 
	   "Slightly Inaccurate", "Slightly Accurate",
	   "Moderately Accurate", "Very Accurate")
	bfi$As1 = factor(bfi$A1, levels = 1:6, labels = mapStrings)
	bfi$As2 = factor(bfi$A2, levels = 1:6, labels = mapStrings)
	bfi$As3 = factor(bfi$A3, levels = 1:6, labels = mapStrings)
	bfi$As4 = factor(bfi$A4, levels = 1:6, labels = mapStrings)
	bfi$As5 = factor(bfi$A5, levels = 1:6, labels = mapStrings)
	bfi= umx_score_scale(name="As", base="As", pos=2:5, rev=1, mapStrings = mapStrings, data= bfi)
	expect_equal(bfi$A, bfi$As)

	bfi$Astr1 = as.character(bfi$As1)
	bfi$Astr2 = as.character(bfi$As2)
	bfi$Astr3 = as.character(bfi$As3)
	bfi$Astr4 = as.character(bfi$As4)
	bfi$Astr5 = as.character(bfi$As5)
	bfi = umx_score_scale(name="Astr", base="Astr", pos=2:5, rev=1, mapStrings = mapStrings, data= bfi)

	expect_equal(bfi$A, bfi$Astr)
	# copes with bad name requests
	expect_error( umx_score_scale(base = "NotPresent", pos=2:5, rev=1, max=6, data=bfi) )

})

test_that("umx_score_scale collate and internal xmu_collate_reliabilities accumulate reliabilities", {
	require(umx)
	library(psych)
	library(psychTools)
	data(bfi)
	expect_false("umx_scale_reliabilities" %in% getNamespaceExports("umx"))
	expect_false("xmu_collate_reliabilities" %in% getNamespaceExports("umx"))

	oldStore = getOption("umx_scale_reliabilities")
	on.exit(options(umx_scale_reliabilities = oldStore), add = TRUE)
	options(umx_scale_reliabilities = NULL)

	# bare init starts with an empty three-column store
	umx_score_scale(collate = "init")
	emptyStore = getOption("umx_scale_reliabilities")
	expect_equal(names(emptyStore), c("scale", "reliability", "type"))
	expect_equal(nrow(emptyStore), 0)

	# primary workflow: collate = "init" on the first scored scale, auto-append on the next
	tmp = umx_score_scale("A", pos = 2:5, rev = 1, max = 6, data = bfi, name = "A", alpha = TRUE, collate = "init")
	expect_true("A" %in% names(tmp))
	tmp = umx_score_scale("E", pos = 3:5, rev = 1:2, max = 6, data = tmp, name = "E", alpha = TRUE)
	# collate = "show" defaults to type = "omega_t"
	shownDefault = umx_score_scale(collate = "show")
	expect_equal(nrow(shownDefault), 2)
	expect_equal(sort(unique(shownDefault$scale)), c("A", "E"))
	expect_equal(unique(shownDefault$type), "omega_t")
	# type = "all" shows all stored reliability types; multi-type vectors and type = "alpha" filter cleanly
	shown = umx_score_scale(collate = "show", type = "all")
	expect_equal(nrow(shown), 4)
	expect_equal(sort(unique(shown$scale)), c("A", "E"))
	expect_equal(sort(unique(shown$type)), c("alpha", "omega_t"))
	expect_equal(nrow(umx_score_scale(collate = "show", type = "alpha")), 2)
	expect_equal(unique(umx_score_scale(collate = "show", type = "alpha")$type), "alpha")
	expect_equal(nrow(umx_score_scale(collate = "show", type = c("alpha", "omega_t"))), 4)
	expect_error(umx_score_scale(collate = "show", type = "bogus"))
	expect_error(umx_score_scale(collate = "show", type = 5))

	# passing data + collate = "show" errors to protect the data frame from being overwritten
	expect_error(
		umx_score_scale("E", pos = 3:5, rev = 1:2, max = 6, data = tmp, alpha = TRUE, collate = "show"),
		"compute this scale's reliability, THEN call umx_score_scale"
	)
	# show is non-destructive
	expect_equal(nrow(umx_score_scale(collate = "show", type = "all")), 4)

	# stored values match independent computation from the same scored items
	dfA = bfi[, paste0("A", 1:5)]
	dfA$A1 = 7 - dfA$A1
	expect_equal(shown[shown$scale == "A" & shown$type == "alpha", "reliability"], as.numeric(umx::reliability(cov(dfA, use = "pairwise.complete.obs"))$alpha))
	# psych::omega warns that omega_h is not meaningful with one factor: same call the production code suppresses
	suppressWarnings({ omegaA = psych::omega(dfA, nfactors = 1) })
	expect_equal(shown[shown$scale == "A" & shown$type == "omega_t", "reliability"], omegaA$omega.tot)
	dfE = bfi[, paste0("E", 1:5)]
	dfE$E1 = 7 - dfE$E1
	dfE$E2 = 7 - dfE$E2
	expect_equal(shown[shown$scale == "E" & shown$type == "alpha", "reliability"], as.numeric(umx::reliability(cov(dfE, use = "pairwise.complete.obs"))$alpha))
	suppressWarnings({ omegaE = psych::omega(dfE, nfactors = 1) })
	expect_equal(shown[shown$scale == "E" & shown$type == "omega_t", "reliability"], omegaE$omega.tot)

	# re-scoring the same scale replaces its rows instead of duplicating them
	tmp = umx_score_scale("A", pos = 2:5, rev = 1, max = 6, data = bfi, name = "A", alpha = TRUE)
	shown = umx_score_scale(collate = "show", type = "all")
	expect_equal(nrow(shown), 4)

	# omega_h is stored when more than one omega factor is requested
	tmp = umx_score_scale("O", pos = c(1, 3, 4), rev = c(2, 5), max = 6, data = bfi, name = "O", alpha = TRUE, omegaNfactors = 2)
	shown = umx_score_scale(collate = "show", type = "all")
	expect_equal(nrow(shown), 7)
	expect_equal(nrow(umx_score_scale(collate = "show", type = "omega_h")), 1)
	expect_equal(sort(shown[shown$scale == "O", "type"]), c("alpha", "omega_h", "omega_t"))
	dfO = bfi[, paste0("O", 1:5)]
	dfO$O2 = 7 - dfO$O2
	dfO$O5 = 7 - dfO$O5
	suppressWarnings({ omegaO = psych::omega(dfO, nfactors = 2) })
	expect_equal(shown[shown$scale == "O" & shown$type == "omega_h", "reliability"], omegaO$omega_h)

	# internal helper show accepts a type filter, defaulting to all rows
	alphaOnly = umx:::xmu_collate_reliabilities("show", type = "alpha")
	expect_equal(nrow(alphaOnly), 3)
	expect_equal(unique(alphaOnly$type), "alpha")
	expect_equal(nrow(umx:::xmu_collate_reliabilities("show", type = c("alpha", "omega_t"))), 6)
	expect_equal(nrow(umx:::xmu_collate_reliabilities("show")), 7)

	# unknown types report an empty table with a message
	expect_message(umx:::xmu_collate_reliabilities("show", type = "omega_x"), "No stored reliabilities of type")
	emptyFilter = umx:::xmu_collate_reliabilities("show", type = "omega_x")
	expect_equal(nrow(emptyFilter), 0)
	expect_equal(names(emptyFilter), c("scale", "reliability", "type"))

	# digits passes through to the printed table only (stored values keep full precision)
	alphaVal = alphaOnly[alphaOnly$scale == "A", "reliability"]
	lowRes = format(round(alphaVal, 1))
	highRes = format(round(alphaVal, 4))
	oneDigit = capture.output(umx_score_scale(collate = "show", type = "alpha", digits = 1))
	fourDigit = capture.output(umx_score_scale(collate = "show", type = "alpha", digits = 4))
	expect_true(any(grepl(lowRes, oneDigit, fixed = TRUE)))
	expect_false(any(grepl(highRes, oneDigit, fixed = TRUE)))
	expect_true(any(grepl(highRes, fourDigit, fixed = TRUE)))

	# report validation works on umx_score_scale(collate = "show")
	expect_error(umx_score_scale(collate = "show", report = "docx"))

	# manual add appends, "print" aliases "show", and init clears
	umx:::xmu_collate_reliabilities("add", scale_name = "N", reliability = 0.5, type = "alpha")
	shown = umx:::xmu_collate_reliabilities("show")
	expect_equal(nrow(shown), 8)
	expect_equal(shown[shown$scale == "N", "reliability"], 0.5)
	expect_equal(umx:::xmu_collate_reliabilities("print"), shown)
	umx:::xmu_collate_reliabilities("init")
	expect_equal(nrow(getOption("umx_scale_reliabilities")), 0)
	expect_message(umx_score_scale(collate = "show", type = "all"), "No scale reliabilities stored")
	expect_message(umx_score_scale(collate = "show"), "No scale reliabilities stored yet")

	# collate = "init" with alpha = FALSE does not blow up and emits a polite note without forcing alpha on
	expect_message(
		{ tmpNoAlpha = umx_score_scale("A", pos = 2:5, rev = 1, max = 6, data = bfi, name = "A", alpha = FALSE, collate = "init") },
		"only records reliabilities when alpha = TRUE"
	)
	expect_true("A" %in% names(tmpNoAlpha))
	expect_equal(nrow(getOption("umx_scale_reliabilities")), 0)

	# add without type defaults to omega_t; unknown or multiple types fail
	added = umx:::xmu_collate_reliabilities("add", scale_name = "N", reliability = 0.5)
	expect_equal(added[added$scale == "N", "type"], "omega_t")
	# bad item names on collate = "init" do not wipe existing store
	expect_error(umx_score_scale(base = "NotPresent", pos = 2:5, rev = 1, max = 6, data = bfi, alpha = TRUE, collate = "init"))
	expect_equal(nrow(getOption("umx_scale_reliabilities")), 1)
	umx:::xmu_collate_reliabilities("init") # clear the default-type row

	# bad inputs fail with informative errors
	expect_error(umx:::xmu_collate_reliabilities("explode"))
	expect_error(umx:::xmu_collate_reliabilities("add", scale_name = "N", reliability = 0.5, type = "omega_x"), "must be one of")
	expect_error(umx:::xmu_collate_reliabilities("add", scale_name = "N", reliability = 0.5, type = c("alpha", "omega_t")), "must be one of")
	expect_error(umx:::xmu_collate_reliabilities("add", scale_name = "N", reliability = "high", type = "alpha"))
	expect_error(umx:::xmu_collate_reliabilities("show", type = 5))

	# collate = "off" drops the store (both bare and with data)
	expect_null(umx_score_scale(collate = "off"))
	expect_null(getOption("umx_scale_reliabilities"))
	tmp = umx_score_scale("A", pos = 2:5, rev = 1, max = 6, data = bfi, name = "A", alpha = TRUE)
	expect_null(getOption("umx_scale_reliabilities"))
	expect_message(umx_score_scale(collate = "show", type = "all"), "No scale reliabilities stored")

	umx_score_scale(collate = "init")
	tmpOff = umx_score_scale("A", pos = 2:5, rev = 1, max = 6, data = bfi, name = "A", alpha = TRUE, collate = "off")
	expect_true("A" %in% names(tmpOff))
	expect_null(getOption("umx_scale_reliabilities"))
})
