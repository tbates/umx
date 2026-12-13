# plot.umx_GWAS: internal ggplot2 Manhattan and Q-Q plots (no ggwas dependency).

library(testthat)
library(umx)

test_that("plot.umx_GWAS Manhattan obeys downsampling, thresholds, highlight, labels, and chromosome filter", {
	set.seed(42)
	nPerChr = 500L
	nTotal  = 3L * nPerChr
	gwasDf  = data.frame(
		SNP = paste0("rs", seq_len(nTotal)),
		CHR = rep(1:3, each = nPerChr),
		BP  = rep(seq_len(nPerChr) * 1000L, times = 3L),
		P   = stats::runif(nTotal, min = 1e-4, max = 1),
		stringsAsFactors = FALSE
	)
	sigIdx = c(50L, 250L, 700L, 1100L, 1400L)
	gwasDf$P[sigIdx] = c(1e-12, 5e-11, 2e-10, 8e-9, 3e-8)
	class(gwasDf) = c("umx_GWAS", "data.frame")

	# Default Manhattan returns ggplot and obeys downsample rule (all 5 sig kept + capped rest)
	set.seed(123)
	pDown = plot(gwasDf, type = "manhattan", downsample = TRUE, downsample_n = 200L, title = "Manhattan Test")
	expect_true(inherits(pDown, "ggplot"))
	expect_equal(pDown$labels$title, "Manhattan Test")

	builtDown = ggplot2::ggplot_build(pDown)
	basePts   = builtDown$data[[1]]
	expect_equal(nrow(basePts), 5L + 200L)
	expect_true(all(round(-log10(gwasDf$P[sigIdx]), 6) %in% round(basePts$y, 6)))

	# Genome-wide (5e-8) and suggestive (1e-5) hline intercepts
	hlineYs = c()
	for (k in seq_along(builtDown$data)) {
		if ("yintercept" %in% names(builtDown$data[[k]])) {
			hlineYs = c(hlineYs, builtDown$data[[k]]$yintercept)
		}
	}
	expect_true(any(abs(hlineYs - (-log10(5e-8))) < 1e-10))
	expect_true(any(abs(hlineYs - (-log10(1e-5))) < 1e-10))

	# Highlight overplots in firebrick; label_top_n = 3 adds exactly 3 text labels
	hiSnps = c("rs50", "rs700", "rs10")
	pAnnot = plot(gwasDf, type = "manhattan", highlight_snps = hiSnps, label_top_n = 3L, downsample = TRUE, downsample_n = 100L)
	builtAnnot = ggplot2::ggplot_build(pAnnot)

	hiLayerIdx = NA_integer_
	txtLayerIdx = NA_integer_
	for (k in seq_along(pAnnot$layers)) {
		if (inherits(pAnnot$layers[[k]]$geom, "GeomText")) {
			txtLayerIdx = k
		}
		if (k > 1L && inherits(pAnnot$layers[[k]]$geom, "GeomPoint")) {
			hiLayerIdx = k
		}
	}
	expect_false(is.na(hiLayerIdx))
	expect_equal(nrow(builtAnnot$data[[hiLayerIdx]]), 3L)
	expect_true(all(builtAnnot$data[[hiLayerIdx]]$colour == "firebrick"))

	expect_false(is.na(txtLayerIdx))
	expect_equal(nrow(builtAnnot$data[[txtLayerIdx]]), 3L)
	expect_setequal(builtAnnot$data[[txtLayerIdx]]$label, c("rs50", "rs250", "rs700"))

	# chromosomes = 2 restricts plotted x data to chromosome 2 only
	pChr2 = plot(gwasDf, type = "manhattan", chromosomes = 2, downsample = FALSE)
	builtChr2 = ggplot2::ggplot_build(pChr2)
	expect_equal(nrow(builtChr2$data[[1]]), nPerChr)
	expect_equal(range(builtChr2$data[[1]]$x), range(gwasDf$BP[gwasDf$CHR == 2L]))
})

test_that("plot.umx_GWAS Q-Q tracks diagonal under null, deviates in tail under signal, and keeps unbiased tail under downsampling", {
	set.seed(99)
	nTotal = 1500L

	# Null uniform input stays close to the diagonal
	nullDf = data.frame(
		SNP = paste0("rs", seq_len(nTotal)),
		CHR = rep(1:3, each = 500L),
		BP  = rep(seq_len(500L) * 1000L, times = 3L),
		P   = stats::runif(nTotal),
		stringsAsFactors = FALSE
	)
	class(nullDf) = c("umx_GWAS", "data.frame")

	pNull = plot(nullDf, type = "qq", downsample = FALSE, title = "Null QQ")
	expect_true(inherits(pNull, "ggplot"))
	builtNull = ggplot2::ggplot_build(pNull)

	ptIdx = NA_integer_
	ribIdx = NA_integer_
	for (k in seq_along(pNull$layers)) {
		if (inherits(pNull$layers[[k]]$geom, "GeomPoint"))  ptIdx  = k
		if (inherits(pNull$layers[[k]]$geom, "GeomRibbon")) ribIdx = k
	}
	expect_false(is.na(ptIdx))
	expect_false(is.na(ribIdx))

	nullPts = builtNull$data[[ptIdx]]
	expect_equal(nrow(nullPts), nTotal)
	expect_lt(max(abs(nullPts$y - nullPts$x)), 0.6)

	# Ribbon encloses the expected diagonal
	ribDat = builtNull$data[[ribIdx]]
	expect_true(all(ribDat$ymin <= ribDat$x + 1e-8))
	expect_true(all(ribDat$ymax >= ribDat$x - 1e-8))

	# Spiked input deviates strongly above diagonal in the tail
	spikedDf = nullDf
	sigIdx   = c(50L, 250L, 700L, 1100L, 1400L)
	spikedDf$P[sigIdx] = c(1e-12, 5e-11, 2e-10, 8e-9, 3e-8)

	pFull = plot(spikedDf, type = "qq", downsample = FALSE)
	builtFull = ggplot2::ggplot_build(pFull)
	fullPts   = builtFull$data[[ptIdx]]
	topFull   = fullPts[order(fullPts$y, decreasing = TRUE)[1:5], ]
	expect_gt(min(topFull$y - topFull$x), 3.0)

	# Downsampling keeps all 5 sig + capped bulk AND preserves exact full-n expected x for the 5 tail hits
	set.seed(7)
	pThin = plot(spikedDf, type = "qq", downsample = TRUE, downsample_n = 200L)
	builtThin = ggplot2::ggplot_build(pThin)
	thinPts   = builtThin$data[[ptIdx]]
	expect_equal(nrow(thinPts), 5L + 200L)
	topThin   = thinPts[order(thinPts$y, decreasing = TRUE)[1:5], ]
	expect_equal(topThin$x, topFull$x, tolerance = 1e-12)
	expect_equal(topThin$y, topFull$y, tolerance = 1e-12)
})
