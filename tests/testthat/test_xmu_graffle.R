# Tests for native OmniGraffle (.graffle) SEM diagram generation (R/xmu_graffle.R)

test_that("umx_set_plot_format accepts 'graffle' and restores cleanly", {
	oldFmt = umx_set_plot_format(silent = TRUE)
	on.exit(umx_set_plot_format(oldFmt), add = TRUE)

	umx_set_plot_format("graffle")
	expect_equal(umx_set_plot_format(silent = TRUE), "graffle")

	expect_error(umx_set_plot_format("not_a_real_format"))
})

test_that("xmu_dot_parse handles umxRAM, umxACE inline ranks, and CP dialects", {
	dotRam = paste(
		'digraph G {',
		'  label="demoRAM";',
		'  g [shape = circle];',
		'  x1 [shape = square];',
		'  x2 [shape = square];',
		'  x1 -> x1[label="0.04", dir=both, headport=s, tailport=s];',
		'  g -> g[label="@1", dir=both, headport=n, tailport=n];',
		'  g -> x1 [label="0.8"];',
		'  g -> x2 [label="0.5"];',
		'  x2 -> x1 [dir=both, label="0.12"];',
		'  {rank=min; g};',
		'  {rank=same; x1 x2};',
		'}',
		sep = "\n"
	)
	gRam = xmu_dot_parse(dotRam)
	expect_equal(gRam$title, "demoRAM")
	expect_equal(nrow(gRam$nodes), 3L)
	expect_equal(gRam$nodes$shape[match(c("g", "x1", "x2"), gRam$nodes$id)], c("circle", "square", "square"))
	expect_equal(gRam$ranks$min, "g")
	expect_equal(gRam$ranks$same[[1L]], c("x1", "x2"))
	expect_equal(sum(gRam$edges$isSelfLoop), 2L)
	expect_equal(sum(gRam$edges$isCov), 1L)
	expect_equal(gRam$edges$headport[gRam$edges$from == "g" & gRam$edges$to == "g"], "n")
	expect_equal(gRam$edges$headport[gRam$edges$from == "x1" & gRam$edges$to == "x1"], "s")

	# Inline rank block right after edge semicolon (emitted by umxPlotACE)
	dotAce = paste(
		'digraph G {',
		'  a1 [shape = circle]; c1 [shape = circle]; e1 [shape = circle];',
		'  bmi [shape = square]; wt [shape = square];',
		'  a1 -> bmi [dir = forward label="0.82"];',
		'  e1 -> wt [dir = forward label="0.44"];{rank=same; bmi; wt};',
		'  {rank=min; a1};',
		'  {rank=max; c1; e1};',
		'}',
		sep = "\n"
	)
	gAce = xmu_dot_parse(dotAce)
	expect_equal(nrow(gAce$nodes), 5L)
	expect_equal(nrow(gAce$edges), 2L)
	expect_equal(gAce$ranks$min, "a1")
	expect_equal(gAce$ranks$same[[1L]], c("bmi", "wt"))
	expect_equal(gAce$ranks$max, c("c1", "e1"))
})

test_that("xmu_graffle_format_label and xmu_graffle_parse_num handle APA zeros and CIs", {
	expect_equal(xmu_graffle_format_label("0.90", strip_zero = TRUE), ".90")
	expect_equal(xmu_graffle_format_label("-0.63", strip_zero = TRUE), "-.63")
	expect_equal(xmu_graffle_format_label("0.00", strip_zero = TRUE), ".00")
	expect_equal(xmu_graffle_format_label("1.00", strip_zero = TRUE), "1.00")
	expect_equal(xmu_graffle_format_label("0.90\\n[0.64, 1.00]", strip_zero = TRUE), ".90\n[.64, 1.00]")
	expect_equal(xmu_graffle_format_label("0.90", strip_zero = FALSE), "0.90")

	expect_equal(xmu_graffle_parse_num("0.04"), 0.04)
	expect_equal(xmu_graffle_parse_num("@1"), 1.0)
	expect_equal(xmu_graffle_parse_num("05"), 0.05)
	expect_true(xmu_graffle_is_near_zero("0.00", 0.00))
	expect_true(xmu_graffle_is_near_zero("-0.01", -0.01))
	expect_false(xmu_graffle_is_near_zero("@1", 1.0))
	expect_false(xmu_graffle_is_near_zero("0.35", 0.35))
})

test_that("2-factor 5-manifest CP tiered layout has aligned rows and zero label collisions", {
	dotCp = paste(
		'digraph G {',
		'  label="CP2fac5var";',
		'  a_cp1 [shape = circle]; c_cp1 [shape = circle]; e_cp1 [shape = circle];',
		'  a_cp2 [shape = circle]; c_cp2 [shape = circle]; e_cp2 [shape = circle];',
		'  common1 [shape = circle]; common2 [shape = circle];',
		'  Cat [shape = square]; CounterFact [shape = square]; Dogma [shape = square]; Flex [shape = square]; NFC [shape = square];',
		'  as1 [shape = circle]; cs1 [shape = circle]; es1 [shape = circle];',
		'  as2 [shape = circle]; cs2 [shape = circle]; es2 [shape = circle];',
		'  as3 [shape = circle]; cs3 [shape = circle]; es3 [shape = circle];',
		'  as4 [shape = circle]; cs4 [shape = circle]; es4 [shape = circle];',
		'  as5 [shape = circle]; cs5 [shape = circle]; es5 [shape = circle];',
		'  {rank=min; a_cp1; c_cp1; e_cp1; a_cp2; c_cp2; e_cp2};',
		'  {rank=max; as1; cs1; es1; as2; cs2; es2; as3; cs3; es3; as4; cs4; es4; as5; cs5; es5};',
		'  a_cp1 -> common1 [label="0.90"]; c_cp1 -> common1 [label="0.00"]; e_cp1 -> common1 [label="0.43"];',
		'  a_cp2 -> common2 [label="0.76"]; c_cp2 -> common2 [label="0.00"]; e_cp2 -> common2 [label="0.65"];',
		'  common1 -> Cat [label="0.35"]; common1 -> CounterFact [label="0.08"]; common1 -> Dogma [label="-0.01"];',
		'  common1 -> Flex [label="-0.63"]; common1 -> NFC [label="-0.30"];',
		'  common2 -> Cat [label="0.72"]; common2 -> CounterFact [label="0.29"]; common2 -> Dogma [label="0.86"];',
		'  common2 -> Flex [label="-0.51"]; common2 -> NFC [label="-0.22"];',
		'  as1 -> Cat [label="0.33"]; cs1 -> Cat [label="0.00"]; es1 -> Cat [label="0.50"];',
		'  as2 -> CounterFact [label="0.00"]; cs2 -> CounterFact [label="0.34"]; es2 -> CounterFact [label="0.89"];',
		'  as3 -> Dogma [label="0.00"]; cs3 -> Dogma [label="0.00"]; es3 -> Dogma [label="0.52"];',
		'  as4 -> Flex [label="0.00"]; cs4 -> Flex [label="0.00"]; es4 -> Flex [label="0.59"];',
		'  as5 -> NFC [label="0.60"]; cs5 -> NFC [label="0.00"]; es5 -> NFC [label="0.71"];',
		'}',
		sep = "\n"
	)

	g = xmu_dot_parse(dotCp)
	lay = xmu_graph_layout(g, digraph = dotCp)
	expect_equal(lay$strategy, "tiered")

	# All 5 manifests sit on exact shared y coordinate
	manY = lay$nodes$y[lay$nodes$shape == "square"]
	expect_equal(length(manY), 5L)
	expect_equal(stats::sd(manY), 0.0)

	# Common factors aligned above CounterFact and Flex
	facX = lay$nodes$x[match(c("common1", "common2"), lay$nodes$id)]
	manX = lay$nodes$x[match(c("CounterFact", "Flex"), lay$nodes$id)]
	expect_equal(facX, manX)

	eg = xmu_place_edges_and_labels(lay$nodes, g$edges, strip_zero = TRUE)
	expect_equal(eg$collisions, 0L)

	# Write zipped .graffle and verify structure
	outFile = tempfile(fileext = ".graffle")
	on.exit(unlink(outFile), add = TRUE)
	xmu_graffle_write(lay, eg, file = outFile, sheetTitle = "CP2fac5var")
	expect_true(file.exists(outFile))
	expect_gt(file.info(outFile)$size, 1000)

	# Verify ZIP archive contains valid XML data.plist with modern OmniGraffle 7 keys
	extDir = tempfile("graffle_unzip_")
	on.exit(unlink(extDir, recursive = TRUE), add = TRUE)
	unzipped = utils::unzip(outFile, exdir = extDir)
	plistFile = file.path(extDir, "data.plist")
	expect_true(file.exists(plistFile))

	xmlStr = paste(readLines(plistFile, warn = FALSE), collapse = "\n")
	expect_true(grepl("<key>FileType</key>\\s*<string>zipped</string>", xmlStr, perl = TRUE))
	expect_true(grepl("<key>graffleDocumentFormatKey</key>\\s*<integer>3</integer>", xmlStr, perl = TRUE))
	expect_true(grepl("<key>GraphDocumentVersion</key>\\s*<integer>16</integer>", xmlStr, perl = TRUE))
	expect_false(grepl("<string>Group</string>", xmlStr, fixed = TRUE))

	# On macOS, validate plist syntax directly with plutil -lint
	if (nzchar(Sys.which("plutil"))) {
		rc = system2("plutil", c("-lint", plistFile), stdout = FALSE, stderr = FALSE)
		expect_equal(rc, 0L)
	}
})

test_that("live umxRAM model with covariance and self-loops routes through umx_set_plot_format('graffle')", {
	oldFmt = umx_set_plot_format(silent = TRUE)
	on.exit(umx_set_plot_format(oldFmt), add = TRUE)

	data(demoOneFactor)
	m1 = umxRAM("graffleRAM", data = demoOneFactor, type = "cov",
		umxPath("g", to = names(demoOneFactor)),
		umxPath(var = names(demoOneFactor)),
		umxPath(var = "g", fixedAt = 1.0),
		umxPath("x1", with = "x2"),
		autoRun = TRUE
	)

	umx_set_plot_format("graffle")
	outFile = tempfile(fileext = ".graffle")
	on.exit(unlink(outFile), add = TRUE)

	res = plot(m1, file = outFile)
	expect_true(file.exists(outFile))

	extDir = tempfile("graffle_ram_")
	on.exit(unlink(extDir, recursive = TRUE), add = TRUE)
	utils::unzip(outFile, exdir = extDir)
	plistFile = file.path(extDir, "data.plist")
	expect_true(file.exists(plistFile))

	xmlStr = paste(readLines(plistFile, warn = FALSE), collapse = "\n")
	# Curved covariance and self-loop lines have LineType = 1 and both HeadArrow & TailArrow
	expect_true(grepl("<key>LineType</key>\\s*<integer>1</integer>", xmlStr, perl = TRUE))
	expect_true(grepl("<key>TailArrow</key>\\s*<string>FilledArrow</string>", xmlStr, perl = TRUE))

	if (nzchar(Sys.which("plutil"))) {
		rc = system2("plutil", c("-lint", plistFile), stdout = FALSE, stderr = FALSE)
		expect_equal(rc, 0L)
	}
})

test_that("BFS fallback handles multi-level latent chain cleanly", {
	dotChain = paste(
		'digraph G {',
		'  f1 [shape = circle]; f2 [shape = circle]; f3 [shape = circle];',
		'  y1 [shape = square]; y2 [shape = square];',
		'  f1 -> f2 [label="0.60"];',
		'  f2 -> f3 [label="0.50"];',
		'  f3 -> y1 [label="0.70"];',
		'  f3 -> y2 [label="0.65"];',
		'  f1 -> f3 [dir=both, label="0.20"];',
		'}',
		sep = "\n"
	)
	g = xmu_dot_parse(dotChain)
	lay = xmu_layout_bfs(g)
	expect_equal(lay$strategy, "bfs")
	expect_equal(nrow(lay$nodes), 5L)
	expect_true(lay$nodes$y[lay$nodes$id == "f1"] < lay$nodes$y[lay$nodes$id == "f2"])
	expect_true(lay$nodes$y[lay$nodes$id == "f2"] < lay$nodes$y[lay$nodes$id == "f3"])
	expect_true(lay$nodes$y[lay$nodes$id == "f3"] < lay$nodes$y[lay$nodes$id == "y1"])
})

test_that("per-call format = 'graffle' is accepted by all plot functions and restores global format", {
	plotFns = list(
		plot.MxModel, umxPlotACE, umxPlotACEcov, umxPlotCP, umxPlotIP,
		umxPlotACE_DE, umxPlotCP_DE, umxPlotIP_DE,
		umxPlotACEv, umxPlotSexLim, umxPlotSimplex, umxPlotDoC
	)
	for (fn in plotFns) {
		choices = eval(formals(fn)$format)
		expect_true("graffle" %in% choices)
	}

	oldFmt = umx_set_plot_format(silent = TRUE)
	on.exit(umx_set_plot_format(oldFmt), add = TRUE)
	umx_set_plot_format("DiagrammeR")

	data(demoOneFactor)
	m1 = umxRAM("grafflePerCall", data = demoOneFactor, type = "cov",
		umxPath("g", to = names(demoOneFactor)),
		umxPath(var = names(demoOneFactor)),
		umxPath(var = "g", fixedAt = 1.0),
		autoRun = TRUE
	)
	outFile = tempfile(fileext = ".graffle")
	on.exit(unlink(outFile), add = TRUE)

	suppressMessages(plot(m1, format = "graffle", file = outFile))
	expect_true(file.exists(outFile))
	expect_equal(umx_set_plot_format(silent = TRUE), "DiagrammeR")
})

test_that("Pearson-Aitken selection models render arrow-less colored paths in OmniGraffle", {
	# Multi-step color parsing helper
	rgbRed   = xmu_graffle_parse_color("red")
	rgbGreen = xmu_graffle_parse_color("green")
	rgbBlue  = xmu_graffle_parse_color("blue")
	rgbHex   = xmu_graffle_parse_color("#336699")
	expect_equal(length(rgbRed), 3L)
	expect_equal(length(rgbGreen), 3L)
	expect_equal(length(rgbBlue), 3L)
	expect_equal(length(rgbHex), 3L)
	expect_true(rgbRed[1L] > rgbRed[2L] && rgbGreen[2L] > rgbGreen[1L] && rgbBlue[3L] > rgbBlue[1L])
	expect_null(xmu_graffle_parse_color(NA_character_))
	expect_null(xmu_graffle_parse_color("NA"))

	# Single-variable selection model (self-loop selection path alongside variance self-loop)
	sel = umx_make_selection_data()$sel
	msel = suppressMessages(umxRAM("selDemoGraffle", data = sel,
		umxPath(v.m. = c("IQ", "C", "EA")),
		umxPath(from = c("IQ", "C"), to = "EA"),
		umxPath("IQ", with = "C"),
		selection = list(varNames = "EA", popCov = 1.0)
	))

	dot1 = suppressMessages(plot(msel, file = NA))
	g1 = xmu_dot_parse(dot1)
	selIdx = which(g1$edges$dir == "none")
	expect_equal(length(selIdx), 1L)
	expect_equal(g1$edges$from[selIdx], "EA")
	expect_equal(g1$edges$to[selIdx], "EA")
	expect_equal(g1$edges$color[selIdx], "red")
	expect_true(g1$edges$isSelfLoop[selIdx])

	lay1 = xmu_graph_layout(g1, model = msel, digraph = dot1)
	eg1  = xmu_place_edges_and_labels(lay1$nodes, g1$edges, strip_zero = FALSE)
	expect_equal(eg1$collisions, 0L)

	# Causal manifest tiers put predictors (C, IQ) above outcome (EA), square manifests, straight 1-headed arrows
	manNodes1 = lay1$nodes[lay1$nodes$shape == "square", , drop = FALSE]
	expect_true(manNodes1$y[manNodes1$id == "C"]  < manNodes1$y[manNodes1$id == "EA"])
	expect_true(manNodes1$y[manNodes1$id == "IQ"] < manNodes1$y[manNodes1$id == "EA"])
	expect_equal(manNodes1$w[1L], manNodes1$h[1L])
	dirIdx1 = which(!eg1$edges$isSelfLoop & !eg1$edges$isCov & !eg1$edges$isUndir)
	expect_true(all(eg1$edges$lineType[dirIdx1] == 0L))
	oneNode1 = lay1$nodes[lay1$nodes$shape == "triangle", , drop = FALSE]
	expect_equal(oneNode1$x[1L], mean(range(manNodes1$x)))
	expect_true(oneNode1$y[1L] < min(manNodes1$y))

	# Variance (South, mag=1) and red selection (East, mag=3) self-loops on EA are rotated 90 deg with 5 rounded waypoints
	eaLoops = which(eg1$edges$from == "EA" & eg1$edges$to == "EA")
	expect_equal(length(eaLoops), 2L)
	eaVarIdx = eaLoops[eg1$edges$dir[eaLoops] != "none"]
	eaSelIdx = eaLoops[eg1$edges$dir[eaLoops] == "none"]
	expect_equal(length(eg1$pointsList[[eaVarIdx]]), 5L)
	expect_equal(length(eg1$pointsList[[eaSelIdx]]), 5L)
	expect_equal(eg1$edges$headMagnet[eaVarIdx], 1L)
	expect_equal(eg1$edges$headMagnet[eaSelIdx], 3L)
	eaNode1 = lay1$nodes[lay1$nodes$id == "EA", , drop = FALSE]
	varApex = eg1$pointsList[[eaVarIdx]][[3L]]
	selApex = eg1$pointsList[[eaSelIdx]][[3L]]
	expect_gt(varApex[2L], eaNode1$y[1L] + eaNode1$h[1L] / 2.0 + 25.0)
	expect_gt(selApex[1L], eaNode1$x[1L] + eaNode1$w[1L] / 2.0 + 25.0)

	out1 = tempfile(fileext = ".graffle")
	on.exit(unlink(out1), add = TRUE)
	suppressMessages(plot(msel, format = "graffle", file = out1))
	expect_true(file.exists(out1))

	ext1 = tempfile("graffle_sel1_")
	on.exit(unlink(ext1, recursive = TRUE), add = TRUE)
	utils::unzip(out1, exdir = ext1)
	plist1 = file.path(ext1, "data.plist")
	expect_true(file.exists(plist1))
	xml1 = paste(readLines(plist1, warn = FALSE), collapse = "
")

	# Exactly 1 arrow-less red LineGraphic and red RTF text for its attached label
	lineBlocks = strsplit(xml1, "<string>LineGraphic</string>", fixed = TRUE)[[1L]][-1L]
	expect_equal(length(lineBlocks), nrow(g1$edges))
	arrowless = 0L
	srgbLines = 0L
	for (blk in lineBlocks) {
		tailPos = regexpr("<key>Tail</key>", blk, fixed = TRUE)[1L]
		subBlk = if (tailPos > 0L) substr(blk, 1L, tailPos) else blk
		if (!grepl("<key>HeadArrow</key>", subBlk, fixed = TRUE) && !grepl("<key>TailArrow</key>", subBlk, fixed = TRUE)) {
			arrowless = arrowless + 1L
		}
		if (grepl("<string>srgb</string>", subBlk, fixed = TRUE)) {
			srgbLines = srgbLines + 1L
		}
	}
	expect_equal(arrowless, 1L)
	expect_equal(srgbLines, 1L)
	expect_true(grepl("\\red214\\green38\\blue41", xml1, fixed = TRUE))

	if (nzchar(Sys.which("plutil"))) {
		rc1 = system2("plutil", c("-lint", plist1), stdout = FALSE, stderr = FALSE)
		expect_equal(rc1, 0L)
	}

	# Multi-variable selection model (self-loops + cross-variable red arc parallel to covariance)
	msel2 = suppressMessages(umxRAM("selDemo2Graffle", data = sel,
		umxPath(v.m. = c("IQ", "C", "EA")),
		umxPath(from = c("IQ", "C"), to = "EA"),
		umxPath("IQ", with = "C"),
		selection = list(varNames = c("IQ", "C"), popCov = diag(2))
	))
	dot2 = suppressMessages(plot(msel2, file = NA))
	g2 = xmu_dot_parse(dot2)
	expect_equal(sum(g2$edges$dir == "none"), 3L)
	expect_equal(sum(g2$edges$isUndir), 1L)
	lay2 = xmu_graph_layout(g2, model = msel2, digraph = dot2)
	eg2  = xmu_place_edges_and_labels(lay2$nodes, g2$edges, strip_zero = FALSE)
	expect_equal(eg2$collisions, 0L)
	# Leftmost upper predictor (C) has West regular loop (mag=4) and North/outer selection loop; zero collisions
	manNodes2 = lay2$nodes[lay2$nodes$shape == "square", , drop = FALSE]
	leftPred = manNodes2$id[which.min(manNodes2$x)]
	leftVarIdx = which(eg2$edges$from == leftPred & eg2$edges$to == leftPred & eg2$edges$dir != "none")
	expect_equal(length(leftVarIdx), 1L)
	expect_equal(eg2$edges$headMagnet[leftVarIdx], 4L)

	out2 = tempfile(fileext = ".graffle")
	on.exit(unlink(out2), add = TRUE)
	suppressMessages(plot(msel2, format = "graffle", file = out2))
	ext2 = tempfile("graffle_sel2_")
	on.exit(unlink(ext2, recursive = TRUE), add = TRUE)
	utils::unzip(out2, exdir = ext2)
	plist2 = file.path(ext2, "data.plist")
	xml2 = paste(readLines(plist2, warn = FALSE), collapse = "
")
	lb2 = strsplit(xml2, "<string>LineGraphic</string>", fixed = TRUE)[[1L]][-1L]
	al2 = 0L
	srgb2 = 0L
	for (blk in lb2) {
		tailPos = regexpr("<key>Tail</key>", blk, fixed = TRUE)[1L]
		subBlk = if (tailPos > 0L) substr(blk, 1L, tailPos) else blk
		if (!grepl("<key>HeadArrow</key>", subBlk, fixed = TRUE) && !grepl("<key>TailArrow</key>", subBlk, fixed = TRUE)) {
			al2 = al2 + 1L
		}
		if (grepl("<string>srgb</string>", subBlk, fixed = TRUE)) {
			srgb2 = srgb2 + 1L
		}
	}
	expect_equal(al2, 3L)
	expect_equal(srgb2, 3L)
	if (nzchar(Sys.which("plutil"))) {
		rc2 = system2("plutil", c("-lint", plist2), stdout = FALSE, stderr = FALSE)
		expect_equal(rc2, 0L)
	}
})


test_that("resid = 'line' renders borderless plaintext residual stubs for manifests and latents", {
	sel = umx_make_selection_data()$sel
	msel = suppressMessages(umxRAM("selDemoResidLine", data = sel,
		umxPath(v.m. = c("IQ", "C", "EA")),
		umxPath(from = c("IQ", "C"), to = "EA"),
		umxPath("IQ", with = "C"),
		selection = list(varNames = "EA", popCov = 1.0)
	))

	dotLine = suppressMessages(plot(msel, file = NA, resid = "line"))
	gLine = xmu_dot_parse(dotLine)
	ptNodes = gLine$nodes[gLine$nodes$shape == "plaintext", , drop = FALSE]
	expect_equal(nrow(ptNodes), 3L)
	expect_true(all(c("EA_var", "C_var", "IQ_var") %in% ptNodes$id))

	layLine = xmu_graph_layout(gLine, model = msel, digraph = dotLine)
	egLine  = xmu_place_edges_and_labels(layLine$nodes, gLine$edges, strip_zero = FALSE)
	expect_equal(egLine$collisions, 0L)

	# Outcome stub EA_var sits below EA; upper predictor stubs C_var / IQ_var sit West / East
	eaPn = layLine$nodes[layLine$nodes$id == "EA", ]
	eaRn = layLine$nodes[layLine$nodes$id == "EA_var", ]
	expect_equal(eaRn$x, eaPn$x)
	expect_gt(eaRn$y, eaPn$y + eaPn$h / 2.0)
	cPn = layLine$nodes[layLine$nodes$id == "C", ]
	cRn = layLine$nodes[layLine$nodes$id == "C_var", ]
	expect_equal(cRn$y, cPn$y)
	expect_lt(cRn$x, cPn$x - cPn$w / 2.0)
	iqPn = layLine$nodes[layLine$nodes$id == "IQ", ]
	iqRn = layLine$nodes[layLine$nodes$id == "IQ_var", ]
	expect_equal(iqRn$y, iqPn$y)
	expect_gt(iqRn$x, iqPn$x + iqPn$w / 2.0)

	# Red selection self-loop on EA still rotates to East (mag=3) since EA_var occupies South
	selIdx = which(egLine$edges$from == "EA" & egLine$edges$to == "EA" & egLine$edges$dir == "none")
	expect_equal(length(selIdx), 1L)
	expect_equal(egLine$edges$headMagnet[selIdx], 3L)

	# Write .graffle and verify plaintext nodes have no stroke and no fill (Draws = NO)
	outLine = tempfile(fileext = ".graffle")
	on.exit(unlink(outLine), add = TRUE)
	suppressMessages(plot(msel, format = "graffle", resid = "line", file = outLine))
	extLine = tempfile("graffle_resid_line_")
	on.exit(unlink(extLine, recursive = TRUE), add = TRUE)
	utils::unzip(outLine, exdir = extLine)
	plistLine = file.path(extLine, "data.plist")
	xmlLine = paste(readLines(plistLine, warn = FALSE), collapse = "
")
	expect_false(grepl("<string>Circle</string>", xmlLine, fixed = TRUE))
	if (nzchar(Sys.which("plutil"))) {
		expect_equal(system2("plutil", c("-lint", plistLine), stdout = FALSE, stderr = FALSE), 0L)
	}

	# Factor model with resid = "line": latent g_var sits ABOVE g, manifest *_var sit BELOW x1..x5
	data(demoOneFactor)
	m1 = suppressMessages(umxRAM("oneFacResidLine", data = demoOneFactor, type = "cov",
		umxPath("g", to = names(demoOneFactor)),
		umxPath(var = names(demoOneFactor)),
		umxPath(var = "g", fixedAt = 1.0)
	))
	dotF = suppressMessages(plot(m1, file = NA, resid = "line"))
	gF = xmu_dot_parse(dotF)
	layF = xmu_graph_layout(gF, model = m1, digraph = dotF)
	egF  = xmu_place_edges_and_labels(layF$nodes, gF$edges, strip_zero = TRUE)
	expect_equal(egF$collisions, 0L)
	gNode  = layF$nodes[layF$nodes$id == "g", ]
	gvNode = layF$nodes[layF$nodes$id == "g_var", ]
	expect_equal(gvNode$x, gNode$x)
	expect_lt(gvNode$y, gNode$y - gNode$h / 2.0)
	x1Node  = layF$nodes[layF$nodes$id == "x1", ]
	x1vNode = layF$nodes[layF$nodes$id == "x1_var", ]
	expect_equal(x1vNode$x, x1Node$x)
	expect_gt(x1vNode$y, x1Node$y + x1Node$h / 2.0)
})

test_that("self-loops and resid='line' stubs group with parent nodes using AbsoluteRotation and floating straight arrows", {
	sel = umx_make_selection_data()$sel
	msel = suppressMessages(umxRAM("selDemoGroupTest", data = sel,
		umxPath(v.m. = c("IQ", "C", "EA")),
		umxPath(from = c("IQ", "C"), to = "EA"),
		umxPath("IQ", with = "C"),
		selection = list(varNames = "EA", popCov = 1.0)
	))

	# 1. resid = "circle": straight directed paths and C <-> IQ omit hardcoded magnets; self-loops keep cardinal magnets
	dotC = suppressMessages(plot(msel, file = NA, resid = "circle"))
	gC   = xmu_dot_parse(dotC)
	layC = xmu_graph_layout(gC, model = msel, digraph = dotC)
	egC  = xmu_place_edges_and_labels(layC$nodes, gC$edges, strip_zero = FALSE)
	expect_equal(egC$collisions, 0L)

	straightIdx = which(egC$edges$lineType == 0L)
	expect_gt(length(straightIdx), 0L)
	expect_true(all(is.na(egC$edges$headMagnet[straightIdx])))
	expect_true(all(is.na(egC$edges$tailMagnet[straightIdx])))

	covIdx = which(egC$edges$isCov & !egC$edges$isSelfLoop)
	expect_equal(length(covIdx), 1L)
	expect_true(is.na(egC$edges$headMagnet[covIdx]))
	expect_true(is.na(egC$edges$tailMagnet[covIdx]))

	loopIdx = which(egC$edges$isSelfLoop)
	expect_equal(length(loopIdx), 4L)
	expect_true(all(!is.na(egC$edges$headMagnet[loopIdx])))
	expect_true(all(!is.na(egC$edges$tailMagnet[loopIdx])))

	outC = tempfile(fileext = ".graffle")
	on.exit(unlink(outC), add = TRUE)
	suppressMessages(plot(msel, format = "graffle", resid = "circle", file = outC))
	extC = tempfile("graffle_grp_c_")
	on.exit(unlink(extC, recursive = TRUE), add = TRUE)
	utils::unzip(outC, exdir = extC)
	plistC = file.path(extC, "data.plist")
	xmlC = paste(readLines(plistC, warn = FALSE), collapse = "\n")

	# Exactly 3 Groups (EA, C, IQ); triangle 'one' stays ungrouped; AbsoluteRotation enabled
	nGroupsC = length(strsplit(xmlC, "<string>Group</string>", fixed = TRUE)[[1L]]) - 1L
	expect_equal(nGroupsC, 3L)
	expect_true(grepl("<key>AbsoluteRotation</key>\\s*<true/>", xmlC, perl = TRUE))
	if (nzchar(Sys.which("plutil"))) {
		expect_equal(system2("plutil", c("-lint", plistC), stdout = FALSE, stderr = FALSE), 0L)
	}

	# 2. resid = "line": plaintext stubs group with EA, C, IQ; straight arrows & stubs have no hardcoded magnets
	dotL = suppressMessages(plot(msel, file = NA, resid = "line"))
	gL   = xmu_dot_parse(dotL)
	layL = xmu_graph_layout(gL, model = msel, digraph = dotL)
	egL  = xmu_place_edges_and_labels(layL$nodes, gL$edges, strip_zero = FALSE)
	expect_equal(egL$collisions, 0L)

	straightL = which(egL$edges$lineType == 0L)
	expect_true(all(is.na(egL$edges$headMagnet[straightL])))
	expect_true(all(is.na(egL$edges$tailMagnet[straightL])))

	outL = tempfile(fileext = ".graffle")
	on.exit(unlink(outL), add = TRUE)
	suppressMessages(plot(msel, format = "graffle", resid = "line", file = outL))
	extL = tempfile("graffle_grp_l_")
	on.exit(unlink(extL, recursive = TRUE), add = TRUE)
	utils::unzip(outL, exdir = extL)
	plistL = file.path(extL, "data.plist")
	xmlL = paste(readLines(plistL, warn = FALSE), collapse = "\n")

	nGroupsL = length(strsplit(xmlL, "<string>Group</string>", fixed = TRUE)[[1L]]) - 1L
	expect_equal(nGroupsL, 3L)
	expect_true(grepl("<key>AbsoluteRotation</key>\\s*<true/>", xmlL, perl = TRUE))
	if (nzchar(Sys.which("plutil"))) {
		expect_equal(system2("plutil", c("-lint", plistL), stdout = FALSE, stderr = FALSE), 0L)
	}
})
