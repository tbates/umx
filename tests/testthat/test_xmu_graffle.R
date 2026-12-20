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
