# Unit tests for umx_file_base()
library(testthat)
library(umx)

test_that("umx_file_base resolves first existing directory across me, you, and ...", {
	dirA = tempfile("umx_fb_a_")
	dirB = tempfile("umx_fb_b_")
	dir.create(dirA)
	dir.create(dirB)
	on.exit(unlink(c(dirA, dirB), recursive = TRUE), add = TRUE)

	expect_equal(umx_file_base(me = "/nonexistent/mac/path", you = dirA), dirA)
	expect_equal(umx_file_base(me = dirA, you = dirB), dirA)
	expect_equal(umx_file_base(me = "C:/nonexistent/win", you = "/nonexistent/linux", extra = dirB), dirB)
	expect_equal(umx_file_base(me = c("/nonexistent/one", dirB)), dirB)
})

test_that("umx_file_base strips trailing slashes and supports normalize", {
	dirA = tempfile("umx_fb_slash_")
	dir.create(dirA)
	on.exit(unlink(dirA, recursive = TRUE), add = TRUE)

	expect_equal(umx_file_base(me = paste0(dirA, "/"), you = "/nonexistent"), dirA)
	normOut = umx_file_base(me = dirA, normalize = TRUE)
	expect_equal(normOut, normalizePath(dirA, winslash = "/", mustWork = FALSE))
})

test_that("umx_file_base resolves relative file with mustExist TRUE and FALSE", {
	dirA = tempfile("umx_fb_f1_")
	dirB = tempfile("umx_fb_f2_")
	dir.create(dirA)
	dir.create(dirB)
	on.exit(unlink(c(dirA, dirB), recursive = TRUE), add = TRUE)

	target = file.path(dirB, "data.csv")
	writeLines("x,y\n1,2", target)

	# Both dirA and dirB exist, but only dirB contains data.csv
	expect_equal(umx_file_base(me = dirA, you = dirB, file = "data.csv", mustExist = TRUE), target)

	# For output files not yet written, mustExist = FALSE picks first existing base dir
	expect_equal(umx_file_base(me = dirA, you = dirB, file = "out.csv", mustExist = FALSE), file.path(dirA, "out.csv"))
	expect_equal(umx_file_base(me = "/nonexistent", you = dirB, file = "out.csv", mustExist = FALSE), file.path(dirB, "out.csv"))
})

test_that("umx_file_base resolves direct file paths and handles missing paths cleanly", {
	fA = tempfile("umx_fb_direct_", fileext = ".csv")
	writeLines("a,b\n1,2", fA)
	on.exit(unlink(fA), add = TRUE)

	expect_equal(umx_file_base(me = "/nonexistent/a.csv", you = fA), fA)
	expect_true(is.na(umx_file_base(me = "/nonexistent/a", you = "/nonexistent/b", mustExist = FALSE)))
	expect_error(umx_file_base(me = "/nonexistent/a", you = "/nonexistent/b"), "me: /nonexistent/a")
	expect_error(umx_file_base(me = "/nonexistent/a", you = "/nonexistent/b", file = "out.csv", mustExist = FALSE), "none of the candidate base directories exist")
	expect_error(umx_file_base(), "at least one non-empty path")
	expect_error(umx_file_base(me = tempdir(), file = ""), "single non-empty character string")
})
