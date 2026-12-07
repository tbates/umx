library(umx)
library(testthat)

test_that("umxVersion prints the loaded OpenMx path", {
	msgs = character()
	withCallingHandlers(umxVersion(verbose = TRUE), message = function(m) {
		msgs <<- c(msgs, conditionMessage(m))
		invokeRestart("muffleMessage")
	})
	expect_true(any(grepl("OpenMx path: ", msgs, fixed = TRUE)))
	expect_true(any(grepl(find.package("OpenMx"), msgs, fixed = TRUE)))
	expect_true(any(grepl("umx path: ", msgs, fixed = TRUE)))
	expect_true(any(grepl(find.package("umx"), msgs, fixed = TRUE)))
})
