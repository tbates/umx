# test_file("~/bin/umx/tests/testthat/test_residuals.MxModel.r") 
library(testthat)
library(umx)

# TODO make tests for residuals!
# [] need to get the text output test working
# [] need to test suppress,
# [] digits
# [] Latents in RAM
# [] Latents non-RAM !

test_that("residuals.MxModel works", {
	require(umx)
	data(demoOneFactor)
	manifests = names(demoOneFactor)
	m1 = umxRAM("test", data = mxData(cov(demoOneFactor), type = "cov", numObs = 500),
		umxPath("g", to = manifests),
		umxPath(var = manifests),
		umxPath(var = "g", fixedAt = 1)
	)

	expect_output(residuals(m1))
	# "
	# |   |x1   |x2    |x3   |x4    |x5 |
	# |:--|:----|:-----|:----|:-----|:--|
	# |x1 |.    |.     |0.01 |.     |.  |
	# |x2 |.    |.     |0.01 |-0.01 |.  |
	# |x3 |0.01 |0.01  |.    |.     |.  |
	# |x4 |.    |-0.01 |.    |.     |.  |
	# |x5 |.    |.     |.    |.     |.  |
	# [1] \"nb: You can zoom in on bad values with, e.g. suppress = .01, which will hide values smaller than this. Use digits = to round\""
})

test_that("residuals.MxModel aligns observed to expected order", {
	data(demoOneFactor)
	manifests = names(demoOneFactor)
	m1 = umxRAM("test", data = mxData(cov(demoOneFactor), type = "cov", numObs = 500),
		umxPath("g", to = manifests),
		umxPath(var = manifests),
		umxPath(var = "g", fixedAt = 1)
	)
	r = residuals(m1)
	A = mxEval(A, m1)
	S = mxEval(S, m1)
	E = solve(diag(1, nrow(A)) - A)
	dimnames(E) = dimnames(A)
	Eimp = E %*% S %*% t(E)
	O = m1$data$observed
	want = cov2cor(O) - cov2cor(Eimp[manifests, manifests])
	expect_equal(unname(r), unname(want))
	Eux = umxExpCov(m1, latents = FALSE)
	expect_equal(unname(Eux["x1", "x2"]), unname(Eimp["x1", "x2"]))
	naive = cov2cor(O) - cov2cor(mxGetExpected(m1, "covariance"))
	expect_gt(max(abs(unname(naive) - unname(want))), 0.05)
})

test_that("residuals.MxModel aligns raw-data residuals and means", {
	data(demoOneFactor)
	manifests = names(demoOneFactor)
	m1 = umxRAM("testraw", data = demoOneFactor,
		umxPath("g", to = manifests),
		umxPath(v.m. = manifests),
		umxPath(v1m0 = "g")
	)
	r = residuals(m1)
	A = mxEval(A, m1)
	S = mxEval(S, m1)
	E = solve(diag(1, nrow(A)) - A)
	dimnames(E) = dimnames(A)
	Eimp = E %*% S %*% t(E)
	O = umxHetCor(demoOneFactor)
	want = O[manifests, manifests] - cov2cor(Eimp[manifests, manifests])
	expect_equal(unname(r), unname(want))
	Mux = umxExpMeans(m1)
	Mmx = mxGetExpected(m1, "means")
	expect_equal(unname(Mux[1, "x1"]), unname(Mmx[1, "x1"]))
})
