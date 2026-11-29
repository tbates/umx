library(testthat)
library(umx)
library(OpenMx)

# Feature: twin builders filter data= by zygosity codes correctly. Default
# codes split MZ/DZ rows; multi-code vectors are kept whole (were: the MZ
# line defaulted to "DZ" rows, and scalar-test ifelse() truncated vectors
# to [1]). Builds only (autoRun = FALSE); asserts group sizes.
test_that("umxACE splits data= by default codes", {
	data(GFF)
	m = umxACE(selDVs = c("gff", "fc", "qol", "hap", "sat", "AD"), data = GFF,
		zyg = "zyg_2grp", autoRun = FALSE)
	expect_equal(nrow(m$MZ$data$observed), 1171)
	expect_equal(nrow(m$DZ$data$observed), 2014)
})

test_that("umxACE keeps multi-code vectors whole", {
	data(GFF)
	mzCodes = c("MZMM", "MZFF")
	dzCodes = c("DZMM", "DZFF")
	m = umxACE(selDVs = c("gff", "fc", "qol", "hap", "sat", "AD"), data = GFF,
		zyg = "zyg_6grp", mzData = mzCodes, dzData = dzCodes, autoRun = FALSE)
	expect_equal(nrow(m$MZ$data$observed), nrow(subset(GFF, zyg_6grp %in% mzCodes)))
	expect_equal(nrow(m$DZ$data$observed), nrow(subset(GFF, zyg_6grp %in% dzCodes)))
})

test_that("umxCP splits data= by default codes", {
	data(GFF)
	m = umxCP(selDVs = c("gff", "fc", "qol", "hap", "sat", "AD"), nFac = 1,
		data = GFF, zyg = "zyg_2grp", autoRun = FALSE)
	expect_equal(nrow(m$MZ$data$observed), 1171)
	expect_equal(nrow(m$DZ$data$observed), 2014)
})

test_that("umxCP keeps multi-code vectors whole", {
	data(GFF)
	mzCodes = c("MZMM", "MZFF")
	dzCodes = c("DZMM", "DZFF")
	m = umxCP(selDVs = c("gff", "fc", "qol", "hap", "sat", "AD"), nFac = 1,
		data = GFF, zyg = "zyg_6grp", mzData = mzCodes, dzData = dzCodes,
		autoRun = FALSE)
	expect_equal(nrow(m$MZ$data$observed), nrow(subset(GFF, zyg_6grp %in% mzCodes)))
	expect_equal(nrow(m$DZ$data$observed), nrow(subset(GFF, zyg_6grp %in% dzCodes)))
})

test_that("umxIP splits data= by default codes", {
	data(GFF)
	m = umxIP(selDVs = c("gff", "fc"), sep = "_T", data = GFF, zyg = "zyg_2grp",
		mzData = NULL, dzData = NULL, autoRun = FALSE)
	expect_equal(nrow(m$MZ$data$observed), 1171)
	expect_equal(nrow(m$DZ$data$observed), 2014)
})

test_that("umxIP keeps multi-code vectors whole", {
	data(GFF)
	mzCodes = c("MZMM", "MZFF")
	dzCodes = c("DZMM", "DZFF")
	m = umxIP(selDVs = c("gff", "fc"), sep = "_T", data = GFF, zyg = "zyg_6grp",
		mzData = mzCodes, dzData = dzCodes, autoRun = FALSE)
	expect_equal(nrow(m$MZ$data$observed), nrow(subset(GFF, zyg_6grp %in% mzCodes)))
	expect_equal(nrow(m$DZ$data$observed), nrow(subset(GFF, zyg_6grp %in% dzCodes)))
})

test_that("umxDoC keeps multi-code vectors whole", {
	data(docData)
	mzCodes = c("MZFF", "MZMM")
	dzCodes = c("DZFF", "DZMM")
	m = umxDoC(var1Indicators = paste0("varA", 1:3), var2Indicators = paste0("varB", 1:3),
		data = docData, mzData = mzCodes, dzData = dzCodes, autoRun = FALSE)
	expect_equal(nrow(m$MZ$data$observed), nrow(subset(docData, zygosity %in% mzCodes)))
	expect_equal(nrow(m$DZ$data$observed), nrow(subset(docData, zygosity %in% dzCodes)))
})

test_that("umxDoC2 keeps multi-code vectors whole", {
	data(docData)
	mzCodes = c("MZFF", "MZMM")
	dzCodes = c("DZFF", "DZMM")
	m = umxDoC2(var1Indicators = paste0("varA", 1:3), var2Indicators = paste0("varB", 1:3),
		data = docData, mzData = mzCodes, dzData = dzCodes, autoRun = FALSE)
	expect_equal(nrow(m$MZ$data$observed), nrow(subset(docData, zygosity %in% mzCodes)))
	expect_equal(nrow(m$DZ$data$observed), nrow(subset(docData, zygosity %in% dzCodes)))
})
