library(umx)
library(testthat)

# Up-to-date check tests: pure string logic (no network).

buildInfoDec = paste(c(
	"Version: 2.50",
	"SHA: 43493acf1e3b687e9ca518a720dfe3935320da68",
	"SHA7: 43493ac",
	"OS: macOS",
	"Arch: arm64",
	"R: 4.6",
	"Date: 2026-12-05T03:59:42Z",
	"File: OpenMx_2.50_43493ac_macOS_arm64_R4.6.tgz"
), collapse = "\n")

test_that("build_info_field reads File and SHA7", {
	expect_equal(xmu_genomicmx_build_info_field(buildInfoDec, "File"), "OpenMx_2.50_43493ac_macOS_arm64_R4.6.tgz")
	expect_equal(xmu_genomicmx_build_info_field(buildInfoDec, "SHA7"), "43493ac")
	expect_null(xmu_genomicmx_build_info_field(buildInfoDec, "Nope"))
	expect_null(xmu_genomicmx_build_info_field("", "File"))
	expect_null(xmu_genomicmx_build_info_field(NULL, "File"))
})

test_that("up_to_date matches stamps correctly", {
	expect_true(xmu_genomicmx_up_to_date("972106a", "972106a"))
	expect_true(xmu_genomicmx_up_to_date("v2.50.00.00-139-g43493acf1", "43493ac"))
	expect_false(xmu_genomicmx_up_to_date("e36a297", "43493ac"))
	expect_false(xmu_genomicmx_up_to_date("unknown", "43493ac"))
	expect_false(xmu_genomicmx_up_to_date("", "43493ac"))
	expect_false(xmu_genomicmx_up_to_date(NULL, "43493ac"))
	expect_false(xmu_genomicmx_up_to_date(NA_character_, "43493ac"))
	expect_false(xmu_genomicmx_up_to_date("v2.50.00.00-139-g43493acf1-dirty", "43493ac"))
	expect_false(xmu_genomicmx_up_to_date("43493ac", NULL))
	expect_false(xmu_genomicmx_up_to_date("43493ac", ""))
})

test_that("installed_openmx_sha mirrors the namespace stamp", {
	s = xmu_installed_openmx_sha()
	ns = tryCatch(asNamespace("OpenMx"), error = function(e) NULL)
	if (is.null(ns) || !exists("gitVersion", envir = ns, inherits = FALSE)) {
		expect_null(s)
	} else {
		expect_equal(s, get("gitVersion", envir = ns, inherits = FALSE))
	}
})
