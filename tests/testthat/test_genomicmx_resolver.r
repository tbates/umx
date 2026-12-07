library(umx)
library(testthat)

# Resolver selection tests: BUILD_INFO-directed pick (no network).
# Fixture mirrors the Dec 2026 release: four same-platform generations where
# lexicographic SHA order ('e' > '4') picks stale August over current December.

macUrls = c(
	"https://github.com/tbates/umx/releases/download/genomicmx/OpenMx_2.50_2aa7f91_macOS_arm64_R4.6.tgz",
	"https://github.com/tbates/umx/releases/download/genomicmx/OpenMx_2.50_e36a297_macOS_arm64_R4.6.tgz",
	"https://github.com/tbates/umx/releases/download/genomicmx/OpenMx_2.50_10056f4_macOS_arm64_R4.6.tgz",
	"https://github.com/tbates/umx/releases/download/genomicmx/OpenMx_2.50_43493ac_macOS_arm64_R4.6.tgz"
)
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

test_that("resolver follows BUILD_INFO, not SHA order", {
	pick = xmu_select_genomicmx_asset(macUrls, buildInfoDec)
	expect_equal(pick, macUrls[4])
	expect_false(grepl("e36a297", pick, fixed = TRUE))
})

test_that("resolver returns NULL without an exact match", {
	expect_null(xmu_select_genomicmx_asset(macUrls, "Version: 2.50\nNo file line here\n"))
	expect_null(xmu_select_genomicmx_asset(macUrls, ""))
	expect_null(xmu_select_genomicmx_asset(character(0), buildInfoDec))
	expect_null(xmu_select_genomicmx_asset(macUrls, "File: OpenMx_9.99_deadbee_macOS_arm64_R4.6.tgz\n"))
})
