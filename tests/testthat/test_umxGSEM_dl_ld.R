# umxGSEM_dl_ld: cache-hit is offline; custom urls skip the EUR checksum; bad urls error.

library(testthat)
library(umx)

test_that("umxGSEM_dl_ld uses the cache when 22 chromosomes are present", {
	tmpDir = file.path(tempdir(), paste0("gsem_ld_", as.integer(Sys.time())))
	on.exit(unlink(tmpDir, recursive = TRUE), add = TRUE)
	dir.create(tmpDir)
	for (cc in 1:22) {
		writeLines("100", file.path(tmpDir, paste0(cc, ".l2.M_5_50")))
		writeBin(raw(8), file.path(tmpDir, paste0(cc, ".l2.ldscore.gz")))
	}
	badUrl = "https://invalid.example/eur_w_ld_chr.tar.gz"
	expect_message(
		got <- umxGSEM_dl_ld(dest = tmpDir, overwrite = FALSE, url = badUrl),
		"Using cached", fixed = TRUE)
	expect_equal(got, tmpDir)
})

test_that("umxGSEM_dl_ld errors on missing cache and bad url", {
	skip_on_cran()
	tmpDir = file.path(tempdir(), paste0("gsem_ld_miss_", as.integer(Sys.time())))
	on.exit(unlink(tmpDir, recursive = TRUE), add = TRUE)
	expect_error(
		umxGSEM_dl_ld(dest = tmpDir, overwrite = FALSE, url = "https://invalid.example/eur_w_ld_chr.tar.gz"),
		"Download failed", fixed = TRUE)
})

test_that("umxGSEM_dl_ld installs a local tarball without the EUR checksum", {
	tmpRoot = file.path(tempdir(), paste0("gsem_ld_tar_", as.integer(Sys.time())))
	on.exit(unlink(tmpRoot, recursive = TRUE), add = TRUE)
	srcDir = file.path(tmpRoot, "eur_w_ld_chr")
	dir.create(srcDir, recursive = TRUE)
	for (cc in 1:22) {
		writeLines("100", file.path(srcDir, paste0(cc, ".l2.M_5_50")))
		writeBin(raw(8), file.path(srcDir, paste0(cc, ".l2.ldscore.gz")))
	}
	tarball = file.path(tmpRoot, "custom.tar.gz")
	oldWd = getwd()
	on.exit(setwd(oldWd), add = TRUE)
	setwd(tmpRoot)
	utils::tar(tarball, files = "eur_w_ld_chr", compression = "gzip", tar = "internal")
	setwd(oldWd)
	destDir = file.path(tmpRoot, "installed")
	got = umxGSEM_dl_ld(dest = destDir, url = paste0("file://", tarball), overwrite = TRUE)
	expect_equal(got, destDir)
	expect_true(all(file.exists(file.path(destDir, paste0(1:22, ".l2.ldscore.gz")))))
	expect_true(all(file.exists(file.path(destDir, paste0(1:22, ".l2.M_5_50")))))
})

test_that("umxGSEM_dl_ld rejects a wrong checksum", {
	tmpRoot = file.path(tempdir(), paste0("gsem_ld_md5_", as.integer(Sys.time())))
	on.exit(unlink(tmpRoot, recursive = TRUE), add = TRUE)
	srcDir = file.path(tmpRoot, "eur_w_ld_chr")
	dir.create(srcDir, recursive = TRUE)
	for (cc in 1:22) {
		writeLines("100", file.path(srcDir, paste0(cc, ".l2.M_5_50")))
		writeBin(raw(8), file.path(srcDir, paste0(cc, ".l2.ldscore.gz")))
	}
	tarball = file.path(tmpRoot, "custom.tar.gz")
	oldWd = getwd()
	on.exit(setwd(oldWd), add = TRUE)
	setwd(tmpRoot)
	utils::tar(tarball, files = "eur_w_ld_chr", compression = "gzip", tar = "internal")
	setwd(oldWd)
	expect_error(
		umxGSEM_dl_ld(dest = file.path(tmpRoot, "installed"), url = paste0("file://", tarball),
			md5 = "deadbeefdeadbeefdeadbeefdeadbeef", overwrite = TRUE),
		"Checksum mismatch", fixed = TRUE)
})
