# umxGSEM_ldsc: imxLDSC wrap, OpenMx V names, umxGSEM can consume the covstruc.

library(testthat)
library(umx)

skip_if(is.null(get0("imxLDSC", envir = asNamespace("OpenMx"), inherits = FALSE)), "imxLDSC not in this OpenMx")
skip_if_not(xmu_has_summary_mxData(), "OpenMx fork with type='summary' support is required")

test_that("umxGSEM_ldsc labels V and umxGSEM accepts the covstruc", {
	testDir = file.path(tempdir(), paste0("umx_ldsc_", as.integer(Sys.time())))
	on.exit(unlink(testDir, recursive = TRUE), add = TRUE)
	dir.create(testDir)
	oldWd = getwd()
	on.exit(setwd(oldWd), add = TRUE)
	setwd(testDir)

	nSnp = 80L
	snpIds = paste0("rs", seq_len(nSnp))
	a1Ref = rep(c("A", "C"), length.out = nSnp)
	a2Ref = rep(c("G", "T"), length.out = nSnp)
	refFile = file.path(testDir, "w_hm3.snplist")
	write.table(data.frame(SNP = snpIds, A1 = a1Ref, A2 = a2Ref, stringsAsFactors = FALSE),
		refFile, row.names = FALSE, col.names = TRUE, sep = " ", quote = FALSE, eol = "\n")

	# Positive LDSC heritability and covariance signal: Z^2 scales positively with L2
	set.seed(42)
	l2Chr1  = runif(nSnp, 1, 5)
	signs   = rep(c(1, -1), length.out = nSnp)
	zShared = rnorm(nSnp, mean = 0, sd = 0.25)
	z1      = signs * sqrt(1 + 2.0 * l2Chr1) + zShared + rnorm(nSnp, mean = 0, sd = 0.15)
	z2      = signs * sqrt(1 + 1.5 * l2Chr1) + zShared + rnorm(nSnp, mean = 0, sd = 0.15)
	p1      = 2 * stats::pnorm(-abs(z1))
	p2      = 2 * stats::pnorm(-abs(z2))

	g1 = file.path(testDir, "t1.txt")
	write.table(data.frame(SNP = snpIds, A1 = a1Ref, A2 = a2Ref, P = p1,
		effect = z1 / sqrt(1000), N = rep(1000, nSnp), INFO = 0.95, MAF = 0.2, stringsAsFactors = FALSE),
		g1, row.names = FALSE, col.names = TRUE, sep = " ", quote = FALSE, eol = "\n")
	g2 = file.path(testDir, "t2.txt")
	write.table(data.frame(SNP = snpIds, A1 = a1Ref, A2 = a2Ref, P = p2,
		effect = z2 / sqrt(1200), N = rep(1200, nSnp), INFO = 0.98, MAF = 0.25, stringsAsFactors = FALSE),
		g2, row.names = FALSE, col.names = TRUE, sep = " ", quote = FALSE, eol = "\n")

	ss = umxGSEM_munge(files = c(g1, g2), hm3 = refFile, Ns = c(1000, 1200),
		trait.names = c("T1", "T2"), output_dir = testDir, overwrite = TRUE)
	expect_true(all(file.exists(ss)))

	ldDir = file.path(testDir, "ld")
	dir.create(ldDir)
	for (cc in 1:22) {
		writeLines("100", file.path(ldDir, paste0(cc, ".l2.M_5_50")))
		con = gzfile(file.path(ldDir, paste0(cc, ".l2.ldscore.gz")), "w")
		l2Vals = if (cc == 1L) l2Chr1 else runif(nSnp, 1, 5)
		write.table(data.frame(CHR = cc, SNP = snpIds, BP = seq_len(nSnp), L2 = l2Vals,
			stringsAsFactors = FALSE), con, row.names = FALSE, col.names = TRUE, sep = "\t", quote = FALSE)
		close(con)
	}

	covstruc = umxGSEM_ldsc(
		traits = ss,
		sample.prev = c(NA, NA),
		population.prev = c(NA, NA),
		ld = ldDir,
		wld = ldDir,
		trait.names = c("T1", "T2"),
		n.blocks = 5,
		stand = TRUE,
		select = 1
	)
	expect_true(all(c("S", "V", "I", "N", "m") %in% names(covstruc)))
	expect_equal(colnames(covstruc$S), c("T1", "T2"))
	expect_equal(colnames(covstruc$V), umx:::xmu_gsem_vech_names(c("T1", "T2")))
	expect_equal(dim(covstruc$V), c(3L, 3L))
	expect_true(all(is.finite(covstruc$S)))
	expect_true(all(diag(covstruc$S) > 0))
	expect_true(all(diag(covstruc$V) >= 0))
	expect_silent(umx:::xmu_gsem_check_format(covstruc))

	m = umxGSEM("F1 ~= T1 + T2", covstruc = covstruc, estimation = "DWLS",
		autoRun = FALSE, tryHard = "no", name = "ldsc_cf")
	expect_s4_class(m, "MxModelGSEM")
	expect_setequal(m$manifestVars, c("T1", "T2"))
	expect_setequal(colnames(m$data$observedStats$cov), c("T1", "T2"))
	expect_true(!is.null(m$data$observedStats$useWeight))
	expect_true(!is.null(m$data$observedStats$asymCov))
})

test_that("umxGSEM_ldsc fails fast on a missing ld folder", {
	tmpDir = file.path(tempdir(), paste0("ldsc_nold_", as.integer(Sys.time())))
	on.exit(unlink(tmpDir, recursive = TRUE), add = TRUE)
	dir.create(tmpDir)
	t1 = file.path(tmpDir, "t1.sumstats.gz")
	t2 = file.path(tmpDir, "t2.sumstats.gz")
	writeLines("stub", t1)
	writeLines("stub", t2)
	expect_error(
		umxGSEM_ldsc(traits = c(t1, t2), sample.prev = c(NA, NA), population.prev = c(NA, NA),
			ld = file.path(tmpDir, "no_such_dir"), wld = file.path(tmpDir, "no_such_dir")),
		"umxGSEM_dl_ld", fixed = TRUE)
	expect_error(
		umxGSEM_ldsc(traits = c(t1, t2), sample.prev = c(NA, NA), population.prev = c(NA, NA)),
		"umxGSEM_dl_ld", fixed = TRUE)
})

test_that("umxGSEM_ldsc fails fast on an incomplete ld folder", {
	tmpDir = file.path(tempdir(), paste0("ldsc_partld_", as.integer(Sys.time())))
	on.exit(unlink(tmpDir, recursive = TRUE), add = TRUE)
	dir.create(tmpDir)
	t1 = file.path(tmpDir, "t1.sumstats.gz")
	t2 = file.path(tmpDir, "t2.sumstats.gz")
	writeLines("stub", t1)
	writeLines("stub", t2)
	ldDir = file.path(tmpDir, "ld")
	dir.create(ldDir)
	writeLines("100", file.path(ldDir, "1.l2.M_5_50"))
	writeBin(raw(8), file.path(ldDir, "1.l2.ldscore.gz"))
	expect_error(
		umxGSEM_ldsc(traits = c(t1, t2), sample.prev = c(NA, NA), population.prev = c(NA, NA),
			ld = ldDir, wld = ldDir),
		"umxGSEM_dl_ld", fixed = TRUE)
})

test_that("umxGSEM_ldsc fails fast on a bad wld folder with sep_weights", {
	tmpDir = file.path(tempdir(), paste0("ldsc_badwld_", as.integer(Sys.time())))
	on.exit(unlink(tmpDir, recursive = TRUE), add = TRUE)
	dir.create(tmpDir)
	t1 = file.path(tmpDir, "t1.sumstats.gz")
	t2 = file.path(tmpDir, "t2.sumstats.gz")
	writeLines("stub", t1)
	writeLines("stub", t2)
	ldDir = file.path(tmpDir, "ld")
	dir.create(ldDir)
	for (cc in 1:22) {
		writeLines("100", file.path(ldDir, paste0(cc, ".l2.M_5_50")))
		writeBin(raw(8), file.path(ldDir, paste0(cc, ".l2.ldscore.gz")))
	}
	expect_error(
		umxGSEM_ldsc(traits = c(t1, t2), sample.prev = c(NA, NA), population.prev = c(NA, NA),
			ld = ldDir, wld = file.path(tmpDir, "no_such_dir"), sep_weights = TRUE),
		"'wld'", fixed = TRUE)
})

test_that("umxGSEM start-value helper skips eigen starts silently when diag(S) <= 0", {
	sBad = matrix(c(-1e-6, 0, 0, 0.1), nrow = 2L, dimnames = list(c("T1", "T2"), c("T1", "T2")))
	vNames = umx:::xmu_gsem_vech_names(c("T1", "T2"))
	vGood = diag(c(0.01, 0.01, 0.01))
	dimnames(vGood) = list(vNames, vNames)
	badCov = list(S = sBad, V = vGood)

	m = expect_no_warning(
		umxGSEM("F1 ~= T1 + T2", covstruc = badCov, estimation = "DWLS",
			autoRun = FALSE, tryHard = "no", name = "neg_diag_s")
	)
	expect_s4_class(m, "MxModelGSEM")
})
