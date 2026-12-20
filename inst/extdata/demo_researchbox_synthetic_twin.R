# ==============================================================================
# End-to-End ResearchBox Open-Science Workflow for Synthetic Twin Data (umx)
# ==============================================================================
# NOTE: Copy this template into your working directory before editing
# (do not edit the bundled copy inside the umx package):
#   demoSrc  = system.file("extdata", "demo_researchbox_synthetic_twin.R", package = "umx")
#   demoCopy = file.path(getwd(), "my_researchbox_synthetic_twin.R")
#   file.copy(demoSrc, demoCopy, overwrite = FALSE)
#   file.edit(demoCopy)
#
# Run it as-is using umx's built-in `twinData`, then adapt the configuration
# block and Step 1 to your own twin registry dataset.
# ==============================================================================

library(umx)

# ------------------------------------------------------------------------------
# 0. Project & ResearchBox Configuration (keep this block in your paper script!)
# ------------------------------------------------------------------------------
# Workflow tip:
#   - On your first run, leave researchboxID = NULL and set openBoxInBrowser = TRUE
#     interactively to open https://researchbox.org/ and click CREATE.
#   - Once ResearchBox assigns your numeric box ID (and optional peer-review
#     passcode for masked review), paste them below and re-run this script.
#     Your README, manuscript statement, and console summary will then carry the
#     exact URLs, and setting openBoxInBrowser = TRUE will open your box directly.

researchboxID = NULL          # e.g., 1234L once created on https://researchbox.org/
researchboxPasscode = NULL    # e.g., "RQMBDA" for masked peer-review sharing
openBoxInBrowser = FALSE      # set TRUE interactively to open ResearchBox in browser

outDir = file.path(tempdir(), "researchbox_twin_bundle") # e.g., "~/Desktop/researchbox_twin_bundle"
prefix = "twin_study_synthetic" # filename stem prepended to exported files (default in function is "synthetic_twin")
seed = 2026L

# ------------------------------------------------------------------------------
# 1. Prepare Raw mzData / dzData (with realistic missingness) & Fit Twin Models
# ------------------------------------------------------------------------------
# Replace this section with your real twin dataset and manuscript models.
data(twinData)
selDVs = c("wt", "bmi", "ht")
sep = ""
selVars = tvars(selDVs, sep = sep)

mzData = subset(twinData, zygosity == "MZFF", select = selVars)
dzData = subset(twinData, zygosity == "DZFF", select = selVars)
mzData = mzData[stats::complete.cases(mzData), ][seq_len(250L), ]
dzData = dzData[stats::complete.cases(dzData), ][seq_len(250L), ]

# Express height in cm rather than metres so trait variances are on comparable scales
mzData$ht1 = mzData$ht1 * 100
mzData$ht2 = mzData$ht2 * 100
dzData$ht1 = dzData$ht1 * 100
dzData$ht2 = dzData$ht2 * 100

# Inject realistic twin-registry missingness (twin-2 non-response ~12% and
# wave-2 height missingness ~8%) so FIML is required while keeping missingness
# patterns well-populated (each pattern N >= 10 for privacy hygiene).
set.seed(seed)
mzDropT2 = sample(seq_len(nrow(mzData)), size = 30L)
dzDropT2 = sample(seq_len(nrow(dzData)), size = 30L)
mzData[mzDropT2, c("wt2", "bmi2", "ht2")] = NA_real_
dzData[dzDropT2, c("wt2", "bmi2", "ht2")] = NA_real_

mzDropHt = sample(setdiff(seq_len(nrow(mzData)), mzDropT2), size = 20L)
dzDropHt = sample(setdiff(seq_len(nrow(dzData)), dzDropT2), size = 20L)
mzData[mzDropHt, c("ht1", "ht2")] = NA_real_
dzData[dzDropHt, c("ht1", "ht2")] = NA_real_

# Fit two competing multivariate models on the REAL twin data:
#   - mACE: Cholesky ACE (unconstrained multivariate genetic/environmental structure)
#   - mCP:  Common Pathway ACE (more parsimonious single-latent-factor structure)
mACE = umxACE(name = "ACE_real", selDVs = selDVs, sep = sep, mzData = mzData, dzData = dzData, tryHard = "yes")
mCP  = umxCP(name = "CP_real", selDVs = selDVs, sep = sep, mzData = mzData, dzData = dzData, tryHard = "yes")

cat("\n=== Step 1: Original real-data model comparison ===\n")
umxCompare(mACE, mCP)

# ------------------------------------------------------------------------------
# 2. Choosing Between Raw/Saturated Moments vs. Model-Implied Moments
# ------------------------------------------------------------------------------
# Key methodological choice:
#
#   (A) source = "saturated" (from raw mzData/dzData OR from a fitted model):
#       DEFAULT and RECOMMENDED for ResearchBox / journal data sharing.
#       Estimates unrestricted per-group FIML-saturated means and covariances
#       (the exact normal-theory sufficient statistics of the observed data) and
#       matches them under a randomly permuted copy of the observed missingness
#       mask. Because NO biometric structure (ACE, ADE, CP, IP) is baked into
#       the synthetic data, reviewers and secondary analysts can reproduce your
#       primary model AND fairly test competing models against one another.
#
#   (B) source = "model" (from a fitted model such as mCP):
#       Generates synthetic data from the fitted structural model's own expected
#       means and covariances. Appropriate for teaching examples, power studies,
#       or illustrating an idealized model--NOT for archival peer-review sharing,
#       because real-data misfit is removed and competing models are artificially
#       disadvantaged relative to the generating model.

# (A) Saturated synthesis directly from raw mzData / dzData (no model baked in)
synFromRaw = umx_make_synthetic_twin_data(
	mzData = mzData,
	dzData = dzData,
	selDVs = selDVs,
	sep = sep,
	source = "saturated",
	empirical = TRUE,
	missing = "pattern",
	seed = seed
)

# (B) Model-implied synthesis from mCP (contrast only: bakes CP structure in)
synFromModel = umx_make_synthetic_twin_data(
	mCP,
	source = "model",
	empirical = TRUE,
	missing = "pattern",
	seed = seed
)

# Compare how well each synthetic dataset preserves the ACE vs. CP fit contrast
mACE_onRawSyn = umxACE(
	name = "ACE_satSyn", selDVs = selDVs, sep = sep,
	mzData = synFromRaw$groups$MZ, dzData = synFromRaw$groups$DZ, tryHard = "yes"
)
mCP_onRawSyn = umxCP(
	name = "CP_satSyn", selDVs = selDVs, sep = sep,
	mzData = synFromRaw$groups$MZ, dzData = synFromRaw$groups$DZ, tryHard = "yes"
)
mACE_onModSyn = umxACE(
	name = "ACE_modSyn", selDVs = selDVs, sep = sep,
	mzData = synFromModel$groups$MZ, dzData = synFromModel$groups$DZ, tryHard = "yes"
)
mCP_onModSyn = umxCP(
	name = "CP_modSyn", selDVs = selDVs, sep = sep,
	mzData = synFromModel$groups$MZ, dzData = synFromModel$groups$DZ, tryHard = "yes"
)

contrastTab = data.frame(
	dataset = c("Real data", "Synthetic (source = 'saturated')", "Synthetic (source = 'model' from CP)"),
	ACE_minus2LL = c(summary(mACE)$Minus2LogLikelihood, summary(mACE_onRawSyn)$Minus2LogLikelihood, summary(mACE_onModSyn)$Minus2LogLikelihood),
	CP_minus2LL = c(summary(mCP)$Minus2LogLikelihood, summary(mCP_onRawSyn)$Minus2LogLikelihood, summary(mCP_onModSyn)$Minus2LogLikelihood),
	deltaMinus2LL_CP_vs_ACE = c(
		summary(mCP)$Minus2LogLikelihood - summary(mACE)$Minus2LogLikelihood,
		summary(mCP_onRawSyn)$Minus2LogLikelihood - summary(mACE_onRawSyn)$Minus2LogLikelihood,
		summary(mCP_onModSyn)$Minus2LogLikelihood - summary(mACE_onModSyn)$Minus2LogLikelihood
	),
	stringsAsFactors = FALSE
)
cat("\n=== Step 2: Why source = 'saturated' is preferred for open-science sharing ===\n")
print(contrastTab, digits = 4, row.names = FALSE)

# ------------------------------------------------------------------------------
# 3. Build Verified ResearchBox Export Bundle (Saturated + verifyModel = TRUE)
# ------------------------------------------------------------------------------
# What `syn` holds: the returned `umxSyntheticTwinData` object stores everything
# produced by the run in memory -- synthetic data ($data, $groups), sufficient
# statistics ($sufficientStats), fidelity and refit checks ($fidelity,
# $twinCorComparison, $modelComparison), privacy audit ($privacy), ResearchBox
# URLs and checklist ($researchbox), manuscript paragraph ($manuscriptText), and
# named paths to every exported file ($files["data"], $files["codebook"], etc.).
#
# Passing your primary fitted model `mACE` with `source = "saturated"` uses the
# exact same unrestricted FIML-saturated moments as raw mzData/dzData, while also
# automatically refitting `mACE` on the synthetic data (`verifyModel = TRUE`).
syn = umx_make_synthetic_twin_data(
	mACE,
	source = "saturated",
	empirical = TRUE,
	missing = "pattern",
	equateTwins = FALSE,
	verifyModel = TRUE,
	seed = seed,
	outDir = outDir,
	prefix = prefix,
	researchboxID = researchboxID,
	researchboxPasscode = researchboxPasscode,
	openBox = openBoxInBrowser
)

cat("\n=== Step 3: Synthetic bundle summary, fidelity, refit, and privacy audit ===\n")
print(syn)
cat("\nCross-twin correlation recovery:\n")
print(syn$twinCorComparison, digits = 4, row.names = FALSE)

# ------------------------------------------------------------------------------
# 4. Independent Reviewer Reload Test (Simulating a Download from ResearchBox)
# ------------------------------------------------------------------------------
# Using syn$files["data"], syn$files["verify"], and syn$files["codebook"] works
# regardless of what `prefix` you chose (or if you left `prefix` at its default).
cat("\n=== Step 4: Independent reload verification from exported CSVs ===\n")
reloaded = utils::read.csv(syn$files["data"], stringsAsFactors = FALSE)
mzReload = subset(reloaded, zygosity == "MZ")
dzReload = subset(reloaded, zygosity == "DZ")

mACE_reload = umxACE(name = "ACE_reload", selDVs = selDVs, sep = sep, mzData = mzReload, dzData = dzReload, tryHard = "yes")
mCP_reload  = umxCP(name = "CP_reload", selDVs = selDVs, sep = sep, mzData = mzReload, dzData = dzReload, tryHard = "yes")
umxCompare(mACE_reload, mCP_reload)

# Verify the standalone covariance-data script runs cleanly from the export folder
oldWd = getwd()
setwd(dirname(syn$files["verify"]))
covEnv = new.env(parent = globalenv())
sys.source(basename(syn$files["verify"]), envir = covEnv)
setwd(oldWd)
cat("Standalone _verify_cov.R status code:", covEnv$satCovModel@output$status$code, "\n")

# Inspect the generated ResearchBox variable codebook
codebook = utils::read.csv(syn$files["codebook"], stringsAsFactors = FALSE)
cat("\nGenerated ResearchBox codebook (", nrow(codebook), " variables):\n", sep = "")
print(codebook[, c("variable", "role", "type", "nObsTotal", "missingPct")], row.names = FALSE)

# ------------------------------------------------------------------------------
# 5. ResearchBox Upload Checklist & Ready-to-Paste Manuscript Statement
# ------------------------------------------------------------------------------
cat("\n=== Step 5: ResearchBox Upload Checklist ===\n")
for (stepLine in syn$researchbox$uploadSteps) {
	cat(stepLine, "\n")
}

cat("\nExported files ready to drag-and-drop from:\n  ", dirname(syn$files["data"]), "\n", sep = "")
for (fPath in syn$files) {
	cat("  - ", basename(fPath), "\n", sep = "")
}

cat("\n=== Ready-to-Paste Manuscript Data Availability Statement ===\n")
cat(syn$manuscriptText, "\n")
