#  Copyright 2007-2022 Timothy C. Bates
#
#   Licensed under the Apache License, Version 2.0 (the "License");
#   you may not use this file except in compliance with the License.
#   You may obtain a copy of the License at
# 
#        https://www.apache.org/licenses/LICENSE-2.0
# 
#   Unless required by applicable law or agreed to in writing, software
#   distributed under the License is distributed on an "AS IS" BASIS,
#   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
#   See the License for the specific language governing permissions and
#   limitations under the License.

# ==================================================
# = Twin data for Direction of causation modelling =
# ==================================================
#' Twin data for Direction of causation modelling
#'
#' A dataset containing indicators for two traits `varA` and `varB`, each measured in MZ and DZ twins.
#'
#' It is designed to show off [umxDoC()] testing the hypothesis `varA` causes `varB`, `varB` causes `varA`, both cause each other.
#' 
#' * *zygosity* "MZFF", "DZFF", "MZMM", or "DZMM"
#' * *varA1_T1* Twin one's manifest 1 for varA
#' * *varA2_T1* Twin one's manifest 2 for varA
#' * *varA3_T1* Twin one's manifest 3 for varA
#' * *varB1_T1* Twin one's manifest 1 for varB
#' * *varB2_T1* Twin one's manifest 2 for varB
#' * *varB3_T1* Twin one's manifest 3 for varB
#' * *varA1_T2* Twin two's manifest 1 for varA
#' * *varA2_T2* Twin two's manifest 2 for varA
#' * *varA3_T2* Twin two's manifest 3 for varA
#' * *varB1_T2* Twin two's manifest 1 for varB
#' * *varB2_T2* Twin two's manifest 2 for varB
#' * *varB3_T2* Twin two's manifest 3 for varB
#' 
#' @docType data
#' @keywords datasets
#' @family datasets
#' @name docData
#' @seealso - [umxDoC()], [plot.MxModelDoC()], [umxSummary.MxModelDoC()], [umxModify()]
#' @references N.A. Gillespie and N.G. Martin (2005). Direction of Causation Models. 
#' In *Encyclopedia of Statistics in Behavioral Science*, **1**, 496-499. Eds. Brian S. Everitt & David C. Howell
#' @usage data(docData)
#' @format A data frame 6 manifests for each of two twins in 1400 families of MZ and DZ twins
#' @examples
#' data(docData)
#' str(docData)
#' mzData = subset(docData, zygosity %in% c("MZFF", "MZMM"))
#' dzData = subset(docData, zygosity %in% c("DZFF", "DZMM"))
#' par(mfrow = c(1, 2))  # 1 rows and 3 columns
#' plot(varA1_T2 ~varA1_T1, ylim = c(-4, 4), data = mzData, main="MZ")
#' tmp = round(cor.test(~varA1_T1 + varA1_T2, data = mzData)$estimate, 2)
#' text(x=-4, y=3, labels = paste0("r = ", tmp))
#' plot(varA1_T2 ~varA1_T1, ylim = c(-4, 4), data = dzData, main="DZ")
#' tmp = round(cor.test(~varA1_T1 + varA1_T2, data = dzData)$estimate, 2)
#' text(x=-4, y=3, labels = paste0("r = ", tmp))
#' par(mfrow = c(1, 1))  # back to as it was
NULL

# ===================================
# = General Family Functioning data =
# ===================================

#' Twin data: General Family Functioning, divorce, and well-being.
#'
#' Measures of family functioning, happiness and related variables in twins, and
#' their brothers and sisters. (see details)
#'
#' @details
#' Several scales in the data are described in  van der Aa et al. (2010).
#' General Family Functioning (GFF) refers to adolescents' evaluations general family health
#' vs. pathology. It assesses problem solving, communication, roles within the household,
#' affection, and control. GFF was assessed with a Dutch translation of the General Functioning
#' sub-scale of the McMaster Family Assessment Device (FAD) (Epstein et al., 1983).
#' 
#' Family Conflict (FC) refers to adolescents' evaluations of the amount of openly 
#' expressed anger, aggression, and conflict among family members. Conflict
#' sub-scale of the Family Environment Scale (FES) (Moos, 1974)
#' 
#' Quality of life in general (QLg) was assessed with the 10-step Cantril
#' Ladder from best- to worst-possible life (Cantril, 1965).
#' 
#'   * *zyg_6grp*: Six-level zygosity: MZMM, DZMM, MZFF, DZFF, DZMF, DZFM
#'   * *zyg_2grp*: Two-level zygosity measure: 'MZ', 'DZ'
#'   * *divorce*: Parental divorce status: 0 = No, 1 = Yes
#'   * *sex_T1*: Sex of twin 1: 0 = "male", 1 = "female"
#'   * *age_T1*: Age of twin 1 (years)
#'   * *gff_T1*: General family functioning for twin 1
#'   * *fc_T1*: Family conflict sub-scale of the FES
#'   * *qol_T1*: Quality of life for twin 1
#'   * *hap_T1*: General happiness for twin 1
#'   * *sat_T1*: Satisfaction with life for twin 1
#'   * *AD_T1*: Anxiety and Depression for twin 1
#'   * *SOMA_T1*: Somatic complaints for twin 1
#'   * *SOC_T1*: Social problems for twin 1
#'   * *THOU_T1*: Thought disorder problems for twin 1
#'   * *sex_T2*: Sex of twin 2
#'   * *age_T2*: Age of twin 2
#'   * *gff_T2*: General family functioning for twin 2
#'   * *fc_T2*: Family conflict sub-scale of the FES
#'   * *qol_T2*: Quality of life for twin 2
#'   * *hap_T2*: General happiness for twin 2
#'   * *sat_T2*: Satisfaction with life for twin 2
#'   * *AD_T2*: Anxiety and Depression for twin 2
#'   * *SOMA_T2*: Somatic complaints for twin 2
#'   * *SOC_T2*: Social problems for twin 2
#'   * *THOU_T2*: Thought disorder problems for twin 2
#'   * *sex_Ta*: Sex of sib 1
#'   * *age_Ta*: Age of sib 1
#'   * *gff_Ta*: General family functioning for sib 1
#'   * *fc_Ta*: Family conflict sub-scale of the FES
#'   * *qol_Ta*: Quality of life for sib 1
#'   * *hap_Ta*: General happiness for sib 1
#'   * *sat_Ta*: Satisfaction with life for sib 1
#'   * *AD_Ta*: Anxiety and Depression for sib 1
#'   * *SOMA_Ta*: Somatic complaints for sib 1
#'   * *SOC_Ta*: Social problems for sib 1
#'   * *THOU_Ta*: Thought disorder problems for sib 1
#'   * *sex_Ts*: Sex of sib 2
#'   * *age_Ts*: Age of sib 2
#'   * *gff_Ts*: General family functioning for sib 2
#'   * *fc_Ts*: Family conflict sub-scale of the FES
#'   * *qol_Ts*: Quality of life for sib 2
#'   * *hap_Ts*: General happiness for sib 2
#'   * *sat_Ts*: Satisfaction with life for sib 2
#'   * *AD_Ts*: Anxiety and Depression for sib 2
#'   * *SOMA_Ts*: Somatic complaints for sib 2
#'   * *SOC_Ts*: Social problems for sib 2
#'   * *THOU_Ts*: Thought disorder problems for sib 2
#'
#' @docType data
#' @keywords datasets
#' @family datasets
#' @name GFF
#' @usage data(GFF)
#' @format A data frame with 1000 rows of twin-family data columns.
#' @references van der Aa, N., Boomsma, D. I., Rebollo-Mesa, I., Hudziak, J. J., & Bartels, 
#' M. (2010). Moderation of genetic factors by parental divorce in adolescents' 
#' evaluations of family functioning and subjective wellbeing. Twin Research 
#' and Human Genetics, **13**, 143-162. \doi{10.1375/twin.13.2.143}
#' @examples
#' \dontrun{
#' # Twin 1 variables (end in '_T1')
#' data(GFF)
#' umx_names(GFF, "1$") # Just variables ending in 1 (twin 1)
#' str(GFF) # first few rows
#' 
#' 
#' m1 = umxACE(selDVs= "gff", sep = "_T",
#' 	mzData = subset(GFF, zyg_2grp == "MZ"), 
#' 	dzData = subset(GFF, zyg_2grp == "DZ")
#' )
#' }
#'
NULL

# ================================
# = Anthropometric data on twins =
# ================================
#' Anthropometric data on twins
#'
#' A dataset containing height, weight, BMI, and skin-fold fat measures in several
#' hundred US twin families participating in the MCV Cardiovascular Twin Study (PI Schieken).
#' Biceps and Triceps are folds above and below the upper arm (holding arm palm upward),
#' Calf (fold on the calf muscle), Subscapular (fold over the shoulder blade), 
#' Suprailiacal (fold between the hip and ribs).
#' 
#' * *fan* FamilyID (t1=male,t2=female)
#' * *zyg* Zygosity  1:mzm, 2:mzf, 3:dzm, 4:dzf, 5:dzo
#' * *ht_T1*  Height of twin 1 (cm)
#' * *wt_T1*  Weight of twin 1 (kg)
#' * *bmi_T1* BMI of twin 1
#' * *bml_T1* log BMI of twin 1
#' * *bic_T1* Biceps Skinfold of twin 1
#' * *caf_T1* Calf Skinfold of twin 1
#' * *ssc_T1* Subscapular Skinfold of twin 1
#' * *sil_T1* Suprailiacal Skinfold of twin 1
#' * *tri_T1* Triceps Skinfold of twin 1
#' * *ht_T2*  Height of twin 2
#' * *wt_T2*  Weight of twin 2
#' * *bmi_T2* BMI of twin 2
#' * *bml_T2* log BMI of twin 2
#' * *bic_T2* Biceps Skinfold of twin 2
#' * *caf_T2* Calf Skinfold of twin 2
#' * *ssc_T2* Subscapular Skinfold of twin 2
#' * *sil_T2* Suprailiacal Skinfold of twin 2
#' * *tri_T2* Triceps Skinfold of twin 2
#' 
#' @docType data
#' @keywords datasets
#' @family datasets
#' @name us_skinfold_data
#' @references Moskowitz, W. B., Schwartz, P. F., & Schieken, R. M. (1999).
#' Childhood passive smoking, race, and coronary artery disease risk: the MCV Twin Study. Medical College of Virginia.
#' *Archives of Pediatrics and Adolescent Medicine*, **153**, 446-453. \doi{10.1001/archpedi.153.5.446}.
#' @usage data(us_skinfold_data)
#' @format A data frame with 53940 twin families (1 per row) each twin measured on 10 variables.
#' @examples
#' \dontrun{
#' data(us_skinfold_data)
#' str(us_skinfold_data)
#' par(mfrow = c(1, 2))  # 1 rows and 3 columns
#' plot(ht_T1 ~ht_T2, ylim = c(130, 165), data = subset(us_skinfold_data, zyg == 1))
#' plot(ht_T1 ~ht_T2, ylim = c(130, 165), data = subset(us_skinfold_data, zyg == 3))
#' par(mfrow = c(1, 1))  # back to as it was
#' }
NULL

# Load Data
# iqdat = read.table(file = "~/Desktop/IQ.txt", header = TRUE)
# iqdat$zygosity = NA
# iqdat$zygosity[iqdat$zyg %in% 1] = "MZ"
# iqdat$zygosity[iqdat$zyg %in% 2] = "DZ"
# iqdat = iqdat[, c('zygosity','IQ1_T1','IQ2_T1','IQ3_T1','IQ4_T1','IQ1_T2','IQ2_T2','IQ3_T2','IQ4_T2')]
# head(iqdat); dim(iqdat); str(iqdat)
# names(iqdat) = c('zygosity', 'IQ_age1_T1','IQ_age2_T1','IQ_age3_T1','IQ_age4_T1','IQ_age1_T2','IQ_age2_T2','IQ_age3_T2','IQ_age4_T2')
# save("iqdat", file = "iqdat.rda")
# system(paste("open ",shQuote(getwd(), type = "csh")))

# ==============================
# = IQ measured longitudinally =
# ==============================
#' Twin data: IQ measured longitudinally across 4 ages.
#'
#' Measures of IQ across four ages in 261 pairs of identical twins and 301 pairs of fraternal (DZ) twins. (see details).
#' It is used as data for the [umxSimplex()] examples.
#' 
#' @details
#' \itemize{
#'   \item zygosity Zygosity (MZ or DZ)
#'   \item IQ_age1_T1 T1 IQ measured at age 1
#'   \item IQ_age2_T1 T1 IQ measured at age 2
#'   \item IQ_age3_T1 T1 IQ measured at age 3
#'   \item IQ_age4_T1 T1 IQ measured at age 4
#'   \item IQ_age1_T2 T2 IQ measured at age 1
#'   \item IQ_age2_T2 T2 IQ measured at age 2
#'   \item IQ_age3_T2 T2 IQ measured at age 3
#'   \item IQ_age4_T2 T2 IQ measured at age 4
#' }
#' 
#' @docType data
#' @keywords datasets
#' @family datasets
#' @name iqdat
#' @references Boomsma, D. I., Martin, N. G., & Molenaar, P. C. (1989). Factor and simplex models for
#' repeated measures: application to two psychomotor measures of alcohol sensitivity in twins.
#' *Behavior Genetics*, **19**, 79-96. \doi{10.1007/BF01065885}.
#' @usage data(iqdat)
#' @format A data frame with 562 rows (twin families). Nine measures on each twin.
#' @seealso [umxSimplex()]
#' @examples
#' \dontrun{
#' data(iqdat)
#' str(iqdat)
#' par(mfrow = c(1, 3))  # 1 rows and 3 columns
#' plot(IQ_age4_T1 ~ IQ_age4_T2, ylim = c(50, 150), data = subset(iqdat, zygosity == "MZ"))
#' plot(IQ_age4_T1 ~ IQ_age4_T2, ylim = c(50, 150), data = subset(iqdat, zygosity == "DZ"))
#' plot(IQ_age1_T1 ~ IQ_age4_T2, data = subset(iqdat, zygosity == "MZ"))
#' par(mfrow = c(1, 1))  # back to as it was
#' }
NULL

# ==========================
# = Fischbein weight data  =
# ==========================
#' Weight data across time.
#'
#' A dataframe containing correlations of weight for 66 females measured 6 times at 6-month intervals.
#' 
#' * Weight1: Weight at time 1 (t0)
#' * Weight2: Weight at time 2 (t0 + 6 months)
#' * Weight3: Weight at time 3 (t0 + 12 months)
#' * Weight4: Weight at time 4 (t0 + 18 months)
#' * Weight5: Weight at time 5 (t0 + 24 months)
#' * Weight6: Weight at time 6 (t0 + 32 months)
#' 
#'
#' @details
#' Created as follows:
#'
#' ```
#' Fischbein_wt = umx_read_lower(file = "", diag = TRUE, names = paste0("Weight", 1:6), ensurePD= TRUE)
#' 1.000
#' 0.985	1.000
#' 0.968	0.981	1.000
#' 0.957	0.970	0.985	1.000
#' 0.932	0.940	0.964	0.975	1.000
#' 0.890	0.897	0.927	0.949	0.973	1.000
#' ```
#'
#' @docType data
#' @keywords datasets
#' @family datasets
#' @name Fischbein_wt
#' @references Fischbein, S. (1977). Intra-pair similarity in physical growth of monozygotic and of dizygotic twins during puberty. 
#' *Annals of Human Biology*, **4**. 417-430. \doi{10.1080/03014467700002401}
#' @usage data(Fischbein_wt)
#' @format A 6*6 correlation matrix based on n = 66 female subjects.
#' @examples
#' \dontrun{
#' data(Fischbein_wt) # load the data
#' str(Fischbein_wt) # data.frame
#' as.matrix(Fischbein_wt) # convert to matrix
#' }
NULL


# ==========================================
# = Anthropometric Genomic SEM LDSC data   =
# ==========================================
#' Anthropometric Genomic SEM LDSC dataset.
#'
#' A dataset containing the genetic covariance structure from LD score regression (LDSC)
#' for 9 anthropometric phenotypes: BMI, WHR, CO, Waist, Hip, Height, IHC, BL, and BW.
#' Same list layout as [Psych_LDSC] - pass the object as `covstruc` to [umxGSEM()] or
#' [umxGSEM_GWAS()].
#'
#' @details
#' LDSC list fields (same `S`/`V`/`I`/`N`/`m` layout as GenomicSEM `ldsc`; **`V` names are OpenMx residual labels**):
#' * **`S`**: 9 x 9 genetic covariance matrix among the phenotypes
#'   (diagonals are SNP heritabilities on the LDSC scale).
#' * **`V`**: 45 x 45 sampling covariance of the unique elements of `S`
#'   (OpenMx vech order; dimnames like `var_BMI`, `poly_WHR_BMI`). Used as asymptotic covariance for WLS/DWLS. Not GenomicSEM `BMI_BMI` / `WHR_BMI`.
#' * **`I`**: 9 x 9 **LDSC intercept** matrix. Diagonal = per-trait LDSC intercepts
#'   (expected near 1 without confounding; elevations can flag stratification).
#'   Off-diagonal = cross-trait intercepts reflecting sample overlap. Used for genomic
#'   control when expanding SNPs in [umxGSEM_GWAS()].
#' * **`N`**: 1 x 45 effective sample sizes for each unique `S` element.
#' * **`m`**: Number of SNPs used in LDSC (here 1,173,569).
#'
#' @docType data
#' @keywords datasets
#' @family GSEM
#' @family datasets
#' @name Anthro_LDSC
#' @usage data(Anthro_LDSC)
#' @format A list with elements `S`, `V`, `I`, `N`, and `m` (see Details).
#' @seealso [Psych_LDSC], [umxGSEM()], [umxGSEM_GWAS()], [umxGSEM_ldsc()]
#' @examples
#' \dontrun{
#' data(Anthro_LDSC)
#' str(Anthro_LDSC, max.level = 1)
#' names(Anthro_LDSC) # S, V, I, N, m
#' # I = LDSC intercepts (diag) and cross-trait intercepts (off-diag)
#' Anthro_LDSC$I[1:3, 1:3]
#' }
NULL


# ==========================================================
# = Psychiatric & Educational Genomic SEM LDSC data         =
# ==========================================================
#' Psychiatric and educational attainment Genomic SEM LDSC dataset.
#'
#' A dataset containing the genetic covariance structure from LD score regression (LDSC)
#' for 5 psychiatric and educational attainment phenotypes: **SCZ**, **BIP**, **MDD**,
#' **EA**, and **INSOM**. This is the object shape returned by GenomicSEM / [umxGSEM_ldsc()]
#' and the example `covstruc` used throughout the GSEM helpers (see also [Anthro_LDSC]).
#'
#' @details
#' LDSC list fields (same `S`/`V`/`I`/`N`/`m` layout as GenomicSEM `ldsc`; **`V` names are OpenMx residual labels**):
#' * **`S`**: 5 x 5 genetic covariance matrix among the phenotypes
#'   (diagonals are SNP heritabilities on the LDSC scale).
#' * **`V`**: 15 x 15 sampling covariance of the unique elements of `S`
#'   (OpenMx vech order; dimnames like `var_SCZ`, `poly_BIP_SCZ`). Used as asymptotic covariance for WLS/DWLS. Not GenomicSEM `SCZ_SCZ` / `BIP_SCZ`.
#' * **`I`**: 5 x 5 **LDSC intercept** matrix. Diagonal = per-trait LDSC intercepts
#'   (expected near 1 without confounding). Off-diagonal = cross-trait intercepts
#'   reflecting sample overlap. Preferred input for GC in [umxGSEM_GWAS()].
#' * **`N`**: 1 x 15 effective sample sizes for each unique `S` element.
#' * **`m`**: Number of SNPs used in LDSC.
#'
#' @docType data
#' @keywords datasets
#' @family GSEM
#' @family datasets
#' @name Psych_LDSC
#' @usage data(Psych_LDSC)
#' @format A list with elements `S`, `V`, `I`, `N`, and `m` (see Details).
#' @seealso [Anthro_LDSC], [umxGSEM()], [umxGSEM_GWAS()], [umxGSEM_ldsc()]
#' @examples
#' data(Psych_LDSC)
#' str(Psych_LDSC, max.level = 1)
#' names(Psych_LDSC) # "V" "S" "I" "N" "m"
#' # Pretty-print S, I, V, ... (see also umxSummary on WLS mxData)
#' umxSummary(Psych_LDSC)
#' # I = LDSC intercept matrix (diag ~ 1; off-diag = sample overlap)
#' round(Psych_LDSC$I, 3)
#' # Common factor of all five traits (Grotzinger et al. 2019 style DWLS GSEM)
#' \dontrun{
#' m1 = umxGSEM(model = "g ~= SCZ + BIP + MDD + EA + INSOM",
#'              covstruc = Psych_LDSC, estimation = "DWLS")
#' umxSummary(m1)
#' }
NULL


# ==========================================================
# = Holzinger and Swineford (1939) WLS Ordinal Dataset    =
# ==========================================================
#' Holzinger and Swineford (1939) partitioned into ordered factors for WLS teaching.
#'
#' A dataset containing cognitive test scores `x1` to `x9` for 301 students from two schools. 
#' This is a modified version of the classic [lavaan::HolzingerSwineford1939] or OpenMx's [OpenMx::HS.ability.data] dataset (which contains the original continuous data),
#' where the variables `x1` to `x9` have been converted into ordered factors (2, 3, or 4 categories) 
#' using quantile-based cuts. It is designed for demonstrating and teaching Weighted Least Squares (WLS) 
#' estimation with ordinal data.
#'
#' @details
#' The variables are:
#' * `id`: Student ID
#' * `sex`: Gender (1 = male, 2 = female)
#' * `ageyr`: Age in years
#' * `agemo`: Age in months
#' * `school`: School (Grant-White or Pasteur)
#' * `grade`: Grade (7 or 8)
#' * `x1`: Visual perception (2-category ordered factor)
#' * `x2`: Cubes (2-category ordered factor)
#' * `x3`: Lozenges (2-category ordered factor)
#' * `x4`: Paragraph comprehension (3-category ordered factor)
#' * `x5`: Sentence completion (3-category ordered factor)
#' * `x6`: Word meaning (3-category ordered factor)
#' * `x7`: Speeded addition (4-category ordered factor)
#' * `x8`: Code (4-category ordered factor)
#' * `x9`: Speeded counting of dots (4-category ordered factor)
#'
#' @docType data
#' @keywords datasets
#' @family datasets
#' @name HSwls
#' @usage data(HSwls)
#' @format A data frame with 301 rows and 15 variables.
#' @seealso [OpenMx::HS.ability.data], [umxRAM()]
#' @references Holzinger, K. J., & Swineford, F. (1939). A study in factor analysis: The stability of a bi-factor solution. 
#' *Supplementary Educational Monographs*, no. 48. Chicago: University of Chicago Press.
#' @examples
#' \dontrun{
#' data(HSwls)
#' # x1:x3 represent visual perception
#' # x4:x6 represent verbal ability
#' # x7:x9 represent speed
#' 
#' m1 = umxRAM("WLS_HS", data = HSwls, type = "DWLS",
#'   umxPath(v1m0 = c("visual", "verbal", "speed")),
#'   umxPath(from = "visual", to = c("x1", "x2", "x3")),
#'   umxPath(from = "verbal", to = c("x4", "x5", "x6")),
#'   umxPath(from = "speed" , to = c("x7", "x8", "x9")),
#'
#'   umxPath(unique.bivariate = c("visual", "verbal", "speed")),
#'   umxPath(v.m. = c("x1", "x2", "x3", "x4", "x5", "x6", "x7", "x8", "x9"))
#' )
#' plot(m1, means=FALSE, std=TRUE, splines=FALSE, min = c("visual", "verbal", "speed"))
#' umxSummary(m1, uncertainty= "MLR")
#' 
#' data(HS.ability.data)
#' df = HS.ability.data
#' 
#' verbal = c("general" , "paragrap", "sentence")
#' space  = c("visual"  , "cubes"   , "flags"   )
#' math   = c("addition", "code"    , "counting")
#' 
#' manifests = c(verbal, space, math)
#' out = factanal(df[, manifests], factors = 3, scores = "Bartlett", na.action = na.exclude)
#' 
#' m1 = umxRAM("One Factor", data = df,
#' 	umxPath(v1m0 = "G"),
#' 	umxPath(v.m. = c(manifests, "V", "S", "M")),
#' 	umxPath(from = "V", to = verbal),
#' 	umxPath(from = "S", to = space),
#' 	umxPath(from = "M", to = math),
#' 
#' 	umxPath(from = "G", to = c("V", "S", "M"))
#' )
#' plot(m1, means=FALSE, std=TRUE, max= manifests, min="G", same= c("V", "S", "M"))
#' }
NULL

# ===================================
# = Maes 1998 assortative mating data =
# ===================================

#' Spouse correlations by diagnosis (Maes et al., 1998)
#'
#' 10x10 correlation matrices (5 diagnoses x wife/husband) from two
#' population-based spouse samples (ABD and AFT), for assortative-mating
#' (Pearson-selection) examples with `arrows=0` cross-spouse paths.
#'
#' @docType data
#' @keywords datasets
#' @family datasets
#' @name maes1998
#' @usage data(maes1998)
#' @format A list with `abd` and `aft` 10x10 correlation matrices (variables
#'   wifeALC ... wifePHO, husbandALC ... husbandPHO) and `nObs` (854, 568).
#' @source Maes et al. (1998) Tables 2-3; values identical to OpenMx
#'   `inst/models/passing/maes1998.R` lines 14-103, nObs from its lines 115/121.
#' @seealso - [umx_concept_selection]
#' @references Maes, H. H., Neale, M. C., Kendler, K. S., Hewitt, J. K.,
#'   Silberg, J. L., Foley, D. L., ... & Eaves, L. J. (1998). Assortative
#'   mating for major psychiatric diagnoses in two population-based samples.
#'   *Psychological medicine*, **28**(6), 1389-1401.
#' @examples
#' data(maes1998)
#' str(maes1998)
#' # Small version first (2 diagnoses: easier to grok, same structure).
#' allVars = colnames(maes1998$abd)
#' twoVars = allVars[c(1:2, 6:7)]
#' twoWife = twoVars[startsWith(twoVars, "wife")]
#' twoHusband = twoVars[startsWith(twoVars, "husband")]
#' m1 = mxModel("alc_gad",
#' 	umxRAM("abd", data = mxData(maes1998$abd[twoVars, twoVars], type = "cov",
#' 		numObs = maes1998$nObs[["abd"]]), autoRun = FALSE,
#' 		umxPath(unique.bivariate = twoWife, lbound = -0.99, ubound = 0.99),
#' 		umxPath(unique.bivariate = twoHusband, lbound = -0.99, ubound = 0.99),
#' 		umxPath(twoWife, twoHusband, arrows = 0, connect = "unique.pairs",
#' 			lbound = -0.99, ubound = 0.99),
#' 		umxPath(var = twoVars, fixedAt = 1)),
#' 	umxRAM("aft", data = mxData(maes1998$aft[twoVars, twoVars], type = "cov",
#' 		numObs = maes1998$nObs[["aft"]]), autoRun = FALSE,
#' 		umxPath(unique.bivariate = twoWife, lbound = -0.99, ubound = 0.99),
#' 		umxPath(unique.bivariate = twoHusband, lbound = -0.99, ubound = 0.99),
#' 		umxPath(twoWife, twoHusband, arrows = 0, connect = "unique.pairs",
#' 			lbound = -0.99, ubound = 0.99),
#' 		umxPath(var = twoVars, fixedAt = 1)),
#' 	mxFitFunctionMultigroup(c("abd", "aft")))
#' m1 = umxRun(m1) # Chi(14) = 51.08, CFI = 0.91
#' # Full version in umxRAM syntax (cf. OpenMx maes1998.R).
#' # Labels are automatic (selection paths get sel_ labels); the w/h/d tags
#' # of the original script are unnecessary.
#' # Gated: the full fit takes >10s in R CMD check; small version above still runs.
#' \dontrun{
#' wifeDiagnosis = allVars[startsWith(allVars, "wife")]
#' husbandDiagnosis = allVars[startsWith(allVars, "husband")]
#' abd = umxRAM("abd", data = mxData(maes1998$abd, type = "cov",
#' 	numObs = maes1998$nObs[["abd"]]), autoRun = FALSE,
#' 	umxPath(unique.bivariate = wifeDiagnosis, lbound = -0.99, ubound = 0.99),
#' 	umxPath(unique.bivariate = husbandDiagnosis, lbound = -0.99, ubound = 0.99),
#' 	umxPath(wifeDiagnosis, husbandDiagnosis, arrows = 0, connect = "unique.pairs",
#' 		lbound = -0.99, ubound = 0.99),
#' 	umxPath(var = allVars, fixedAt = 1))
#' aft = umxRAM("aft", data = mxData(maes1998$aft, type = "cov",
#' 	numObs = maes1998$nObs[["aft"]]), autoRun = FALSE,
#' 	umxPath(unique.bivariate = wifeDiagnosis, lbound = -0.99, ubound = 0.99),
#' 	umxPath(unique.bivariate = husbandDiagnosis, lbound = -0.99, ubound = 0.99),
#' 	umxPath(wifeDiagnosis, husbandDiagnosis, arrows = 0, connect = "unique.pairs",
#' 		lbound = -0.99, ubound = 0.99),
#' 	umxPath(var = allVars, fixedAt = 1))
#' fig6 = mxModel("fig6", abd, aft, mxFitFunctionMultigroup(c("abd", "aft")))
#' fig6 = umxRun(fig6) # Chi(65) = 544.05, CFI = .876
#' }
NULL
