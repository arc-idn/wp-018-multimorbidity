# Step 21. Loads the objects of the paper: the aggregates bundle of the claims analysis (list A, with the patient file A$pt), the community survey
# bundle (list RK), the companion-table writer wcsv(), the number formats, the chart colours and the English display labels. The bundle is the
# frozen output of R/sql_engine/engine_multimorbidity.R (it reads the BPJS database, which needs authorised access) and of R/00_extract_riskesdas.R
# (it reads the survey files of the Dataverse). Reads multimorbidity_aggregates.rds and multimorbidity_riskesdas.rds; writes outputs/tables/*.csv
# (through wcsv).

OUT_DIR <- "outputs"
if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR)
TBL <- file.path(OUT_DIR, "tables")
if (!dir.exists(TBL)) dir.create(TBL)
wcsv <- function(df, name) {
  write.csv(df, file.path(TBL, paste0(name, ".csv")), row.names = FALSE)
  df
}

# ---- the bundles ---------------------------------------------------------------------------------------------------------------
# integer64 columns (counts from the database) are widened to numbers before any use
fix64 <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64)
  else if (inherits(x, "integer64")) as.numeric(x) else x
}
A <- fix64(readRDS("multimorbidity_aggregates.rds"))
RK <- readRDS("multimorbidity_riskesdas.rds")
pt <- A$pt
# spending by year: the bundle holds the weighted projection (total_bil_idr), the number of claims and the mean amount of a claim; the in-sample
# amount is the number of claims times the mean amount (the mean is rounded to the rupiah)
A$cost_year_std <- data.frame(
  yr = A$cost_year$yr, n_claims_raw = as.numeric(A$cost_year$n_claims),
  cost_bil_insample = round(as.numeric(A$cost_year$n_claims) * A$cost_year$mean_cost / 1e9, 1),
  cost_bil_proj = A$cost_year$total_bil_idr, mean_cost = A$cost_year$mean_cost, median_cost = A$cost_year$median_cost)

# ---- chart colours (centre palette, restrained: one colour for each condition) -----------------------------------------------------------
NAVY <- "#1E3A5F"; BLUE <- "#5f8fbf"; TEAL <- "#1F5E6B"; GOLD <- ARC_GOLD; DEEP <- ARC_DEEP; PURPLE <- "#6E1A34"; GREEN <- "#51766f"; GREY <- ARC_MUTED
COND_COLS <- c("Diabetes Mellitus (E10-14)" = NAVY, "Hypertension (I10/I12/I15)" = DEEP, "Ischaemic Heart Disease (I20/I21/I25)" = PURPLE,
               "Heart Failure (I50)" = GOLD, "Stroke (I60-69)" = TEAL, "Chronic Kidney Disease (N18)" = BLUE)
MM_COLS <- c("1 condition" = GREEN, "2 conditions" = BLUE, "3 conditions" = GOLD, ">=4 conditions" = DEEP)
ISL_COLS <- c("Jawa" = NAVY, "Sumatera" = BLUE, "Sulawesi" = TEAL, "Kalimantan" = GOLD, "Bali-Nusra" = GREEN, "Maluku-Papua" = PURPLE)

# ---- English display labels (the engine writes Indonesian factor levels; the bundle is not changed) -----------------------------------
EN_LEVEL <- c(
  "Diabetes Melitus (E10-14)" = "Diabetes Mellitus (E10-14)", "Hipertensi (I10/I12/I15)" = "Hypertension (I10/I12/I15)",
  "Penyakit Jantung Iskemik (I20/I21/I25)" = "Ischaemic Heart Disease (I20/I21/I25)", "Gagal Jantung (I50)" = "Heart Failure (I50)",
  "Stroke (I60-69)" = "Stroke (I60-69)", "Penyakit Ginjal Kronik (N18)" = "Chronic Kidney Disease (N18)",
  "1 kondisi" = "1 condition", "2 kondisi" = "2 conditions", "3 kondisi" = "3 conditions", ">=4 kondisi" = ">=4 conditions",
  "Laki-laki" = "Male", "Perempuan" = "Female", "Tidak diketahui" = "Unknown", "Missing" = "Missing",
  "Kelas I" = "Class I", "Kelas II" = "Class II", "Kelas III" = "Class III",
  "Bukan Pekerja" = "Non-worker (BP)", "PPU" = "Formal-sector employee (PPU)", "PBPU (Mandiri)" = "Informal self-paying (PBPU)",
  "PBI APBN" = "PBI central-subsidised", "PBI APBD" = "PBI regional-subsidised",
  "PBI (Disubsidi)" = "PBI (subsidised)", "PBI (disubsidi)" = "PBI (subsidised)", "Non-PBI" = "Non-PBI")
EN_CHAR <- c("Jenis Kelamin" = "Sex", "Kelompok Usia" = "Age group", "Segmentasi (Membership)" = "Membership segment", "Kelas Rawat" = "Ward class",
             "Pulau" = "Island", "Jumlah Kondisi" = "Number of conditions")
relab <- function(x) { x <- as.character(x); ifelse(is.na(EN_LEVEL[x]), x, EN_LEVEL[x]) }
relab_char <- function(x) { x <- as.character(x); ifelse(is.na(EN_CHAR[x]), x, EN_CHAR[x]) }
short_cond <- function(x) gsub(" \\(.*", "", relab(x))          # condition name without its ICD codes

# ---- number formats ------------------------------------------------------------------------------------------------------------
fmt <- function(x) formatC(round(as.numeric(x)), format = "d", big.mark = ",")
pct1 <- function(x) sprintf("%.1f", as.numeric(x))
yrx <- function() scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4)))
th <- function(b = 12) theme_arc(b)
gfmt <- function(g) gt_arc(g)
# source line that ends every caption
SRC <- "Source: BPJS Kesehatan Sample Data, regular sample (households, about 1%), 2015-2024; patients with at least one hospital claim (FKRTL) that carries a diagnosis of one of six cardiometabolic conditions; weighted (PSTV15) to the national projection of JKN members."
SRC_RK <- "Source: Riskesdas 2018 and Indonesia Health Survey (SKI) 2023, harmonised files, adults aged 15 years and older; weighted."
# caption of a figure: bold title, unit, an optional note on the figure, and the source line
fcap <- function(title, unit, note = NULL, src = SRC) paste0("**", title, ".** Unit: ", unit, ". ", if (!is.null(note)) paste0(note, " "), src)
# every ggplot of the paper prints at the width of the page column
