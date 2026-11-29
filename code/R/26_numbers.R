# Step 26. The register of numbers of the text: every number quoted in the prose is computed here from the bundles and the patient file, or is an external
# figure with its source, and is registered once under a key (N$key$text). Checks of the statements of the text that name a rank or a count ("four of the five",
# "the lowest rates are in ...") stop the render when the data no longer support the statement. Reads A, RK, pt (R/21_load.R) and R/24_prep.R; writes nothing.

# ---- helpers ------------------------------------------------------------------------------------------------------------------------
reg <- function(key, value, text) invisible(num(key, value, text))
yr_tot <- setNames(A$mm_year$wt_pts, A$mm_year$yr)
cond_key <- c("Hipertensi (I10/I12/I15)" = "htn", "Diabetes Melitus (E10-14)" = "dm", "Penyakit Jantung Iskemik (I20/I21/I25)" = "ihd",
              "Stroke (I60-69)" = "stroke", "Gagal Jantung (I50)" = "chf", "Penyakit Ginjal Kronik (N18)" = "ckd")
cy <- A$cond_prev_year
cyv <- function(k, y) cy$wt_pts[cy$key == k & cy$yr == y]
cond_name <- c(htn = "hypertension", dm = "diabetes", ihd = "ischaemic heart disease", stroke = "stroke", chf = "heart failure", ckd = "chronic kidney disease")

# ---- cohort and years ---------------------------------------------------------------------------------------------------------------------
reg("n_pts", nrow(pt), fx(nrow(pt), 0)); reg("n_wt", sum(pt$w), fx(sum(pt$w), 0)); reg("n_ev", A$meta$ev_rows, fx(A$meta$ev_rows, 0))
for (y in c(2015, 2016, 2017, 2019, 2020, 2021, 2024)) reg(paste0("tot", y), yr_tot[[as.character(y)]], fx(yr_tot[[as.character(y)]], 0))
reg("fold_24_17", yr_tot[["2024"]] / yr_tot[["2017"]], fx(yr_tot[["2024"]] / yr_tot[["2017"]], 1))
reg("fall2020", 100 * (1 - yr_tot[["2020"]] / yr_tot[["2019"]]), pcx(100 * (1 - yr_tot[["2020"]] / yr_tot[["2019"]])))
for (k in names(cond_name)) reg(paste0(k, "24"), cyv(k, 2024), fx(cyv(k, 2024), 0))
reg("ht24_share", 100 * cyv("htn", 2024) / yr_tot[["2024"]], pcx(100 * cyv("htn", 2024) / yr_tot[["2024"]]))
reg("dm24_share", 100 * cyv("dm", 2024) / yr_tot[["2024"]], pcx(100 * cyv("dm", 2024) / yr_tot[["2024"]]))
fold <- sapply(names(cond_name), function(k) cyv(k, 2024) / cyv(k, 2015))
reg("fold_min", min(fold), fx(min(fold), 1)); reg("fold_min_name", cond_name[names(which.min(fold))], cond_name[names(which.min(fold))])
reg("fold_max", max(fold), fx(max(fold), 1)); reg("fold_max_name", cond_name[names(which.max(fold))], cond_name[names(which.max(fold))])
j <- function(k) 100 * (cyv(k, 2017) / cyv(k, 2016) - 1)
reg("jump17", 100 * (yr_tot[["2017"]] / yr_tot[["2016"]] - 1), pcx(100 * (yr_tot[["2017"]] / yr_tot[["2016"]] - 1)))
reg("jump17_chf", j("chf"), pcx(j("chf"))); reg("jump17_stroke", j("stroke"), pcx(j("stroke")))
ce <- A$cond_ever
for (k in names(cond_name)) {
  v <- ce$wt_pts[ce$key == k]
  reg(paste0("ever_", k), 100 * v / sum(pt$w), pcx(100 * v / sum(pt$w)))
  reg(paste0("ever_", k, "_m"), v / 1e6, fx(v / 1e6, 1))
}
reg("ever_ckd_share", 100 * ce$wt_pts[ce$key == "ckd"] / sum(pt$w), pcx(100 * ce$wt_pts[ce$key == "ckd"] / sum(pt$w)))
stopifnot(all(sapply(2015:2024, function(y) which.max(sapply(names(cond_name), function(k) cyv(k, y))) == 1)))          # hypertension is the most frequent condition in every year
stopifnot(identical(names(sort(sapply(names(cond_name), function(k) cyv(k, 2024)), decreasing = TRUE)), c("htn", "dm", "ihd", "stroke", "chf", "ckd")))   # order of 2024 as written in the text

# ---- number of conditions, multimorbidity ---------------------------------------------------------------------------------------------
md <- A$mm_dist
for (i in 1:4) reg(paste0("pct_", i), md$pct[match(levels(pt$mm_cat)[i], md$mm_cat)], pcx(md$pct[match(levels(pt$mm_cat)[i], md$mm_cat)]))
reg("pct_mm", 100 * weighted.mean(pt$ncond >= 2, pt$w), pcx(100 * weighted.mean(pt$ncond >= 2, pt$w)))
reg("mean_nc", weighted.mean(pt$ncond, pt$w), fx(weighted.mean(pt$ncond, pt$w), 2))
ea <- A$equity_age
reg("mm_age_u18", ea$pct_mm[ea$age_kat == "<18"], pcx(ea$pct_mm[ea$age_kat == "<18"])); reg("mm_age_60", ea$pct_mm[ea$age_kat == ">=60"], pcx(ea$pct_mm[ea$age_kat == ">=60"]))
my <- A$mm_year
mm_from18 <- my$pct_mm[my$yr >= 2018]
reg("mm_min", min(mm_from18), pcx(min(mm_from18))); reg("mm_max", max(mm_from18), pcx(max(mm_from18)))
for (y in c(2015, 2016, 2017, 2024)) reg(paste0("pct_mm", ifelse(y == 2024, "24", substr(y, 3, 4))), my$pct_mm[my$yr == y], pcx(my$pct_mm[my$yr == y]))
reg("mm24_n", my$wt_mm[my$yr == 2024], fx(my$wt_mm[my$yr == 2024], 0))
reg("parity_n", nrow(PARITY), as.character(nrow(PARITY))); stopifnot(all(PARITY$same))

# ---- co-occurrence --------------------------------------------------------------------------------------------------------------------
co <- A$cooccur
for (i in 1:3) reg(paste0("pair", i), co$pct_of_cm[i], pcx(co$pct_of_cm[i]))
reg("pair_min", min(co$pct_of_cm), pcx(min(co$pct_of_cm)))
stopifnot(sum(grepl("Hipertensi", paste(co$cond_a[1:5], co$cond_b[1:5]))) == 4)                                            # hypertension belongs to four of the five most frequent pairs
stopifnot(grepl("Stroke", co$cond_a[which.min(co$pct_of_cm)]) || grepl("Stroke", co$cond_b[which.min(co$pct_of_cm)]), grepl("Ginjal", paste(co$cond_a[which.min(co$pct_of_cm)], co$cond_b[which.min(co$pct_of_cm)])))
cm <- A$cooccur_matrix
mx <- function(a, b) cm$pct[cm$key_a == a & cm$key_b == b]
reg("dm_ht", mx("dm", "htn"), pcx(mx("dm", "htn"))); reg("ckd_ht", mx("ckd", "htn"), pcx(mx("ckd", "htn"))); reg("ckd_dm", mx("ckd", "dm"), pcx(mx("ckd", "dm"))); reg("chf_ihd", mx("chf", "ihd"), pcx(mx("chf", "ihd")))
ct <- A$combo_top
reg("combo1", ct$pct[1], pcx(ct$pct[1])); reg("combo2", ct$pct[2], pcx(ct$pct[2])); reg("combo3", ct$pct[3], pcx(ct$pct[3]))
stopifnot(identical(ct$combo[1:3], c("htn", "dm", "stroke")), ct$combo[4] == "dm+htn")
reg("combo_dmht", ct$pct[ct$combo == "dm+htn"], pcx(ct$pct[ct$combo == "dm+htn"])); reg("combo_top20", sum(ct$pct), pcx(sum(ct$pct)))

# ---- sequence -------------------------------------------------------------------------------------------------------------------------
ed <- A$entry_dist
ep <- function(k) ed$pct[ed$entry_lab == names(cond_key)[cond_key == k]]
for (k in names(cond_name)) reg(paste0("entry_", k), ep(k), pcx(ep(k)))
reg("entry_htn_dm", ep("htn") + ep("dm"), pcx(ep("htn") + ep("dm")))
reg("tie_all", SENS_TIE$share_tied[1], pcx(SENS_TIE$share_tied[1])); reg("tie_mm", SENS_TIE$share_tied[2], pcx(SENS_TIE$share_tied[2]))
sd_ <- function(rule, entry) SENS_DIST$pct[SENS_DIST$rule == rule & SENS_DIST$entry == entry]
r_as <- "Clinical order (rule of the analysis)"; r_rev <- "Reverse clinical order"
reg("sens_dm_asis", sd_(r_as, COND_LAB_EN["dm"]), pcx(sd_(r_as, COND_LAB_EN["dm"]))); reg("sens_dm_rev", sd_(r_rev, COND_LAB_EN["dm"]), pcx(sd_(r_rev, COND_LAB_EN["dm"])))
reg("sens_stroke_asis", sd_(r_as, COND_LAB_EN["stroke"]), pcx(sd_(r_as, COND_LAB_EN["stroke"]))); reg("sens_stroke_rev", sd_(r_rev, COND_LAB_EN["stroke"]), pcx(sd_(r_rev, COND_LAB_EN["stroke"])))
for (r in unique(SENS_DIST$rule)) stopifnot(SENS_DIST$entry[SENS_DIST$rule == r][which.max(SENS_DIST$pct[SENS_DIST$rule == r])] == COND_LAB_EN["htn"])   # hypertension is the most frequent entry point under each rule
pg <- A$progression_time
reg("pt_min", min(pg$median_months), fx(min(pg$median_months), 1)); reg("pt_max", max(pg$median_months), fx(max(pg$median_months), 1))
reg("pt_dm", pg$median_months[pg$entry == "dm"], fx(pg$median_months[pg$entry == "dm"], 1))
reg("pt_mean_min", min(pg$mean_months), fx(min(pg$mean_months), 1)); reg("pt_mean_max", max(pg$mean_months), fx(max(pg$mean_months), 1))
stopifnot(pg$entry[which.min(pg$median_months)] == "dm", all(pg$entry[pg$median_months == max(pg$median_months)] %in% c("stroke", "chf")), max(pg$median_months) < 3)
tr <- A$transition
for (i in 1:5) reg(paste0("tr", i), tr$pct[i], pcx(tr$pct[i]))
stopifnot(tr$from[1] == "dm", tr$to[1] == "htn", tr$from[2] == "htn", tr$to[2] == "stroke", tr$from[3] == "ihd", tr$to[3] == "chf", tr$from[4] == "htn", tr$to[4] == "ihd", tr$from[5] == "htn", tr$to[5] == "dm")

# ---- admissions -----------------------------------------------------------------------------------------------------------------------
py <- A$pph_year
for (y in c(2015, 2017, 2019, 2020, 2021, 2024)) reg(paste0("pph", y), py$wt_pph[py$yr == y], fx(py$wt_pph[py$yr == y], 0))
reg("pph24", A$y2024$pph$wt_pph, fx(A$y2024$pph$wt_pph, 0)); stopifnot(A$y2024$pph$wt_pph == py$wt_pph[py$yr == 2024])
reg("pph_cost24", A$y2024$pph$pph_cost_bil, fx(A$y2024$pph$pph_cost_bil / 1e3, 1)); reg("cost24", A$y2024$pph$total_cost_bil, fx(A$y2024$pph$total_cost_bil / 1e3, 1))
reg("pph_cost_share24", 100 * A$y2024$pph$pph_cost_bil / A$y2024$pph$total_cost_bil, pcx(100 * A$y2024$pph$pph_cost_bil / A$y2024$pph$total_cost_bil))
reg("pph_pts_share", 100 * A$cohort_flow$pph_pts / A$cohort_flow$analytic_cohort, pcx(100 * A$cohort_flow$pph_pts / A$cohort_flow$analytic_cohort))
reg("pph_per100", 100 * py$wt_pph[py$yr == 2024] / yr_tot[["2024"]], fx(100 * py$wt_pph[py$yr == 2024] / yr_tot[["2024"]], 1))
pm <- A$pph_by_mm
for (i in 1:4) { m <- levels(pt$mm_cat)[i]; reg(paste0("pphpt_", i), pm$pph_per_pt[pm$mm_cat == m], fx(pm$pph_per_pt[pm$mm_cat == m], 2)); if (i %in% c(1, 4)) reg(paste0("anypph_", i), pm$pct_any_pph[pm$mm_cat == m], pcx(pm$pct_any_pph[pm$mm_cat == m])) }
eo <- A$entry_outcome
eov <- function(k, col) eo[[col]][eo$entry_lab == names(cond_key)[cond_key == k]]
for (k in c("dm", "htn", "ckd")) reg(paste0("pphpt_e_", k), eov(k, "pph_per_pt"), fx(eov(k, "pph_per_pt"), 2))
reg("anypph_e_stroke", eov("stroke", "pct_any_pph"), pcx(eov("stroke", "pct_any_pph"))); reg("anypph_e_dm", eov("dm", "pct_any_pph"), pcx(eov("dm", "pct_any_pph")))
for (k in c("dm", "ihd", "stroke")) reg(paste0("prog_", k), eov(k, "pct_progress_mm"), pcx(eov(k, "pct_progress_mm")))
stopifnot(which.max(eo$pph_per_pt) == which(eo$entry_lab == names(cond_key)[cond_key == "dm"]), which.min(eo$pct_progress_mm) == which(eo$entry_lab == names(cond_key)[cond_key == "stroke"]),
          which.max(eo$pct_any_pph) == which(eo$entry_lab == names(cond_key)[cond_key == "stroke"]))
reg("sens_pph_dm", SENS_PPH$pph_per_pt_unique[SENS_PPH$entry == COND_LAB_EN["dm"]], fx(SENS_PPH$pph_per_pt_unique[SENS_PPH$entry == COND_LAB_EN["dm"]], 2))
reg("sens_pph_htn", SENS_PPH$pph_per_pt_unique[SENS_PPH$entry == COND_LAB_EN["htn"]], fx(SENS_PPH$pph_per_pt_unique[SENS_PPH$entry == COND_LAB_EN["htn"]], 2))
stopifnot(which.max(SENS_PPH$pph_per_pt_unique) == 1)                                                                       # diabetes carries the most admissions per patient among patients with one first condition
reg("readmit30", A$readmit$readmit30_pct, pcx(A$readmit$readmit30_pct)); reg("readmit90", A$readmit$readmit90_pct, pcx(A$readmit$readmit90_pct)); reg("readmit_n", A$readmit$n_disc, fx(A$readmit$n_disc, 0))
reg("dx_noncm", DX_NONCM_NAMED, pcx(DX_NONCM_NAMED)); reg("dx_blank", DX_BLANK, pcx(DX_BLANK))
dxp <- function(code) A$pph_dx$pct[A$pph_dx$icd == code]
reg("dx_e11", dxp("E11"), pcx(dxp("E11"))); reg("dx_i50", dxp("I50"), pcx(dxp("I50"))); reg("dx_i64", dxp("I64"), pcx(dxp("I64"))); reg("dx_i10", dxp("I10"), pcx(dxp("I10")))
reg("dx_gap", 100 * sum(py$wt_pph[py$yr %in% 2015:2016]) / sum(py$wt_pph), pcx(100 * sum(py$wt_pph[py$yr %in% 2015:2016]) / sum(py$wt_pph)))

# ---- spending -------------------------------------------------------------------------------------------------------------------------
cy2 <- A$cost_year_std
cyr <- function(y, col) cy2[[col]][cy2$yr == y]
for (y in c(2015, 2019, 2020, 2024)) reg(paste0("cost", y), cyr(y, "cost_bil_proj"), fx(cyr(y, "cost_bil_proj") / 1e3, 1))
reg("cost_fold", cyr(2024, "cost_bil_proj") / cyr(2015, "cost_bil_proj"), fx(cyr(2024, "cost_bil_proj") / cyr(2015, "cost_bil_proj"), 1))
reg("cost_fall2020", 100 * (1 - cyr(2020, "cost_bil_proj") / cyr(2019, "cost_bil_proj")), pcx(100 * (1 - cyr(2020, "cost_bil_proj") / cyr(2019, "cost_bil_proj"))))
reg("mean2015", cyr(2015, "mean_cost"), fx(cyr(2015, "mean_cost") / 1e6, 2)); reg("mean2024", cyr(2024, "mean_cost"), fx(cyr(2024, "mean_cost") / 1e6, 2))
reg("claims2015", cyr(2015, "n_claims_raw"), fx(cyr(2015, "n_claims_raw"), 0)); reg("claims2024", cyr(2024, "n_claims_raw"), fx(cyr(2024, "n_claims_raw"), 0))
cc <- A$cost_cond
ccv <- function(k) cc$total_bil[cc$key == k]
for (k in c("dm", "ckd", "ihd")) reg(paste0("cc_", k), ccv(k), fx(ccv(k) / 1e3, 1))
reg("cc_sum", sum(cc$total_bil), fx(sum(cc$total_bil) / 1e3, 1)); reg("cost_total", A$cost_total_bil, fx(A$cost_total_bil / 1e3, 1))
stopifnot(identical(cc$key[1:3], c("dm", "ckd", "ihd")), abs(sum(A$cost_year$total_bil_idr) - A$cost_total_bil) < 0.5)
cb <- A$cbg_top
reg("cbg_dial", cb$total_bil_idr[1], fx(cb$total_bil_idr[1] / 1e3, 1)); reg("cbg_dial_share", 100 * cb$total_bil_idr[1] / A$cost_total_bil, pcx(100 * cb$total_bil_idr[1] / A$cost_total_bil))
stopifnot(cb$cbg[1] == "PROSEDUR DIALISIS")
cmm <- A$cost_mm
reg("mc_1", cmm$mean_cost_mil[1], fx(cmm$mean_cost_mil[1], 1)); reg("mc_4", cmm$mean_cost_mil[4], fx(cmm$mean_cost_mil[4], 1))
reg("tc_4", cmm$total_bil[4], fx(cmm$total_bil[4] / 1e3, 1)); reg("tc_4_share", 100 * cmm$total_bil[4] / sum(cmm$total_bil), pcx(100 * cmm$total_bil[4] / sum(cmm$total_bil)))
for (i in 1:4) reg(c("par1", "par5", "par10", "par20")[i], A$pareto$spend_share[i], pcx(A$pareto$spend_share[i]))
reg("pph_cost_total", A$pph_cost_total_bil, fx(A$pph_cost_total_bil / 1e3, 1)); reg("pph_cost_total_share", 100 * A$pph_cost_total_bil / A$cost_total_bil, pcx(100 * A$pph_cost_total_bil / A$cost_total_bil))
sp <- A$cost_pph_split; sp_sum <- sp$pph_bil + sp$other_inp_bil + sp$out_bil
reg("split_sum", sp_sum, fx(sp_sum / 1e3, 1)); reg("split_gap", A$cost_total_bil - sp_sum, fx((A$cost_total_bil - sp_sum) / 1e3, 1)); reg("split_gap_pct", 100 * (A$cost_total_bil - sp_sum) / A$cost_total_bil, pcx(100 * (A$cost_total_bil - sp_sum) / A$cost_total_bil))
reg("wam1", 24, "24%"); reg("wam5", 55, "55%"); reg("wam10", 68, "68%")      # external: Wammes 2018, abstract (shares of the cost of the highest 1, 5 and 10 per cent within a year)

# ---- place and persons -----------------------------------------------------------------------------------------------------------------
gi <- A$geo_island; t1 <- A$table1
reg("java_share", gi$pct[gi$island == "Jawa"], pcx(gi$pct[gi$island == "Jawa"])); reg("mp_share", gi$pct[gi$island == "Maluku-Papua"], pcx(gi$pct[gi$island == "Maluku-Papua"])); reg("sum_share", gi$pct[gi$island == "Sumatera"], pcx(gi$pct[gi$island == "Sumatera"]))
t1v <- function(ch, lv, col) t1[[col]][t1$char == ch & t1$level == lv]
reg("java_members", t1v("Pulau", "Jawa", "GeneralPop"), pcx(t1v("Pulau", "Jawa", "GeneralPop"))); reg("mp_members", t1v("Pulau", "Maluku-Papua", "GeneralPop"), pcx(t1v("Pulau", "Maluku-Papua", "GeneralPop")))
sr <- A$served_rate_prov |> dplyr::filter(!grepl("diketahui", prov_name))
reg("rate_hi", max(sr$cm_rate_per100k), fx(max(sr$cm_rate_per100k), 0)); reg("rate_hi_name", sr$prov_name[which.max(sr$cm_rate_per100k)], sr$prov_name[which.max(sr$cm_rate_per100k)])
reg("rate_lo", min(sr$cm_rate_per100k), fx(min(sr$cm_rate_per100k), 0)); reg("rate_lo_name", sr$prov_name[which.min(sr$cm_rate_per100k)], sr$prov_name[which.min(sr$cm_rate_per100k)])
stopifnot(setequal(head(sr$prov_name[order(sr$cm_rate_per100k)], 5), c("Papua", "Papua Barat", "Maluku Utara", "Nusa Tenggara Timur", "Maluku")))
gm <- A$geo_mm
reg("mm_prov_min", min(gm$pct_mm), pcx(min(gm$pct_mm))); reg("mm_prov_min_name", gm$prov_name[which.min(gm$pct_mm)], gm$prov_name[which.min(gm$pct_mm)])
reg("mm_prov_max", max(gm$pct_mm), pcx(max(gm$pct_mm))); reg("mm_prov_max_name", gm$prov_name[which.max(gm$pct_mm)], gm$prov_name[which.max(gm$pct_mm)])
stopifnot(sum(head(gm$island, 5) == "Jawa") == 4)                                                                           # Java holds four of the five highest values
sg <- A$ses_gradient
sgv <- function(s) sg$rate_per1000[sg$seg == s]
reg("seg_nw", sgv(1), fx(sgv(1), 1)); reg("seg_pbpu", sgv(4), fx(sgv(4), 1)); reg("seg_ppu", sgv(5), fx(sgv(5), 1)); reg("seg_apbn", sgv(2), fx(sgv(2), 1)); reg("seg_apbd", sgv(3), fx(sgv(3), 1))
stopifnot(which.max(sg$rate_per1000) == which(sg$seg == 1), which.min(sg$rate_per1000) == which(sg$seg == 3))
es <- A$equity_segment
reg("mm_nonpbi", es$pct_mm[es$pbi == "Non-PBI"], pcx(es$pct_mm[es$pbi == "Non-PBI"])); reg("mm_pbi", es$pct_mm[es$pbi == "PBI (Disubsidi)"], pcx(es$pct_mm[es$pbi == "PBI (Disubsidi)"]))
reg("pph_pbi", es$pct_pph[es$pbi == "PBI (Disubsidi)"], pcx(es$pct_pph[es$pbi == "PBI (Disubsidi)"])); reg("pph_nonpbi", es$pct_pph[es$pbi == "Non-PBI"], pcx(es$pct_pph[es$pbi == "Non-PBI"]))
reg("nc_u18", ea$mean_ncond[ea$age_kat == "<18"], fx(ea$mean_ncond[ea$age_kat == "<18"], 2)); reg("nc_60", ea$mean_ncond[ea$age_kat == ">=60"], fx(ea$mean_ncond[ea$age_kat == ">=60"], 2))
reg("pph_age_u18", ea$pct_pph[ea$age_kat == "<18"], pcx(ea$pct_pph[ea$age_kat == "<18"])); reg("pph_age_60", ea$pct_pph[ea$age_kat == ">=60"], pcx(ea$pct_pph[ea$age_kat == ">=60"]))
reg("age4059_pat", t1v("Kelompok Usia", "40-59", "Overall"), pcx(t1v("Kelompok Usia", "40-59", "Overall"))); reg("age4059_mem", t1v("Kelompok Usia", "40-59", "GeneralPop"), pcx(t1v("Kelompok Usia", "40-59", "GeneralPop")))
reg("age60_pat", t1v("Kelompok Usia", ">=60", "Overall"), pcx(t1v("Kelompok Usia", ">=60", "Overall"))); reg("age60_mem", t1v("Kelompok Usia", ">=60", "GeneralPop"), pcx(t1v("Kelompok Usia", ">=60", "GeneralPop")))
reg("female_pat", t1v("Jenis Kelamin", "Perempuan", "Overall"), pcx(t1v("Jenis Kelamin", "Perempuan", "Overall"))); reg("female_mem", t1v("Jenis Kelamin", "Perempuan", "GeneralPop"), pcx(t1v("Jenis Kelamin", "Perempuan", "GeneralPop")))
esx <- A$equity_sex
reg("mm_male", esx$pct_mm[esx$sex_lab == "Laki-laki"], pcx(esx$pct_mm[esx$sex_lab == "Laki-laki"])); reg("mm_female", esx$pct_mm[esx$sex_lab == "Perempuan"], pcx(esx$pct_mm[esx$sex_lab == "Perempuan"]))

# ---- community survey -----------------------------------------------------------------------------------------------------------------
r18 <- RK$r2018; r23 <- RK$r2023
pc23 <- function(k, col) r23$percond[[col]][r23$percond$cond == k]
reg("r23_ht", pc23("htn", "prev"), pcx(pc23("htn", "prev"))); reg("r23_dm", pc23("dm", "prev"), pcx(pc23("dm", "prev")))
reg("r23_ht_cases", pc23("htn", "cases") / 1e6, fx(pc23("htn", "cases") / 1e6, 1)); reg("r23_stroke_cases", pc23("stroke", "cases") / 1e6, fx(pc23("stroke", "cases") / 1e6, 1)); reg("r23_ckd_cases", pc23("ckd", "cases") / 1e6, fx(pc23("ckd", "cases") / 1e6, 1))
reg("r18_mm", r18$mm$mm2, pcx(r18$mm$mm2)); reg("r23_mm", r23$mm$mm2, pcx(r23$mm$mm2)); reg("r18_aff", r18$mm$among_affected_mm2, pcx(r18$mm$among_affected_mm2)); reg("r23_aff", r23$mm$among_affected_mm2, pcx(r23$mm$among_affected_mm2))
reg("r18_mm_n", r18$mm$n_raw, fx(r18$mm$n_raw, 0)); reg("r23_mm_n", r23$mm$n_raw, fx(r23$mm$n_raw, 0))
adults23 <- pc23("htn", "cases") / (pc23("htn", "prev") / 100)                       # adults aged 15 years and over implied by the hypertension cases and prevalence
reg("dm_cases", pc23("dm", "cases") / 1e6, fx(pc23("dm", "cases") / 1e6, 1)); reg("dm_cases_corr", pc23("dm", "prev") / 100 * adults23 / 1e6, fx(pc23("dm", "prev") / 100 * adults23 / 1e6, 1))

# ---- external figures, each with its source -------------------------------------------------------------------------------------------
reg("roth_deaths", 18.6, "18.6")           # Roth 2020, abstract: deaths from cardiovascular disease in 2019, millions
reg("barnett_n", 1751841, "1,751,841"); reg("barnett_mm", 23.2, "23.2%")                         # Barnett 2012, abstract
reg("erfc_n", 689300, "689,300"); reg("erfc_cohorts", 91, "91"); reg("erfc_years", 12, "12")      # Emerging Risk Factors Collaboration 2015, abstract
reg("griselda_mm", 18.6, "18.6%"); reg("griselda_n", 11867, "11,867")                              # Griselda 2023, abstract (IFLS-5, 2014, adults aged 40 years and older)
reg("yolanda_n", 9018, "9,018"); reg("yolanda_mm", 72.4, "72.4%")                                  # Yolanda 2026, abstract (heart failure patients, JKN claims 2019-2024)
reg("alkaff_n", 30, "30")                                                                          # Alkaff 2021, abstract (participants with type 2 diabetes)
reg("ski_ht", 29.2, "29.2%")                                                                       # Ministry of Health, main results of SKI 2023 (measured hypertension, age 15 years and older)
