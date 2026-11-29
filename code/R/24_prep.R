# Step 24. Objects that several exhibits and the text share, all computed from the bundle: (1) the check of the bundle, which recomputes from the patient
# file the objects that the engine built in R and compares them with the stored values; (2) the sensitivity of the entry point to the rule for ties,
# when two conditions are first recorded on the same date; (3) the share of admissions of the top diagnoses whose principal diagnosis is not
# cardiometabolic. Reads A and pt (R/21_load.R); writes outputs/tables/parity.csv and outputs/tables/sens_entry*.csv.

COND_ORDER <- c("dm", "htn", "ihd", "chf", "stroke", "ckd")
COND_LAB_EN <- c(dm = "Diabetes Mellitus (E10-14)", htn = "Hypertension (I10/I12/I15)", ihd = "Ischaemic Heart Disease (I20/I21/I25)",
                 chf = "Heart Failure (I50)", stroke = "Stroke (I60-69)", ckd = "Chronic Kidney Disease (N18)")

# ---- first date of each condition, as a matrix (patients x conditions) ---------------------------------------------------------------
FD <- sapply(COND_ORDER, function(k) as.numeric(as.Date(pt[[paste0("f_", k)]])))
colnames(FD) <- COND_ORDER
FD_MIN <- do.call(pmin, c(as.data.frame(FD), na.rm = TRUE))
FD_MIN[!is.finite(FD_MIN)] <- NA
AT_MIN <- (FD == FD_MIN) & !is.na(FD)                        # TRUE where a condition is recorded on the first date
AT_MIN[is.na(AT_MIN)] <- FALSE
N_FIRST <- rowSums(AT_MIN)                                    # number of conditions first recorded on the first date
ENTRY_ASIS <- ifelse(N_FIRST > 0, COND_ORDER[max.col(AT_MIN, ties.method = "first")], NA)               # earliest date, ties by clinical order (the engine rule)
ENTRY_REV  <- ifelse(N_FIRST > 0, COND_ORDER[7 - max.col(AT_MIN[, 6:1, drop = FALSE], ties.method = "first")], NA)   # ties by the reverse order
ENTRY_SIM  <- ifelse(N_FIRST > 1, "several on the first date", ifelse(N_FIRST == 1, ENTRY_ASIS, NA))     # ties kept as their own group
stopifnot(identical(unname(COND_LAB_EN[ENTRY_ASIS]), unname(relab(pt$entry_lab))) || all(COND_LAB_EN[ENTRY_ASIS] == relab(pt$entry_lab), na.rm = TRUE))

wshare <- function(x, w) { t <- tapply(w, x, sum); 100 * t / sum(t) }
sens_dist <- function(entry, label) {
  d <- data.frame(rule = label, entry = names(wshare(entry[!is.na(entry)], pt$w[!is.na(entry)])),
                  pct = as.numeric(wshare(entry[!is.na(entry)], pt$w[!is.na(entry)])))
  d$entry <- ifelse(d$entry %in% COND_ORDER, COND_LAB_EN[d$entry], d$entry); d
}
SENS_DIST <- rbind(sens_dist(ENTRY_ASIS, "Clinical order (rule of the analysis)"), sens_dist(ENTRY_REV, "Reverse clinical order"),
                   sens_dist(ENTRY_SIM, "Tied conditions as a group of their own"))
SENS_DIST$pct <- round(SENS_DIST$pct, 1)
# potentially preventable admissions per patient by entry point, restricted to patients with one first condition (no tie)
uniq <- N_FIRST == 1
SENS_PPH <- do.call(rbind, lapply(COND_ORDER, function(k) {
  i <- uniq & ENTRY_ASIS == k & !is.na(ENTRY_ASIS)
  data.frame(entry = COND_LAB_EN[k], pts_unique = sum(i), pph_per_pt_unique = round(weighted.mean(pt$n_pph[i], pt$w[i]), 2),
             pph_per_pt_all = A$entry_outcome$pph_per_pt[match(names(EN_LEVEL)[match(COND_LAB_EN[k], EN_LEVEL)], A$entry_outcome$entry_lab)])
}))
SENS_TIE <- data.frame(
  group = c("All patients", "Patients with two or more conditions"),
  share_tied = c(100 * weighted.mean(N_FIRST > 1, pt$w), 100 * weighted.mean(N_FIRST[pt$ncond >= 2] > 1, pt$w[pt$ncond >= 2])))
wcsv(SENS_DIST, "sens_entry_distribution"); wcsv(SENS_PPH, "sens_entry_pph"); wcsv(SENS_TIE, "sens_entry_ties")

# ---- check of the bundle: objects built in R from the patient file are recomputed and compared with the stored values -------------------
chk <- function(name, new, old, tol) {
  new <- as.numeric(unlist(new)); old <- as.numeric(unlist(old))
  d <- if (length(new) == length(old)) max(abs(new - old), na.rm = TRUE) else NA_real_
  data.frame(object = name, values = length(old), max_difference = d, tolerance = tol, same = !is.na(d) && d <= tol)
}
w <- pt$w
ck <- list()
ck$mm_dist <- chk("Patients by number of conditions (percent)", round(100 * tapply(w, pt$mm_cat, sum) / sum(w), 1)[levels(pt$mm_cat)], A$mm_dist$pct[match(levels(pt$mm_cat), A$mm_dist$mm_cat)], 0.051)
ck$cond_ever <- chk("Patients ever recorded with each condition (weighted)", sapply(COND_ORDER, function(k) round(sum(w[pt[[paste0("e_", k)]]]))), A$cond_ever$wt_pts[match(COND_ORDER, A$cond_ever$key)], 1)
eo <- A$entry_outcome
eo_new <- do.call(rbind, lapply(COND_ORDER, function(k) { i <- which(pt$entry == k); data.frame(key = k, pct_mm = round(100 * weighted.mean(pt$ncond[i] >= 2, w[i]), 1),
  pph = round(weighted.mean(pt$n_pph[i], w[i]), 2), anypph = round(100 * weighted.mean(pt$any_pph[i], w[i]), 1)) }))
eo_old <- eo[match(names(EN_LEVEL)[match(COND_LAB_EN[COND_ORDER], EN_LEVEL)], eo$entry_lab), ]
ck$entry <- chk("Progression, mean admissions and share ever admitted by entry point", c(eo_new$pct_mm, eo_new$pph, eo_new$anypph), c(eo_old$pct_progress_mm, eo_old$pph_per_pt, eo_old$pct_any_pph), 0.051)
ck$pph_mm <- chk("Potentially preventable admissions per patient by number of conditions", sapply(levels(pt$mm_cat), function(m) round(weighted.mean(pt$n_pph[pt$mm_cat == m], w[pt$mm_cat == m]), 2)), A$pph_by_mm$pph_per_pt[match(levels(pt$mm_cat), A$pph_by_mm$mm_cat)], 0.0051)
ck$cost_mm <- chk("Spending by number of conditions (IDR billion)", sapply(levels(pt$mm_cat), function(m) round(sum(pt$total_cost[pt$mm_cat == m] * w[pt$mm_cat == m], na.rm = TRUE) / 1e9, 1)), A$cost_mm$total_bil[match(levels(pt$mm_cat), A$cost_mm$mm_cat)], 0.051)
pc <- pt[!is.na(pt$total_cost) & pt$total_cost > 0, ]; pc <- pc[order(-pc$total_cost), ]; pc$cum <- cumsum(pc$total_cost * pc$w) / sum(pc$total_cost * pc$w); pc$cump <- cumsum(pc$w) / sum(pc$w)
ck$pareto <- chk("Share of spending of the highest 1, 5, 10 and 20 per cent of patients", sapply(c(.01, .05, .10, .20), function(p) round(100 * pc$cum[which(pc$cump >= p)[1]], 1)), A$pareto$spend_share, 0.051)
ck$island <- chk("Patients by island (weighted)", sapply(A$geo_island$island, function(i) round(sum(w[pt$island == i]))), A$geo_island$wt_pts, 1)
ck$age <- chk("Multimorbidity by age group (percent)", sapply(A$equity_age$age_kat, function(a) round(100 * weighted.mean(pt$multimorbid[which(pt$age_kat == a)], w[which(pt$age_kat == a)]), 1)), A$equity_age$pct_mm, 0.051)
cb <- table(factor(pt$combo[pt$ncond >= 1]))
cmb <- tapply(w[pt$ncond >= 1], pt$combo[pt$ncond >= 1], sum)
ck$combo <- chk("Most frequent combinations of conditions (weighted patients)", round(cmb[A$combo_top$combo]), A$combo_top$wt_pts, 1)
# pairs and transitions: the order of the conditions of a patient is the order of their first dates, ties by clinical order
two <- which(pt$ncond >= 2)
ord <- t(apply(FD[two, , drop = FALSE], 1, function(r) { pr <- order(r, seq_along(r), na.last = NA); c(pr, rep(NA_integer_, 6 - length(pr)))[1:6] }))
fr <- ord[, 1]; to <- ord[, 2]
tr <- tapply(w[two], paste(COND_ORDER[fr], COND_ORDER[to]), sum)
ck$trans <- chk("Most frequent first-to-second transitions (weighted patients)", round(tr[paste(A$transition$from, A$transition$to)]), A$transition$wt_pts, 1)
gap <- (FD[cbind(two, to)] - FD[cbind(two, fr)]) / 30.44
pm <- tapply(seq_along(two), COND_ORDER[fr], function(ix) round(median(gap[ix][gap[ix] >= 0]), 1))
ck$progtime <- chk("Median months from the entry point to the second condition", pm[A$progression_time$entry], A$progression_time$median_months, 0.051)
PARITY <- do.call(rbind, ck); rownames(PARITY) <- NULL
wcsv(PARITY, "parity")

# ---- share of the admissions of the top diagnoses whose principal diagnosis is not cardiometabolic -------------------------------------
CM_CODES <- "^(E1[0-4]|I1[0-5]|I2[0-5]|I50|I6[0-9]|N18)"
dx <- A$pph_dx
dx$cm <- grepl(CM_CODES, dx$icd)
dx$blank <- is.na(dx$icd) | dx$icd == ""
DX_NONCM_NAMED <- sum(dx$pct[!dx$cm & !dx$blank]); DX_BLANK <- sum(dx$pct[dx$blank]); DX_CM <- sum(dx$pct[dx$cm]); DX_TOTAL <- sum(dx$pct)
