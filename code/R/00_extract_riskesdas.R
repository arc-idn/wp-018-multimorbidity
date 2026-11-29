## RUN FROM THE ANALYSIS FOLDER:  ARC_DATAVERSE=<Dataverse folder> Rscript R/00_extract_riskesdas.R   (not part of the render; the paper reads the bundle it writes)
## ###########################################################################
## riskesdas_precompute.R - community prevalence of the cardiometabolic
## conditions (Riskesdas 2018 + SKI 2023) for the treatment-gap triangulation
## vs JKN-served prevalence. Multimorbidity = >=2 of {DM, Hipertensi, Stroke, PGK}
## co-present in the same respondent. (IHD/heart history has no harmonized var ->
## excluded from the community multimorbidity count; noted in the report.)
## Harmonized ARC AMALGAM "Data Integrasi Stabil" files. Adults >=15.
## Output: small RDS multimorbidity_riskesdas.rds (read by the paper through R/21_load.R).
## ###########################################################################
suppressPackageStartupMessages({library(haven); library(dplyr)})
## The folder of the Dataverse is read through ONE variable (read only); the output goes to the analysis folder (or to ARC_OUT).
DV  <- Sys.getenv("ARC_DATAVERSE", "")
if (!nzchar(DV) || !dir.exists(DV)) stop("Set ARC_DATAVERSE to the Dataverse folder (read only), for example Sys.setenv(ARC_DATAVERSE = 'data/dataverse').")
OUT <- Sys.getenv("ARC_OUT", ".")
F18 <- file.path(DV, "1. Population Based/Riskesdas/2. Data Hasil/Data Integrasi Stabil Riskesdas 2018.rds")
F23 <- file.path(DV, "1. Population Based/Riskesdas/2. Data Hasil/Data Integrasi Stabil SKI 2023.rds")

wprev <- function(flag,w){ ok<-!is.na(flag)&!is.na(w)&w>0; 100*sum(w[ok&flag],na.rm=TRUE)/sum(w[ok],na.rm=TRUE) }
wn    <- function(flag,w){ ok<-!is.na(flag)&!is.na(w)&w>0; sum(w[ok&flag],na.rm=TRUE) }
asf   <- function(x) as.character(haven::as_factor(x))

build_year <- function(F, year, wv_pref){
  d <- readRDS(F)
  wv <- intersect(wv_pref, names(d))[1]
  cat(sprintf("[riskesdas] %d weight var = %s\n", year, wv))
  g <- d |> transmute(
    w    = as.numeric(.data[[wv]]),
    age  = suppressWarnings(as.numeric(haven::zap_labels(age))),
    prov = as.character(province_gis_name),
    urb  = asf(district_type),
    ## hypertension = measured (final_hypertension_status == Hypertension)
    htn  = if("final_hypertension_status" %in% names(d))
             ifelse(asf(final_hypertension_status)=="Hypertension", TRUE,
             ifelse(asf(final_hypertension_status) %in% c("Normotension","Prehypertension"), FALSE, NA)) else NA,
    ## diabetes: 2023 dm_final_status (lab+history) ; 2018 dm_by_history only (history)
    dm   = if("dm_final_status" %in% names(d))
             ifelse(asf(dm_final_status)=="diabetes", TRUE, ifelse(asf(dm_final_status)=="normal", FALSE, NA))
           else if("dm_by_history" %in% names(d))
             ifelse(asf(dm_by_history)=="Diabetes", TRUE, ifelse(asf(dm_by_history)=="Non-Diabetes", FALSE, NA)) else NA,
    ## stroke history (self-report dx)
    stroke = if("stroke_history" %in% names(d))
             ifelse(asf(stroke_history)=="Stroke History", TRUE, ifelse(asf(stroke_history)=="Not Diagnosed", FALSE, NA)) else NA,
    ## CKD history (self-report dx)
    ckd  = if("ckd_history_binary" %in% names(d))
             ifelse(asf(ckd_history_binary)=="CKD History", TRUE, ifelse(asf(ckd_history_binary)=="Not Diagnosed", FALSE, NA))
           else if("ckd_history" %in% names(d))
             ifelse(asf(ckd_history) %in% c("CKD History","CKD on HD"), TRUE, ifelse(asf(ckd_history)=="Not Diagnosed", FALSE, NA)) else NA)
  ad <- g |> filter(!is.na(age) & age>=15)
  ## per-condition community prevalence (adults >=15)
  conds <- c("htn","dm","stroke","ckd")
  percond <- lapply(conds, function(c){
    fl <- ad[[c]]; data.frame(cond=c, prev=wprev(fl, ad$w), n_raw=sum(!is.na(fl)), cases=wn(fl, ad$w)) })
  percond <- do.call(rbind, percond)
  ## multimorbidity: among respondents with non-missing on the 4 conds, count positives
  sub <- ad |> filter(!is.na(htn)&!is.na(dm)&!is.na(stroke)&!is.na(ckd))
  sub$nc <- sub$htn + sub$dm + sub$stroke + sub$ckd
  mm <- list(
    n_raw = nrow(sub),
    any1  = wprev(sub$nc>=1, sub$w),
    mm2   = wprev(sub$nc>=2, sub$w),
    mm3   = wprev(sub$nc>=3, sub$w),
    among_affected_mm2 = { aff<-sub|>filter(nc>=1); wprev(aff$nc>=2, aff$w) })
  ## province-level hypertension prevalence (the largest entry point) for geo gap
  prov <- ad |> filter(!is.na(htn), !is.na(prov)) |> group_by(prov) |>
    summarise(prev_htn=wprev(htn,w), n_raw=n(), .groups="drop") |> filter(n_raw>=200) |> arrange(desc(prev_htn))
  urb <- ad |> filter(!is.na(htn), urb %in% c("CITY","DISTRICT")) |> group_by(urb) |>
    summarise(prev_htn=wprev(htn,w), prev_dm=wprev(dm,w), n_raw=n(), .groups="drop") |>
    mutate(urb=recode(urb, CITY="Perkotaan", DISTRICT="Perdesaan"))
  cat(sprintf("[riskesdas] %d adult: HTN %.1f%%, DM %.2f%%, stroke %.2f%%, CKD %.2f%%; MM(>=2/4) %.2f%%\n",
      year, percond$prev[1], percond$prev[2], percond$prev[3], percond$prev[4], mm$mm2))
  list(year=year, percond=percond, mm=mm, prov=prov, urb=urb, wv=wv)
}

r18 <- build_year(F18, 2018, c("weight_final","weight_total"))
r23 <- build_year(F23, 2023, c("weight_total","weight_final","weight_riskesdas23"))

R <- list(r2018=r18, r2023=r23,
  meta=list(built=as.character(Sys.time()),
    source="ARC AMALGAM harmonized Riskesdas 2018 + SKI 2023 (Data Integrasi Stabil)",
    note=paste("Hipertensi = pengukuran tekanan darah (final_hypertension_status).",
      "DM 2023 = dm_final_status (lab+riwayat); DM 2018 = riwayat (dm_by_history) saja, tidak sebanding penuh.",
      "Stroke & PGK = riwayat diagnosis dokter (self-report), bukan biomarker -> underestimasi.",
      "Multimorbiditas komunitas dihitung atas 4 kondisi yang punya variabel terharmonisasi (HT, DM, stroke, PGK);",
      "PJK/gagal jantung tidak punya variabel riwayat terharmonisasi sehingga tidak masuk hitung komunitas.",
      "Dewasa >=15 tahun. Pembanding sisi-permintaan = prevalensi terlayani JKN (klaim FKRTL).")))
saveRDS(R, file.path(OUT,"multimorbidity_riskesdas.rds"))
cat("[riskesdas] SAVED multimorbidity_riskesdas.rds\n")
