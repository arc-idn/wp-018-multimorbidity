## NOT PART OF THE RENDER. Copy of the engine of the claims analysis, kept unchanged except for the output folder (see the line OUT <-) and the dashes in the comments.
## It reads the BPJS Kesehatan sample in PostgreSQL (schema reguler), cleans and aggregates INSIDE the database, and writes
## multimorbidity_aggregates.rds. It needs database read access (an authorised person on the analysis server) and was not re-run for edition 7:
## the paper reads the stored bundle and checks it (R/24_prep.R). Run from the analysis folder:  Rscript R/sql_engine/engine_multimorbidity.R
## ==========================================================================
## Multimorbiditas kardiometabolik - Multimorbiditas Kardiometabolik dalam JKN Indonesia (BPJS Sample)
## ENGINE: schema `reguler` (sampel rumah tangga 1% -> kerangka tak bias untuk
## tren & rate populasi). Lintas 6 kondisi kardiometabolik (cardiometabolic
## continuum): DM (E10-14), Hipertensi (I10/I12/I15), PJK/IHD (I20/I21/I25),
## Gagal Jantung (I50), Stroke (I60-69, fokus I63), PGK/CKD (N18).
## FOKUS: ko-okurensi & SEKUENS antar kondisi dalam individu sepanjang waktu;
## entry point (HT/DM tak terkendali) -> hilir admisi yang dapat dicegah (PPH).
## COST = FKL48 (biaya verifikasi / verified-paid), bukan FKL47. /1e9 = miliar.
## Weighted PSTV15. Codebook-correct PSTV/FKL. bit64 utk count(*)::bigint.
## Read references/bpjs_codebook.md (FKL15A vs FKL17A, FKL48, comorbidity=FKL15A+SDX).
## ==========================================================================
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(bit64); library(dplyr); library(tidyr); library(lubridate)
})
## Output folder: the analysis folder (or ARC_OUT). The password is read from the environment (BPJS_DB_PASSWORD or PGPASSWORD), never typed here.
OUT <- Sys.getenv("ARC_OUT", ".")
LOG <- file.path(OUT,"engine.log")
lg <- function(...) cat(sprintf("[%s] ", format(Sys.time(),"%H:%M:%S")), ..., "\n", file=LOG, append=TRUE)
cat("", file=LOG)
con <- dbConnect(RPostgres::Postgres(),
  dbname=Sys.getenv("BPJS_DB_NAME"), host=Sys.getenv("BPJS_DB_HOST"),
  port=as.integer(Sys.getenv("BPJS_DB_PORT")), user=Sys.getenv("BPJS_DB_USER"),
  password=Sys.getenv("BPJS_DB_PASSWORD"))
q  <- function(sql) dbGetQuery(con, sql); ex <- function(sql) dbExecute(con, sql)
lg("connected")

## ---- The 6 cardiometabolic conditions (SWAP/CONFIG) ------------------------
## Each: a label, an ICD regex on the primary 3/4-char code, and on SDX (4-char prefix).
## Severity/clinical-order rank used to assign a patient's "index" condition for some views.
COND <- list(
  dm     = list(lab="Diabetes Melitus (E10-14)",      rx="E1[0-4]"),
  htn    = list(lab="Hipertensi (I10/I12/I15)",       rx="I1[025]"),
  ihd    = list(lab="Penyakit Jantung Iskemik (I20/I21/I25)", rx="I2[0-5]"),
  chf    = list(lab="Gagal Jantung (I50)",            rx="I50"),
  stroke = list(lab="Stroke (I60-69)",                rx="I6"),
  ckd    = list(lab="Penyakit Ginjal Kronik (N18)",   rx="N18"))
COND_ORDER <- c("dm","htn","ihd","chf","stroke","ckd")
COND_LAB   <- sapply(COND, `[[`, "lab")

## per-condition boolean (any dx field OR SDX) on a claim
cbool <- function(rx) sprintf(
  "(upper(\"FKL15A\") ~ '^%1$s' OR upper(\"FKL16\") ~ '^%1$s' OR upper(\"FKL17A\") ~ '^%1$s' OR upper(\"FKL18\") ~ '^%1$s' OR upper(\"SDX\") ~ '(^|[^A-Z])%1$s')", rx)
## "any cardiometabolic" claim
ANY_CM <- sprintf("(%s)", paste(sapply(COND_ORDER, function(k) cbool(COND[[k]]$rx)), collapse=" OR "))

## PPH = potentially preventable hospitalization for these ACSC conditions: an
## INPATIENT (FKL10=2) claim whose principal/secondary dx is one of the
## cardiometabolic ACSC set (DM complications, HT crisis, CHF, IHD/angina, stroke).
## (ACSC/avoidable admission framing per AHRQ PQI + OECD avoidable-admission set.)
PPH_RX <- "(E1[0-4]|I1[025]|I2[0-5]|I50|I6)"
PPH_BOOL <- sprintf("(\"FKL10\"=2 AND %s)", cbool(PPH_RX))

prov_lu <- tibble::tribble(~prov,~prov_name,~island,
 11,"Aceh","Sumatera",12,"Sumatera Utara","Sumatera",13,"Sumatera Barat","Sumatera",14,"Riau","Sumatera",
 15,"Jambi","Sumatera",16,"Sumatera Selatan","Sumatera",17,"Bengkulu","Sumatera",18,"Lampung","Sumatera",
 19,"Kep. Bangka Belitung","Sumatera",21,"Kepulauan Riau","Sumatera",31,"DKI Jakarta","Jawa",
 32,"Jawa Barat","Jawa",33,"Jawa Tengah","Jawa",34,"DI Yogyakarta","Jawa",35,"Jawa Timur","Jawa",36,"Banten","Jawa",
 51,"Bali","Bali-Nusra",52,"Nusa Tenggara Barat","Bali-Nusra",53,"Nusa Tenggara Timur","Bali-Nusra",
 61,"Kalimantan Barat","Kalimantan",62,"Kalimantan Tengah","Kalimantan",63,"Kalimantan Selatan","Kalimantan",
 64,"Kalimantan Timur","Kalimantan",65,"Kalimantan Utara","Kalimantan",71,"Sulawesi Utara","Sulawesi",
 72,"Sulawesi Tengah","Sulawesi",73,"Sulawesi Selatan","Sulawesi",74,"Sulawesi Tenggara","Sulawesi",
 75,"Gorontalo","Sulawesi",76,"Sulawesi Barat","Sulawesi",81,"Maluku","Maluku-Papua",82,"Maluku Utara","Maluku-Papua",
 91,"Papua Barat","Maluku-Papua",94,"Papua","Maluku-Papua",95,"Papua Barat Daya","Maluku-Papua",
 96,"Papua Selatan","Maluku-Papua",97,"Papua Tengah","Maluku-Papua",98,"Papua Pegunungan","Maluku-Papua")

## ===========================================================================
## STEP 1 - case pids: any cardiometabolic claim in reguler.fkrtl 2015-2024 ==
## ===========================================================================
lg("define case pids (cardiometabolic universe in reguler.fkrtl)")
ex("DROP TABLE IF EXISTS cmpid")
ex(sprintf("CREATE TEMP TABLE cmpid AS
  SELECT DISTINCT (\"PSTV01\"::bigint)::text pid
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND %s", ANY_CM))
ex("CREATE INDEX ON cmpid(pid)"); ex("ANALYZE cmpid")
ncase <- as.numeric(q("SELECT count(*) n FROM cmpid")$n); lg("case pids:", ncase)

## materialize all FKRTL claims of case pids
lg("materialize cmrtl")
ex("DROP TABLE IF EXISTS cmrtl")
ex("CREATE TEMP TABLE cmrtl AS SELECT f.* FROM reguler.fkrtl f JOIN cmpid p ON (f.\"PSTV01\"::bigint)::text=p.pid
    WHERE f.year BETWEEN 2015 AND 2024")
ex("CREATE INDEX ON cmrtl((\"PSTV01\"::bigint))"); ex("ANALYZE cmrtl")

## ===========================================================================
## STEP 2 - claim-level cardiometabolic event table `ev` (per-condition flags) =
## COST FIELD = FKL48 (verified-paid). Disease-cost scope = claims carrying a
## cardiometabolic ICD in FKL15A/SDX (claim-level) -> demand & supply agree.
## ===========================================================================
lg("build event table ev")
cm_flags <- paste(sprintf("%s c_%s", sapply(COND_ORDER, function(k) cbool(COND[[k]]$rx)), COND_ORDER), collapse=",\n    ")
ex("DROP TABLE IF EXISTS ev")
ex(sprintf("CREATE TEMP TABLE ev AS
  SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, \"PSTV18\"::int dyear,
    year::int yr, CASE WHEN \"FKL10\"=2 THEN 'inp' ELSE 'out' END lvl, \"FKL10\"::int fkl10,
    \"FKL03\"::date d, \"FKL04\"::date dis, \"FKL14\"::int fkl14,
    \"FKL07\"::int own, \"FKL09\"::int htype, \"FKL11\"::int poli, upper(trim(\"FKL19A\")) cbg,
    CASE WHEN \"FKL48\">0 THEN \"FKL48\"::numeric END cost,
    upper(left(trim(\"FKL15A\"),3)) dx3, upper(left(trim(\"FKL15A\"),4)) dx4, upper(\"SDX\") sdx,
    %s,
    %s pph,
    (%s) is_cm
  FROM cmrtl
  WHERE %s",
  cm_flags, PPH_BOOL, ANY_CM, ANY_CM))
ex("CREATE INDEX ON ev(pid)"); ex("CREATE INDEX ON ev(pid,d)"); ex("ANALYZE ev")
nev <- q("SELECT count(*) n, count(DISTINCT pid) p FROM ev")
lg("ev rows:", as.numeric(nev$n), " distinct pid:", as.numeric(nev$p))

## ===========================================================================
## STEP 3 - FKTP cardiometabolic contacts (FKP15 dx) for the same pids ========
## ===========================================================================
fktp_tabs <- q("SELECT table_name FROM information_schema.tables
  WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
lg("fktp tables:", paste(fktp_tabs, collapse=","))
FKTP_RX <- paste(sapply(COND_ORDER, function(k) COND[[k]]$rx), collapse="|")
fktp_union <- paste(sprintf(
 "SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, EXTRACT(YEAR FROM date_kap)::int yr,
    date_kap::date d, upper(left(trim(\"FKP15\"),3)) dx3
  FROM reguler.%s WHERE EXTRACT(YEAR FROM date_kap) BETWEEN 2015 AND 2024
    AND upper(left(trim(\"FKP15\"),3)) ~ '^(%s)'", fktp_tabs, FKTP_RX), collapse="\n  UNION ALL\n  ")
ex("DROP TABLE IF EXISTS fk")
ex(sprintf("CREATE TEMP TABLE fk AS %s", fktp_union))
ex("CREATE INDEX ON fk(pid)"); ex("ANALYZE fk")
nfk <- q("SELECT count(*) n, count(DISTINCT pid) p FROM fk")
lg("fk rows:", as.numeric(nfk$n))

A <- list()
A$meta <- list(built=as.character(Sys.time()),
  source="the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - kerangka tak bias untuk tren & rate populasi)",
  case_def="Pasien kardiometabolik = >=1 klaim FKRTL dengan ICD salah satu dari DM(E10-14), Hipertensi(I10/12/15), PJK(I20-25), Gagal Jantung(I50), Stroke(I60-69), atau PGK(N18) di FKL15A/16/17A/18/SDX, 2015-2024. FKTP via FKP15.",
  cost_def="Biaya = FKL48 (biaya verifikasi / verified-paid), tertimbang PSTV15. Lingkup biaya penyakit = klaim FKRTL ber-ICD kardiometabolik (FKL15A/SDX).",
  pph_def="Admisi yang dapat dicegah (PPH/ACSC) = klaim RAWAT INAP (FKL10=2) dengan diagnosis kardiometabolik (AHRQ PQI / OECD avoidable-admission set).",
  cond_lab=COND_LAB, years="2015-2024", weight="PSTV15 (proyeksi nasional)",
  ev_rows=as.numeric(nev$n), ev_pids=as.numeric(nev$p), case_pids=ncase, fktp_tabs=fktp_tabs)

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
lg("L0 cohort flow")
A$cohort_flow <- q(sprintf("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) member_cohort,
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl) any_fkrtl_claim,
  (SELECT count(DISTINCT pid) FROM ev) cm_fkrtl_pts,
  (SELECT count(DISTINCT pid) FROM fk) cm_fktp_pts,
  (SELECT count(DISTINCT pid) FROM ev WHERE pph) pph_pts,
  %s analytic_cohort", ncase))

## ===========================================================================
## STEP 4 - PATIENT-LEVEL multimorbidity backbone =============================
## per patient: which conditions ever present, first-date of each condition,
## counts, cost, inpatient/PPH flags.
## ===========================================================================
lg("patient backbone")
firstdate_sql <- paste(sprintf("min(d) FILTER (WHERE c_%1$s) f_%1$s", COND_ORDER), collapse=",\n  ")
ever_sql      <- paste(sprintf("bool_or(c_%1$s) e_%1$s", COND_ORDER), collapse=",\n  ")
pt <- q(sprintf("SELECT pid, max(w) w, max(sex) sex, min(birth) birth, max(seg) seg, max(kelas) kelas,
  max(prov) prov, max(kab) kab, max(dyear) dyear, min(yr) first_yr, max(yr) last_yr,
  count(*) FILTER (WHERE lvl='out') n_rjtl,
  count(*) FILTER (WHERE lvl='inp') n_ritl,
  count(*) FILTER (WHERE pph) n_pph,
  bool_or(pph) any_pph,
  sum(cost) total_cost,
  sum(cost) FILTER (WHERE pph) pph_cost,
  %s,
  %s
  FROM ev GROUP BY pid", ever_sql, firstdate_sql))
lg("patients (fkrtl):", nrow(pt))
## coalesce ever-flags (bool_or NULL when all-NULL) to FALSE
 econd <- paste0("e_",COND_ORDER)
pt <- pt |> mutate(across(all_of(econd), ~coalesce(.x, FALSE)),
  n_pph=coalesce(n_pph,0L), any_pph=coalesce(any_pph,FALSE))
## attach FKTP contact counts
fkc <- q("SELECT pid, count(*) n_fktp FROM fk GROUP BY pid")
pt <- pt |> left_join(fkc, by="pid") |> mutate(n_fktp=coalesce(n_fktp,0L))
## number of distinct cardiometabolic conditions per patient (the multimorbidity count)
pt$ncond <- rowSums(as.matrix(pt[,econd]))
pt <- pt |> mutate(
  mm_cat = cut(ncond, c(-Inf,1,2,3,Inf), labels=c("1 kondisi","2 kondisi","3 kondisi",">=4 kondisi")),
  multimorbid = ncond>=2,
  age=first_yr-year(birth), age=ifelse(age<0|age>110,NA,age),
  age_kat=cut(age,c(-Inf,17,39,59,Inf),labels=c("<18","18-39","40-59",">=60")),
  sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan",.default="Tidak diketahui"),
  seg_lab=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU",.default="Missing"),
  pbi=case_when(seg %in% c(2,3)~"PBI (Disubsidi)", seg %in% c(1,4,5)~"Non-PBI", TRUE~"Missing"),
  kelas_lab=recode(kelas,`1`="Kelas I",`2`="Kelas II",`3`="Kelas III",.default="Missing"),
  visits_total=coalesce(n_fktp,0L)+coalesce(n_rjtl,0L)+coalesce(n_ritl,0L),
  any_inp=n_ritl>0, any_fktp=n_fktp>0, any_fkrtl=(n_rjtl+n_ritl)>0,
  island=coalesce(prov_lu$island[match(prov,prov_lu$prov)],"Tidak diketahui"))

## ---- PILLAR 1: prevalence of each condition (served) + multimorbidity ------
lg("P1 prevalence")
## served prevalent patients per condition per year (any claim w/ that condition that year)
percond_year <- function(k){
  q(sprintf("WITH vr AS (SELECT pid, max(w) w, yr FROM ev WHERE c_%s GROUP BY pid, yr)
    SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr ORDER BY yr", k)) |>
    mutate(cond=COND[[k]]$lab, key=k)
}
A$cond_prev_year <- bind_rows(lapply(COND_ORDER, percond_year))
## cumulative ever-prevalent per condition (patient-level)
A$cond_ever <- tibble::tibble(key=COND_ORDER, cond=unname(COND_LAB),
  raw_pts=sapply(econd, function(c) sum(pt[[c]])),
  wt_pts =sapply(econd, function(c) round(sum(pt$w[pt[[c]]])))) |> arrange(desc(wt_pts))
## multimorbidity count distribution (patient-level)
A$mm_dist <- pt |> count(mm_cat, wt=w, name="wt_pts") |>
  left_join(count(pt, mm_cat, name="raw_pts"), by="mm_cat") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1))
## multimorbidity prevalence among cardiometabolic patients per year (>=2 conditions by that year)
A$mm_year <- q(sprintf("WITH cy AS (
   SELECT pid, yr, max(w) w, %s
   FROM ev GROUP BY pid, yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts,
    count(*) FILTER (WHERE nc>=2) raw_mm, round(sum(w) FILTER (WHERE nc>=2)) wt_mm
  FROM (SELECT pid,yr,w, (%s) nc FROM cy) z GROUP BY yr ORDER BY yr",
  paste(sprintf("bool_or(c_%1$s) y_%1$s", COND_ORDER), collapse=", "),
  paste(sprintf("y_%s::int", COND_ORDER), collapse="+"))) |>
  mutate(pct_mm=round(100*wt_mm/wt_pts,1))

## ---- PILLAR 2: condition co-occurrence (pairwise + sets) -------------------
lg("P2 co-occurrence")
## pairwise co-occurrence matrix (patient-level, weighted)
pairs <- expand.grid(a=COND_ORDER, b=COND_ORDER, stringsAsFactors=FALSE) |>
  filter(match(a,COND_ORDER) < match(b,COND_ORDER))
A$cooccur <- do.call(rbind, lapply(seq_len(nrow(pairs)), function(i){
  a<-pairs$a[i]; b<-pairs$b[i]; both <- pt[[paste0("e_",a)]] & pt[[paste0("e_",b)]]
  data.frame(cond_a=COND[[a]]$lab, cond_b=COND[[b]]$lab,
    raw_pts=sum(both), wt_pts=round(sum(pt$w[both])),
    pct_of_cm=round(100*sum(pt$w[both])/sum(pt$w),1))
})) |> arrange(desc(wt_pts))
## full pairwise matrix (for heatmap): % of patients with cond_a who also have cond_b
A$cooccur_matrix <- do.call(rbind, lapply(COND_ORDER, function(a){
  do.call(rbind, lapply(COND_ORDER, function(b){
    haveA <- pt[[paste0("e_",a)]]; both <- haveA & pt[[paste0("e_",b)]]
    data.frame(cond_a=COND[[a]]$lab, cond_b=COND[[b]]$lab, key_a=a, key_b=b,
      pct=ifelse(sum(pt$w[haveA])>0, round(100*sum(pt$w[both])/sum(pt$w[haveA]),1), NA))
  }))
}))
## most common condition combination SETS (the multimorbidity phenotypes)
pt$combo <- apply(as.matrix(pt[,econd]), 1, function(r){
  s <- COND_ORDER[as.logical(r)]; if(length(s)==0) "(none)" else paste(s, collapse="+")})
A$combo_top <- pt |> filter(ncond>=1) |> count(combo, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,ncond>=1), combo, name="raw_pts"), by="combo") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts)) |> head(20)

## ---- PILLAR 3: SEQUENCING / trajectory -------------------------------------
lg("P3 sequencing")
## index (first) cardiometabolic condition per patient = the entry point.
## use the first-date columns; ties broken by clinical order in COND_ORDER.
fcols <- paste0("f_",COND_ORDER)
fm <- as.data.frame(lapply(fcols, function(c) as.Date(pt[[c]]))); names(fm)<-COND_ORDER
idx <- apply(fm, 1, function(r){
  if(all(is.na(r))) return(NA_character_)
  mn <- min(r, na.rm=TRUE); cand <- COND_ORDER[which(!is.na(r) & r==mn)]
  cand[which.min(match(cand, COND_ORDER))]   # earliest; tie -> clinical order
})
pt$entry <- idx
pt$entry_lab <- ifelse(is.na(pt$entry), "Tidak diketahui", COND_LAB[pt$entry])
A$entry_dist <- pt |> filter(!is.na(entry)) |> count(entry_lab, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(entry)), entry_lab, name="raw_pts"), by="entry_lab") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
## for each entry point: progression to multimorbidity (>=2 cond) and to PPH admission
A$entry_outcome <- pt |> filter(!is.na(entry)) |> group_by(entry_lab) |>
  summarise(n_pts=n(), wt_pts=round(sum(w)),
    pct_progress_mm=round(100*weighted.mean(ncond>=2, w),1),
    mean_ncond=round(weighted.mean(ncond, w),2),
    pct_any_pph=round(100*weighted.mean(any_pph, w),1),
    pph_per_pt=round(weighted.mean(n_pph, w),2),
    mean_cost_mil=round(weighted.mean(total_cost, w, na.rm=TRUE)/1e6,1), .groups="drop") |>
  arrange(desc(pct_any_pph))
## transition pairs: among 2+ condition patients, ordered first->second condition
two <- pt |> filter(ncond>=2)
trans <- do.call(rbind, lapply(seq_len(nrow(two)), function(i){
  r <- two[i,]; dts <- sapply(COND_ORDER, function(k) as.numeric(as.Date(r[[paste0("f_",k)]])))
  present <- COND_ORDER[!is.na(dts)]; dts <- dts[!is.na(dts)]
  ord <- present[order(dts, match(present, COND_ORDER))]
  if(length(ord)<2) return(NULL)
  data.frame(from=ord[1], to=ord[2], w=r$w)
}))
A$transition <- trans |> group_by(from,to) |>
  summarise(raw_pts=n(), wt_pts=round(sum(w)), .groups="drop") |>
  mutate(from_lab=COND_LAB[from], to_lab=COND_LAB[to],
         pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts)) |> head(20)
## time between entry and next condition (median months) by entry
A$progression_time <- do.call(rbind, lapply(seq_len(nrow(two)), function(i){
  r<-two[i,]; dts <- sapply(COND_ORDER, function(k) as.numeric(as.Date(r[[paste0("f_",k)]])))
  present<-COND_ORDER[!is.na(dts)]; dts<-dts[!is.na(dts)]; ord<-order(dts, match(present,COND_ORDER))
  d1<-dts[ord][1]; d2<-dts[ord][2]; data.frame(entry=present[ord][1], gap=(d2-d1)/30.44, w=r$w)
})) |> group_by(entry) |>
  summarise(n=n(), median_months=round(median(gap[gap>=0]),1),
            mean_months=round(weighted.mean(gap[gap>=0], w[gap>=0]),1), .groups="drop") |>
  mutate(entry_lab=COND_LAB[entry]) |> arrange(median_months)

## ---- PILLAR 4: PPH / downstream avoidable admissions -----------------------
lg("P4 PPH")
A$pph_year <- q("SELECT yr, count(*) FILTER (WHERE pph) raw_pph, round(sum(w) FILTER (WHERE pph)) wt_pph,
   count(DISTINCT pid) FILTER (WHERE pph) raw_pph_pts,
   round(sum(cost*w) FILTER (WHERE pph)/1e9,2) pph_cost_bil
   FROM ev GROUP BY yr ORDER BY yr")
## PPH by index condition (which entry yields most downstream avoidable admissions)
A$pph_by_entry <- A$entry_outcome |> select(entry_lab, wt_pts, pct_any_pph, pph_per_pt) |>
  arrange(desc(pph_per_pt))
## PPH burden by number of conditions (multimorbidity gradient)
A$pph_by_mm <- pt |> group_by(mm_cat) |>
  summarise(n_pts=n(), wt_pts=round(sum(w)),
    pct_any_pph=round(100*weighted.mean(any_pph,w),1),
    pph_per_pt=round(weighted.mean(n_pph,w),2),
    mean_inp=round(weighted.mean(n_ritl,w),2), .groups="drop")
## 30/90-day readmission among PPH admissions
A$readmit <- q("WITH inp AS (SELECT pid, d adm, dis FROM ev WHERE pph AND d IS NOT NULL AND dis IS NOT NULL),
  j AS (SELECT a.pid,a.dis,
    (EXISTS(SELECT 1 FROM ev b WHERE b.pph AND b.pid=a.pid AND b.d>a.dis AND b.d<=a.dis+30))::int r30,
    (EXISTS(SELECT 1 FROM ev b WHERE b.pph AND b.pid=a.pid AND b.d>a.dis AND b.d<=a.dis+90))::int r90 FROM inp a)
  SELECT count(*) n_disc, round(100.0*sum(r30)/count(*),1) readmit30_pct,
    round(100.0*sum(r90)/count(*),1) readmit90_pct FROM j")
## PPH dx breakdown (ICD code + name)
A$pph_dx <- q("SELECT dx3 icd, count(*) raw, round(sum(w)) wt, round(sum(cost*w)/1e9,2) cost_bil
   FROM ev WHERE pph AND dx3 IS NOT NULL GROUP BY dx3 ORDER BY wt DESC LIMIT 20")
icdlu <- q("SELECT icd10_code, icd10_description FROM icd10")
A$pph_dx <- A$pph_dx |> left_join(icdlu, by=c("icd"="icd10_code")) |>
  mutate(name=coalesce(icd10_description,"-"), pct=round(100*wt/sum(wt),1)) |>
  select(icd, name, raw, wt, pct, cost_bil)

## ---- PILLAR 5: COST (FKL48) ------------------------------------------------
lg("P5 cost (FKL48)")
A$cost_year <- q("SELECT yr, count(*) n_claims, round(sum(cost*w)/1e9,1) total_bil_idr,
   round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
   FROM ev WHERE cost IS NOT NULL GROUP BY yr ORDER BY yr")
## cost by condition (claim-level, condition-coded) - disease-cost scope
A$cost_cond <- bind_rows(lapply(COND_ORDER, function(k){
  q(sprintf("SELECT round(sum(cost*w)/1e9,1) total_bil, count(*) n_claims FROM ev WHERE c_%s AND cost IS NOT NULL", k)) |>
    mutate(cond=COND[[k]]$lab, key=k)
})) |> arrange(desc(total_bil))
## cost by multimorbidity count (patient-level)
A$cost_mm <- pt |> group_by(mm_cat) |>
  summarise(n_pts=n(), wt_pts=round(sum(w)),
    total_bil=round(sum(total_cost*w,na.rm=TRUE)/1e9,1),
    mean_cost_mil=round(weighted.mean(total_cost,w,na.rm=TRUE)/1e6,2), .groups="drop")
## PPH vs non-PPH spend
A$cost_pph_split <- q("SELECT
   round(sum(cost*w) FILTER(WHERE pph)/1e9,1) pph_bil,
   round(sum(cost*w) FILTER(WHERE NOT pph AND lvl='inp')/1e9,1) other_inp_bil,
   round(sum(cost*w) FILTER(WHERE lvl='out')/1e9,1) out_bil
   FROM ev WHERE cost IS NOT NULL")
## Pareto: weighted cost concentration
pc <- pt |> filter(!is.na(total_cost) & total_cost>0) |> arrange(desc(total_cost)) |>
  mutate(wc=total_cost*w, cum=cumsum(wc)/sum(wc), cump=cumsum(w)/sum(w))
A$pareto <- data.frame(top_pct=c(1,5,10,20),
  spend_share=sapply(c(.01,.05,.10,.20), function(p) round(100*pc$cum[which(pc$cump>=p)[1]],1)))
A$cost_total_bil <- round(sum(pt$total_cost*pt$w, na.rm=TRUE)/1e9,1)
A$pph_cost_total_bil <- round(sum(pt$pph_cost*pt$w, na.rm=TRUE)/1e9,1)
## INA-CBG top
A$cbg_top <- q("SELECT cbg, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
   FROM ev WHERE cbg IS NOT NULL AND cbg<>'' AND cost IS NOT NULL GROUP BY cbg ORDER BY total_bil_idr DESC LIMIT 15")

## ---- PILLAR 6: GEOGRAPHY ---------------------------------------------------
lg("P6 geo")
A$geo_prov <- pt |> count(prov,wt=w,name="wt_pts") |> left_join(count(pt,prov,name="raw_pts"),by="prov") |>
  left_join(prov_lu,by="prov") |> mutate(prov_name=coalesce(prov_name,"Tidak diketahui"),
  island=coalesce(island,"Tidak diketahui"), pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
## multimorbidity share + PPH rate by province
A$geo_mm <- pt |> filter(!is.na(prov)) |> group_by(prov) |>
  summarise(wt_pts=round(sum(w)), pct_mm=round(100*weighted.mean(multimorbid,w),1),
    pph_per1k=round(1000*weighted.mean(any_pph,w),1), .groups="drop") |>
  left_join(prov_lu,by="prov") |> filter(!is.na(prov_name) & wt_pts>0) |> arrange(desc(pct_mm))
A$geo_island <- A$geo_prov |> filter(island!="Tidak diketahui") |> group_by(island) |>
  summarise(wt_pts=sum(wt_pts),raw_pts=sum(raw_pts),.groups="drop") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$district_mm <- pt |> filter(!is.na(kab)) |> group_by(kab) |>
  summarise(wt_pts=round(sum(w)), raw_pts=n(), pct_mm=round(100*weighted.mean(multimorbid,w),1), .groups="drop") |>
  filter(raw_pts>=20) |> arrange(desc(pct_mm))

## ---- PILLAR 7: EQUITY ------------------------------------------------------
lg("P7 equity")
A$equity_segment <- pt |> group_by(pbi) |>
  summarise(n_pts=n(), wt_pts=round(sum(w)), pct_mm=round(100*weighted.mean(multimorbid,w),1),
    pct_pph=round(100*weighted.mean(any_pph,w),1),
    median_cost=round(median(total_cost,na.rm=TRUE)), .groups="drop")
A$equity_segment_detail <- pt |> group_by(seg_lab) |>
  summarise(n_pts=n(), wt_pts=round(sum(w)), pct_mm=round(100*weighted.mean(multimorbid,w),1),
    pct_pph=round(100*weighted.mean(any_pph,w),1), .groups="drop") |> arrange(desc(wt_pts))
A$equity_island <- pt |> group_by(island) |>
  summarise(n_pts=n(), wt_pts=round(sum(w)), pct_mm=round(100*weighted.mean(multimorbid,w),1),
    pct_pph=round(100*weighted.mean(any_pph,w),1), .groups="drop") |> arrange(desc(wt_pts))
A$equity_age <- pt |> filter(!is.na(age_kat)) |> group_by(age_kat) |>
  summarise(n_pts=n(), wt_pts=round(sum(w)), mean_ncond=round(weighted.mean(ncond,w),2),
    pct_mm=round(100*weighted.mean(multimorbid,w),1),
    pct_pph=round(100*weighted.mean(any_pph,w),1), .groups="drop")
A$equity_sex <- pt |> filter(sex %in% 1:2) |> group_by(sex_lab) |>
  summarise(n_pts=n(), wt_pts=round(sum(w)), mean_ncond=round(weighted.mean(ncond,w),2),
    pct_mm=round(100*weighted.mean(multimorbid,w),1),
    pct_pph=round(100*weighted.mean(any_pph,w),1), .groups="drop")

## ---- TABLE 1 + General Pop denominators ------------------------------------
lg("Table 1 + genm")
ex("DROP TABLE IF EXISTS genm")
ex("CREATE TEMP TABLE genm AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
   \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov,
   (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date))::int age
   FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("ANALYZE genm")
gp_n <- q("SELECT count(*) raw, round(sum(w)) wt FROM genm")
gen <- q("SELECT chr, level, round(100.0*sum(w)/sum(sum(w)) OVER (PARTITION BY chr),1) pct, count(*) n FROM (
    SELECT w,'Jenis Kelamin' chr, CASE sex WHEN 1 THEN 'Laki-laki' WHEN 2 THEN 'Perempuan' END level FROM genm WHERE sex IN (1,2)
    UNION ALL SELECT w,'Kelompok Usia', CASE WHEN age<18 THEN '<18' WHEN age<40 THEN '18-39' WHEN age<60 THEN '40-59' ELSE '>=60' END FROM genm WHERE age BETWEEN 0 AND 110
    UNION ALL SELECT w,'Segmentasi (Membership)', CASE seg WHEN 1 THEN 'Bukan Pekerja' WHEN 2 THEN 'PBI APBN' WHEN 3 THEN 'PBI APBD' WHEN 4 THEN 'PBPU (Mandiri)' WHEN 5 THEN 'PPU' END FROM genm WHERE seg IN (1,2,3,4,5)
    UNION ALL SELECT w,'Kelas Rawat', CASE kelas WHEN 1 THEN 'Kelas I' WHEN 2 THEN 'Kelas II' WHEN 3 THEN 'Kelas III' END FROM genm WHERE kelas IN (1,2,3)
    UNION ALL SELECT w,'Pulau', CASE WHEN prov BETWEEN 11 AND 21 THEN 'Sumatera' WHEN prov BETWEEN 31 AND 36 THEN 'Jawa'
       WHEN prov BETWEEN 51 AND 53 THEN 'Bali-Nusra' WHEN prov BETWEEN 61 AND 65 THEN 'Kalimantan'
       WHEN prov BETWEEN 71 AND 76 THEN 'Sulawesi' WHEN prov>=81 THEN 'Maluku-Papua' END FROM genm WHERE prov IS NOT NULL
  ) z WHERE level IS NOT NULL GROUP BY chr, level")
A$genpop_dist <- gen |> rename(char=chr)
wdist <- function(df,var,lab){ df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing","Tidak diketahui")) |>
    count(level=as.character(.data[[var]]), wt=w, name="n") |> mutate(pct=round(100*n/sum(n),1), char=lab) |> select(char,level,pct) }
col_long <- function(df){ bind_rows(wdist(df,"sex_lab","Jenis Kelamin"), wdist(df,"age_kat","Kelompok Usia"),
    wdist(df,"seg_lab","Segmentasi (Membership)"), wdist(df,"kelas_lab","Kelas Rawat"),
    wdist(df,"island","Pulau"), wdist(df,"mm_cat","Jumlah Kondisi")) }
char_order <- c("Jenis Kelamin","Kelompok Usia","Segmentasi (Membership)","Kelas Rawat","Pulau","Jumlah Kondisi")
o  <- col_long(pt) |> rename(Overall=pct)
mm <- col_long(filter(pt,multimorbid)) |> rename(Multimorbid=pct)
gp <- gen |> transmute(char=chr, level, GeneralPop=pct)
A$table1 <- o |> full_join(mm,by=c("char","level")) |> full_join(gp,by=c("char","level")) |>
  mutate(char=factor(char,levels=char_order)) |> arrange(char, desc(Overall)) |>
  select(char,level,Overall,Multimorbid,GeneralPop)
A$table1_n <- data.frame(kolom=c("Overall (CM)","Multimorbid","GeneralPop"),
  wt=c(round(sum(pt$w)), round(sum(pt$w[pt$multimorbid])), as.numeric(gp_n$wt)),
  raw=c(nrow(pt), sum(pt$multimorbid), as.numeric(gp_n$raw)))

## served-rate per 100k JKN members per province (cardiometabolic & multimorbid)
A$genpop_prov <- q("SELECT prov, count(*) raw, round(sum(w)) wt FROM genm WHERE prov IS NOT NULL GROUP BY prov")
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, cm_wt=wt_pts) |>
  left_join(pt |> filter(multimorbid) |> count(prov, wt=w, name="mm_wt"), by="prov") |>
  left_join(A$genpop_prov |> select(prov, genpop_wt=wt), by="prov") |>
  filter(!is.na(genpop_wt) & genpop_wt>0 & !is.na(prov_name)) |>
  mutate(cm_rate_per100k=round(cm_wt/genpop_wt*1e5,0),
         mm_rate_per100k=round(coalesce(mm_wt,0)/genpop_wt*1e5,0)) |> arrange(desc(cm_rate_per100k))
A$genpop_seg <- q("SELECT seg, count(*) raw, round(sum(w)) wt FROM genm WHERE seg IN (1,2,3,4,5) GROUP BY seg")
seg_lab_map <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
A$ses_gradient <- pt |> filter(seg %in% 1:5) |> count(seg, wt=w, name="cm_wt") |>
  left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)], pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per1000=round(cm_wt/genpop_wt*1000,1)) |> arrange(desc(rate_per1000))

## ---- LATEST-YEAR (2024) snapshot -------------------------------------------
lg("LATEST 2024")
## 2024 prevalent patients per condition + multimorbidity in 2024
A$y2024_cond <- q(sprintf("WITH cy AS (SELECT pid, max(w) w, %s FROM ev WHERE yr=2024 GROUP BY pid)
  SELECT %s FROM cy",
  paste(sprintf("bool_or(c_%1$s) y_%1$s", COND_ORDER), collapse=", "),
  paste(sprintf("round(sum(w) FILTER(WHERE y_%1$s)) wt_%1$s", COND_ORDER), collapse=", ")))
A$y2024 <- list(
  cond = tibble::tibble(key=COND_ORDER, cond=unname(COND_LAB),
    wt_pts=as.numeric(unlist(A$y2024_cond[1, paste0("wt_",COND_ORDER)]))) |> arrange(desc(wt_pts)),
  mm = q(sprintf("WITH cy AS (SELECT pid, max(w) w, (%s) nc FROM (
       SELECT pid, w, %s FROM (SELECT pid, max(w) w, %s FROM ev WHERE yr=2024 GROUP BY pid) t) u GROUP BY pid, nc)
     SELECT count(*) raw_pts, round(sum(w)) wt_pts, count(*) FILTER(WHERE nc>=2) raw_mm,
       round(sum(w) FILTER(WHERE nc>=2)) wt_mm FROM cy",
     paste(sprintf("y_%s::int", COND_ORDER), collapse="+"),
     paste(sprintf("y_%1$s", COND_ORDER), collapse=", "),
     paste(sprintf("bool_or(c_%1$s) y_%1$s", COND_ORDER), collapse=", "))),
  pph = q("SELECT count(*) FILTER(WHERE pph) raw_pph, round(sum(w) FILTER(WHERE pph)) wt_pph,
     round(sum(cost*w) FILTER(WHERE pph)/1e9,2) pph_cost_bil,
     round(sum(cost*w)/1e9,1) total_cost_bil FROM ev WHERE yr=2024")
)
A$y2024$mm$pct_mm <- round(100*A$y2024$mm$wt_mm / A$y2024$mm$wt_pts, 1)

## save patient backbone last (after all derived columns)
A$pt <- pt
saveRDS(A, file.path(OUT,"multimorbidity_aggregates.rds"))
lg("SAVED bundle. DONE.")
dbDisconnect(con)
cat("\n== HEADLINES ==\n")
print(A$cohort_flow); print(A$cond_ever); print(A$mm_dist)
cat("entry distribution:\n"); print(A$entry_dist)
cat("entry -> outcome (PPH):\n"); print(A$entry_outcome)
cat("cost total (miliar):", A$cost_total_bil, " PPH cost (miliar):", A$pph_cost_total_bil, "\n")
print(A$pareto); print(A$y2024$mm)
cat("DONE\n")
