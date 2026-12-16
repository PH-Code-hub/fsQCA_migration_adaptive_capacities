
# =============================================================================
# 0.1 Libraries
# =============================================================================
rm(list = ls())
library(dplyr)
library(readxl)
library(writexl)
library(QCA)

# =============================================================================
# 0.2 Paths and risk-data diagnostics
# =============================================================================
# Run from the repository root, or set MIGRATION_PROJECT_ROOT.
# Optional directory overrides should be absolute paths.
ROOT <- normalizePath(Sys.getenv("MIGRATION_PROJECT_ROOT", unset = getwd()), mustWork = TRUE)
INPUT_DIR <- Sys.getenv("MIGRATION_INPUT_DIR", unset = file.path(ROOT, "data"))
OUTPUT_DIR <- Sys.getenv("MIGRATION_OUTPUT_DIR", unset = file.path(ROOT, "outputs"))
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
input_file <- file.path(INPUT_DIR, "fsqca_input.xlsx")
calibrated_file <- file.path(OUTPUT_DIR, "calibrated_data.xlsx")
risk <- read_excel(file.path(INPUT_DIR, "risk_summary.xlsx"))
# Use the original raw climate risk series for the descriptive diagnostic.
# The column name is configurable so existing private workbooks need not change.
risk_raw_column <- Sys.getenv("MIGRATION_RISK_RAW_COLUMN", unset = "risk_raw")
if (!risk_raw_column %in% names(risk)) {
  stop("Set MIGRATION_RISK_RAW_COLUMN to the original raw risk column in risk_summary.xlsx.", call. = FALSE)
}

quantile(risk[[risk_raw_column]], probs=c(.05,.10,.25,.30,.40,.50,.75,.90,.95,.99), na.rm=TRUE)

risk_thresholds <- c(0.0006003275, 0.0014435392, 0.0049015309)
if (!interactive()) pdf(file.path(OUTPUT_DIR, "risk_distribution.pdf"))
hist(risk[[risk_raw_column]], breaks=100, main="Distribution of Climate Risk", xlab="Climate risk", col="steelblue")
abline(v=risk_thresholds, col="red", lty=2, lwd=2)
if (!interactive()) dev.off()
# =============================================================================
# Step 1: Defining conditions and outcomes
# =============================================================================
cat("\n****************** fsQCA ******************\n")
raw <- read_excel(input_file, sheet = "Processed_data")

# Recover origin attractiveness when using an older input file that contains
# destination attractiveness but not the newly added origin column.
if (!"origin_attractiveness" %in% names(raw) &&
    all(c("orig_area","dest_area","destination_attractiveness") %in% names(raw))) {
  attractiveness_lookup <- raw %>%
    select(dest_area,destination_attractiveness) %>%
    distinct(dest_area,.keep_all=TRUE) %>%
    rename(orig_area=dest_area,origin_attractiveness=destination_attractiveness)
  raw <- raw %>% left_join(attractiveness_lookup,by="orig_area")
}

risk_thresholds <- c(0.0006003275, 0.0014435392, 0.0049015309) # Full exclusion, crossover, full inclusion

n_cut <- 70
incl_cut <- 0.85
pri_cut <- 0.65

# The baseline uses all seven conditions; Step 7 expects this full set.

# Manuscript terminology (acronym -> stable internal identifier):
# LC: Latent capacity -> CAPITALS
# TH: Climate threat -> THREAT
# RA: Risk appraisal -> THREAT_APPRAISAL
# CA: Coping appraisal -> COPING_CAPACITY
# OSO: Origin socioeconomic opportunity -> ORIGIN_OPPORTUNITY
# DSO: Destination socioeconomic opportunity -> DESTINATION_OPPORTUNITY
# PROX: Geographical proximity -> PROXIMITY
# Internal identifiers and exported column names are retained for reproducibility.
conditions <- c("CAPITALS","THREAT","THREAT_APPRAISAL","COPING_CAPACITY",
                "ORIGIN_OPPORTUNITY","DESTINATION_OPPORTUNITY","PROXIMITY")

condition_sources <- c(CAPITALS="capitals", THREAT="risk_origin_move_year",
                       THREAT_APPRAISAL="det_threat_appraisal", COPING_CAPACITY="det_coping_appraisal",
                       ORIGIN_OPPORTUNITY="origin_attractiveness", DESTINATION_OPPORTUNITY="destination_attractiveness",
                       PROXIMITY="distance_km")

fuzzy_conditions <- intersect(conditions, c("CAPITALS","THREAT","THREAT_APPRAISAL","COPING_CAPACITY",
                                            "ORIGIN_OPPORTUNITY","DESTINATION_OPPORTUNITY","PROXIMITY"))
selected_vars <- unique(unname(condition_sources[conditions]))

# Directional expectations automatically follow selected conditions
# Directional expectations: 1 = presence, 0 = absence, "-" = unspecified
dir_high <- c(CAPITALS="0", THREAT="1", THREAT_APPRAISAL="1", COPING_CAPACITY="0",
              ORIGIN_OPPORTUNITY="-", DESTINATION_OPPORTUNITY="-", PROXIMITY="-")
dir_low  <- c(CAPITALS="1", THREAT="0", THREAT_APPRAISAL="0", COPING_CAPACITY="1",
              ORIGIN_OPPORTUNITY="-", DESTINATION_OPPORTUNITY="-", PROXIMITY="-")

dir_high <- unname(dir_high[conditions])
dir_low  <- unname(dir_low[conditions])



calibrate_fuzzy <- function(x,quantiles=c(.10,.50,.90)) QCA::calibrate(x,type="fuzzy",thresholds=quantile(x,quantiles,na.rm=TRUE))

# =============================================================================
# 1.1 Analytical sample: complete cases
# =============================================================================
dat <- raw %>% filter(complete.cases(across(all_of(c("risk_destination_move_year",selected_vars)))))
cat("Total moves:",nrow(raw),"\n")
cat("Complete cases:",nrow(dat),"\n")
cat("Retained:",round(100*nrow(dat)/nrow(raw),2),"%\n")

# =============================================================================
# Step 2: Calibration
# =============================================================================
if ("CAPITALS" %in% conditions) dat$CAPITALS <- calibrate_fuzzy(dat$capitals)
if ("THREAT" %in% conditions) dat$THREAT <- calibrate(dat$risk_origin_move_year,type="fuzzy",thresholds=risk_thresholds)
if ("THREAT_APPRAISAL" %in% conditions) dat$THREAT_APPRAISAL <- calibrate_fuzzy(dat$det_threat_appraisal)
if ("COPING_CAPACITY" %in% conditions) dat$COPING_CAPACITY <- calibrate_fuzzy(dat$det_coping_appraisal)
if ("ORIGIN_OPPORTUNITY" %in% conditions) dat$ORIGIN_OPPORTUNITY <- calibrate_fuzzy(dat$origin_attractiveness)
if ("DESTINATION_OPPORTUNITY" %in% conditions) dat$DESTINATION_OPPORTUNITY <- calibrate_fuzzy(dat$destination_attractiveness)
if ("PROXIMITY" %in% conditions) dat$PROXIMITY <- 1 - calibrate_fuzzy(dat$distance_km)

dat$HIGH_DEST_RISK <- calibrate(dat$risk_destination_move_year,type="fuzzy",thresholds=risk_thresholds)
dat$LOW_DEST_RISK <- 1 - dat$HIGH_DEST_RISK

cat("\nRisk calibration thresholds:",paste(risk_thresholds,collapse=", "),"\n")

# =============================================================================
# 2.1 Set memberships and crossover adjustment
# =============================================================================
qca_dat <- as.data.frame(dat[,c("person_id","year_move","HIGH_DEST_RISK","LOW_DEST_RISK",conditions)])

cat("\n--- Cases at crossover (0.5) before adjustment ---\n")
for (x in fuzzy_conditions) {
  n_half <- sum(qca_dat[[x]] == 0.5,na.rm=TRUE)
  pct_half <- mean(qca_dat[[x]] == 0.5,na.rm=TRUE)*100
  cat(x,": ",n_half," cases (",round(pct_half,2),"%)\n",sep="")
}

qca_dat[,fuzzy_conditions] <- lapply(qca_dat[,fuzzy_conditions,drop=FALSE],function(x) {x[x == 0.5] <- 0.500001; x})

cat("\n--- Remaining cases at 0.5 ---\n")
print(sapply(qca_dat[,fuzzy_conditions,drop=FALSE],function(x) sum(x == 0.5,na.rm=TRUE)))
cat("Outcome cases at 0.5:",sum(qca_dat$HIGH_DEST_RISK == 0.5,na.rm=TRUE),"\n")

writexl::write_xlsx(qca_dat,calibrated_file)

# =============================================================================
# Step 3: Diagnostic assessment of condition overlap
# =============================================================================
cor_mat <- cor(qca_dat[,conditions,drop=FALSE],use="pairwise.complete.obs",method="spearman")

cor_rank <- as.data.frame(as.table(cor_mat)) %>%
  rename(Condition_1=Var1,Condition_2=Var2,Correlation=Freq) %>%
  filter(as.character(Condition_1)<as.character(Condition_2)) %>%
  mutate(Abs_Correlation=abs(Correlation)) %>%
  arrange(desc(Abs_Correlation)) %>%
  mutate(Rank=row_number())

print(cor_rank %>% select(Rank,Condition_1,Condition_2,Correlation),row.names=FALSE)

# =============================================================================
# Step 4: Necessity analysis
# =============================================================================
necessity_metrics <- function(x,y) {
  inter <- pmin(x,y)
  data.frame(consistency=sum(inter,na.rm=TRUE)/sum(y,na.rm=TRUE),coverage=sum(inter,na.rm=TRUE)/sum(x,na.rm=TRUE))
}

nec_presence <- do.call(rbind,lapply(conditions,function(x) {
  out <- necessity_metrics(qca_dat[[x]],qca_dat$HIGH_DEST_RISK)
  rownames(out) <- x
  out
}))

nec_absence <- do.call(rbind,lapply(conditions,function(x) {
  out <- necessity_metrics(1-qca_dat[[x]],qca_dat$HIGH_DEST_RISK)
  rownames(out) <- paste0("~",x)
  out
}))

cat("\n--- Presence ---\n")
print(nec_presence)
cat("\n--- Absence ---\n")
print(nec_absence)

nec_low_presence <- do.call(rbind,lapply(conditions,function(x) {
  out <- necessity_metrics(qca_dat[[x]],qca_dat$LOW_DEST_RISK)
  rownames(out) <- x
  out
}))

nec_low_absence <- do.call(rbind,lapply(conditions,function(x) {
  out <- necessity_metrics(1-qca_dat[[x]],qca_dat$LOW_DEST_RISK)
  rownames(out) <- paste0("~",x)
  out
}))

cat("\n--- Low destination risk: presence ---\n")
print(nec_low_presence)
cat("\n--- Low destination risk: absence ---\n")
print(nec_low_absence)

safe_minimize <- function(tt,...) {
  tryCatch(minimize(tt,...),error=function(e) {
    cat("\nNo sufficient solution identified:\n",conditionMessage(e),"\n")
    NULL
  })
}
safe_print <- function(x) tryCatch(print(x), error=function(e) cat("[Solution is too complex for default printing; inspect the truth table/output object.]\n"))

# =============================================================================
# Step 5: Truth table construction and minimization
# 5.1 High destination climate risk
# =============================================================================
tt_main <- truthTable(qca_dat,outcome="HIGH_DEST_RISK",conditions=conditions,n.cut=n_cut,incl.cut=incl_cut,pri.cut=pri_cut)
print(tt_main)

sol_main_con <- safe_minimize(tt_main,details=TRUE)
cat("\n--- Conservative Solution ---\n")
safe_print(sol_main_con)

sol_main_par <- safe_minimize(tt_main,include="?",details=TRUE)
cat("\n--- Parsimonious Solution ---\n")
safe_print(sol_main_par)

sol_main_int <- safe_minimize(tt_main,include="?",dir.exp=dir_high,details=TRUE)
cat("\n--- Intermediate Solution ---\n")
safe_print(sol_main_int)

# =============================================================================
# 5.2 Low destination climate risk
# =============================================================================
tt_no_reduction <- truthTable(qca_dat,outcome="LOW_DEST_RISK",conditions=conditions,n.cut=n_cut,incl.cut=incl_cut,pri.cut=pri_cut)
print(tt_no_reduction)

sol_no_reduction_con <- safe_minimize(tt_no_reduction,details=TRUE)
cat("\n--- Conservative Solution ---\n")
safe_print(sol_no_reduction_con)

sol_no_reduction_par <- safe_minimize(tt_no_reduction,include="?",details=TRUE)
cat("\n--- Parsimonious Solution ---\n")
safe_print(sol_no_reduction_par)

sol_no_reduction_int <- safe_minimize(tt_no_reduction,include="?",dir.exp=dir_low,details=TRUE)
cat("\n--- Intermediate Solution ---\n")
safe_print(sol_no_reduction_int)


# =============================================================================
# Step 6: Evaluating and interpreting configurations
# =============================================================================
# The solution objects printed in Step 5 contain consistency, PRI and coverage.
# The supplementary case-level interpretation is implemented in post_result_analysis_final.R.
# Persist the selected intermediate expressions so post-analysis always uses
# the exact expressions printed by this run rather than a manually copied table.
solution_paths <- function(x, outcome) {
  if (is.null(x)) return(character())
  z <- capture.output(print(x)); i <- grep("^M1:", z)[1]; j <- grep(paste0("-> ", outcome), z)[1]
  if (is.na(i) || is.na(j) || j < i) return(if(!is.null(x$solution)) x$solution[[1]] else character())
  e <- paste(z[i:j], collapse=" "); e <- sub("^M1:\\s*", "", e); e <- sub("\\s+->.*$", "", e)
  e <- gsub("\\s+", " ", e); strsplit(e, " \\+ ")[[1]]
}
saveRDS(list(high=solution_paths(sol_main_int,"HIGH_DEST_RISK"), low=solution_paths(sol_no_reduction_int,"LOW_DEST_RISK"),
             conditions=conditions, risk_thresholds=risk_thresholds, n_cut=n_cut,
             incl_cut=incl_cut, pri_cut=pri_cut, fuzzy_conditions=fuzzy_conditions),
        file.path(OUTPUT_DIR, "fsqca_solution_spec.rds"))


# =============================================================================
# Step 7: Sensitivity analysis
# =============================================================================

sens_file <- file.path(OUTPUT_DIR,"sensitivity_analysis.xlsx")
stopifnot(nrow(dat)==nrow(qca_dat),
          identical(as.character(dat$person_id),as.character(qca_dat$person_id)),
          identical(as.character(dat$year_move),as.character(qca_dat$year_move)),
          all(c("CAPITALS","THREAT","THREAT_APPRAISAL","COPING_CAPACITY",
                "ORIGIN_OPPORTUNITY","DESTINATION_OPPORTUNITY","PROXIMITY") %in% conditions))
risk_dest <- dat$risk_destination_move_year
sensitivity_table <- data.frame()

# Extract intermediate solutions and their fit statistics; preserve the original export schema.
# No calibration, truth table or minimization is performed inside this function.
add_result <- function(tab,sol,change_name,model_name,q,n,inc,pri) {
  row <- data.frame(Change=change_name,Model=model_name,
                    N=if (inherits(q,"error")) NA_integer_ else nrow(q),
                    n.cut=n,incl.cut=inc,pri.cut=pri,
                    Solution=NA_character_,Configuration=NA_character_,
                    incl=NA_character_,PRI=NA_character_,covS=NA_character_,covU=NA_character_,
                    Solution_incl=NA_real_,Solution_PRI=NA_real_,Solution_covS=NA_real_,
                    Status="OK",stringsAsFactors=FALSE)
  if (inherits(sol,"error") || is.null(sol) || length(sol$i.sol)==0L) {
    row$Status <- if (inherits(sol,"error")) conditionMessage(sol) else "No intermediate solution"
    return(rbind(tab,row))
  }
  before <- nrow(tab)
  for (i in seq_along(sol$i.sol)) {
    ic <- sol$i.sol[[i]]$IC
    id <- names(sol$i.sol)[i]
    if (length(id)==0L || is.na(id) || !nzchar(id)) id <- paste0("M",i)
    models <- if (length(ic$individual)) ic$individual else list(ic)
    for (j in seq_along(models)) {
      fit <- models[[j]]
      if (is.null(fit$incl.cov) || NROW(fit$incl.cov)==0L) next
      z <- as.data.frame(fit$incl.cov)
      row$Solution <- paste0(id,if (length(models)>1L) paste0(":M",j) else "")
      row$Configuration <- paste(rownames(z),collapse=" | ")
      row$incl <- if ("inclS" %in% names(z)) paste(round(z$inclS,3),collapse=" | ") else NA_character_
      row$PRI <- if ("PRI" %in% names(z)) paste(round(z$PRI,3),collapse=" | ") else NA_character_
      row$covS <- if ("covS" %in% names(z)) paste(round(z$covS,3),collapse=" | ") else NA_character_
      row$covU <- if ("covU" %in% names(z)) paste(round(z$covU,3),collapse=" | ") else NA_character_
      m <- as.data.frame(fit$sol.incl.cov)
      row$Solution_incl <- if (NROW(m)>0L && "inclS" %in% names(m)) m$inclS[1] else NA_real_
      row$Solution_PRI <- if (NROW(m)>0L && "PRI" %in% names(m)) m$PRI[1] else NA_real_
      row$Solution_covS <- if (NROW(m)>0L && "covS" %in% names(m)) m$covS[1] else NA_real_
      tab <- rbind(tab,row)
    }
  }
  if (nrow(tab)==before) {
    row$Status <- "Intermediate solution fit unavailable"
    tab <- rbind(tab,row)
  }
  tab
}

# =============================================================================
# S0. Baseline (for comparison)
# =============================================================================

change_s <- "Baseline"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)


# =============================================================================
# 7.1 Alternative outcome calibration
# =============================================================================

# =============================================================================
# S1. Risk calibration: 5/50/95 percentiles
# =============================================================================

# In the supplied analysis, S1 and S2 recalibrate the destination outcome only;
# origin climate threat remains calibrated at its baseline anchors.
change_s <- "Outcome calibration: 5/50/95"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_thresholds <- quantile(risk_dest,c(.05,.50,.95),na.rm=TRUE,names=FALSE)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$HIGH_DEST_RISK <- calibrate(risk_dest,type="fuzzy",thresholds=s_thresholds)
  qca_s$LOW_DEST_RISK <- 1-qca_s$HIGH_DEST_RISK
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S2. Risk calibration: 1/50/99 percentiles
# =============================================================================

change_s <- "Outcome calibration: 1/50/99"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_thresholds <- quantile(risk_dest,c(.01,.50,.99),na.rm=TRUE,names=FALSE)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$HIGH_DEST_RISK <- calibrate(risk_dest,type="fuzzy",thresholds=s_thresholds)
  qca_s$LOW_DEST_RISK <- 1-qca_s$HIGH_DEST_RISK
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)


# =============================================================================
# 7.2 Alternative condition calibration
# =============================================================================

# =============================================================================
# S3. Latent capacity calibration: 5/50/95 percentiles
# =============================================================================

# Climate threat retains its original fixed risk anchors. Change one condition only.
change_s <- "CAPITALS calibration: 5/50/95"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_raw <- dat$capitals
  s_thresholds <- quantile(s_raw,c(.05,.50,.95),na.rm=TRUE,names=FALSE)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$CAPITALS <- calibrate(s_raw,type="fuzzy",thresholds=s_thresholds)
  qca_s$CAPITALS[!is.na(qca_s$CAPITALS) & qca_s$CAPITALS==.5] <- .500001
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S4. Latent capacity calibration: 1/50/99 percentiles
# =============================================================================

change_s <- "CAPITALS calibration: 1/50/99"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_raw <- dat$capitals
  s_thresholds <- quantile(s_raw,c(.01,.50,.99),na.rm=TRUE,names=FALSE)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$CAPITALS <- calibrate(s_raw,type="fuzzy",thresholds=s_thresholds)
  qca_s$CAPITALS[!is.na(qca_s$CAPITALS) & qca_s$CAPITALS==.5] <- .500001
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S5. Risk appraisal calibration: 5/50/95 percentiles
# =============================================================================

change_s <- "THREAT_APPRAISAL calibration: 5/50/95"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_raw <- dat$det_threat_appraisal
  s_thresholds <- quantile(s_raw,c(.05,.50,.95),na.rm=TRUE,names=FALSE)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$THREAT_APPRAISAL <- calibrate(s_raw,type="fuzzy",thresholds=s_thresholds)
  qca_s$THREAT_APPRAISAL[!is.na(qca_s$THREAT_APPRAISAL) & qca_s$THREAT_APPRAISAL==.5] <- .500001
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S6. Risk appraisal calibration: 1/50/99 percentiles
# =============================================================================

change_s <- "THREAT_APPRAISAL calibration: 1/50/99"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_raw <- dat$det_threat_appraisal
  s_thresholds <- quantile(s_raw,c(.01,.50,.99),na.rm=TRUE,names=FALSE)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$THREAT_APPRAISAL <- calibrate(s_raw,type="fuzzy",thresholds=s_thresholds)
  qca_s$THREAT_APPRAISAL[!is.na(qca_s$THREAT_APPRAISAL) & qca_s$THREAT_APPRAISAL==.5] <- .500001
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S7. Coping appraisal calibration: 5/50/95 percentiles
# =============================================================================

change_s <- "COPING_CAPACITY calibration: 5/50/95"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_raw <- dat$det_coping_appraisal
  s_thresholds <- quantile(s_raw,c(.05,.50,.95),na.rm=TRUE,names=FALSE)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$COPING_CAPACITY <- calibrate(s_raw,type="fuzzy",thresholds=s_thresholds)
  qca_s$COPING_CAPACITY[!is.na(qca_s$COPING_CAPACITY) & qca_s$COPING_CAPACITY==.5] <- .500001
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S8. Coping appraisal calibration: 1/50/99 percentiles
# =============================================================================

change_s <- "COPING_CAPACITY calibration: 1/50/99"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_raw <- dat$det_coping_appraisal
  s_thresholds <- quantile(s_raw,c(.01,.50,.99),na.rm=TRUE,names=FALSE)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$COPING_CAPACITY <- calibrate(s_raw,type="fuzzy",thresholds=s_thresholds)
  qca_s$COPING_CAPACITY[!is.na(qca_s$COPING_CAPACITY) & qca_s$COPING_CAPACITY==.5] <- .500001
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S9. Origin socioeconomic opportunity calibration: 5/50/95 percentiles
# =============================================================================

change_s <- "ORIGIN_OPPORTUNITY calibration: 5/50/95"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_raw <- dat$origin_attractiveness
  s_thresholds <- quantile(s_raw,c(.05,.50,.95),na.rm=TRUE,names=FALSE)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$ORIGIN_OPPORTUNITY <- calibrate(s_raw,type="fuzzy",thresholds=s_thresholds)
  qca_s$ORIGIN_OPPORTUNITY[!is.na(qca_s$ORIGIN_OPPORTUNITY) & qca_s$ORIGIN_OPPORTUNITY==.5] <- .500001
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S10. Origin socioeconomic opportunity calibration: 1/50/99 percentiles
# =============================================================================

change_s <- "ORIGIN_OPPORTUNITY calibration: 1/50/99"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_raw <- dat$origin_attractiveness
  s_thresholds <- quantile(s_raw,c(.01,.50,.99),na.rm=TRUE,names=FALSE)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$ORIGIN_OPPORTUNITY <- calibrate(s_raw,type="fuzzy",thresholds=s_thresholds)
  qca_s$ORIGIN_OPPORTUNITY[!is.na(qca_s$ORIGIN_OPPORTUNITY) & qca_s$ORIGIN_OPPORTUNITY==.5] <- .500001
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S11. Destination socioeconomic opportunity calibration: 5/50/95 percentiles
# =============================================================================

change_s <- "DESTINATION_OPPORTUNITY calibration: 5/50/95"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_raw <- dat$destination_attractiveness
  s_thresholds <- quantile(s_raw,c(.05,.50,.95),na.rm=TRUE,names=FALSE)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$DESTINATION_OPPORTUNITY <- calibrate(s_raw,type="fuzzy",thresholds=s_thresholds)
  qca_s$DESTINATION_OPPORTUNITY[!is.na(qca_s$DESTINATION_OPPORTUNITY) & qca_s$DESTINATION_OPPORTUNITY==.5] <- .500001
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S12. Destination socioeconomic opportunity calibration: 1/50/99 percentiles
# =============================================================================

change_s <- "DESTINATION_OPPORTUNITY calibration: 1/50/99"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_raw <- dat$destination_attractiveness
  s_thresholds <- quantile(s_raw,c(.01,.50,.99),na.rm=TRUE,names=FALSE)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$DESTINATION_OPPORTUNITY <- calibrate(s_raw,type="fuzzy",thresholds=s_thresholds)
  qca_s$DESTINATION_OPPORTUNITY[!is.na(qca_s$DESTINATION_OPPORTUNITY) & qca_s$DESTINATION_OPPORTUNITY==.5] <- .500001
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S13. Geographical proximity calibration: 5/50/95 percentiles
# =============================================================================

change_s <- "PROXIMITY calibration: 5/50/95"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_raw <- dat$distance_km
  s_thresholds <- quantile(s_raw,c(.05,.50,.95),na.rm=TRUE,names=FALSE)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$PROXIMITY <- 1-calibrate(s_raw,type="fuzzy",thresholds=s_thresholds)
  qca_s$PROXIMITY[!is.na(qca_s$PROXIMITY) & qca_s$PROXIMITY==.5] <- .500001
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S14. Geographical proximity calibration: 1/50/99 percentiles
# =============================================================================

change_s <- "PROXIMITY calibration: 1/50/99"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_raw <- dat$distance_km
  s_thresholds <- quantile(s_raw,c(.01,.50,.99),na.rm=TRUE,names=FALSE)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$PROXIMITY <- 1-calibrate(s_raw,type="fuzzy",thresholds=s_thresholds)
  qca_s$PROXIMITY[!is.na(qca_s$PROXIMITY) & qca_s$PROXIMITY==.5] <- .500001
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)


# =============================================================================
# 7.3 Alternative frequency thresholds
# =============================================================================

# =============================================================================
# S15. Frequency threshold: n.cut = 100
# =============================================================================

change_s <- "Frequency threshold: 100"
qca_s <- qca_dat
conds_s <- conditions
n_s <- 100; incl_s <- incl_cut; pri_s <- pri_cut

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S16. Frequency threshold: n.cut = 50
# =============================================================================

change_s <- "Frequency threshold: 50"
qca_s <- qca_dat
conds_s <- conditions
n_s <- 50; incl_s <- incl_cut; pri_s <- pri_cut

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S17. Frequency threshold: n.cut = 35
# =============================================================================

change_s <- "Frequency threshold: 35"
qca_s <- qca_dat
conds_s <- conditions
n_s <- 35; incl_s <- incl_cut; pri_s <- pri_cut

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)


# =============================================================================
# 7.4 Alternative consistency and PRI thresholds
# =============================================================================

# =============================================================================
# S18. Consistency threshold: incl.cut = 0.80
# =============================================================================

change_s <- "Consistency threshold: 0.80"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- .80; pri_s <- pri_cut

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S19. Consistency threshold: incl.cut = 0.90
# =============================================================================

change_s <- "Consistency threshold: 0.90"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- .90; pri_s <- pri_cut

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S20. PRI threshold: pri.cut = 0.60
# =============================================================================

change_s <- "PRI threshold: 0.60"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- .60

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S21. PRI threshold: pri.cut = 0.70
# =============================================================================

change_s <- "PRI threshold: 0.70"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- .70

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)


# =============================================================================
# 7.5 Replacement of conditions with dimensions
# =============================================================================

# =============================================================================
# S22. Latent capacity without physical capital
# =============================================================================

change_s <- "Capitals without physical capital"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_raw <- rowMeans(dat[,c("financial_capital","human_capital","social_capital")])
  s_thresholds <- quantile(s_raw,c(.10,.50,.90),na.rm=TRUE,names=FALSE)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$CAPITALS <- calibrate(s_raw,type="fuzzy",thresholds=s_thresholds)
  qca_s$CAPITALS[!is.na(qca_s$CAPITALS) & qca_s$CAPITALS==.5] <- .500001
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S23. Risk appraisal without disaster experience
# =============================================================================

change_s <- "Threat appraisal without disaster experience"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_raw <- dat$dim_risk_perception
  s_thresholds <- quantile(s_raw,c(.10,.50,.90),na.rm=TRUE,names=FALSE)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$THREAT_APPRAISAL <- calibrate(s_raw,type="fuzzy",thresholds=s_thresholds)
  qca_s$THREAT_APPRAISAL[!is.na(qca_s$THREAT_APPRAISAL) & qca_s$THREAT_APPRAISAL==.5] <- .500001
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S24. Risk appraisal without risk perception
# =============================================================================

# Previous disaster experience is binary, so keep crisp 0/1 membership.
change_s <- "Threat appraisal without risk perception"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  qca_s$THREAT_APPRAISAL <- dat$ind_disaster_experience_origin_residence
  if (any(!is.na(qca_s$THREAT_APPRAISAL) & !qca_s$THREAT_APPRAISAL %in% c(0,1)))
    stop("Expected binary disaster experience (0/1)")
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S25. Origin and destination socioeconomic opportunity without housing affordability
# =============================================================================

# Both opportunity conditions change in this specification only.
change_s <- "Origin and destination opportunities without housing affordability"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  abs_file_s <- file.path(INPUT_DIR,"Regional_Statistics_ABS,ABS_REGIONAL_LGA_2021.csv")
  if (!file.exists(abs_file_s)) {
    hits <- list.files(INPUT_DIR,
                       pattern="ABS_REGIONAL_LGA_2021\\.csv$",recursive=TRUE,full.names=TRUE)
    if (length(hits)!=1L) stop("Set abs_file_s to the original ABS_REGIONAL_LGA_2021.csv")
    abs_file_s <- hits[1]
  }
  a <- readr::read_csv(abs_file_s,show_col_types=FALSE) %>%
    filter(REGIONTYPE=="LGA2021",TIME_PERIOD==2021,MEASURE %in% c("EQUIV_2","RENT_4","LF_4")) %>%
    transmute(lga_code=as.integer(LGA_2021),measure=MEASURE,value=as.numeric(OBS_VALUE)) %>%
    tidyr::pivot_wider(names_from=measure,values_from=value) %>%
    mutate(aff=as.numeric(scale(EQUIV_2/ifelse(RENT_4>0,RENT_4,NA_real_))),
           job=as.numeric(scale(ifelse(LF_4>0,1/LF_4,NA_real_))))
  oi <- match(as.integer(dat$orig_area),a$lga_code)
  di <- match(as.integer(dat$dest_area),a$lga_code)
  af <- c(a$aff[oi],a$aff[di]); job <- c(a$job[oi],a$job[di])
  original <- c(dat$origin_attractiveness,dat$destination_attractiveness)
  if (any(!is.finite(c(af,job,original)))) stop("Missing original ABS opportunity components")
  if (max(abs(original-(af+job)/2))<1e-7) {
    reduced <- job
  } else {
    # Assumes the documented three-component index: affordability, jobs, remoteness.
    # Verify this formula against the upstream data preparation script if scores differ.
    reduced <- (3*original-af)/2
    cat("Opportunity replacement: retaining jobs and remoteness (three-component upstream specification)\n")
  }
  origin_s <- head(reduced,nrow(dat)); destination_s <- tail(reduced,nrow(dat))
  origin_thresholds <- quantile(origin_s,c(.10,.50,.90),na.rm=TRUE,names=FALSE)
  destination_thresholds <- quantile(destination_s,c(.10,.50,.90),na.rm=TRUE,names=FALSE)
  if (any(!is.finite(c(origin_thresholds,destination_thresholds))) ||
      any(diff(origin_thresholds)<=0) || any(diff(destination_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$ORIGIN_OPPORTUNITY <- calibrate(origin_s,type="fuzzy",thresholds=origin_thresholds)
  qca_s$DESTINATION_OPPORTUNITY <- calibrate(destination_s,type="fuzzy",thresholds=destination_thresholds)
  qca_s$ORIGIN_OPPORTUNITY[!is.na(qca_s$ORIGIN_OPPORTUNITY) & qca_s$ORIGIN_OPPORTUNITY==.5] <- .500001
  qca_s$DESTINATION_OPPORTUNITY[!is.na(qca_s$DESTINATION_OPPORTUNITY) & qca_s$DESTINATION_OPPORTUNITY==.5] <- .500001
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)


# =============================================================================
# 7.6 Removal of conditions
# =============================================================================

# =============================================================================
# S26. Exclusion of climate threat
# =============================================================================

change_s <- "Remove THREAT"
qca_s <- qca_dat
conds_s <- setdiff(conditions,"THREAT")
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S27. Exclusion of geographical proximity
# =============================================================================

change_s <- "Remove PROXIMITY"
qca_s <- qca_dat
conds_s <- setdiff(conditions,"PROXIMITY")
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S28. Exclusion of origin socioeconomic opportunity
# =============================================================================

change_s <- "Remove ORIGIN_OPPORTUNITY"
qca_s <- qca_dat
conds_s <- setdiff(conditions,"ORIGIN_OPPORTUNITY")
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S29. Exclusion of destination socioeconomic opportunity
# =============================================================================

change_s <- "Remove DESTINATION_OPPORTUNITY"
qca_s <- qca_dat
conds_s <- setdiff(conditions,"DESTINATION_OPPORTUNITY")
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)


# =============================================================================
# 7.7 Outcome transformations
# =============================================================================

# =============================================================================
# S30. Logarithmic transformation of outcome
# =============================================================================

# Transform the original anchors as well as the raw destination risk.
change_s <- "Log transformation"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  offset <- if (any(risk_dest==0)) min(risk_dest[risk_dest>0])/2 else 0
  s_thresholds <- log(risk_thresholds+offset)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$HIGH_DEST_RISK <- calibrate(log(risk_dest+offset),type="fuzzy",thresholds=s_thresholds)
  qca_s$LOW_DEST_RISK <- 1-qca_s$HIGH_DEST_RISK
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S31. Square root transformation of outcome
# =============================================================================

change_s <- "Square-root transformation"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_thresholds <- sqrt(risk_thresholds)
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$HIGH_DEST_RISK <- calibrate(sqrt(risk_dest),type="fuzzy",thresholds=s_thresholds)
  qca_s$LOW_DEST_RISK <- 1-qca_s$HIGH_DEST_RISK
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# S32. Squared transformation of outcome
# =============================================================================

change_s <- "Squared transformation"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  s_thresholds <- risk_thresholds^2
  if (any(!is.finite(s_thresholds)) || any(diff(s_thresholds)<=0)) stop("Invalid/tied calibration anchors")
  qca_s$HIGH_DEST_RISK <- calibrate(risk_dest^2,type="fuzzy",thresholds=s_thresholds)
  qca_s$LOW_DEST_RISK <- 1-qca_s$HIGH_DEST_RISK
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)


# =============================================================================
# 7.8 Exclusion of extreme cases
# =============================================================================

# =============================================================================
# S33. Exclusion of extreme cases (bottom and top 1% of destination risk)
# =============================================================================

# Keep original calibration and thresholds. Ties at percentile boundaries are retained.
change_s <- "Exclude bottom/top 1% destination risk"
qca_s <- qca_dat
conds_s <- conditions
n_s <- n_cut; incl_s <- incl_cut; pri_s <- pri_cut

qca_s <- tryCatch({
  lim <- quantile(risk_dest,c(.01,.99),na.rm=TRUE,names=FALSE)
  qca_s <- qca_s[risk_dest>=lim[1] & risk_dest<=lim[2],,drop=FALSE]
  qca_s[complete.cases(qca_s[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conds_s),drop=FALSE]),,drop=FALSE]
},error=identity)

# HIGH_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="HIGH_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_high[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"HIGH_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# LOW_DEST_RISK
sol_s <- tryCatch({
  if (inherits(qca_s,"error")) stop(qca_s)
  tt_s <- truthTable(qca_s,outcome="LOW_DEST_RISK",conditions=conds_s,n.cut=n_s,incl.cut=incl_s,pri.cut=pri_s)
  minimize(tt_s,include="?",dir.exp=dir_low[match(conds_s,conditions)],details=TRUE)
},error=identity)
sensitivity_table <- add_result(sensitivity_table,sol_s,change_s,"LOW_DEST_RISK",qca_s,n_s,incl_s,pri_s)

# =============================================================================
# 7.9 Export sensitivity results
# =============================================================================
writexl::write_xlsx(sensitivity_table,sens_file)
cat("\nSensitivity analyses:",length(unique(sensitivity_table$Change)),"specifications;",
    nrow(sensitivity_table),"result rows\nSaved to:",sens_file,"\n")
if (interactive()) View(sensitivity_table)

# Record the actual runtime environment (private output, not an analytical input).
writeLines(capture.output(sessionInfo()), file.path(OUTPUT_DIR, "sessionInfo_fsqca.txt"))
