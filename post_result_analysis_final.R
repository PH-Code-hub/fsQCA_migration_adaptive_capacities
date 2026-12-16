
# =============================================================================
# Step 6: Evaluating and interpreting configurations (supplementary analysis)
# =============================================================================
# Companion to fsQCA_final_code.R. Run that script first.
rm(list = ls())
library(haven); library(dplyr); library(readxl); library(tidyr); library(writexl); library(QCA)

# Run from the repository root, or set MIGRATION_PROJECT_ROOT.
# Optional directory overrides should be absolute paths.

# =============================================================================
# 6.1 Paths and inputs
# =============================================================================
ROOT <- normalizePath(Sys.getenv("MIGRATION_PROJECT_ROOT", unset = getwd()), mustWork = TRUE)
INPUT_DIR <- Sys.getenv("MIGRATION_INPUT_DIR", unset = file.path(ROOT, "data"))
OUTPUT_DIR <- Sys.getenv("MIGRATION_OUTPUT_DIR", unset = file.path(ROOT, "outputs"))
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
OUT <- file.path(OUTPUT_DIR, "post_result_analysis.xlsx")
SPEC <- file.path(OUTPUT_DIR, "fsqca_solution_spec.rds")


# =============================================================================
# 6.2 HILDA variable definitions
# =============================================================================
# Edit this map when HILDA codebook names are confirmed.
VARS <- list(
  age = c("hgage"), tenure = c("hstenr"),
  mortgage_balance = c("hsmgowe"), rent = c("hsrnt"),
  employment = c("esbrd"),
  income_pos = c("hifdip"), income_neg = c("hifdin"),
  household_size = c("hhpers")
)

# Retain individual HILDA response options; grouped summaries are calculated later.
# These are multiple-response items, so percentages need not sum to 100 percent.
REASONS <- c(
  mhreanj="To start a new job with a new employer", mhreawp="To be nearer place of work",
  mhreast="To be close to place of study", mhreawt="Work transfer",
  mhreaob="To start own business", mhrearb="Decided to relocate own business",
  mhrealb="To get a larger/better place", mhreasm="To get a smaller/less expensive place",
  mhreapo="To get a place of my own/our own", mhreamr="To get married/moved in with partner",
  mhreabn="To live in a better neighbourhood", mhreaff="To be closer to friends and/or family",
  mhrealw="To look for work", mhreamb="Marital/relationship breakdown",
  mhreapn="Property no longer available", mhreaev="Evicted",
  mhreafm="To follow a spouse or parent/Whole family moved", mhreama="Moved to Australia (NFI)",
  mhreaas="To be closer to amenities/services/public transport", mhreals="Seeking change of lifestyle",
  mhreatr="Temporary relocation", mhreagh="Government housing (no choice)",
  mhreahr="Health reasons", mhrearo="Travelling/returned from overseas",
  mhreapf="Personal/family reasons (NFI)", mhreawr="Work reasons (NFI)",
  mhreahn="Housing/neighbourhood reason (NFI)", mhreani="NEI to classify",
  mhreana="Not Answered", mhreaos="Other"
)

waves <- letters[1:23]; wave_year <- setNames(2001:2023, waves)
hdir <- Sys.getenv("MIGRATION_HILDA_DIR", unset = file.path(INPUT_DIR, "HILDA", "Stata Combined Data Files"))
post_vars <- unique(c(unlist(VARS, use.names = FALSE), names(REASONS)))
# Wave 23 insurance and natural-hazard awareness variables (base names; the
# reader adds the wave prefix, e.g. ihbi -> wihbi).
wave23_vars <- c("ihbi","ihbifd","ihbis","ihbise","ihbisp","ihbisw","ihbisg","ihbisr","ihbist","ihbiso","ihbisrf","ihbisdk",
                 "ihbimsp","ihbimrc","ihbimre","ihbimrf","ihbic","ihbice","ihbicp","ihbicu","ihbicr","ihbico","ihbicrf","ihbicdk",
                 "ihbinc","ihbihr","ihbisc","ihbihg","ihbina","ihbirf","ihbidk","ihbbc","ihrund")
insurance_aliases <- c(ihbisdk="ihbisrk", ihbicdk="ihbicrk", ihbidk="ihbirk")
post_vars <- unique(c(post_vars, wave23_vars, unname(insurance_aliases), "lslarea", "pntrisk"))
person_key <- function(x) {
  z <- trimws(if(is.numeric(x)) format(x,scientific=FALSE,trim=TRUE) else as.character(x)); n <- suppressWarnings(as.integer(z))
  if (any(is.na(n) | n <= 0 | !grepl("^[0-9]+$", z))) stop("Invalid HILDA person ID.")
  sprintf("%07d", n)
}

# =============================================================================
# 6.3 Validate the analytical sample and upstream memberships
# =============================================================================
raw <- read_excel(file.path(INPUT_DIR, "fsqca_input.xlsx"), sheet = "Processed_data") %>% mutate(person_id=person_key(person_id))
qca_file <- read_excel(file.path(OUTPUT_DIR,"calibrated_data.xlsx")) %>% mutate(person_id=person_key(person_id))

if (!file.exists(SPEC)) stop("Run fsQCA_final_code.R first; solution specification is missing.")
spec <- readRDS(SPEC)
conditions <- spec$conditions
# Stable internal identifiers match the upstream export; see README for manuscript labels.
sources <- c(CAPITALS="capitals", THREAT="risk_origin_move_year",
             THREAT_APPRAISAL="det_threat_appraisal", COPING_CAPACITY="det_coping_appraisal",
             ORIGIN_OPPORTUNITY="origin_attractiveness", DESTINATION_OPPORTUNITY="destination_attractiveness",
             PROXIMITY="distance_km")
risk_thresholds <- spec$risk_thresholds
if(anyDuplicated(raw[c("person_id","year_move")]) || anyDuplicated(qca_file[c("person_id","year_move")])) stop("Duplicate episode keys found in fsQCA files.")
# The calibrated export defines the upstream complete-case sample; raw may contain excluded episodes.
if(nrow(anti_join(qca_file,raw,by=c("person_id","year_move")))) stop("Calibrated episodes missing from raw input.")
if(!all(unname(sources[conditions]) %in% names(raw))) stop("Missing upstream condition sources in Processed_data; rerun data preparation.")
expected_keys <- raw %>% filter(complete.cases(across(all_of(c("risk_destination_move_year",unname(sources[conditions])))))) %>% select(person_id,year_move)
if(nrow(anti_join(expected_keys,qca_file,by=c("person_id","year_move"))) ||
   nrow(anti_join(qca_file,expected_keys,by=c("person_id","year_move")))) stop("Calibrated export does not match upstream complete-case selection. Rerun fsQCA_final_code.R.")
overlap <- setdiff(intersect(names(raw),names(qca_file)),c("person_id","year_move"))
if(length(overlap)) stop("Unexpected duplicate columns between raw and calibrated inputs: ",paste(overlap,collapse=", "))
fsqca <- qca_file %>% inner_join(raw,by=c("person_id","year_move"), relationship="one-to-one")
stopifnot(nrow(fsqca)==nrow(qca_file))
if(!all(c("HIGH_DEST_RISK","LOW_DEST_RISK",conditions) %in% names(fsqca))) stop("Calibrated dataset is missing expected outcomes/conditions.")
memberships <- as.matrix(fsqca[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conditions)])
if(any(!is.finite(memberships) | memberships < 0 | memberships > 1)) stop("Invalid calibrated memberships detected.")
if(any(abs(fsqca$HIGH_DEST_RISK+fsqca$LOW_DEST_RISK-1)>1e-6)) stop("High-/low-risk outcome memberships are not complements.")


# =============================================================================
# 6.4 Truth table assignments and configuration membership
# =============================================================================
# Reproduce the upstream truth tables using exported memberships and saved cutoffs;
# never recalibrate or minimise. Use QCA's own case assignments, not rounded scores.
tt_data <- as.data.frame(qca_file[,c("HIGH_DEST_RISK","LOW_DEST_RISK",conditions)])
rownames(tt_data) <- as.character(seq_len(nrow(tt_data)))
truth_cases <- function(outcome) {
  tt <- QCA::truthTable(tt_data,outcome=outcome,conditions=conditions,
                       n.cut=spec$n_cut,incl.cut=spec$incl_cut,pri.cut=spec$pri_cut,complete=TRUE)
  z <- tt$tt
  stopifnot(all(c(conditions,"OUT","n","incl","PRI","cases") %in% names(z)))
  members <- strsplit(as.character(z$cases),",",fixed=TRUE)
  members <- lapply(members,function(x) trimws(x[nzchar(trimws(x))]))
  if(anyNA(z$n) || any(lengths(members)!=as.integer(as.character(z$n)))) stop("QCA truth-table case counts do not match row frequencies.")
  ix <- as.integer(unlist(members,use.names=FALSE)); rr <- rep(seq_len(nrow(z)),lengths(members))
  if(anyNA(ix) || anyDuplicated(ix) || !setequal(ix,seq_len(nrow(tt_data)))) stop("Unexpected QCA case assignments; inspect truth table and crossover scores.")
  to_num <- function(x) suppressWarnings(as.numeric(as.character(x)))
  tibble(person_id=qca_file$person_id[ix],year_move=qca_file$year_move[ix],
         truth_table_row=as.integer(rownames(z)[rr]),
         truth_table_pattern=apply(z[rr,conditions,drop=FALSE],1,paste0,collapse=""),
         truth_table_OUT=as.character(z$OUT[rr]),truth_table_n=to_num(z$n[rr]),
         truth_table_incl=to_num(z$incl[rr]),truth_table_PRI=to_num(z$PRI[rr]))
}
tt_high <- truth_cases("HIGH_DEST_RISK"); tt_low <- truth_cases("LOW_DEST_RISK")
stopifnot(identical(tt_high %>% arrange(person_id,year_move) %>% select(person_id,year_move,truth_table_row),
                    tt_low %>% arrange(person_id,year_move) %>% select(person_id,year_move,truth_table_row)))
expr_membership <- function(d, expr) {
  terms <- trimws(strsplit(expr,"*",fixed=TRUE)[[1]])
  vars <- sub("^~","",terms)
  if(!all(vars %in% conditions)) stop("Invalid stored intermediate path: ",expr)
  Reduce(pmin,lapply(terms,function(t) {v<-sub("^~","",t); if(startsWith(t,"~")) 1-d[[v]] else d[[v]]}))
}
name_paths <- function(x,prefix) if(length(x)) setNames(x,paste0(prefix,seq_along(x))) else character()
paths <- c(name_paths(spec$low,"L"),name_paths(spec$high,"H"))
if(!length(paths)) stop("No saved intermediate solution paths.")
# Preserve all solution-path matches for descriptive summaries, but classify typical/deviant
# cases only when their actual truth-table row is positive for the corresponding outcome.
cfg <- bind_rows(lapply(names(paths),function(g) {
  low <- startsWith(g,"L")
  d <- fsqca %>% inner_join(if(low) tt_low else tt_high,by=c("person_id","year_move"),relationship="one-to-one")
  d$configuration <- g; d$configuration_expression <- paths[[g]]
  d$configuration_membership <- expr_membership(d,paths[[g]])
  d$outcome_membership <- if(low) d$LOW_DEST_RISK else d$HIGH_DEST_RISK
  d <- d %>% filter(configuration_membership>.5) %>% mutate(
    sufficiency_deviation=pmax(0,configuration_membership-outcome_membership),
    case_classification=case_when(
      truth_table_OUT=="?" ~ "Remainder-row case",
      truth_table_OUT!="1" ~ "Non-positive-row case",
      outcome_membership==.5 ~ "Outcome crossover",
      outcome_membership<.5 ~ "Deviant case (in kind)",
      sufficiency_deviation>1e-8 ~ "Deviant case (in degree)",
      TRUE ~ "Typical case"))
  if(!any(d$truth_table_OUT=="1")) stop("Stored solution path covers no positive truth-table rows: ",g)
  d
}))

# =============================================================================
# 6.5 Typical and deviant cases
# =============================================================================
typical_deviant_stats <- cfg %>% group_by(configuration,case_classification) %>% summarise(
  cases=n(),mean_configuration_membership=mean(configuration_membership),mean_outcome_membership=mean(outcome_membership),
  mean_sufficiency_deviation=mean(sufficiency_deviation),max_sufficiency_deviation=max(sufficiency_deviation),
  mean_risk_origin=mean(risk_origin_move_year),mean_risk_destination=mean(risk_destination_move_year),
  mean_capitals=mean(capitals),mean_coping=mean(det_coping_appraisal),mean_threat_appraisal=mean(det_threat_appraisal),
  mean_origin_opportunity=mean(origin_attractiveness),mean_destination_opportunity=mean(destination_attractiveness),
  mean_distance_km=mean(distance_km),.groups="drop")
cases <- bind_rows(fsqca %>% mutate(configuration="Overall", configuration_expression=NA_character_, configuration_membership=1,
                                    outcome_membership=NA_real_, case_classification=NA_character_), cfg) %>%
  mutate(person_id=as.character(person_id), previous_year=year_move-1L, post_year=year_move)

# Reuse the upstream distance_km measure without recalculating distances.
cases <- cases %>% mutate(geodesic_distance_km=distance_km)


# =============================================================================
# 6.6 Read longitudinal HILDA records and CPI
# =============================================================================
pick <- function(nms, x) { z <- intersect(x, nms); if(length(z)) z[1] else NA_character_ }
# Read Stata files directly in R using haven (no external reader).
read_wave <- function(letter) {
  file <- file.path(hdir, paste0("Combined_", letter, "230u.dta"))
  if (!file.exists(file)) stop("Missing HILDA wave file: ", file)
  
  wanted <- unique(c(
    "xwaveid", paste0(letter, "hhid"),
    paste0(letter, c("hhs3lga", "hhs3ra", "hhmove", "hhmvehk")),
    paste0(letter, post_vars)
  ))
  
  # any_of() keeps only requested variables present in this wave.
  # Try the native Stata encoding first, then Latin-1 if needed.
  x <- tryCatch(
    haven::read_dta(file, col_select = tidyselect::any_of(wanted)),
    error = function(e) {
      tryCatch(
        haven::read_dta(file, encoding = "latin1",
                        col_select = tidyselect::any_of(wanted)),
        error = function(e2) {
          stop("Unable to read ", basename(file), " with haven. ",
               "Default encoding: ", conditionMessage(e),
               "; Latin-1: ", conditionMessage(e2), call. = FALSE)
        }
      )
    }
  )
  
  required <- c("xwaveid", paste0(letter, "hhid"))
  if (!all(required %in% names(x))) {
    stop("Missing required identifiers in ", basename(file), ": ",
         paste(setdiff(required, names(x)), collapse = ", "),
         call. = FALSE)
  }
  
  # Keep numeric response codes rather than Stata value labels.
  # Normalise types across waves, as in the previous CSV reader.
  numeric_codes <- function(v) {
    v <- haven::zap_labels(v)
    if (is.character(v)) v[v %in% c("", "NA", ".")] <- NA_character_
    out <- suppressWarnings(as.numeric(v))
    if (any(!is.na(v) & is.na(out))) {
      stop("Unexpected nonnumeric value in ", basename(file),
           call. = FALSE)
    }
    out[is.na(out)] <- NA_real_
    out
  }
  # Harmonise the optional household move flag from Stata value labels rather
  # than assuming that all releases use the same no-move response code.
  mv <- paste0(letter,"hhmove")
  if (mv %in% names(x)) {
    labs <- attr(x[[mv]],"labels"); txt <- tolower(names(labs))
    no <- grepl("did not move|not moved|not move|no move|same address|^no$",txt)
    yes <- !no & grepl("mov|^yes$",txt) & !grepl("unknown|not applicable|not asked|refus|don.t know|non.respond|not able",txt)
    if(length(labs)) { no <- no & unname(labs)>=0; yes <- yes & unname(labs)>=0 }
    if (length(labs) && any(no) && any(yes)) {
      val <- numeric_codes(x[[mv]])
      x[[mv]] <- case_when(val %in% unname(labs[yes]) ~ 1, val %in% unname(labs[no]) ~ 2, TRUE ~ NA_real_)
    } else {
      warning("Could not verify hhmove labels in ",basename(file),"; using distance/known moves instead.")
      x[[mv]] <- rep(NA_real_,nrow(x))
    }
  }
  x <- x %>% mutate(across(everything(), numeric_codes))
  
  names(x) <- sub(paste0("^", letter), "", names(x))
  x %>% mutate(
    person_id = person_key(xwaveid),
    household_id = as.character(hhid)
  ) %>%
    select(-xwaveid, -hhid) %>%
    mutate(year = wave_year[[letter]])
}

panel <- bind_rows(lapply(waves, read_wave))
if(!nrow(panel)) stop("No HILDA waves were read.")
read_cpi <- function() {
  u <- "https://www.abs.gov.au/statistics/economy/price-indexes-and-inflation/consumer-price-index-australia/jun-2026/6401017.xlsx"
  f <- Sys.getenv("MIGRATION_CPI_FILE", unset = "")
  if (!nzchar(f)) {
    f <- tempfile(fileext=".xlsx"); download.file(u,f,mode="wb",quiet=TRUE)
  } else if (!file.exists(f)) stop("MIGRATION_CPI_FILE does not exist.", call. = FALSE)
  z <- read_excel(f,sheet="Data1",skip=9,range=cell_cols("A:B"),col_names=c("date","cpi"))
  if (inherits(z$date,"Date")) z$date <- as.Date(z$date)
  else if (inherits(z$date,c("POSIXct","POSIXlt"))) z$date <- as.Date(z$date)
  else if (is.numeric(z$date)) z$date <- as.Date(z$date,origin="1899-12-30")
  else z$date <- suppressWarnings(as.Date(as.numeric(as.character(z$date)),origin="1899-12-30"))
  z %>% mutate(cpi=suppressWarnings(as.numeric(cpi)),year=as.integer(format(date,"%Y"))) %>%
    filter(!is.na(year),!is.na(cpi)) %>% group_by(year) %>% summarise(cpi=mean(cpi),.groups="drop")
}
if(anyDuplicated(panel[c("person_id","year")])) stop("HILDA panel is not unique by person and wave.")
cpi_tbl <- read_cpi(); required_cpi_years <- sort(unique(c(2021,fsqca$year_move,fsqca$year_move-1L)))
if(anyDuplicated(cpi_tbl$year) || length(setdiff(required_cpi_years,cpi_tbl$year))) stop("CPI coverage is incomplete for required year(s): ",paste(setdiff(required_cpi_years,cpi_tbl$year),collapse=", "))
panel <- panel %>% left_join(cpi_tbl,by="year",relationship="many-to-one")
cpi_2021 <- cpi_tbl$cpi[match(2021,cpi_tbl$year)]
stopifnot(is.finite(cpi_2021),cpi_2021>0,all(is.finite(cpi_tbl$cpi) & cpi_tbl$cpi>0))
resolved <- sapply(VARS, pick, nms = names(panel)); print(resolved)
reason_names <- intersect(names(REASONS), names(panel))
clean <- function(x) { x <- as.numeric(x); x[x < 0] <- NA_real_; x }
for(v in intersect(post_vars, names(panel))) panel[[v]] <- clean(panel[[v]])


# =============================================================================
# 6.7 Link pre- and post-migration interviews
# =============================================================================
pre <- panel %>% rename(previous_year = year) %>%
  select(person_id, previous_year, any_of(c("household_id","cpi",unname(resolved), reason_names))) %>%
  rename_with(~paste0("pre_", .x), any_of(c("household_id","cpi",unname(resolved), reason_names))) %>% distinct(person_id,previous_year,.keep_all=TRUE)
post <- panel %>% rename(post_year = year) %>%
  select(person_id, post_year, any_of(c("household_id","cpi",unname(resolved), reason_names))) %>%
  rename_with(~paste0("post_", .x), any_of(c("household_id","cpi",unname(resolved), reason_names))) %>% distinct(person_id,post_year,.keep_all=TRUE)

dat <- cases %>% mutate(person_id = as.character(person_id), previous_year = year_move - 1L,
                        post_year = year_move) %>%
  left_join(pre, by = c("person_id", "previous_year"),relationship="many-to-one") %>%
  left_join(post, by = c("person_id", "post_year"),relationship="many-to-one")

getv <- function(d, v, when) {
  z <- resolved[[v]]
  if(is.na(z)) rep(NA_real_, nrow(d)) else d[[paste0(when, "_", z)]]
}
reason_any <- function(d, vars) {
  vars <- intersect(vars, names(d)); if(!length(vars)) return(rep(NA_real_, nrow(d)))
  z <- as.data.frame(lapply(d[vars], function(x) {x<-as.numeric(x); ifelse(x %in% c(0,1),x,NA_real_)}))
  yes <- rowSums(z==1,na.rm=TRUE)>0; complete_no <- rowSums(!is.na(z))==length(vars)
  ifelse(yes,1,ifelse(complete_no,0,NA_real_))
}
dat <- dat %>% mutate(
  age = getv(pick(everything()), "age", "pre"),
  pre_tenure = getv(pick(everything()), "tenure", "pre"),
  post_tenure = getv(pick(everything()), "tenure", "post"),
  pre_mortgage = getv(pick(everything()), "mortgage_balance", "pre"),
  post_mortgage = getv(pick(everything()), "mortgage_balance", "post"),
  pre_rent = getv(pick(everything()), "rent", "pre"),
  post_rent = getv(pick(everything()), "rent", "post"),
  pre_household_size = getv(pick(everything()), "household_size", "pre"),
  post_household_size = getv(pick(everything()), "household_size", "post"),
  pre_cpi = pre_cpi,
  post_cpi = post_cpi,
  pre_employment = getv(pick(everything()), "employment", "pre"),
  post_employment = getv(pick(everything()), "employment", "post"),
  pre_income = (getv(pick(everything()), "income_pos", "pre") - getv(pick(everything()), "income_neg", "pre")) * cpi_2021 / pre_cpi / sqrt(ifelse(pre_household_size > 0, pre_household_size, NA_real_)),
  post_income = (getv(pick(everything()), "income_pos", "post") - getv(pick(everything()), "income_neg", "post")) * cpi_2021 / post_cpi / sqrt(ifelse(post_household_size > 0, post_household_size, NA_real_)),
  pre_nominal_income = getv(pick(everything()), "income_pos", "pre") - getv(pick(everything()), "income_neg", "pre"),
  post_nominal_income = getv(pick(everything()), "income_pos", "post") - getv(pick(everything()), "income_neg", "post"),
  pre_income_to_rent = ifelse(pre_rent > 0, pre_nominal_income / (12 * pre_rent), NA_real_),
  post_income_to_rent = ifelse(post_rent > 0, post_nominal_income / (12 * post_rent), NA_real_),
  affordability_change = post_income_to_rent - pre_income_to_rent,
  risk_change = risk_destination_move_year - risk_origin_move_year,
  income_change = post_income - pre_income,
  risk_direction = case_when(is.na(risk_change) ~ NA_character_, risk_change < 0 ~ "Climate-risk reduction", risk_change > 0 ~ "Climate-risk increase", TRUE ~ "No climate-risk change"),
  socioeconomic_direction = case_when(is.na(income_change) ~ NA_character_, income_change > 0 ~ "Socioeconomic improvement", income_change < 0 ~ "Socioeconomic deterioration", TRUE ~ "No income change"),
  quadrant = case_when(
    is.na(risk_direction) | is.na(socioeconomic_direction) ~ NA_character_,
    risk_direction == "Climate-risk reduction" & socioeconomic_direction == "Socioeconomic improvement" ~ "Potential adaptation co-benefit",
    risk_direction == "Climate-risk reduction" & socioeconomic_direction == "Socioeconomic deterioration" ~ "Environmental improvement with socioeconomic trade-off",
    risk_direction == "Climate-risk reduction" ~ "Risk reduction with no income change",
    risk_direction == "Climate-risk increase" & socioeconomic_direction == "Socioeconomic improvement" ~ "Socioeconomic gain with environmental trade-off",
    risk_direction == "Climate-risk increase" & socioeconomic_direction == "Socioeconomic deterioration" ~ "Potential compounding disadvantage",
    risk_direction == "Climate-risk increase" ~ "Risk increase with no income change",
    risk_direction == "No climate-risk change" & socioeconomic_direction == "Socioeconomic improvement" ~ "Income improvement with no risk change",
    risk_direction == "No climate-risk change" & socioeconomic_direction == "Socioeconomic deterioration" ~ "Income deterioration with no risk change",
    risk_direction == "No climate-risk change" & socioeconomic_direction == "No income change" ~ "No change in risk or income",
    TRUE ~ NA_character_))

for(g in names(REASONS)) dat[[paste0("reason_", g)]] <- reason_any(dat, paste0("post_", g))

tenure_label <- function(x, loan) case_when(
  x == 2 ~ "Renting", x == 1 & loan > 0 ~ "Owning with mortgage",
  x == 1 & loan == 0 ~ "Owning outright", x == 1 & is.na(loan) ~ "Owner, loan status unresolved",
  x == 3 ~ "Rent-buy scheme", x == 4 ~ "Rent free / life tenure",
  TRUE ~ NA_character_)
employment_label <- function(x) case_when(
  x == 1 ~ "Employed", x == 2 ~ "Unemployed", x == 3 ~ "Not in the labour force",
  TRUE ~ NA_character_)
dat <- dat %>% mutate(
  pre_tenure = tenure_label(pre_tenure, pre_mortgage), post_tenure = tenure_label(post_tenure, post_mortgage),
  pre_employment = employment_label(pre_employment), post_employment = employment_label(post_employment),
  tenure_change = case_when(is.na(pre_tenure) | is.na(post_tenure) | pre_tenure == "Owner, loan status unresolved" | post_tenure == "Owner, loan status unresolved" ~ NA_character_, pre_tenure == post_tenure ~ "No tenure change", TRUE ~ "Tenure changed"),
  employment_change = case_when(is.na(pre_employment) | is.na(post_employment) ~ NA_character_, pre_employment == post_employment ~ "No employment-status change", TRUE ~ "Employment status changed"),
  age_group = cut(age, c(-Inf, 15, 24, 34, 44, 54, 64, Inf),
                  labels = c("Under 16", "16–24", "25–34", "35–44", "45–54", "55–64", "65+")))

share <- function(x) as.data.frame(table(x, useNA = "no")) %>%
  rename(option = x, n = Freq) %>% mutate(denominator=sum(n), percent=ifelse(denominator>0,100*n/denominator,NA_real_))
by_group <- function(d, x) d %>% group_by(group = ifelse(is.na(configuration), "Overall", configuration)) %>%
  group_modify(~share(.x[[x]])) %>% ungroup()


# =============================================================================
# 6.8 Reasons for moving
# =============================================================================
reason_stats <- bind_rows(lapply(names(REASONS), function(g) {
  x <- paste0("reason_", g); dat %>% group_by(group = ifelse(is.na(configuration), "Overall", configuration)) %>%
    summarise(option = unname(REASONS[[g]]), variable = g,
              fsqca_cases = n(),
              n = sum(.data[[x]] == 1, na.rm = TRUE), denominator = sum(!is.na(.data[[x]])),
              percent = ifelse(denominator>0,100*n/denominator,NA_real_),
              response_coverage_percent = 100 * denominator / fsqca_cases, .groups = "drop")
}))
reason_categories <- list(
  Housing = c("mhrealb","mhreasm","mhreapo","mhreabn","mhreaas","mhreahn"),
  Employment = c("mhreanj","mhreawp","mhreawt","mhreaob","mhrearb","mhrealw","mhreawr"),
  Education = c("mhreast"),
  Family = c("mhreamr","mhreamb","mhreaff","mhreafm","mhreapf"),
  Lifestyle = c("mhreals","mhreama","mhreatr","mhrearo"),
  Health = c("mhreahr"),
  `Involuntary relocation` = c("mhreapn","mhreaev","mhreagh"),
  Other = c("mhreaos")
)
reason_category_stats <- bind_rows(lapply(names(reason_categories), function(g) {
  vars <- paste0("reason_", reason_categories[[g]])
  dat %>% mutate(.cat_yes=if_any(all_of(vars),~.x %in% 1),
                 .cat_complete=if_all(all_of(vars),~!is.na(.x)),
                 .cat_status=ifelse(.cat_yes,1,ifelse(.cat_complete,0,NA_real_))) %>%
    group_by(group=ifelse(is.na(configuration),"Overall",configuration)) %>%
    summarise(option=g, fsqca_cases=n(), n=sum(.cat_status==1,na.rm=TRUE), denominator=sum(!is.na(.cat_status)),
              percent=ifelse(denominator>0,100*n/denominator,NA_real_), response_coverage_percent=100*denominator/fsqca_cases, .groups="drop")
}))

# =============================================================================
# 6.9 Age, housing tenure, employment and financial circumstances
# =============================================================================
age_stats <- dat %>% group_by(group = ifelse(is.na(configuration), "Overall", configuration)) %>%
  summarise(n = n(), valid_age_n=sum(!is.na(age)), mean_age = mean(age, na.rm = TRUE), median_age = median(age, na.rm = TRUE), .groups = "drop")
# Before/after tenure comparisons must use the same paired cases at both stages.
tenure_dat <- dat %>% filter(configuration == "Overall", !is.na(pre_tenure), !is.na(post_tenure))
tenure_cfg <- dat %>% filter(configuration != "Overall", !is.na(pre_tenure), !is.na(post_tenure))
tenure_stats <- bind_rows(
  share(tenure_dat$pre_tenure) %>% mutate(group = "Overall", stage = "Pre-move", .before = 1),
  by_group(tenure_cfg, "pre_tenure") %>% mutate(stage = "Pre-move"),
  share(tenure_dat$post_tenure) %>% mutate(group = "Overall", stage = "Post-move", .before = 1),
  by_group(tenure_cfg, "post_tenure") %>% mutate(stage = "Post-move"))
# Employment comparisons also use the same paired cases at both stages.
employment_dat <- dat %>% filter(configuration == "Overall", !is.na(pre_employment), !is.na(post_employment))
employment_cfg <- dat %>% filter(configuration != "Overall", !is.na(pre_employment), !is.na(post_employment))
employment_stats <- bind_rows(
  share(employment_dat$pre_employment) %>% mutate(group = "Overall", stage = "Pre-move", .before = 1),
  by_group(employment_cfg, "pre_employment") %>% mutate(stage = "Pre-move"),
  share(employment_dat$post_employment) %>% mutate(group = "Overall", stage = "Post-move", .before = 1),
  by_group(employment_cfg, "post_employment") %>% mutate(stage = "Post-move"))
paired_income <- dat %>% filter(is.finite(pre_income),is.finite(post_income))
paired_rent <- dat %>% filter(is.finite(pre_income_to_rent),is.finite(post_income_to_rent))
income_stats <- paired_income %>% group_by(group=ifelse(is.na(configuration),"Overall",configuration)) %>%
  summarise(income_paired_n=n(),mean_pre_real_equiv_income=mean(pre_income),mean_post_real_equiv_income=mean(post_income),
            mean_real_equiv_income_change=mean(income_change),median_real_equiv_income_change=median(income_change),
            mean_pre_nominal_income=mean(pre_nominal_income,na.rm=TRUE),mean_post_nominal_income=mean(post_nominal_income,na.rm=TRUE),.groups="drop")
rent_stats <- paired_rent %>% group_by(group=ifelse(is.na(configuration),"Overall",configuration)) %>%
  summarise(affordability_paired_n=n(),mean_pre_income_rent_ratio=mean(pre_income_to_rent),mean_post_income_rent_ratio=mean(post_income_to_rent),
            mean_affordability_change=mean(affordability_change),.groups="drop")
financial_stats <- full_join(income_stats,rent_stats,by="group",relationship="one-to-one")


# =============================================================================
# 6.10 Geographical context and additional descriptors
# =============================================================================
# Additional case-level descriptors requested for the fsQCA cases.
dat <- dat %>% mutate(move_type=factor(as.character(move_type),levels=c("UU","UR","RU","RR")))
additional_stats <- dat %>% group_by(group = ifelse(is.na(configuration), "Overall", configuration)) %>%
  summarise(
    cases=n(), individuals=n_distinct(person_id), average_moves_per_individual=cases/individuals,
    valid_move_type_n=sum(move_type %in% c("UU","UR","RU","RR"),na.rm=TRUE),
    origin_major_city_percent=ifelse(valid_move_type_n>0,100*sum(move_type %in% c("UU","UR"))/valid_move_type_n,NA_real_),
    destination_major_city_percent=ifelse(valid_move_type_n>0,100*sum(move_type %in% c("UU","RU"))/valid_move_type_n,NA_real_),
    disaster_experience_percent=100*mean(ind_disaster_experience_origin_residence == 1, na.rm=TRUE),
    disaster_experience_n=sum(ind_disaster_experience_origin_residence == 1, na.rm=TRUE),
    disaster_experience_denominator=sum(!is.na(ind_disaster_experience_origin_residence)),
    mean_geodesic_distance_km=mean(geodesic_distance_km,na.rm=TRUE),
    median_geodesic_distance_km=median(geodesic_distance_km,na.rm=TRUE), .groups="drop")
distance_stats <- dat %>% group_by(group=ifelse(is.na(configuration),"Overall",configuration)) %>% summarise(
  episodes=n(),valid_distance_n=sum(is.finite(geodesic_distance_km)),missing_distance_n=sum(!is.finite(geodesic_distance_km)),
  missing_distance_pct=100*missing_distance_n/episodes,mean_distance_km=mean(geodesic_distance_km,na.rm=TRUE),
  median_distance_km=median(geodesic_distance_km,na.rm=TRUE),.groups="drop")
move_context_stats <- by_group(dat, "move_type")
move_context_stats <- move_context_stats %>% rename(move_context=option, n_cases=n)


# =============================================================================
# 6.11 Latent capacity and constituent capital dimensions
# =============================================================================
# Compare latent capacity and its capital dimensions by configuration and overall.
capital_vars <- c(
  capitals="Capitals",
  financial_capital="Financial capital",
  human_capital="Human capital",
  social_capital="Social capital",
  physical_capital="Physical capital",
  ind_household_income="Equivalised disposable household income",
  ind_financial_capacity="Perceived financial capacity",
  ind_educational_attainment="Highest educational attainment",
  ind_housing_price_z="Housing price (z-score)",
  dim_social_support="Social support",
  dim_neighbourhood_cohesion="Neighbourhood cohesion",
  dim_neighbourhood_safety="Neighbourhood safety",
  dim_neighbourhood_affordability="Housing price",
  dim_neighbourhood_quality="Neighbourhood quality",
  ind_many_friends="Friendship network",
  ind_many_friends_z="Friendship network (z-score)",
  ind_confiding_support="Confiding support",
  ind_confiding_support_z="Confiding support (z-score)",
  ind_trouble_support="Support in adversity",
  ind_trouble_support_z="Support in adversity (z-score)",
  ind_low_loneliness="Loneliness (reverse coded)",
  ind_low_loneliness_z="Loneliness (reverse coded; z-score)",
  ind_access_to_help="Unmet support needs (reverse coded)",
  ind_access_to_help_z="Unmet support needs (reverse coded; z-score)",
  ind_help_available="Availability of help",
  ind_help_available_z="Availability of help (z-score)",
  ind_cheered_up="Emotional support",
  ind_cheered_up_z="Emotional support (z-score)",
  ind_neighbour_support="Neighbour support",
  ind_neighbour_support_z="Neighbour support (z-score)",
  ind_community_interaction="Neighbour interaction",
  ind_community_interaction_z="Neighbour interaction (z-score)",
  ind_aggression="Hostility/aggression (reverse coded)",
  ind_aggression_z="Hostility/aggression (reverse coded; z-score)",
  ind_vandalism="Vandalism (reverse coded)",
  ind_vandalism_z="Vandalism (reverse coded; z-score)",
  ind_burglary="Burglary/theft (reverse coded)",
  ind_burglary_z="Burglary/theft (reverse coded; z-score)",
  ind_traffic_noise="Traffic noise (reverse coded)",
  ind_traffic_noise_z="Traffic noise (reverse coded; z-score)",
  ind_industrial_noise="Transport/industrial noise (reverse coded)",
  ind_industrial_noise_z="Transport/industrial noise (reverse coded; z-score)",
  ind_housing_condition="Housing disrepair (reverse coded)",
  ind_housing_condition_z="Housing disrepair (reverse coded; z-score)",
  ind_cleanliness="Neighbourhood litter (reverse coded)",
  ind_cleanliness_z="Neighbourhood litter (reverse coded; z-score)",
  ind_disaster_experience_origin_residence="Prior disaster experience",
  det_environmental_capital="Environmental capital"
)
capital_stats <- bind_rows(lapply(names(capital_vars), function(v) {
  dat %>% group_by(group=ifelse(is.na(configuration), "Overall", configuration)) %>%
    summarise(n=sum(!is.na(.data[[v]])), mean=mean(.data[[v]],na.rm=TRUE),
              median=median(.data[[v]],na.rm=TRUE), .groups="drop") %>%
    mutate(variable=v, capital=unname(capital_vars[[v]]))
})) %>%
  group_by(variable) %>% mutate(full_sample_mean=mean[group=="Overall"][1],
                                difference_from_full_sample_mean=mean-full_sample_mean) %>%
  ungroup() %>% select(group, capital, variable, n, mean, median, full_sample_mean,
                       difference_from_full_sample_mean)



# =============================================================================
# 6.12 Case-level dataset
# =============================================================================
# Export only the complete fsQCA input cases, with all configurations per case.
config_lookup <- cfg %>% transmute(person_id=as.character(person_id), year_move,
                                   relevant_configuration=configuration) %>%
  group_by(person_id, year_move) %>%
  summarise(relevant_configuration=paste(sort(unique(relevant_configuration)), collapse=", "), .groups="drop")
lga_names <- read_excel(file.path(INPUT_DIR, "risk_summary.xlsx"), sheet="risk_summary") %>%
  transmute(lga_code=as.numeric(lga_code), lga_name)
if(anyDuplicated(lga_names$lga_code) || anyDuplicated(lga_names$lga_name)) stop("LGA code/name lookup is not one-to-one.")
case_level <- dat %>% filter(configuration == "Overall") %>%
  select(-configuration,-configuration_expression,-configuration_membership,-outcome_membership,-case_classification,
         -starts_with("truth_table_"),-sufficiency_deviation) %>%
  left_join(config_lookup, by=c("person_id", "year_move")) %>%
  left_join(tt_high %>% rename_with(~paste0("high_",.x),starts_with("truth_table_")),by=c("person_id","year_move"),relationship="one-to-one") %>%
  left_join(tt_low %>% rename_with(~paste0("low_",.x),starts_with("truth_table_")),by=c("person_id","year_move"),relationship="one-to-one") %>%
  left_join(lga_names %>% rename(orig_area=lga_code, origin_lga_name=lga_name), by="orig_area") %>%
  left_join(lga_names %>% rename(dest_area=lga_code, destination_lga_name=lga_name), by="dest_area") %>%
  mutate(relevant_configuration=ifelse(is.na(relevant_configuration), "None", relevant_configuration),
         .before=1) %>% select(relevant_configuration, origin_lga_name, destination_lga_name, everything())


# =============================================================================
# 6.13 Pre-migration preferences and general risk-taking propensity
# =============================================================================
# Both pre-move measures must come from the uninterrupted origin residence spell.
for (v in c("lslarea", "pntrisk", "hhmove", "hhmvehk")) if (!v %in% names(panel)) {
  warning("HILDA variable absent: ", v); panel[[v]] <- NA_real_
}
# hhmove: 1=moved, 2=did not move; use distance only as fallback/corroboration.
# Every known migration in the upstream input also breaks a spell.
known_moves <- raw %>% distinct(person_id, year=year_move) %>% mutate(known_move=TRUE)
history <- panel %>% left_join(known_moves, by=c("person_id","year"), relationship="one-to-one") %>%
  arrange(person_id, year) %>% group_by(person_id) %>%
  mutate(lga=ifelse(is.finite(hhs3lga) & hhs3lga>0, hhs3lga, NA_real_),
         address_move=case_when(coalesce(known_move,FALSE) | hhmove %in% 1 | coalesce(hhmvehk>0,FALSE) ~ 1L,
                                hhmove %in% 2 | coalesce(hhmvehk==0,FALSE) ~ 0L,
                                TRUE ~ NA_integer_),
         same_residence=coalesce(year==lag(year)+1L & lga==lag(lga) & address_move==0L,FALSE),
         spell=cumsum(!same_residence)) %>% ungroup()
keys <- case_level %>% select(person_id, year_move, orig_area)
origin_spell <- history %>% transmute(person_id, year_move=year+1L, origin_lga=lga, origin_spell=spell)
prior <- keys %>% inner_join(origin_spell, by=c("person_id","year_move"), relationship="many-to-one") %>%
  inner_join(history %>% select(person_id, year, lga, spell, lslarea, pntrisk), by="person_id", relationship="many-to-many") %>%
  filter(year<year_move, origin_lga==orig_area, lga==orig_area, spell==origin_spell)
nearest <- function(v, valid) prior %>% filter(.data[[v]] %in% valid) %>%
  group_by(person_id, year_move) %>% slice_max(year,n=1,with_ties=FALSE) %>% ungroup()
preference <- nearest("lslarea",1:5) %>%
  transmute(person_id, year_move, residential_preference_code=lslarea, residential_preference_year=year,
            residential_preference=c("Strong preference to stay", "Moderate preference to stay", "Unsure / No strong preference", "Moderate preference to leave", "Strong preference to leave")[lslarea])
risk_preference <- nearest("pntrisk",0:10) %>%
  transmute(person_id, year_move, general_risk_preference=pntrisk, general_risk_preference_year=year)
case_level <- case_level %>%
  left_join(preference, by=c("person_id","year_move"), relationship="one-to-one") %>%
  left_join(risk_preference, by=c("person_id","year_move"), relationship="one-to-one") %>%
  mutate(origin_risk_class=ifelse(THREAT >= .5,"High","Low"),
         destination_risk_class=ifelse(HIGH_DEST_RISK >= .5,"High","Low"))
stopifnot(nrow(case_level)==nrow(fsqca),
          all(case_level$residential_preference_year < case_level$year_move, na.rm=TRUE),
          all(case_level$general_risk_preference_year < case_level$year_move, na.rm=TRUE))


# =============================================================================
# 6.14 Wave 23 risk awareness and building insurance
# =============================================================================
valid_household <- function(x) !is.na(x) & nzchar(trimws(as.character(x))) & !is.na(suppressWarnings(as.numeric(x))) & suppressWarnings(as.numeric(x))>0
# Wave 23: latest fsQCA episode strictly before 2023, with uninterrupted destination residence.
# The same spell check excludes missing years, unknown moves, and subsequent relocations.
latest_moves <- fsqca %>% transmute(person_id,year_move,dest_area=as.numeric(dest_area)) %>%
  filter(year_move<2023) %>% group_by(person_id) %>% slice_max(year_move,n=1,with_ties=FALSE) %>% ungroup()
stable_keys <- latest_moves %>%
  inner_join(history %>% transmute(person_id,year_move=year,move_lga=lga,move_spell=spell),
             by=c("person_id","year_move"),relationship="one-to-one") %>%
  inner_join(history %>% filter(year==2023) %>% transmute(person_id,w23_lga=lga,w23_spell=spell),
             by="person_id",relationship="one-to-one") %>%
  filter(move_lga==dest_area,w23_lga==dest_area,move_spell==w23_spell) %>% select(person_id,year_move,dest_area)
for (v in names(insurance_aliases)) {
  alt <- insurance_aliases[[v]]
  if (!v %in% names(panel) && alt %in% names(panel)) panel[[v]] <- panel[[alt]]
  else if (v %in% names(panel) && alt %in% names(panel)) panel[[v]] <- coalesce(panel[[v]],panel[[alt]])
}
if (!all(c("ihbi","ihbifd","ihbic","ihrund") %in% names(panel))) stop("Required Wave 23 insurance/awareness variables missing.")
for (v in setdiff(wave23_vars,names(panel))) { warning("Wave 23 variable missing: ",v); panel[[v]] <- NA_real_ }
wave23 <- panel %>% filter(year==2023) %>% select(person_id,household_id,hhs3lga,any_of(wave23_vars)) %>%
  transmute(person_id=as.character(person_id),household_id=as.character(household_id),wave23_lga=as.numeric(hhs3lga),across(any_of(wave23_vars)))
stable23_cases <- stable_keys %>% left_join(wave23,by="person_id",relationship="one-to-one") %>% filter(wave23_lga==dest_area)
stable23 <- bind_rows(
  stable23_cases %>% mutate(configuration="Overall"),
  stable23_cases %>% inner_join(cfg %>% transmute(person_id=as.character(person_id), year_move, configuration),
                                by=c("person_id","year_move"))
)
wave23_labels <- c(
  ihbi="Building currently insured", ihbifd="Building insurance covers flood damage", ihbis="Household stopped building insurance for this dwelling in past 12 months",
  ihbise="Not insured: cannot afford it", ihbisp="Not insured: poor value for money", ihbisw="Not insured: home not worth insuring", ihbisg="Not insured: have not got around to it", ihbisr="Not insured: small risk", ihbist="Not insured: do not trust insurers to pay claims", ihbiso="Not insured: other", ihbisrf="Not insured: refused", ihbisdk="Not insured: do not know",
  ihbimsp="Skipped building-insurance payment due to shortage of money", ihbimrc="Reduced maximum cover to reduce insurance cost due to shortage of money", ihbimre="Increased excess to reduce insurance cost due to shortage of money", ihbimrf="Excluded flood cover to reduce insurance cost due to shortage of money",
  ihbic="Would insurance cover a complete rebuild after severe damage?", ihbice="Insufficient rebuild coverage: full cover too expensive", ihbicp="Insufficient rebuild coverage: full cover poor value", ihbicu="Insufficient rebuild coverage: not updated", ihbicr="Insufficient rebuild coverage: small risk", ihbico="Insufficient rebuild coverage: other", ihbicrf="Insufficient rebuild coverage: refused", ihbicdk="Insufficient rebuild coverage: do not know",
  ihbinc="Increased existing building cover for higher replacement costs", ihbihr="Higher cover reason: home renovations", ihbisc="Higher cover reason: stricter building codes", ihbihg="Higher cover reason: higher building costs generally", ihbina="Higher cover reason: none of the above", ihbirf="Higher cover reason: refused", ihbidk="Higher cover reason: do not know",
  ihbbc="Strata property with building insurance paid by body/owners corporation", ihrund="Reasonable understanding of hazard risk before choosing current location")
wave23_option <- function(v, x) {
  x <- as.numeric(x); out <- rep(NA_character_,length(x))
  if(v=="ihrund") {labs<-c("Strongly agree","Agree","Neither agree nor disagree","Disagree","Strongly disagree"); ok<-x%in%1:5; out[ok]<-labs[match(x[ok],1:5)]}
  else if(v=="ihbinc") {labs<-c("Yes","No","Not applicable: replacement costs have not increased"); ok<-x%in%1:3; out[ok]<-labs[match(x[ok],1:3)]}
  else if(v%in%c("ihbise","ihbisp","ihbisw","ihbisg","ihbisr","ihbist","ihbiso","ihbisrf","ihbisdk","ihbice","ihbicp","ihbicu","ihbicr","ihbico","ihbicrf","ihbicdk","ihbihr","ihbisc","ihbihg","ihbina","ihbirf","ihbidk")) {labs<-c("No","Yes");ok<-x%in%0:1;out[ok]<-labs[match(x[ok],0:1)]}
  else {labs<-c("Yes","No");ok<-x%in%1:2;out[ok]<-labs[match(x[ok],1:2)]}
  out
}
wave23_eligible <- function(d,v) switch(v,
                                        ihbifd=!is.na(d$ihbi)&d$ihbi==1, ihbis=!is.na(d$ihbi)&d$ihbi==2,
                                        ihbise=!is.na(d$ihbi)&d$ihbi==2, ihbisp=!is.na(d$ihbi)&d$ihbi==2, ihbisw=!is.na(d$ihbi)&d$ihbi==2,
                                        ihbisg=!is.na(d$ihbi)&d$ihbi==2, ihbisr=!is.na(d$ihbi)&d$ihbi==2, ihbist=!is.na(d$ihbi)&d$ihbi==2,
                                        ihbiso=!is.na(d$ihbi)&d$ihbi==2, ihbisrf=!is.na(d$ihbi)&d$ihbi==2, ihbisdk=!is.na(d$ihbi)&d$ihbi==2,
                                        ihbimsp=!is.na(d$ihbi)&d$ihbi==1, ihbimrc=!is.na(d$ihbi)&d$ihbi==1, ihbimre=!is.na(d$ihbi)&d$ihbi==1, ihbimrf=!is.na(d$ihbi)&d$ihbi==1,
                                        ihbic=!is.na(d$ihbi)&d$ihbi==1, ihbice=!is.na(d$ihbic)&d$ihbic==2, ihbicp=!is.na(d$ihbic)&d$ihbic==2, ihbicu=!is.na(d$ihbic)&d$ihbic==2,
                                        ihbicr=!is.na(d$ihbic)&d$ihbic==2, ihbico=!is.na(d$ihbic)&d$ihbic==2, ihbicrf=!is.na(d$ihbic)&d$ihbic==2, ihbicdk=!is.na(d$ihbic)&d$ihbic==2,
                                        ihbinc=!is.na(d$ihbi)&d$ihbi==1, ihbbc=!is.na(d$ihbi)&d$ihbi==1,
                                        ihbihr=!is.na(d$ihbinc)&d$ihbinc==1, ihbisc=!is.na(d$ihbinc)&d$ihbinc==1, ihbihg=!is.na(d$ihbinc)&d$ihbinc==1,
                                        ihbina=!is.na(d$ihbinc)&d$ihbinc==1, ihbirf=!is.na(d$ihbinc)&d$ihbinc==1, ihbidk=!is.na(d$ihbinc)&d$ihbinc==1,
                                        rep(TRUE,nrow(d))
)
wave23_levels <- function(v) if(v=="ihrund") c("Strongly agree","Agree","Neither agree nor disagree","Disagree","Strongly disagree") else if(v=="ihbinc") c("Yes","No","Not applicable: replacement costs have not increased") else if(v%in%c("ihbise","ihbisp","ihbisw","ihbisg","ihbisr","ihbist","ihbiso","ihbisrf","ihbisdk","ihbice","ihbicp","ihbicu","ihbicr","ihbico","ihbicrf","ihbicdk","ihbihr","ihbisc","ihbihg","ihbina","ihbirf","ihbidk")) c("No","Yes") else c("Yes","No")
insurance_vars <- setdiff(wave23_vars,"ihrund")
# Resolve all insurance responses across the full Wave 23 household before subsetting.
# Valid repeated household answers must agree; conflicting answers become missing.
# ihrund raw codes: 1=strongly agree, 5=strongly disagree; min(raw) is maximum awareness.
resolve_household <- function(x,v) {
  u <- unique(x[!is.na(wave23_option(v,x))]); if(length(u)==1L) u else NA_real_
}
hh_values <- wave23 %>% filter(valid_household(household_id)) %>% group_by(household_id) %>%
  summarise(across(all_of(insurance_vars),~resolve_household(.x,cur_column())),
            ihrund=if(any(ihrund %in% 1:5)) min(ihrund[ihrund %in% 1:5]) else NA_real_,.groups="drop")
# Household membership can overlap between configurations, but not within one group.
stable23_hh <- stable23 %>% filter(valid_household(household_id)) %>% distinct(configuration,household_id) %>%
  left_join(hh_values,by="household_id",relationship="many-to-one")
stopifnot(!anyDuplicated(stable23_hh[c("configuration","household_id")]))
wave23_summary <- function(vars) bind_rows(lapply(vars,function(v) {
  bind_rows(lapply(c("Overall",names(paths)),function(g) {
    d <- stable23_hh %>% filter(configuration==g)
    eligible <- wave23_eligible(d,v); x <- wave23_option(v,d[[v]]); valid <- eligible & !is.na(x); lev <- wave23_levels(v)
    tibble(group=g,variable=v,question=unname(wave23_labels[v]),option=lev,
           n=vapply(lev,function(o) sum(valid & x==o,na.rm=TRUE),integer(1)),unit="unique household") %>%
      mutate(relevant_households=nrow(d),eligible_n=sum(eligible),valid_n=sum(valid),
             missing_n=eligible_n-valid_n,missing_pct=ifelse(eligible_n>0,100*missing_n/eligible_n,NA_real_),
             proportion=ifelse(valid_n>0,n/valid_n,NA_real_),percent=100*proportion)
  }))
}))
insurance_stats <- wave23_summary(insurance_vars)
awareness_stats <- wave23_summary("ihrund") %>% mutate(aggregation="Maximum valid awareness among all Wave 23 household members")
for(z in list(insurance_stats,awareness_stats)) {
  check <- z %>% group_by(group,variable) %>% summarise(count_ok=sum(n)==first(valid_n),.groups="drop")
  stopifnot(all(check$count_ok))
}
# Household insurance protection: include explicitly uninsured households as No.
# Exclude unknown/inapplicable insurance status and insured households with
# unknown responses to the relevant coverage question(s).
# Retain conditional rates among insured households for comparison.
# Overall counts unique households once; configurations may overlap.
insurance_coverage_summary <- stable23_hh %>%
  mutate(
    valid_insurance = ihbi %in% c(1, 2),
    insured = ihbi %in% 1,
    valid_flood = insured & (ihbifd %in% c(1, 2)),
    valid_rebuild = insured & (ihbic %in% c(1, 2)),
    flood_covered = insured & (ihbifd %in% 1),
    rebuild_covered = insured & (ihbic %in% 1),
    valid_both = valid_flood & valid_rebuild,
    both_covered = flood_covered & rebuild_covered
  ) %>%
  group_by(group = configuration) %>%
  summarise(
    total_households = n_distinct(household_id),
    valid_insurance_n = sum(valid_insurance),
    insured_households = sum(insured),
    valid_flood_n = sum(valid_flood),
    flood_covered_households = sum(flood_covered),
    valid_rebuild_n = sum(valid_rebuild),
    rebuild_covered_households = sum(rebuild_covered),
    valid_both_n = sum(valid_both),
    flood_and_rebuild_households = sum(both_covered),
    .groups = "drop"
  ) %>%
  mutate(
    insurance_unavailable_n = total_households - valid_insurance_n,
    uninsured_households = valid_insurance_n - insured_households,
    flood_missing_n = insured_households - valid_flood_n,
    rebuild_missing_n = insured_households - valid_rebuild_n,
    both_missing_n = insured_households - valid_both_n,
    flood_status_n = valid_flood_n + uninsured_households,
    rebuild_status_n = valid_rebuild_n + uninsured_households,
    both_status_n = valid_both_n + uninsured_households,
    insured_percent = ifelse(valid_insurance_n > 0,
                             100 * insured_households / valid_insurance_n, NA_real_),
    flood_covered_percent = ifelse(flood_status_n > 0,
                                   100 * flood_covered_households / flood_status_n, NA_real_),
    rebuild_covered_percent = ifelse(rebuild_status_n > 0,
                                     100 * rebuild_covered_households / rebuild_status_n, NA_real_),
    flood_and_rebuild_percent = ifelse(both_status_n > 0,
                                       100 * flood_and_rebuild_households / both_status_n, NA_real_),
    flood_among_insured_percent = ifelse(valid_flood_n > 0,
                                         100 * flood_covered_households / valid_flood_n, NA_real_),
    rebuild_among_insured_percent = ifelse(valid_rebuild_n > 0,
                                           100 * rebuild_covered_households / valid_rebuild_n, NA_real_),
    both_among_insured_percent = ifelse(valid_both_n > 0,
                                        100 * flood_and_rebuild_households / valid_both_n, NA_real_)
  ) %>%
  select(group, total_households,
         valid_insurance_n, insured_households, insured_percent,
         flood_status_n, flood_covered_households, flood_covered_percent,
         rebuild_status_n, rebuild_covered_households, rebuild_covered_percent,
         both_status_n, flood_and_rebuild_households, flood_and_rebuild_percent,
         valid_flood_n, flood_among_insured_percent,
         valid_rebuild_n, rebuild_among_insured_percent,
         valid_both_n, both_among_insured_percent,
         insurance_unavailable_n, uninsured_households, flood_missing_n,
         rebuild_missing_n, both_missing_n) %>%
  arrange(match(group, c("Overall", names(paths))))

# Validate unique household counts and nested eligibility/coverage counts.
stopifnot(
  !anyDuplicated(stable23_hh[c("configuration", "household_id")]),
  all(with(insurance_coverage_summary,
           insured_households <= valid_insurance_n &
             valid_insurance_n <= total_households &
             flood_status_n == total_households - insurance_unavailable_n - flood_missing_n &
             rebuild_status_n == total_households - insurance_unavailable_n - rebuild_missing_n &
             both_status_n == total_households - insurance_unavailable_n - both_missing_n &
             flood_status_n <= valid_insurance_n &
             rebuild_status_n <= valid_insurance_n &
             both_status_n <= pmin(flood_status_n, rebuild_status_n) &
             flood_covered_households <= valid_flood_n &
             valid_flood_n <= insured_households &
             rebuild_covered_households <= valid_rebuild_n &
             valid_rebuild_n <= insured_households &
             valid_both_n <= pmin(valid_flood_n, valid_rebuild_n) &
             flood_and_rebuild_households <= pmin(valid_both_n,
                                                  flood_covered_households, rebuild_covered_households)))
)


# =============================================================================
# 6.15 Hawkesbury–Nepean Valley case analysis
# =============================================================================
# Hawkesbury–Nepean Valley focus LGAs.
hn_names <- c("Hawkesbury","Penrith","Blacktown","The Hills Shire")
hn_lgas <- lga_names %>% filter(lga_name %in% hn_names)
hn_expected <- c(Hawkesbury=13800,Penrith=16350,Blacktown=10750,`The Hills Shire`=17420)
if(nrow(hn_lgas)!=4 || anyDuplicated(hn_lgas$lga_code) || !setequal(hn_lgas$lga_code,unname(hn_expected))) stop("Hawkesbury–Nepean LGA name/code lookup failed validation.")
episode_base <- fsqca %>% mutate(person_id=as.character(person_id),
                                 origin_risk_class=ifelse(THREAT >= .5,"High","Low"),
                                 destination_risk_class=ifelse(HIGH_DEST_RISK >= .5,"High","Low"),
                                 risk_transition=paste0(substr(origin_risk_class,1,1),substr(destination_risk_class,1,1)),
                                 risk_change=risk_destination_move_year-risk_origin_move_year)
# Reuse the upstream LGA risk summary unchanged and actual episode scores from the
# calibrated/processed files. No independent ABS z-scores, interpolation or calibration.
all_risk_summary <- read_excel(file.path(INPUT_DIR,"risk_summary.xlsx"),sheet="risk_summary") %>% mutate(lga_code=as.numeric(lga_code))
stopifnot(!anyDuplicated(all_risk_summary$lga_code))
risk_focus <- all_risk_summary %>% filter(lga_code %in% hn_lgas$lga_code) %>% select(-lga_name)
hn_origin <- episode_base %>% filter(orig_area %in% hn_lgas$lga_code) %>% group_by(lga_code=orig_area) %>% summarise(
  origin_episodes=n(),mean_origin_move_risk=mean(risk_origin_move_year),min_origin_move_risk=min(risk_origin_move_year),max_origin_move_risk=max(risk_origin_move_year),
  mean_origin_risk_membership=mean(THREAT),mean_origin_attractiveness=mean(origin_attractiveness),mean_origin_opportunity_membership=mean(ORIGIN_OPPORTUNITY),
  mean_capitals=mean(capitals),mean_threat_appraisal=mean(det_threat_appraisal),mean_coping_capacity=mean(det_coping_appraisal),.groups="drop")
hn_destination <- episode_base %>% filter(dest_area %in% hn_lgas$lga_code) %>% group_by(lga_code=dest_area) %>% summarise(
  destination_episodes=n(),mean_destination_move_risk=mean(risk_destination_move_year),min_destination_move_risk=min(risk_destination_move_year),max_destination_move_risk=max(risk_destination_move_year),
  mean_destination_risk_membership=mean(HIGH_DEST_RISK),mean_destination_attractiveness=mean(destination_attractiveness),mean_destination_opportunity_membership=mean(DESTINATION_OPPORTUNITY),.groups="drop")
# Exact raw LGA scores, when the upstream processed episodes give one unique value.
# If upstream values differ over time or across roles, do not invent a static score.
upstream_opportunity <- bind_rows(
  raw %>% transmute(lga_code=orig_area,opportunity=origin_attractiveness),
  raw %>% transmute(lga_code=dest_area,opportunity=destination_attractiveness)) %>%
  filter(lga_code %in% hn_lgas$lga_code,is.finite(opportunity)) %>%
  group_by(lga_code) %>% summarise(upstream_opportunity_distinct_n=n_distinct(opportunity),
    upstream_lga_opportunity=if(n_distinct(opportunity)==1L) first(opportunity) else NA_real_,.groups="drop")
hn_characteristics <- hn_lgas %>% left_join(risk_focus,by="lga_code",relationship="one-to-one") %>%
  left_join(upstream_opportunity,by="lga_code",relationship="one-to-one") %>%
  left_join(hn_origin,by="lga_code",relationship="one-to-one") %>% left_join(hn_destination,by="lga_code",relationship="one-to-one") %>%
  mutate(across(c(origin_episodes,destination_episodes,upstream_opportunity_distinct_n),~coalesce(.x,0L)),
         risk_full_exclusion=risk_thresholds[1],risk_crossover=risk_thresholds[2],risk_full_inclusion=risk_thresholds[3],
         opportunity_source="Observed upstream episode scores; no reconstructed LGA calibration")
configuration_case_classification <- cfg %>% select(person_id,year_move,configuration,configuration_expression,configuration_membership,outcome_membership,case_classification,starts_with("truth_table_"),sufficiency_deviation)
hn_case_base <- episode_base %>% filter(orig_area%in%hn_lgas$lga_code|dest_area%in%hn_lgas$lga_code)
hn_case_level <- hn_case_base %>% left_join(configuration_case_classification,by=c("person_id","year_move"),relationship="one-to-many") %>%
  mutate(configuration=replace_na(configuration,"Unmatched"),case_classification=replace_na(case_classification,"Unmatched")) %>%
  left_join(lga_names %>% rename(orig_area=lga_code,origin_lga_name=lga_name),by="orig_area",relationship="many-to-one") %>%
  left_join(lga_names %>% rename(dest_area=lga_code,destination_lga_name=lga_name),by="dest_area",relationship="many-to-one") %>%
  select(person_id,year_move,origin_lga_name,destination_lga_name,configuration,configuration_expression,case_classification,
         risk_origin_move_year,risk_destination_move_year,risk_change,origin_risk_class,destination_risk_class,risk_transition,
         configuration_membership,outcome_membership,starts_with("truth_table_"),sufficiency_deviation,capitals,det_coping_appraisal,det_threat_appraisal,origin_attractiveness,
         destination_attractiveness,distance_km)

# =============================================================================
# 6.16 Preference distributions and measurement lag
# =============================================================================
# Preference distributions and measurement lag, using valid-response denominators.
pct_valid <- function(x,values) if(any(!is.na(x))) 100*sum(x %in% values)/sum(!is.na(x)) else NA_real_
mean_valid <- function(x) if(any(!is.na(x))) mean(x,na.rm=TRUE) else NA_real_
median_valid <- function(x) if(any(!is.na(x))) median(x,na.rm=TRUE) else NA_real_
pref_stats <- dat %>% select(person_id,year_move,configuration) %>%
  left_join(case_level %>% select(person_id,year_move,residential_preference_code,residential_preference_year,general_risk_preference,general_risk_preference_year),
            by=c("person_id","year_move"),relationship="many-to-one") %>%
  group_by(group=configuration) %>% summarise(
    residential_preference_n=sum(!is.na(residential_preference_code)),
    residential_preference_pct=100*residential_preference_n/n(),
    strong_preference_stay_pct=pct_valid(residential_preference_code,1),
    moderate_preference_stay_pct=pct_valid(residential_preference_code,2),
    neutral_preference_pct=pct_valid(residential_preference_code,3),
    moderate_preference_leave_pct=pct_valid(residential_preference_code,4),
    strong_preference_leave_pct=pct_valid(residential_preference_code,5),
    preference_stay_pct=pct_valid(residential_preference_code,1:2),
    preference_leave_pct=pct_valid(residential_preference_code,4:5),
    residential_preference_mean_lag=mean_valid(year_move-residential_preference_year),
    residential_preference_median_lag=median_valid(year_move-residential_preference_year),
    general_risk_preference_n=sum(!is.na(general_risk_preference)),
    general_risk_preference_pct=100*general_risk_preference_n/n(),
    general_risk_preference_mean=mean_valid(general_risk_preference),
    general_risk_preference_median=median_valid(general_risk_preference),
    general_risk_preference_mean_lag=mean_valid(year_move-general_risk_preference_year),
    general_risk_preference_median_lag=median_valid(year_move-general_risk_preference_year),.groups="drop")
# Consolidate descriptors by configuration, preserving distinct denominators.
additional_stats <- additional_stats %>%
  left_join(age_stats %>% rename(age_episode_n=n), by="group", relationship="one-to-one") %>%
  left_join(distance_stats %>% select(group, valid_distance_n, missing_distance_n, missing_distance_pct), by="group", relationship="one-to-one") %>%
  left_join(insurance_coverage_summary, by="group", relationship="one-to-one") %>%
  left_join(pref_stats,by="group",relationship="one-to-one")


# =============================================================================
# 6.17 Joint behavioral profiles
# =============================================================================
# Joint behavioural profiles: one record per Wave 23 household within each configuration.
# Risk appetite = maximum valid pre-move score among eligible stable migrant members,
# constructed once per household before configuration selection (5 is not a risk taker).
hh_risk <- stable23_cases %>% filter(valid_household(household_id)) %>%
  left_join(case_level %>% select(person_id,year_move,general_risk_preference),
            by=c("person_id","year_move"),relationship="one-to-one") %>%
  group_by(household_id) %>% summarise(
    risk_score=if(any(general_risk_preference %in% 0:10))
      max(general_risk_preference[general_risk_preference %in% 0:10]) else NA_real_,.groups="drop")
profiles <- stable23_hh %>% left_join(hh_risk,by="household_id",relationship="many-to-one") %>%
  transmute(configuration,household_id,
    risk_awareness=case_when(ihrund %in% 1:2 ~ "High", ihrund %in% 3:5 ~ "Low"),
    flood_protection=case_when(ihbi %in% 1 & ihbifd %in% 1 ~ "Yes",
                               ihbi %in% 2 | (ihbi %in% 1 & ihbifd %in% 2) ~ "No"),
    risk_taker=case_when(risk_score %in% 6:10 ~ "Yes", risk_score %in% 0:5 ~ "No"))
profile_denominators <- profiles %>% group_by(configuration) %>% summarise(
  total_households=n(),valid_households=sum(complete.cases(risk_awareness,flood_protection,risk_taker)),.groups="drop")
profile_stats <- expand_grid(configuration=c("Overall",names(paths)),risk_awareness=c("High","Low"),
                             flood_protection=c("Yes","No"),risk_taker=c("Yes","No")) %>%
  left_join(profiles %>% filter(complete.cases(risk_awareness,flood_protection,risk_taker)) %>%
              count(configuration,risk_awareness,flood_protection,risk_taker),
            by=c("configuration","risk_awareness","flood_protection","risk_taker"),relationship="one-to-one") %>%
  left_join(profile_denominators,by="configuration",relationship="many-to-one") %>%
  mutate(across(c(n,total_households,valid_households),~coalesce(.x,0L)),
         excluded_households=total_households-valid_households,
         percent=ifelse(valid_households>0,100*n/valid_households,NA_real_),
         coverage_percent=ifelse(total_households>0,100*valid_households/total_households,NA_real_))
profile_check <- profile_stats %>% group_by(configuration) %>% summarise(
  ok=n()==8L & sum(n)==first(valid_households) & first(valid_households)<=first(total_households),.groups="drop")
stopifnot(!anyDuplicated(profiles[c("configuration","household_id")]),all(profile_check$ok))


# =============================================================================
# 6.18 Export supplementary results
# =============================================================================
write_xlsx(list(
  Case_level_data = case_level,
  Capital_comparison = capital_stats,
  Reason_for_moving = reason_stats,
  Reason_categories = reason_category_stats,
  Housing_tenure = tenure_stats,
  Employment = employment_stats,
  Financial_changes = financial_stats,
  Additional_descriptors = additional_stats,
  Move_context = move_context_stats,
  Insurance = insurance_stats,
  Risk_Awareness = awareness_stats,
  Behavioural_profiles = profile_stats,
  Hawkesbury_Nepean_Valley_LGA = hn_characteristics,
  Hawkesbury_Nepean_Valley_Case = hn_case_level,
  Config_case_classification = configuration_case_classification,
  Typical_deviant_summary = typical_deviant_stats
), OUT)
cat("Written:", OUT, "\n")

# Record the actual runtime environment (private output, not an analytical input).
writeLines(capture.output(sessionInfo()), file.path(OUTPUT_DIR, "sessionInfo_post_analysis.txt"))
