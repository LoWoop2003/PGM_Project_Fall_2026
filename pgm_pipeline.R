
# 0. SETUP ====================================================================

suppressPackageStartupMessages({
  library(DBI)
  library(duckdb)
  library(bnlearn)
  library(pROC)
})

# saves intermediate steps
# clear folder before starting a new run!!!
dir.create("results/checkpoints", showWarnings = FALSE, recursive = TRUE)

set.seed(2026)

# NOTE: adjust path to your machine
if (file.exists("config/paths.R")) {
  source("config/paths.R")
} else {
  MIMIC_DEMO_DIR <- "C:/mimic/mimic-iv-clinical-database-demo-2.2"
  MIMIC_FULL_DIR <- "C:/mimic/mimiciv/3.1" # access via physionet -> credentialing necessary
  DB_DEMO_PATH   <- "C:/mimic/mimiciv_demo.duckdb"
  DB_FULL_PATH   <- "C:/mimic/mimiciv_3.1.duckdb"
  DATASET        <- "demo"
}
mimic_dir <- if (DATASET == "demo") MIMIC_DEMO_DIR else MIMIC_FULL_DIR
db_path   <- if (DATASET == "demo") DB_DEMO_PATH   else DB_FULL_PATH
dir.create("results", showWarnings = FALSE)

# OUTCOME PARAMETERS
MAP_ITEMIDS  <- c(220181, 220052, 225312)
WINDOW_START <- 48
WINDOW_END   <- 72
THRESHOLD    <- 65        # hypotension: hourly median MAP < 65 mmHg
MIN_HOURS    <- 12        

# MODEL PARAMETERS
SPLIT      <- c(train = 0.85, test = 0.15)
ALPHA      <- 0.05        # significance level of the CI tests in PC-stable
EM_ITER    <- 5           # converged after 3 iterations M2 (BN, DBN)
# SEM_ITER will be set to 20 for follow-up 
SEM_ITER   <- 5           # reached the 5 iterations on M3 (did not converge)
# LW_SAMPLE from 5000 -> 1000 for test run 
LW_SAMPLES <- 5000        # likelihood-weighting samples per prediction
N_BOOT     <- 500         # bootstrap samples for the 95% CIs

# PREDICTOR VARIABLES
# bounds: vital signs from mimic-code vitalsign.sql, labs from Harutyunyan et al. (2019)
VARIABLES <- data.frame(
  variable = c("heart_rate", "map", "map", "map", "resp_rate", "resp_rate",
               "temperature", "temperature", "creatinine", "ph", "lactate", "bilirubin"),
  source   = c(rep("chart", 8), rep("lab", 4)),
  itemid   = c(220045, 220181, 220052, 225312, 220210, 224690,
               223761, 223762, 50912, 50820, 50813, 50885),
  lower    = c(0, 0, 0, 0, 0, 0, 70, 10, 0, 6.3, 0, 0),
  upper    = c(300, 300, 300, 300, 70, 70, 120, 50, 66, 10, 33, 66)
)
DYN_VARS <- unique(VARIABLES$variable)

# CLINICAL THERESHOLDS FOR DISCRETIZATION (S. Sources in GitHub Gist)

CUTS <- list(
  age = list(
    cuts = c(65, 80),
    labels = c("<65", "65-79", "80+")
  ),
  heart_rate = list(
    cuts = c(60, 100),
    labels = c("low", "normal", "high")
  ),
  map = list(
    cuts = 65,
    labels = c("below_65", "at_least_65")
  ),
  resp_rate = list(
    cuts = c(12, 21),
    labels = c("low", "reference", "high")
  ),
  temperature = list(
    cuts = c(36.1, 38.1),
    labels = c("low", "reference", "high")
  ),
  ph = list(
    cuts = c(7.35, 7.46),
    labels = c("low", "normal", "high")
  ),
  creatinine = list(
    cuts = 1.3,
    labels = c("not_elevated", "elevated")
  ),
  lactate = list(
    cuts = 2.1,
    labels = c("not_elevated", "elevated")
  ),
  bilirubin = list(
    cuts = 1.3,
    labels = c("not_elevated", "elevated")
  )
)

TARGET <- "hypotension"


# 1. DATABASE (only once) ======================================================


TABLES <- list(
  hosp = c("patients", "services", "labevents"),
  icu  = c("icustays", "chartevents")
)

# selects only the row we need for our research question                    
FILTER <- list(                                                       
  chartevents = paste(unique(c(MAP_ITEMIDS,                           
                               VARIABLES$itemid[VARIABLES$source == "chart"])), collapse = ", "),
  labevents   = paste(unique(VARIABLES$itemid[VARIABLES$source == "lab"]),
                      collapse = ", ")                                
)                                                                     

if (!file.exists(db_path)) {
  tmp_path <- paste0(db_path, ".tmp")
  if (file.exists(tmp_path)) file.remove(tmp_path)
  message("Building DuckDB database: ", db_path)
  con <- dbConnect(duckdb(), dbdir = tmp_path)
  dbExecute(con, "SET disabled_compression_methods = 'roaring'")
  for (module in names(TABLES)) {
    dbExecute(con, sprintf("CREATE SCHEMA IF NOT EXISTS %s", module))
    for (tab in TABLES[[module]]) {
      f <- file.path(mimic_dir, module, paste0(tab, ".csv.gz"))
      if (!file.exists(f)) stop("File not found: ", f)
      message("  loading ", module, ".", tab, "  (", format(Sys.time(), "%H:%M"), ")")
      where <- if (tab %in% names(FILTER))                            
        sprintf(" WHERE itemid IN (%s)", FILTER[[tab]]) else ""       
      dbExecute(con, sprintf(
        "CREATE OR REPLACE TABLE %s.%s AS
           SELECT * FROM read_csv('%s', header = true, sample_size = -1)%s",
        module, tab, normalizePath(f, winslash = "/"), where))       
    }
  }
  dbDisconnect(con, shutdown = TRUE)
  file.rename(tmp_path, db_path)
}

con <- dbConnect(duckdb(), db_path, read_only = FALSE)
dbExecute(con, "SET disabled_compression_methods = 'roaring'")


# 2. COHORT ===================================================================
# adults, first ICU stay per admission, ICU stay > 48 h; trauma only flagged (D3)

dbExecute(con, "
  CREATE OR REPLACE TABLE cohort AS
  WITH stays AS (
    SELECT i.subject_id, i.hadm_id, i.stay_id, i.intime, i.outtime, i.first_careunit,
           date_diff('minute', i.intime, i.outtime) / 60.0 AS los_hours,
           p.gender,
           p.anchor_age + (year(i.intime) - p.anchor_year) AS age,
           ROW_NUMBER() OVER (PARTITION BY i.hadm_id ORDER BY i.intime) AS stay_seq
    FROM icu.icustays i
    JOIN hosp.patients p ON i.subject_id = p.subject_id
  ),
  trauma AS (
    SELECT s.stay_id,
           MAX(CASE WHEN sv.curr_service IN ('TRAUM', 'TSURG') THEN 1 ELSE 0 END) AS is_trauma
    FROM stays s
    LEFT JOIN hosp.services sv ON s.hadm_id = sv.hadm_id AND sv.transfertime <= s.intime
    GROUP BY s.stay_id
  )
  SELECT s.*, t.is_trauma
  FROM stays s JOIN trauma t ON s.stay_id = t.stay_id
  WHERE s.age >= 18 AND s.stay_seq = 1 AND s.los_hours > 48
")
print(dbGetQuery(con, "SELECT COUNT(*) AS n_cohort, SUM(is_trauma) AS n_trauma FROM cohort"))


#####################################################################################
# SUBSET TO CHECK (NA = full run) FOR TESTRUN ON FULL DATA 
# access to full data via physionet (credentialing necessary)


SUBSET_N <- NA
if (!is.na(SUBSET_N)) {
  dbExecute(con, sprintf("
    CREATE OR REPLACE TABLE cohort AS
    SELECT * FROM cohort USING SAMPLE reservoir(%d ROWS) REPEATABLE (2026)", SUBSET_N))
  print(dbGetQuery(con, "SELECT COUNT(*) AS n_subset, SUM(is_trauma) AS n_trauma FROM cohort"))
}


# 3. OUTCOME ==================================================================
# hypotension = >= 2 consecutive hourly medians of MAP < 65 in (48, 72] h

dbExecute(con, sprintf("
  CREATE OR REPLACE TABLE outcome AS
  WITH map_raw AS (
    SELECT c.stay_id, c.valuenum AS map,
           date_diff('minute', co.intime, c.charttime) / 60.0 AS hours
    FROM icu.chartevents c
    JOIN cohort co ON c.stay_id = co.stay_id
    WHERE c.itemid IN (%s) AND c.charttime <= co.outtime
      AND c.valuenum > 0 AND c.valuenum < 300
  ),
  hourly AS (
    SELECT stay_id, CAST(CEIL(hours) AS INTEGER) AS hour, MEDIAN(map) AS map
    FROM map_raw
    WHERE hours > %d AND hours <= %d
    GROUP BY 1, 2
  ),
  flagged AS (
    SELECT stay_id, hour, map < %d AS low,
           LAG(hour)       OVER (PARTITION BY stay_id ORDER BY hour) AS prev_hour,
           LAG(map < %d)   OVER (PARTITION BY stay_id ORDER BY hour) AS prev_low
    FROM hourly
  ),
  per_stay AS (
    SELECT stay_id, COUNT(*) AS n_hours,
           MAX(CASE WHEN low AND prev_low AND hour - prev_hour = 1 THEN 1 ELSE 0 END) AS hypotension
    FROM flagged GROUP BY stay_id
  )
  SELECT co.stay_id,
         COALESCE(p.n_hours, 0)     AS n_hours,
         COALESCE(p.hypotension, 0) AS hypotension,
         (COALESCE(p.hypotension, 0) = 1 OR COALESCE(p.n_hours, 0) >= %d) AS eligible
  FROM cohort co LEFT JOIN per_stay p ON co.stay_id = p.stay_id
",
                       paste(MAP_ITEMIDS, collapse = ", "), WINDOW_START, WINDOW_END,
                       THRESHOLD, THRESHOLD, MIN_HOURS))
print(dbGetQuery(con, "SELECT COUNT(*) AS n, SUM(hypotension) AS n_hypo,
                              SUM(CASE WHEN eligible THEN 1 ELSE 0 END) AS n_eligible FROM outcome"))


# 4. FEATURES =================================================================
# last value per variable in X1 = [0, 24] h and X2 = (24, 48] h

ids <- function(src) paste(VARIABLES$itemid[VARIABLES$source == src], collapse = ", ")

vals <- dbGetQuery(con, sprintf("
  SELECT c.stay_id, c.itemid, c.charttime, c.valuenum,
         date_diff('minute', co.intime, c.charttime) / 60.0 AS hours
  FROM icu.chartevents c JOIN cohort co ON c.stay_id = co.stay_id
  WHERE c.itemid IN (%s) AND c.valuenum IS NOT NULL
    AND date_diff('minute', co.intime, c.charttime) BETWEEN 0 AND 48 * 60
  UNION ALL
  SELECT co.stay_id, l.itemid, l.charttime, l.valuenum,
         date_diff('minute', co.intime, l.charttime) / 60.0 AS hours
  FROM hosp.labevents l JOIN cohort co ON l.hadm_id = co.hadm_id
  WHERE l.itemid IN (%s) AND l.valuenum IS NOT NULL
    AND date_diff('minute', co.intime, l.charttime) BETWEEN 0 AND 48 * 60
", ids("chart"), ids("lab")))

# plausibility filter, then Fahrenheit -> Celsius
vals <- merge(vals, VARIABLES[, c("itemid", "variable", "lower", "upper")], by = "itemid")
vals <- vals[vals$valuenum > vals$lower & vals$valuenum < vals$upper, ]
is_f <- vals$itemid == 223761
vals$valuenum[is_f] <- (vals$valuenum[is_f] - 32) / 1.8

# last value per stay, variable and window (ties at the same charttime -> mean)
vals$window <- ifelse(vals$hours <= 24, 1, 2)
last_time <- aggregate(charttime ~ stay_id + variable + window, data = vals, FUN = max)
last_vals <- merge(vals, last_time, by = c("stay_id", "variable", "window", "charttime"))
last_vals <- aggregate(valuenum ~ stay_id + variable + window, data = last_vals, FUN = mean)

# wide format: one row per stay, columns like map_1, map_2
last_vals$column <- paste0(last_vals$variable, "_", last_vals$window)
wide <- reshape(last_vals[, c("stay_id", "column", "valuenum")],
                idvar = "stay_id", timevar = "column", direction = "wide")
names(wide) <- sub("valuenum.", "", names(wide), fixed = TRUE)

X1 <- paste0(DYN_VARS, "_1")
X2 <- paste0(DYN_VARS, "_2")
for (col in setdiff(c(X1, X2), names(wide))) wide[[col]] <- NA_real_   # never observed

features <- dbGetQuery(con, "
  SELECT co.subject_id, co.stay_id, co.age, co.gender, o.hypotension, o.eligible
  FROM cohort co JOIN outcome o ON co.stay_id = o.stay_id")
features <- merge(features, wide, by = "stay_id", all.x = TRUE)
features <- features[features$eligible, c("subject_id", "stay_id", "age", "gender",
                                          X1, X2, TARGET)]
dbWriteTable(con, "features", features, overwrite = TRUE)
dbDisconnect(con, shutdown = TRUE)

cat("\nModel data:", nrow(features), "stays,", sum(features$hypotension), "hypotensive\n")
cat("Missingness (%):\n")
print(round(100 * colMeans(is.na(features[, c(X1, X2)])), 1))

# [INTERMEDIATE STEP]
saveRDS(features, "results/checkpoints/features.rds")

# 5. PATIENT-LEVEL SPLIT 85/15 ===============================================

set.seed(2026)

patients <- sample(unique(features$subject_id))
n_p      <- length(patients)
cut_1    <- round(SPLIT["train"] * n_p)
split_of <- setNames(rep(c("train", "test"), c(cut_1, n_p - cut_1)), patients)
features$split <- split_of[as.character(features$subject_id)]

raw <- split(features, features$split)
print(sapply(raw, function(d) c(n = nrow(d), n_hypo = sum(d$hypotension))))


# 6. M1 IMPUTATION (numeric, before discretization, training data only) =======
# BN : median of X2 in the training data
# DBN: LOCF (X2 missing -> X1 of same stay), then medians of X1 / X2 for the rest
# Test data are NOT imputed: missing predictors are marginalized at prediction.

med_1 <- sapply(raw$train[X1], median, na.rm = TRUE)
med_2 <- sapply(raw$train[X2], median, na.rm = TRUE)

impute_median <- function(d, cols, med) {
  for (col in cols) d[[col]][is.na(d[[col]])] <- med[[col]]
  d
}
impute_locf <- function(d) {
  for (v in DYN_VARS) {
    x1 <- paste0(v, "_1"); x2 <- paste0(v, "_2")
    d[[x2]] <- ifelse(is.na(d[[x2]]), d[[x1]], d[[x2]])  
  }
  d <- impute_median(d, X1, med_1)                         
  impute_median(d, X2, med_2)                             
}

train_m1_bn  <- impute_median(raw$train, X2, med_2)
train_m1_dbn <- impute_locf(raw$train)


# 7. DISCRETIZATION ===========================================================

discretize_df <- function(d) {
  out <- data.frame(
    age    = cut(d$age, c(-Inf, CUTS$age$cuts, Inf), CUTS$age$labels, right = FALSE),
    gender = factor(d$gender, levels = c("F", "M"))
  )
  for (col in c(X1, X2)) {
    th <- CUTS[[sub("_[12]$", "", col)]]
    out[[col]] <- cut(d[[col]], c(-Inf, th$cuts, Inf), th$labels, right = FALSE)
  }
  out[[TARGET]] <- factor(ifelse(d$hypotension == 1, "yes", "no"), levels = c("no", "yes"))
  out
}

disc <- lapply(raw, discretize_df)          # with NA (for PC, M2, M3, test)
m1_bn_data  <- discretize_df(train_m1_bn)   # complete (M1, BN)
m1_dbn_data <- discretize_df(train_m1_dbn)  # complete (M1, DBN)

# [INTERMEDIATE STEP]
saveRDS(list(raw = raw, disc = disc, m1_bn_data = m1_bn_data, m1_dbn_data = m1_dbn_data),
        "results/checkpoints/prepared.rds")


# 8. NETWORK CLASSES, BLACKLIST, REFERENCE STRUCTURE ==========================
# tiers: static -> slice 1 -> slice 2 -> outcome
#   no edges into static nodes, no edges from slice 2 to slice 1,
#   no edges out of the outcome, within-slice edges are allowed (acyclic)

STATIC <- c("age", "gender")
networks <- list(
  BN  = list(tiers = list(STATIC, X2, TARGET)),
  DBN = list(tiers = list(STATIC, X1, X2, TARGET))
)
for (nm in names(networks)) {
  tiers <- networks[[nm]]$tiers
  networks[[nm]]$nodes     <- unlist(tiers)
  networks[[nm]]$blacklist <- tiers2blacklist(tiers)
}

# PC-stable on the incomplete training data (locally complete observations).
# CPDAG -> DAG: consistent extension; if none exists (conflicting v-structures),
# keep only the PC skeleton and orient all edges by the a priori node order.
learn_reference <- function(net) {
  d    <- disc$train[, net$nodes]
  pdag <- pc.stable(d, blacklist = net$blacklist, alpha = ALPHA)
  tryCatch(cextend(pdag), error = function(e) {
    message(
      "cextend failed: ", conditionMessage(e),
      "\nFallback: skeleton oriented by node order"
    )
    pdag2dag(skeleton(pdag), ordering = net$nodes)
  })
}

# 9. MODELS ===================================================================

##### NEW:
# BAYES INSTEAD OF MLE TO FIX ZERO PROBABILITIES 
ISS <- 1

fit_bayes <- function(dag, d) {
  bn.fit(dag, d, method = "bayes", iss = ISS)
}

train_m1 <- function(dag, data_imputed) fit_bayes(dag, data_imputed)

train_m2 <- function(dag, d) {
  bn.fit(dag, d, method = "hard-em",
         impute = "bayes-lw", max.iter = EM_ITER,
         fit = "bayes", fit.args = list(iss = ISS),
         start = fit_bayes(dag, d))
}

train_m3 <- function(dag, d, blacklist) {
  sem <- structural.em(d,
                       maximize = "hc",
                       maximize.args = list(blacklist = blacklist, score = "bic"),
                       fit = "bayes", fit.args = list(iss = ISS),
                       impute = "bayes-lw",
                       max.iter = SEM_ITER,
                       start = fit_bayes(dag, d),
                       return.all = TRUE)
  sem$fitted
}

predict_prob <- function(fit, d) {
  pred <- setdiff(names(d), TARGET)
  keys <- apply(d[, pred, drop = FALSE], 1, paste, collapse = "|")
  uniq <- !duplicated(keys)
  p_uniq <- sapply(which(uniq), function(i) {
    row <- d[i, pred, drop = FALSE]
    obs <- pred[!is.na(unlist(row))]
    ev  <- if (length(obs) == 0) TRUE else
      setNames(lapply(obs, function(v) as.character(row[[v]])), obs)
    s <- tryCatch(
      cpdist(fit, nodes = TARGET, evidence = ev, method = "lw", n = LW_SAMPLES),
      error = function(e) NULL)
    if (is.null(s)) return(NA_real_)          # Evidenz unmöglich
    w <- attr(s, "weights"); if (is.null(w)) w <- rep(1, nrow(s))
    if (sum(w) == 0) return(NA_real_)
    sum(w[s[[TARGET]] == "yes"]) / sum(w)
  })
  p_uniq[match(keys, keys[uniq])]
}


# 10. EVALUATION ==============================================================

auprc <- function(y, p) {               # average precision
  o <- order(p, decreasing = TRUE); y <- y[o]
  if (sum(y) == 0) return(NA_real_)
  sum((cumsum(y) / seq_along(y))[y == 1]) / sum(y)
}
auroc <- function(y, p) {
  if (length(unique(y)) < 2) return(NA_real_)
  as.numeric(auc(roc(y, p, quiet = TRUE, direction = "<")))
}
cal_coef <- function(y, p) {            # calibration intercept and slope
  lp <- qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6))
  if (length(unique(y)) < 2) return(c(NA_real_, NA_real_))
  c(coef(glm(y ~ offset(lp), family = binomial))[1],
    coef(glm(y ~ lp, family = binomial))[2])
}
metrics <- function(y, p) {
  cc <- suppressWarnings(cal_coef(y, p))
  c(auroc = auroc(y, p), auprc = auprc(y, p), brier = mean((p - y)^2),
    cal_intercept = cc[[1]], cal_slope = cc[[2]])
}
boot_ci <- function(y, p) {
  b <- replicate(N_BOOT, { i <- sample(length(y), replace = TRUE)
  suppressWarnings(metrics(y[i], p[i])) })
  apply(b, 1, quantile, probs = c(0.025, 0.975), na.rm = TRUE)
}
complexity <- function(fit) {
  c(nodes = length(nodes(fit)), edges = narcs(bn.net(fit)), params = nparams(fit),
    max_parents = max(sapply(nodes(fit), function(n) length(parents(fit, n)))))
}

results <- list(); fits <- list(); calib <- list()

for (net_name in names(networks)) {
  net <- networks[[net_name]]
  cat("\n==========", net_name, "==========\n")
  
  t_ref <- system.time(dag_ref <- learn_reference(net))[["elapsed"]]
  cat("Reference structure:", narcs(dag_ref), "arcs, parents of outcome:",
      paste(parents(dag_ref, TARGET), collapse = ", "), "\n")
  
  m1_data <- if (net_name == "BN") m1_bn_data else m1_dbn_data
  train_d <- disc$train[, net$nodes]
  
  trainers <- list(
    M1 = function() train_m1(dag_ref, m1_data[, net$nodes]),
    M2 = function() train_m2(dag_ref, train_d),
    M3 = function() train_m3(dag_ref, train_d, net$blacklist)
  )
  
  for (m in names(trainers)) {
    set.seed(2026)
    
    ckpt <- sprintf("results/checkpoints/fit_%s_%s.rds", net_name, m)
    if (file.exists(ckpt)) {
      saved <- readRDS(ckpt); fit <- saved$fit; t_train <- saved$t_train
      cat(m, "loaded from checkpoint\n")
    } else {
      set.seed(2026)
      t_train <- system.time(fit <- trainers[[m]]())[["elapsed"]]
      saveRDS(list(fit = fit, t_train = t_train), ckpt)
    }
    fits[[paste(net_name, m)]] <- fit
    
    for (s in "test") {
      d <- disc[[s]][, net$nodes]
      y <- as.integer(d[[TARGET]] == "yes")
      set.seed(2026)
      t_pred <- system.time(p <- predict_prob(fit, d))[["elapsed"]]
      n_na <- sum(is.na(p))
      if (n_na > 0) p[is.na(p)] <- mean(as.integer(disc$train[[TARGET]] == "yes"))
      
      met <- metrics(y, p)
      ci  <- boot_ci(y, p)
      results[[paste(net_name, m, s)]] <- data.frame(
        network = net_name, method = m, set = s, n = length(y), n_events = sum(y),
        metric = names(met), value = round(met, 4),
        ci_low = round(ci[1, names(met)], 4), ci_high = round(ci[2, names(met)], 4),
        train_sec = round(t_train + t_ref, 2), predict_sec = round(t_pred, 2),
        t(complexity(fit)), impossible_evidence = n_na, row.names = NULL)
      saveRDS(results, "results/checkpoints/results_partial.rds")
      if (s == "test") calib[[paste(net_name, m)]] <- data.frame(y = y, p = p)
    }
    cat(m, "done (", round(t_train, 1), "s )\n")
  }
}

res <- do.call(rbind, results)
write.csv(res, "results/model_results.csv", row.names = FALSE)

# compact table: test set, one row per model
test_tab <- reshape(res[res$set == "test", c("network", "method", "metric", "value",
                                             "train_sec", "edges", "params", "max_parents")],
                    idvar = c("network", "method"), timevar = "metric", direction = "wide")
names(test_tab) <- sub("value.", "", names(test_tab), fixed = TRUE)
cat("\n===== TEST SET =====\n")
print(test_tab, row.names = FALSE)

saveRDS(calib, "results/test_predictions.rds")
# calibration curves (test set, quantile bins) --------------------------------
png("results/calibration_curves.png", width = 1200, height = 800, res = 120)
par(mfrow = c(2, 3), mar = c(4, 4, 2.5, 1))
for (nm in names(calib)) {
  cd <- calib[[nm]]
  k  <- max(2, min(5, floor(nrow(cd) / 5)))
  bins <- cut(cd$p, unique(quantile(cd$p, seq(0, 1, length.out = k + 1))),
              include.lowest = TRUE)
  obs  <- tapply(cd$y, bins, mean); pr <- tapply(cd$p, bins, mean)
  plot(pr, obs, xlim = c(0, 1), ylim = c(0, 1), pch = 19, type = "b", main = nm,
       xlab = "Predicted probability", ylab = "Observed rate")
  abline(0, 1, lty = 2, col = "grey50")
}
dev.off()

# learned structures -----------------------------------------------------------
pdf("results/structures.pdf", width = 10, height = 8)
for (nm in names(fits)) plot(bn.net(fits[[nm]]), main = nm)
dev.off()
saveRDS(fits, "results/fitted_models.rds")

cat("\nSaved: results/model_results.csv, calibration_curves.png, structures.pdf,",
    "fitted_models.rds\n")
