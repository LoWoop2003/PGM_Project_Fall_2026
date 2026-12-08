# explore_features.R — explore predictor variables (demo data only)


# SETUP ######################################################################

library(DBI)
source("config/paths.R")
con <- dbConnect(duckdb::duckdb(), DB_DEMO_PATH, read_only = TRUE)


# HELPER FUNCTIONS ###########################################################

# search lab items by label and count measurements
find_lab <- function(term) {
  dbGetQuery(con, sprintf("
    SELECT d.itemid, d.label, d.fluid, d.category, COUNT(l.itemid) AS n
    FROM hosp.d_labitems d
    LEFT JOIN hosp.labevents l ON l.itemid = d.itemid
    WHERE d.label ILIKE '%%%s%%'
    GROUP BY d.itemid, d.label, d.fluid, d.category
    ORDER BY n DESC", term))
}

# search chart items (vital signs) by label and count measurements
find_chart <- function(term) {
  dbGetQuery(con, sprintf("
    SELECT d.itemid, d.label, d.category, d.unitname, COUNT(c.itemid) AS n
    FROM icu.d_items d
    LEFT JOIN icu.chartevents c ON c.itemid = d.itemid
    WHERE d.label ILIKE '%%%s%%'
    GROUP BY d.itemid, d.label, d.category, d.unitname
    ORDER BY n DESC", term))
}


# 1. VITAL SIGNS: check known itemids ########################################

find_chart("heart rate")        # expect 220045
find_chart("respiratory rate")  # expect 220210, 224690
find_chart("temperature")       # expect 223761 (F), 223762 (C)
# MAP: 220181, 220052, 225312 (see explore_map.R)

# NOTE: chosen itemids 
#   heart rate:  220045
#   resp. rate:  220210, 224690 (not 224688 = ventilator setting, not 224689 = spontaneous only)
#   temperature: 223761 (F -> convert to C), 223762 (C)
#                (not 224642 = measurement site, not 226329 = catheter, not in mimic-code)
#   MAP:         220181, 220052, 225312

# 2. LAB VALUES: search itemids ##############################################

find_lab("creatinine")
find_lab("hematocrit")
find_lab("white blood")
find_lab("wbc")
find_lab("ph")




# 3. UNITS ###################################################################

dbGetQuery(con, "
  SELECT itemid, valueuom, COUNT(*) AS n
  FROM hosp.labevents
  WHERE itemid IN (50912, 51221, 51301, 51300, 50820)
  GROUP BY itemid, valueuom
  ORDER BY itemid
")

# NOTE: one unit per itemid, no conversion needed:
#   pH 50820: units (dimensionless) | creatinine 50912: mg/dL |
#   hematocrit 51221: % | WBC 51300 + 51301: K/uL (same unit -> can be pooled)
# Only conversion needed: temperature 223761 (F) -> C


# 4. MISSINGNESS PER WINDOW (cohort) #########################################
# share of cohort stays WITHOUT any value in [0, 24] h and (24, 48] h
# (later, step by step for each variable)

miss <- dbGetQuery(con, "
  WITH vals AS (
    -- vital signs (chartevents, linked by stay_id)
    SELECT co.stay_id,
           CASE WHEN c.itemid = 220045                   THEN 'heart_rate'
                WHEN c.itemid IN (220181, 220052, 225312) THEN 'map'
                WHEN c.itemid IN (220210, 224690)         THEN 'resp_rate'
                WHEN c.itemid IN (223761, 223762)         THEN 'temperature'
           END AS variable,
           date_diff('minute', co.intime, c.charttime) / 60.0 AS hours
    FROM icu.chartevents c
    JOIN cohort co ON c.stay_id = co.stay_id
    WHERE c.itemid IN (220045, 220181, 220052, 225312, 220210, 224690, 223761, 223762)
      AND c.valuenum IS NOT NULL
    UNION ALL
    -- lab values (labevents has no stay_id -> linked by hadm_id)
    SELECT co.stay_id,
           CASE WHEN l.itemid = 50912           THEN 'creatinine'
                WHEN l.itemid = 51221           THEN 'hematocrit'
                WHEN l.itemid IN (51301, 51300) THEN 'wbc'
                WHEN l.itemid = 50820           THEN 'ph'
           END AS variable,
           date_diff('minute', co.intime, l.charttime) / 60.0 AS hours
    FROM hosp.labevents l
    JOIN cohort co ON l.hadm_id = co.hadm_id
    WHERE l.itemid IN (50912, 51221, 51301, 51300, 50820)
      AND l.valuenum IS NOT NULL
  ),
  win AS (
    SELECT DISTINCT stay_id, variable,
           CASE WHEN hours <= 24 THEN 'w1_0_24' ELSE 'w2_24_48' END AS time_window
    FROM vals
    WHERE hours >= 0 AND hours <= 48
  )
  SELECT variable, time_window, COUNT(*) AS n_observed
  FROM win
  GROUP BY variable, time_window
  ORDER BY variable, time_window
")

n_cohort <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM cohort")$n
miss$missing_pct <- round(100 * (1 - miss$n_observed / n_cohort), 1)
miss


# 5. SOME VISUALIZATIONS #######################################################


library(ggplot2)

vals <- dbGetQuery(con, "
  SELECT co.stay_id,
         CASE WHEN c.itemid = 220045                   THEN 'heart_rate'
              WHEN c.itemid IN (220181, 220052, 225312) THEN 'map'
              WHEN c.itemid IN (220210, 224690)         THEN 'resp_rate'
              WHEN c.itemid IN (223761, 223762)         THEN 'temperature'
         END AS variable,
         -- convert Fahrenheit to Celsius
         CASE WHEN c.itemid = 223761 THEN (c.valuenum - 32) / 1.8 ELSE c.valuenum END AS value,
         date_diff('minute', co.intime, c.charttime) / 60.0 AS hours
  FROM icu.chartevents c
  JOIN cohort co ON c.stay_id = co.stay_id
  WHERE c.itemid IN (220045, 220181, 220052, 225312, 220210, 224690, 223761, 223762)
    AND c.valuenum IS NOT NULL
  UNION ALL
  SELECT co.stay_id,
         CASE WHEN l.itemid = 50912           THEN 'creatinine'
              WHEN l.itemid = 51221           THEN 'hematocrit'
              WHEN l.itemid IN (51301, 51300) THEN 'wbc'
              WHEN l.itemid = 50820           THEN 'ph'
         END,
         l.valuenum,
         date_diff('minute', co.intime, l.charttime) / 60.0
  FROM hosp.labevents l
  JOIN cohort co ON l.hadm_id = co.hadm_id
  WHERE l.itemid IN (50912, 51221, 51301, 51300, 50820)
    AND l.valuenum IS NOT NULL
")
vals <- vals[vals$hours >= 0 & vals$hours <= 48, ]
vals$time_window <- ifelse(vals$hours <= 24, "X1 [0, 24] h", "X2 (24, 48] h")



# PLOT 1: missingness heatmap

obs <- unique(vals[, c("stay_id", "variable", "time_window")])
miss_tab <- as.data.frame(table(variable = obs$variable, time_window = obs$time_window))
miss_tab$missing_pct <- round(100 * (1 - miss_tab$Freq / n_cohort))

ggplot(miss_tab, aes(time_window, reorder(variable, missing_pct), fill = missing_pct)) +
  geom_tile(colour = "white", linewidth = 1) +
  geom_text(aes(label = paste0(missing_pct, "%")), size = 3.5) +
  scale_fill_gradient(low = "#F2F6FB", high = "#1F5A99", limits = c(0, 100), name = "Missing (%)") +
  labs(x = NULL, y = NULL, title = "Missingness per variable and time slice") +
  theme_minimal(base_size = 11) + theme(panel.grid = element_blank())



# PLOT 2: Determine time of measurement

ggplot(vals[vals$variable %in% c("creatinine", "hematocrit", "wbc", "ph"), ], aes(hours)) +
  geom_histogram(binwidth = 2, boundary = 0, fill = "#1F5A99", colour = "white") +
  geom_vline(xintercept = 24, linetype = "dashed", colour = "grey40") +
  facet_wrap(~ variable, ncol = 1) +
  scale_x_continuous(breaks = seq(0, 48, 12)) +
  labs(x = "Hours since ICU admission", y = "Number of measurements",
       title = "When are lab values measured?") +
  theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank())



# PLOT 3: Distribution of raw values

ggplot(vals, aes(value)) +
  geom_histogram(bins = 40, fill = "#1F5A99", colour = "white") +
  facet_wrap(~ variable, scales = "free") +
  labs(x = "Value", y = "Count", title = "Distribution of raw values (0-48 h)") +
  theme_minimal(base_size = 10) + theme(panel.grid.minor = element_blank())


# PLOT 4: Missingness of X2 depends on the look-back window

lookback <- do.call(rbind, lapply(c(2, 4, 6, 8, 12, 16, 20, 24), function(lb) {
  v <- vals[vals$hours > 48 - lb & vals$hours <= 48, ]
  o <- tapply(v$stay_id, v$variable, function(x) length(unique(x)))
  data.frame(lookback_h = lb, variable = names(o),
             missing_pct = 100 * (1 - as.numeric(o) / n_cohort))
}))

ggplot(lookback, aes(lookback_h, missing_pct)) +
  geom_line(colour = "#1F5A99", linewidth = 0.8) +
  geom_point(colour = "#1F5A99", size = 2) +
  facet_wrap(~ variable) +
  scale_x_continuous(breaks = c(6, 12, 24)) + scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Look-back window before 48 h (hours)", y = "Missing (%)",
       title = "Missingness of X2 depends on the look-back window") +
  theme_minimal(base_size = 10) + theme(panel.grid.minor = element_blank())


# NOTE: The first variable selection is not kept. Its variables are routine
#   measurements with almost no missing values in 24 h windows (demo: 0-5%,
#   except pH 21% / 41%), so there is too little missingness to compare M1-M3.
#   Possible solution: new selection that includes variables measured only when
#   clinically indicated (e.g. lactate, bilirubin), see next section.


# 6.1 Find itemids for the new candidates (blood only) -----------------------

dbGetQuery(con, "
  SELECT d.itemid, d.label, d.fluid, d.category, COUNT(l.itemid) AS n
  FROM hosp.d_labitems d
  LEFT JOIN hosp.labevents l ON l.itemid = d.itemid
  WHERE (d.label ILIKE '%lactate%' OR d.label ILIKE '%bilirubin%')
    AND d.fluid = 'Blood'
  GROUP BY d.itemid, d.label, d.fluid, d.category
  ORDER BY n DESC
")

# NOTE: chosen itemids:
#   lactate:   50813 (blood gas)
#              not 50954 = lactate dehydrogenase (LD), a different enzyme!
#   bilirubin: 50885 (total)
#              not 50883 / 50884 = direct / indirect bilirubin (subfractions)


# 6.2 Units ------------------------------------------------------------------

dbGetQuery(con, "
  SELECT itemid, valueuom, COUNT(*) AS n
  FROM hosp.labevents
  WHERE itemid IN (50813, 50885)
  GROUP BY itemid, valueuom
  ORDER BY itemid
")

# NOTE: lactate 50813: mmol/L | bilirubin 50885: mg/dL (one unit each)


# 6.3 Variable set (one row per itemid) --------------------------------------

variables <- data.frame(
  variable = c("heart_rate", "map", "map", "map", "resp_rate", "resp_rate",
               "temperature", "temperature",
               "creatinine", "ph", "lactate", "bilirubin"),
  source   = c(rep("chart", 8), rep("lab", 4)),
  itemid   = c(220045, 220181, 220052, 225312, 220210, 224690, 223761, 223762,
               50912, 50820, 50813, 50885)
)


# 6.4 Missingness for any variable set ---------------------------------------

missingness <- function(variables) {
  # builds "WHEN itemid IN (...) THEN 'name'" for each variable of one source
  case_sql <- function(src) {
    v <- variables[variables$source == src, ]
    whens <- sapply(unique(v$variable), function(var)
      sprintf("WHEN itemid IN (%s) THEN '%s'",
              paste(v$itemid[v$variable == var], collapse = ", "), var))
    paste(whens, collapse = " ")
  }
  ids <- function(src) paste(variables$itemid[variables$source == src], collapse = ", ")
  
  sql <- sprintf("
    WITH vals AS (
      SELECT co.stay_id,
             CASE %s END AS variable,
             date_diff('minute', co.intime, c.charttime) / 60.0 AS hours
      FROM icu.chartevents c
      JOIN cohort co ON c.stay_id = co.stay_id
      WHERE c.itemid IN (%s) AND c.valuenum IS NOT NULL
      UNION ALL
      SELECT co.stay_id,
             CASE %s END AS variable,
             date_diff('minute', co.intime, l.charttime) / 60.0 AS hours
      FROM hosp.labevents l
      JOIN cohort co ON l.hadm_id = co.hadm_id
      WHERE l.itemid IN (%s) AND l.valuenum IS NOT NULL
    ),
    win AS (
      SELECT DISTINCT stay_id, variable,
             CASE WHEN hours <= 24 THEN 'x1_0_24' ELSE 'x2_24_48' END AS time_window
      FROM vals
      WHERE hours >= 0 AND hours <= 48
    )
    SELECT variable, time_window, COUNT(*) AS n_observed
    FROM win
    GROUP BY variable, time_window
    ORDER BY variable, time_window",
                 case_sql("chart"), ids("chart"), case_sql("lab"), ids("lab"))
  
  res <- dbGetQuery(con, sql)
  res$missing_pct <- round(100 * (1 - res$n_observed / n_cohort), 1)
  res
}

miss_new <- missingness(variables)
miss_new



# 6.5 Visualizations -----------------------------------------------------------


library(ggplot2)
blue <- "#1F5A99"
theme_set(theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank()))


# 7.0 Load values for any variable set ---------------------------------------
# one row per measurement: stay_id, itemid, value, hours, variable, source, time_window

get_values <- function(variables) {
  chart_ids <- paste(variables$itemid[variables$source == "chart"], collapse = ", ")
  lab_ids   <- paste(variables$itemid[variables$source == "lab"],   collapse = ", ")
  v <- rbind(
    dbGetQuery(con, sprintf("
      SELECT co.stay_id, c.itemid,
             CASE WHEN c.itemid = 223761 THEN (c.valuenum - 32) / 1.8   -- F -> C
                  ELSE c.valuenum END AS value,
             date_diff('minute', co.intime, c.charttime) / 60.0 AS hours
      FROM icu.chartevents c
      JOIN cohort co ON c.stay_id = co.stay_id
      WHERE c.itemid IN (%s) AND c.valuenum IS NOT NULL", chart_ids)),
    dbGetQuery(con, sprintf("
      SELECT co.stay_id, l.itemid, l.valuenum AS value,
             date_diff('minute', co.intime, l.charttime) / 60.0 AS hours
      FROM hosp.labevents l
      JOIN cohort co ON l.hadm_id = co.hadm_id
      WHERE l.itemid IN (%s) AND l.valuenum IS NOT NULL", lab_ids))
  )
  v <- merge(v, variables[, c("itemid", "variable", "source")], by = "itemid")
  v <- v[v$hours >= 0 & v$hours <= 48, ]
  v$time_window <- ifelse(v$hours <= 24, "X1 [0, 24] h", "X2 (24, 48] h")
  v
}

vals_new <- get_values(variables)
obs <- unique(vals_new[, c("stay_id", "variable", "time_window")])


# 7.1 Missingness heatmap ----------------------------------------------------

miss_tab <- as.data.frame(table(variable = obs$variable, time_window = obs$time_window))
miss_tab$missing_pct <- round(100 * (1 - miss_tab$Freq / n_cohort))

p_heatmap <- ggplot(miss_tab, aes(time_window, reorder(variable, missing_pct), fill = missing_pct)) +
  geom_tile(colour = "white", linewidth = 1) +
  geom_text(aes(label = paste0(missing_pct, "%"), colour = missing_pct > 50),
            size = 3.5, show.legend = FALSE) +
  scale_colour_manual(values = c(`FALSE` = "grey15", `TRUE` = "white")) +
  scale_fill_gradient(low = "#F2F6FB", high = blue, limits = c(0, 100), name = "Missing (%)") +
  labs(x = NULL, y = NULL, title = "Missingness per variable and time slice") +
  theme(panel.grid = element_blank())
p_heatmap


# 7.2 Missingness pattern per stay -------------------------------------------
# every row = one ICU stay, every column = one variable; dark = missing

grid <- expand.grid(stay_id     = dbGetQuery(con, "SELECT stay_id FROM cohort")$stay_id,
                    variable    = unique(variables$variable),
                    time_window = c("X1 [0, 24] h", "X2 (24, 48] h"),
                    stringsAsFactors = FALSE)
grid$observed <- paste(grid$stay_id, grid$variable, grid$time_window) %in%
  paste(obs$stay_id,  obs$variable,  obs$time_window)

# sort stays and variables by number of observed values
stay_ord <- aggregate(observed ~ stay_id,  grid, sum)
var_ord  <- aggregate(observed ~ variable, grid, sum)
grid$stay     <- factor(grid$stay_id,  levels = stay_ord$stay_id[order(stay_ord$observed)])
grid$variable <- factor(grid$variable, levels = var_ord$variable[order(-var_ord$observed)])

p_pattern <- ggplot(grid, aes(variable, stay, fill = observed)) +
  geom_tile() +
  facet_wrap(~ time_window) +
  scale_fill_manual(values = c(`TRUE` = "#D9E3EF", `FALSE` = blue),
                    labels = c(`TRUE` = "observed", `FALSE` = "missing"), name = NULL) +
  labs(x = NULL, y = "ICU stays (sorted by number of observed values)",
       title = "Missingness pattern per stay") +
  theme(axis.text.y = element_blank(), panel.grid = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1))
p_pattern


# 7.3 Number of missing variables per stay -----------------------------------

n_miss <- aggregate(!observed ~ stay_id + time_window, grid, sum)
names(n_miss)[3] <- "n_missing"

p_nmiss <- ggplot(n_miss, aes(factor(n_missing))) +
  geom_bar(fill = blue, width = 0.7) +
  facet_wrap(~ time_window) +
  labs(x = "Number of missing variables per stay", y = "Number of stays",
       title = "How many variables are missing per stay?")
p_nmiss


# 7.4 When are lab values measured? ------------------------------------------

p_timing <- ggplot(vals_new[vals_new$source == "lab", ], aes(hours)) +
  geom_histogram(binwidth = 2, boundary = 0, fill = blue, colour = "white") +
  geom_vline(xintercept = 24, linetype = "dashed", colour = "grey40") +
  facet_wrap(~ variable, ncol = 1) +
  scale_x_continuous(breaks = seq(0, 48, 12)) +
  labs(x = "Hours since ICU admission", y = "Number of measurements",
       title = "When are lab values measured?")
p_timing


# 7.5 Distribution of raw values ---------------------------------------------
# raw values before plausibility filtering -> basis for bounds and discretization

p_dist <- ggplot(vals_new, aes(value)) +
  geom_histogram(bins = 40, fill = blue, colour = "white") +
  facet_wrap(~ variable, scales = "free") +
  labs(x = "Value", y = "Count", title = "Distribution of raw values (0-48 h)")
p_dist

# 8. FINAL FEATURE TABLE ######################################################

library(ggplot2)
source("config/variables.R")
blue <- "#1F5A99"
theme_set(theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank()))

features <- dbGetQuery(con, "SELECT * FROM features")
var_cols <- as.vector(t(outer(unique(VARIABLES$variable), 1:2, paste, sep = "_")))

# long format for plotting: one row per stay and feature column
long <- reshape(features[, c("stay_id", var_cols)], direction = "long",
                varying = var_cols, v.names = "value", timevar = "column",
                times = var_cols, idvar = "stay_id")
long$variable <- sub("_[12]$", "", long$column)
long$slice    <- ifelse(grepl("_1$", long$column), "X1 [0, 24] h", "X2 (24, 48] h")


# 8.1 Distribution of each feature, X1 vs X2 ------------------------------------
p_slices <- ggplot(long[!is.na(long$value), ], aes(value, fill = slice)) +
  geom_histogram(bins = 25, position = "identity", alpha = 0.6, colour = "white") +
  facet_wrap(~ variable, scales = "free") +
  scale_fill_manual(values = c("X1 [0, 24] h" = "#8FB0D6", "X2 (24, 48] h" = blue), name = NULL) +
  labs(x = "Last value in time slice", y = "Number of stays",
       title = "Feature distributions by time slice") +
  theme(legend.position = "top")
p_slices


# 8.2 X1 vs X2 of the same variable ---------------------------------------------
# how strongly does a value at 24 h predict the value at 48 h?
pairs <- merge(long[long$slice == "X1 [0, 24] h",  c("stay_id", "variable", "value")],
               long[long$slice == "X2 (24, 48] h", c("stay_id", "variable", "value")],
               by = c("stay_id", "variable"), suffixes = c("_1", "_2"))

p_x1x2 <- ggplot(pairs[complete.cases(pairs), ], aes(value_1, value_2)) +
  geom_abline(linetype = "dashed", colour = "grey60") +     # X2 = X1
  geom_point(colour = blue, alpha = 0.7, size = 1.8) +
  facet_wrap(~ variable, scales = "free") +
  labs(x = "X1: last value in [0, 24] h", y = "X2: last value in (24, 48] h",
       title = "Same variable, two time slices")
p_x1x2


# SUMMARY TABLE ################################################################


source("config/variables.R")
features <- dbGetQuery(con, "SELECT * FROM features")

# "median (Q1-Q3)" of the non-missing values
fmt_iqr <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA)
  q <- quantile(x, c(0.25, 0.5, 0.75))
  sprintf("%.3g (%.3g-%.3g)", q[2], q[1], q[3])
}

summary_table <- do.call(rbind, lapply(unique(VARIABLES$variable), function(v) {
  rows <- VARIABLES[VARIABLES$variable == v, ]
  x1 <- features[[paste0(v, "_1")]]
  x2 <- features[[paste0(v, "_2")]]
  data.frame(
    variable      = v,
    source        = rows$source[1],
    itemids       = paste(rows$itemid, collapse = ", "),
    unit          = if (v == "temperature") "C" else rows$unit[1],
    bounds        = paste(unique(sprintf("%g-%g %s", rows$lower, rows$upper, rows$unit)),
                          collapse = " / "),
    missing_x1    = round(100 * mean(is.na(x1)), 1),   # % stays without value in [0, 24] h
    missing_x2    = round(100 * mean(is.na(x2)), 1),   # % stays without value in (24, 48] h
    median_iqr_x1 = fmt_iqr(x1),
    median_iqr_x2 = fmt_iqr(x2)
  )
}))

summary_table







dbDisconnect(con, shutdown = TRUE)