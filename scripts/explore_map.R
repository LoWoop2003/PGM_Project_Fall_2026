# SETUP #####################################################################################

source("config/paths.R")
library(DBI)
con <- dbConnect(duckdb::duckdb(), DB_DEMO_PATH, read_only = TRUE)

dbGetQuery(con, "SELECT table_schema, table_name FROM information_schema.tables")


# OVERVIEW DEMO DATASET ####################################################################

class(dbGetQuery(con, "SELECT table_schema, table_name FROM information_schema.tables"))
length(dbGetQuery(con, "SELECT table_schema, table_name FROM information_schema.tables"))
class(con)

demodata <- dbGetQuery(con, "SELECT table_schema, table_name FROM information_schema.tables")
table_schema <- unique((demodata["table_schema"]))

demodata["table_name"]

columns <- dbGetQuery(con, "
  SELECT table_schema, table_name, column_name, data_type, ordinal_position
  FROM information_schema.columns
  WHERE table_schema IN ('hosp', 'icu')
  ORDER BY table_schema, table_name, ordinal_position
")

str(columns)
View(columns)

# VARIABLE SELECTION #######################################################################

# icu.d_items -> item id's 

# blood pressure # ============================================================================

# item id's for MAP: 220181 (Non Invasive Blood Pressure mean); 220052 (Arterial Blood Pressure mean); 225312 (ART BP Mean)

dbGetQuery(con, "
  SELECT itemid, label, category, unitname
  FROM icu.d_items
  WHERE label ILIKE '%blood pressure%'
")

dbGetQuery(con, "
  SELECT d.itemid, d.label, d.unitname, COUNT(*) AS n
  FROM icu.chartevents c
  JOIN icu.d_items d ON c.itemid = d.itemid
  WHERE d.label ILIKE '%blood pressure%'
  GROUP BY d.itemid, d.label, d.unitname
  ORDER BY n DESC
")

dbGetQuery(con, "SELECT itemid, label, category FROM icu.d_items WHERE label ILIKE '%ART BP%'")

# PRE-PLAUSIBILITY FILTER
map <- dbGetQuery(con, "
  SELECT c.subject_id,
         c.stay_id,
         c.charttime,
         c.itemid,
         d.label,
         c.valuenum AS map,
         date_diff('minute', co.intime, c.charttime) / 60.0 AS hours_since_icu
  FROM icu.chartevents c
  JOIN icu.d_items d ON c.itemid = d.itemid
  JOIN cohort co     ON c.stay_id = co.stay_id
  WHERE c.itemid IN (220181, 220052, 225312)
    AND c.charttime <= co.outtime
  ORDER BY c.stay_id, c.charttime
")

str(map)
head(map, 20)
summary(map$map)
table(map$label)

# POST-PLAUSIBILITY FILTER (MAP + DBP: 0 - 300, SBP: 0 - 400)
# following mimic-code vitalsign.sql

map_clean <- map[map$map > 0 & map$map < 300 & !is.na(map$map), ]

summary(map_clean$map)
table(map_clean$label)

# How many values were removed?
n_removed <- nrow(map) - nrow(map_clean)
n_removed
round(100 * n_removed / nrow(map), 2)   # in percent

# inspection of the low values:

sum(map_clean$map < 20)
sum(map_clean$map < 30)
map_clean[map_clean$map < 30, c("stay_id", "charttime", "label", "map", "hours_since_icu")]

# ---> NOTE: we can keep the low values, no urgent need to handle them differently

# Measurement Interval

times <- unique(map_clean[, c("stay_id", "charttime")])
times <- times[order(times$stay_id, times$charttime), ]

times$gap_min <- ave(as.numeric(times$charttime), times$stay_id,
                     FUN = function(x) c(NA, diff(x) / 60))

summary(times$gap_min)
quantile(times$gap_min, c(0.1, 0.25, 0.5, 0.75, 0.9), na.rm = TRUE)

hist(times$gap_min[times$gap_min <= 240], breaks = 48,
     xlab = "Minutes between MAP measurements", main = "")

mean(times$gap_min > 60,  na.rm = TRUE)
mean(times$gap_min > 120, na.rm = TRUE)

summary(times$gap_min)
quantile(times$gap_min, c(0.1, 0.25, 0.5, 0.75, 0.9), na.rm = TRUE)

# Aggregation (Mean, Median, ...) -> hourly

win <- map_clean[map_clean$hours_since_icu > 48 & map_clean$hours_since_icu <= 72, ]
win$hour <- ceiling(win$hours_since_icu)
hourly <- aggregate(map ~ stay_id + hour, data = win, FUN = median)

sum(duplicated(hourly[, c("stay_id", "hour")]))

coverage <- aggregate(hour ~ stay_id, data = hourly, FUN = length)
names(coverage)[2] <- "n_hours"
nrow(coverage)              
summary(coverage$n_hours)  
table(coverage$n_hours)

# (48,72] Window

check <- dbGetQuery(con, "SELECT stay_id, los_hours FROM cohort")
nrow(check)

check$possible_hours <- pmin(ceiling(check$los_hours), 72) - 48

check <- merge(check, coverage, by = "stay_id", all.x = TRUE)
check$n_hours[is.na(check$n_hours)] <- 0

check$share_observed <- check$n_hours / check$possible_hours
summary(check$share_observed)

check[check$share_observed < 0.8, ]
check[check$n_hours == 0, ]

# hypotension ###############################################################################

hourly <- hourly[order(hourly$stay_id, hourly$hour), ]

hourly$low <- hourly$map < 65

hourly$prev_hour <- ave(hourly$hour, hourly$stay_id, FUN = function(x) c(NA, head(x, -1)))
hourly$prev_low  <- ave(hourly$low,  hourly$stay_id, FUN = function(x) c(NA, head(x, -1)))

hourly$episode <- hourly$low & hourly$prev_low & (hourly$hour - hourly$prev_hour == 1)

outcome <- aggregate(episode ~ stay_id, data = hourly,
                     FUN = function(x) as.integer(any(x, na.rm = TRUE)),
                     na.action = na.pass)
names(outcome)[2] <- "hypotension"
table(outcome$hypotension)

result <- merge(check, outcome, by = "stay_id", all.x = TRUE)
result$hypotension[is.na(result$hypotension)] <- 0

MIN_HOURS <- 20   
result$eligible <- result$n_hours >= MIN_HOURS

table(result$eligible)
table(result$hypotension[result$eligible])  



# LOAD & INSPECT TABLES #####################################################################

# ICU Stays
icustays <- dbGetQuery(con, "SELECT * FROM icu.icustays")
head(icustays)

# Age, sex (static variables)
hosp.patients <- dbGetQuery(con, "SELECT * FROM hosp.patients")
head(hosp.patients)

# Hopsital admission, in-hospital death, outcome edge cases
hosp.admissions <- dbGetQuery(con, "SELECT * FROM hosp.admissions")
head(hosp.admissions)

# Trauma service -> cohort
hosp.services <- dbGetQuery(con, "SELECT * FROM hosp.services")
head(hosp.services)

# Vital signs (MAP, HR, RR, temperature, GCS, ...)
icu.chartevents <- dbGetQuery(con, "SELECT * FROM icu.chartevents")
head(icu.chartevents)
icu.d_items <- dbGetQuery(con, "SELECT * FROM icu.d_items")
head(icu.d_items)

# Lab values (creatine, haematocrit, lactate)
labevents <- dbGetQuery(con, "SELECT * FROM hosp.labevents LIMIT 10")
head(labevents)
hosp.d_labitems <- dbGetQuery(con, "SELECT * FROM hosp.d_labitems")
head(hosp.d_labitems)

# vasopressors?
icu.inputevents <- dbGetQuery(con, "SELECT * FROM icu.inputevents")
head(icu.inputevents)



dbDisconnect(con, shutdown = TRUE)


