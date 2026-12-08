
library(DBI)
library(ggplot2)
source("config/paths.R")

con <- dbConnect(duckdb::duckdb(), DB_DEMO_PATH, read_only = TRUE)
dir.create("results/figures", recursive = TRUE, showWarnings = FALSE)

blue <- "#1F5A99"
grey <- "#9AA5B1"



variables <- data.frame(
  variable = c("heart_rate", "map", "map", "map", "resp_rate", "resp_rate",
               "temperature", "temperature",
               "creatinine", "ph", "wbc", "wbc", "hematocrit", "lactate", "bilirubin"),
  source   = c(rep("chart", 8), rep("lab", 7)),
  itemid   = c(220045, 220181, 220052, 225312, 220210, 224690, 223761, 223762,
               50912, 50820, 51301, 51300, 51221, 50813, 50885)
)

labels <- c(heart_rate = "Heart rate", map = "MAP", resp_rate = "Respiratory rate",
            temperature = "Temperature", creatinine = "Creatinine", ph = "pH",
            wbc = "White blood cells", hematocrit = "Haematocrit",
            lactate = "Lactate", bilirubin = "Bilirubin")

group_of <- c(heart_rate = "Kept", map = "Kept", resp_rate = "Kept", temperature = "Kept",
              creatinine = "Kept", ph = "Kept",
              wbc = "Removed", hematocrit = "Removed",
              lactate = "Added", bilirubin = "Added")
group_levels <- c("Removed", "Kept", "Added")


# 2. Measurements in [0, 48] h for the cohort (same logic as explore_features.R) --

chart_ids <- paste(variables$itemid[variables$source == "chart"], collapse = ", ")
lab_ids   <- paste(variables$itemid[variables$source == "lab"],   collapse = ", ")

vals <- rbind(
  dbGetQuery(con, sprintf("
    SELECT co.stay_id, c.itemid,
           date_diff('minute', co.intime, c.charttime) / 60.0 AS hours
    FROM icu.chartevents c JOIN cohort co ON c.stay_id = co.stay_id
    WHERE c.itemid IN (%s) AND c.valuenum IS NOT NULL", chart_ids)),
  dbGetQuery(con, sprintf("
    SELECT co.stay_id, l.itemid,
           date_diff('minute', co.intime, l.charttime) / 60.0 AS hours
    FROM hosp.labevents l JOIN cohort co ON l.hadm_id = co.hadm_id
    WHERE l.itemid IN (%s) AND l.valuenum IS NOT NULL", lab_ids))
)
vals <- merge(vals, variables[, c("itemid", "variable", "source")], by = "itemid")
vals <- vals[vals$hours >= 0 & vals$hours <= 48, ]
vals$time_window <- ifelse(vals$hours <= 24, "X(1): 0-24 h", "X(2): 24-48 h")

n_cohort <- dbGetQuery(con, "SELECT COUNT(*) AS n FROM cohort")$n
dbDisconnect(con, shutdown = TRUE)


# 3. Figure 1: missingness per variable and time window, grouped ---------------

obs <- unique(vals[, c("stay_id", "variable", "time_window")])
obs$variable <- factor(obs$variable, levels = names(labels))
miss <- as.data.frame(table(variable = obs$variable, time_window = obs$time_window))
miss$missing_pct <- round(100 * (1 - miss$Freq / n_cohort))
miss$group <- factor(group_of[as.character(miss$variable)], levels = group_levels)
miss$label <- factor(labels[as.character(miss$variable)],
                     levels = rev(labels[order(match(group_of[names(labels)], group_levels))]))

p_miss <- ggplot(miss, aes(time_window, label, fill = missing_pct)) +
  geom_tile(colour = "white", linewidth = 1.2) +
  geom_text(aes(label = paste0(missing_pct, " %"), colour = missing_pct > 50),
            size = 5, show.legend = FALSE) +
  scale_colour_manual(values = c(`FALSE` = "grey15", `TRUE` = "white")) +
  scale_fill_gradient(low = "#F2F6FB", high = blue, limits = c(0, 100), name = "Missing (%)") +
  facet_grid(group ~ ., scales = "free_y", space = "free_y", switch = "y") +
  labs(x = NULL, y = NULL,
       title = "Share of ICU stays without any measurement",
       subtitle = sprintf("MIMIC-IV Demo, %d ICU stays > 48 h", n_cohort)) +
  theme_minimal(base_size = 16) +
  theme(panel.grid = element_blank(),
        strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, face = "bold", hjust = 1),
        axis.text = element_text(colour = "grey15"),
        plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(colour = "grey40"))



print(p_miss)

ggsave("results/figures/predictor_missingness.png", p_miss,
       width = 8, height = 6.5, dpi = 300, bg = "white")


# 4. Figure 2: when are lab values measured? ------------------------

labs_v <- vals[vals$source == "lab", ]
labs_v$label <- factor(labels[labs_v$variable],
                       levels = labels[c("creatinine", "ph", "wbc", "hematocrit",
                                         "lactate", "bilirubin")])
labs_v$group <- factor(group_of[labs_v$variable], levels = group_levels)

p_timing <- ggplot(labs_v, aes(hours, fill = group)) +
  geom_histogram(binwidth = 2, boundary = 0, colour = "white") +
  geom_vline(xintercept = 24, linetype = "dashed", colour = "grey40") +
  facet_wrap(~ label, ncol = 3) +
  scale_fill_manual(values = c(Removed = grey, Kept = "#8FB0D6", Added = blue), name = NULL) +
  scale_x_continuous(breaks = seq(0, 48, 12)) +
  labs(x = "Hours since ICU admission", y = "Number of measurements",
       title = "When are lab values measured?") +
  theme_minimal(base_size = 16) +
  theme(panel.grid.minor = element_blank(), legend.position = "top",
        plot.title = element_text(face = "bold"))

print(p_timing)

ggsave("results/figures/predictor_lab_timing.png", p_timing,
       width = 11, height = 6.5, dpi = 300, bg = "white")

message("Saved: results/figures/predictor_missingness.png, predictor_lab_timing.png")
