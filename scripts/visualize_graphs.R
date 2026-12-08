library(igraph)
library(bnlearn)

if (!exists("networks") || !exists("TARGET")) source("pgm_pipeline.R")

plot_reference <- function(dag, net, title, file,
                           tier_labels = NULL, target = TARGET) {
  edges <- as.data.frame(bnlearn::arcs(dag), stringsAsFactors = FALSE)
  g <- graph_from_data_frame(edges, vertices = data.frame(name = net$nodes),
                             directed = TRUE)
  nt <- length(net$tiers)
  if (is.null(tier_labels))
    tier_labels <- if (nt == 3) c("Static", "(0, 24] h", "Outcome (48, 72] h")
  else         c("Static", "(0, 24] h", "(24, 48] h", "Outcome (48, 72] h")

  tier_of <- setNames(rep(seq_len(nt), lengths(net$tiers)), unlist(net$tiers))
  ymax    <- max(lengths(net$tiers))
  y_of    <- unlist(lapply(net$tiers, function(t)
    if (length(t) == 1) 0 else seq(1, -1, length.out = length(t)) * (length(t) - 1) / (ymax - 1)))
  names(y_of) <- unlist(net$tiers)
  xs  <- seq(-1, 1, length.out = nt)
  v   <- V(g)$name
  lay <- cbind(xs[tier_of[v]], y_of[v])

  par_out  <- edges$from[edges$to == target]
  is_out   <- v == target
  is_par   <- v %in% par_out
  e_out    <- edges$to == target
  same_col <- tier_of[edges$from] == tier_of[edges$to]
  skip     <- abs(tier_of[edges$to] - tier_of[edges$from]) > 1   
  
  INK <- "#595959"; MUTED <- "#595959"; DARK <- "#1C4587"; LIGHT <- "#C9DAF8"; GREY <- "#9E9E9E"
  base_fill <- rep("white", nt)
  vfill  <- base_fill[tier_of[v]]
  vfill[is_par] <- LIGHT
  vfill[is_out] <- DARK
  vframe <- ifelse(is_out | is_par, DARK, GREY)
  vlabc  <- ifelse(is_out, "white", ifelse(is_par, DARK, INK))
  

  vw <- pmax(16, nchar(v) * 2.1)
  
  png(file, width = 2800, height = 1800, res = 250)
  par(mar = c(3.5, 1, 3.5, 1), family = "sans")
  plot(g, layout = lay, rescale = FALSE,
       xlim = c(-1.15, 1.15), ylim = c(-1.1, 1.1), asp = 0,
       vertex.shape = "rectangle", vertex.size = vw, vertex.size2 = 9,
       vertex.color = vfill, vertex.frame.color = vframe, vertex.frame.width = 1.5,
       vertex.label.color = vlabc, vertex.label.cex = 0.85,
       vertex.label.font = ifelse(is_out | is_par, 2, 1), vertex.label.family = "sans",
       edge.color = ifelse(e_out, DARK, adjustcolor(GREY, 0.7)),
       edge.width = ifelse(e_out, 2.4, 1.1),
       edge.arrow.size = 0.45, edge.arrow.width = 1.1,
       edge.curved = ifelse(same_col, 0.5, ifelse(skip, 0.3, 0.1)))  # bow around boxes
  title(title, adj = 0, cex.main = 1.3, col.main = INK, line = 2)
  
  text(xs, 1.17, tier_labels, font = 2, cex = 0.95, col = MUTED, xpd = NA)

  legend("bottom", horiz = TRUE, bty = "n", inset = -0.08, xpd = NA, cex = 0.85,
         text.width = 0.42, x.intersp = 0.6,
         legend = c("Outcome", "Parent of outcome", "Edge into outcome", "Other edge"),
         pch = c(22, 22, NA, NA), pt.cex = 2,
         pt.bg = c(DARK, LIGHT, NA, NA), col = c(DARK, DARK, DARK, GREY),
         lty = c(NA, NA, 1, 1), lwd = c(NA, NA, 2.4, 1.1), text.col = INK)
  dev.off()
  
  cat(title, ":", nrow(edges), "edges; parents of outcome:",
      paste(par_out, collapse = ", "), "\n")
  invisible(g)
}

fits <- readRDS("results/fitted_models.rds")
dir.create("results/figures", showWarnings = FALSE, recursive = TRUE)
for (nm in names(networks)) {
  dag <- bn.net(fits[[paste(nm, "M1")]])
  plot_reference(dag, networks[[nm]],
                 title = paste("Reference structure –", nm),
                 file  = file.path("results/figures", paste0("reference_dag_", nm, ".png")))
}

# ---- Result figures: forest plot (AUROC/AUPRC) + training time vs AUROC ----
library(ggplot2)

res <- read.csv("results/model_results.csv")
res <- res[res$set == "test", ]
dir.create("results/figures", showWarnings = FALSE, recursive = TRUE)

COL    <- c(BN = "#9E9E9E", DBN = "#1C4587")
SHAPE  <- c(M1 = 16, M2 = 15, M3 = 17)
METHOD <- c(M1 = "M1 Imputation", M2 = "M2 Hard EM", M3 = "M3 Structural EM")
theme_res <- theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        axis.text.y = element_text(colour = "#595959"),
        plot.title = element_text(face = "bold", colour = "#595959"),
        plot.caption = element_text(colour = "#595959", hjust = 0),
        strip.text = element_text(face = "bold", size = 14, hjust = 0),
        legend.position = "none")

# 1) Forest plot
fp <- res[res$metric %in% c("auroc", "auprc"), ]
fp$metric <- factor(toupper(fp$metric), levels = c("AUROC", "AUPRC"))
fp$label  <- paste0(fp$network, "  ", METHOD[fp$method])
fp$label  <- factor(fp$label, levels = rev(paste0(rep(c("BN", "DBN"), each = 3), "  ", METHOD)))

p_forest <- ggplot(fp, aes(x = value, y = label, colour = network)) +
  geom_linerange(aes(xmin = ci_low, xmax = ci_high), linewidth = 1) +
  geom_point(aes(shape = method), size = 3.5) +
  geom_text(aes(x = Inf, label = sprintf("%.3f", value)), hjust = -0.2,
            colour = "#595959", size = 3.6) +
  facet_wrap(~ metric, scales = "free_x") +
  scale_colour_manual(values = COL) + scale_shape_manual(values = SHAPE) +
  coord_cartesian(clip = "off") +
  labs(x = NULL, y = NULL,
       caption = sprintf("Point estimate with 95%% bootstrap CI, test set n = %s (%s events)",
                         format(fp$n[1], big.mark = ","), format(fp$n_events[1], big.mark = ","))) +
  theme_res + theme(panel.spacing = unit(3, "lines"), plot.margin = margin(10, 40, 10, 10))
ggsave("results/figures/forest_auc.png", p_forest, width = 11.5, height = 4.6, dpi = 200, bg = "white")

# 2) Training time vs AUROC
ca <- res[res$metric == "auroc", ]
ca$lab   <- paste0(ca$network, " ", ca$method, "\n", ca$params, " params")
ca$left  <- ca$method == "M2"                      # M2 labels left, avoids overlap
fold     <- range(c(ca$train_sec[ca$network == "BN"  & ca$method != "M1"] / ca$train_sec[ca$network == "BN"  & ca$method == "M1"],
                    ca$train_sec[ca$network == "DBN" & ca$method != "M1"] / ca$train_sec[ca$network == "DBN" & ca$method == "M1"]))

p_cost <- ggplot(ca, aes(x = train_sec, y = value, colour = network)) +
  geom_linerange(aes(ymin = ci_low, ymax = ci_high), linewidth = 1, alpha = 0.5) +
  geom_point(aes(shape = method), size = 4) +
  geom_text(data = ca[!ca$left, ], aes(label = lab), hjust = 0, nudge_x = 0.06,
            colour = "#595959", size = 3.4, lineheight = 0.9) +
  geom_text(data = ca[ca$left, ], aes(label = lab), hjust = 1, nudge_x = -0.06,
            colour = "#595959", size = 3.4, lineheight = 0.9) +
  scale_x_log10(limits = c(0.3, 1500), breaks = c(0.5, 1, 10, 100, 1000),
                labels = c("0.5 s", "1 s", "10 s", "100 s", "1000 s")) +
  scale_y_continuous(limits = c(0.70, 0.78)) +
  scale_colour_manual(values = COL) + scale_shape_manual(values = SHAPE) +
  labs(x = "Training time (log scale)", y = "AUROC (95% CI)",
       title = sprintf("Same AUROC, but hard EM / structural EM train %.0f-%.0fx longer",
                       fold[1], fold[2])) +
  theme_res + theme(panel.grid.major.y = element_line(colour = "#E6E6E6"))
ggsave("results/figures/cost_vs_auroc.png", p_cost, width = 9, height = 5, dpi = 200, bg = "white")
