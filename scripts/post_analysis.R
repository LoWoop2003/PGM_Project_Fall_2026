
library(pROC)
library(bnlearn)

out_dir <- "results/post_analysis"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

calib   <- readRDS("results/test_predictions.rds")
fits    <- readRDS("results/fitted_models.rds")
res     <- read.csv("results/model_results.csv", stringsAsFactors = FALSE)
target  <- "hypotension"
models  <- c("BN M1", "BN M2", "BN M3", "DBN M1", "DBN M2", "DBN M3")
methods <- c("M1", "M2", "M3")

stopifnot(all(models %in% names(calib)), all(models %in% names(fits)))
for (m in models) stopifnot(identical(calib[[m]]$y, calib[[models[1]]]$y))


# 1. Paired DeLong tests --------------------------------------------------------

rocs <- lapply(calib[models], function(d)
  roc(d$y, d$p, levels = c(0, 1), direction = "<", quiet = TRUE))

pairs <- rbind(
  data.frame(a = paste("BN", methods), b = paste("DBN", methods), type = "BN vs DBN"),
  data.frame(a = c("BN M1", "BN M1", "DBN M1", "DBN M1"),
             b = c("BN M2", "BN M3", "DBN M2", "DBN M3"), type = "M1 vs Mx")
)

delong <- do.call(rbind, lapply(seq_len(nrow(pairs)), function(i) {
  a <- pairs$a[i]; b <- pairs$b[i]
  t <- roc.test(rocs[[a]], rocs[[b]], method = "delong", paired = TRUE)
  data.frame(comparison = paste(a, "vs", b), type = pairs$type[i],
             auc_a = as.numeric(auc(rocs[[a]])), auc_b = as.numeric(auc(rocs[[b]])),
             auc_diff = as.numeric(auc(rocs[[a]]) - auc(rocs[[b]])),
             z = unname(t$statistic), p_value = t$p.value)
}))
delong$p_holm <- p.adjust(delong$p_value, method = "holm")   # Holm over all 7 tests

write.csv(delong, file.path(out_dir, "delong_tests.csv"), row.names = FALSE)
print(transform(delong, auc_a = round(auc_a, 4), auc_b = round(auc_b, 4),
                auc_diff = round(auc_diff, 4), z = round(z, 2),
                p_value = signif(p_value, 3), p_holm = signif(p_holm, 3)))


# 2. Parents of the target and SHD M1 vs M3 -------------------------------------

par_tab <- do.call(rbind, lapply(models, function(m) {
  pa <- parents(fits[[m]], target)
  data.frame(model = m, n_parents = length(pa), parents = paste(pa, collapse = ", "))
}))
write.csv(par_tab, file.path(out_dir, "hypotension_parents.csv"), row.names = FALSE)
cat("\nParents of", target, ":\n"); print(par_tab, right = FALSE)

struct <- do.call(rbind, lapply(c("BN", "DBN"), function(net) {
  ref <- bn.net(fits[[paste(net, "M1")]])   # M1 = reference structure
  cur <- bn.net(fits[[paste(net, "M3")]])
  a_ref <- apply(arcs(ref), 1, paste, collapse = " -> ")
  a_cur <- apply(arcs(cur), 1, paste, collapse = " -> ")
  tp <- length(intersect(a_cur, a_ref))     # same arc, same direction
  fp <- length(setdiff(a_cur, a_ref))       # new in M3
  fn <- length(setdiff(a_ref, a_cur))       # dropped by M3
  shd_val <- tryCatch(shd(cur, ref), error = function(e) NA)
  data.frame(network = net, shd = shd_val, tp = tp, fp = fp, fn = fn,
             arcs_m1 = narcs(ref), arcs_m3 = narcs(cur))
}))
write.csv(struct, file.path(out_dir, "structure_m1_vs_m3.csv"), row.names = FALSE)
cat("\nStructure M3 vs M1 (reference):\n"); print(struct)


# 3. ROC and precision-recall curves --------------------------------------------

cols <- c(M1 = "#1F5A99", M2 = "#D4793A", M3 = "#3A9A5B")
net_of    <- function(m) sub(" .*", "", m)
method_of <- function(m) sub(".* ", "", m)
lty_of    <- function(m) ifelse(net_of(m) == "BN", 1, 2)  

pr_curve <- function(y, p) {
  o <- order(p, decreasing = TRUE); y <- y[o]; p <- p[o]
  last <- c(diff(p) != 0, TRUE)             
  tp <- cumsum(y)[last]; fp <- cumsum(1 - y)[last]
  data.frame(recall = c(0, tp / sum(y)), precision = c(1, tp / (tp + fp)))
}
avg_precision <- function(pr) sum(diff(pr$recall) * pr$precision[-1])

prs <- lapply(calib[models], function(d) pr_curve(d$y, d$p))

png(file.path(out_dir, "roc_curves.png"), width = 1800, height = 1800, res = 300)
par(mar = c(4.5, 4.5, 1, 1), pty = "s")
plot(NA, xlim = c(0, 1), ylim = c(0, 1), xlab = "1 - Specificity",
     ylab = "Sensitivity", xaxs = "i", yaxs = "i")
abline(0, 1, col = "grey70", lty = 3)
for (m in models)
  lines(1 - rocs[[m]]$specificities, rocs[[m]]$sensitivities,
        col = cols[method_of(m)], lty = lty_of(m), lwd = 1.8)
legend("bottomright", bty = "n", cex = 0.8, col = cols[method_of(models)],
       lty = lty_of(models), lwd = 1.8,
       legend = sprintf("%s (AUC %.3f)", models, sapply(rocs, auc)))
invisible(dev.off())

prev <- mean(calib[[1]]$y)
png(file.path(out_dir, "pr_curves.png"), width = 1800, height = 1800, res = 300)
par(mar = c(4.5, 4.5, 1, 1), pty = "s")
plot(NA, xlim = c(0, 1), ylim = c(0, 1), xlab = "Recall", ylab = "Precision",
     xaxs = "i", yaxs = "i")
abline(h = prev, col = "grey70", lty = 3)   # no-skill baseline = prevalence
for (m in models)
  lines(prs[[m]]$recall, prs[[m]]$precision, type = "s",
        col = cols[method_of(m)], lty = lty_of(m), lwd = 1.8)
legend("topright", bty = "n", cex = 0.8, col = cols[method_of(models)],
       lty = lty_of(models), lwd = 1.8,
       legend = sprintf("%s (AP %.3f)", models, sapply(prs, avg_precision)))
invisible(dev.off())


# 4. Wide results table (one row per model) -------------------------------------

res$model <- paste(res$network, toupper(res$method))
if (!all(models %in% res$model))
  stop("model names in model_results.csv do not match: ",
       paste(unique(res$model), collapse = ", "))

fmt_ci <- function(m, metric, d = 3) {
  r <- res[res$model == m & res$metric == metric, ][1, ]
  if (is.na(r$ci_low)) return(formatC(r$value, d, format = "f"))
  sprintf("%.*f [%.*f, %.*f]", d, r$value, d, r$ci_low, d, r$ci_high)
}
first_val <- function(m, col) res[res$model == m & !is.na(res[[col]]), col][1]

wide <- do.call(rbind, lapply(models, function(m) data.frame(
  model       = m,
  auroc       = fmt_ci(m, "auroc"),
  auprc       = fmt_ci(m, "auprc"),
  brier       = fmt_ci(m, "brier"),
  cal_slope   = fmt_ci(m, "cal_slope", 2),
  nodes       = first_val(m, "nodes"),
  edges       = first_val(m, "edges"),
  params      = first_val(m, "params"),
  train_sec   = round(first_val(m, "train_sec"), 1)
)))
write.csv(wide, file.path(out_dir, "results_table_wide.csv"), row.names = FALSE)
cat("\nResults table:\n"); print(wide, right = FALSE)

# sanity check: pROC AUC should match the pipeline's AUROC
chk <- sapply(models, function(m) res$value[res$model == m & res$metric == "auroc"][1])
if (any(abs(chk - sapply(rocs, auc)) > 1e-3))
  warning("AUROC in model_results.csv differs from pROC AUC on test_predictions.rds")

message("Saved to ", out_dir)