# demo.R -- run from the project root:  Rscript --vanilla demo.R
# Runs the full workflow on deterministic SYNTHETIC data, prints the weekly
# exception report and writes preview.png. No network, no external files.
Sys.setenv(TZ = "UTC")
source("analysis.R")

d <- make_synthetic_data()
res <- run_pipeline(d, storage_tolerance_bcf = 5, pnl_tolerance_usd = 1)
weeks <- sort(unique(d$flows$week_ending))
last <- max(weeks)

cat("=== SYNTHETIC DEMO: weekly regional gas balance and P&L reconciliation ===\n")
cat(sprintf("Weeks ending (Fridays): %s to %s (%d weeks)\n\n", format(min(weeks)), format(last), length(weeks)))

cat("1) Net pipeline inflow by region, week ending", format(last), "(Bcf/d; + = net receiver)\n")
ni_last <- res$net_inflow[res$net_inflow$week_ending == last, c("region", "receipts_bcfd", "deliveries_bcfd", "net_inflow_bcfd")]
print(ni_last, row.names = FALSE, digits = 3)
cat(sprintf("   Check: sum of regional net inflows = %.2e Bcf/d (pipelines only move gas between regions)\n\n",
            sum(ni_last$net_inflow_bcfd)))

cat("2) Storage: reported vs expected (Bcf; expected = prior reported + 7 x balance; tolerance 5 Bcf)\n")
st <- res$storage[!is.na(res$storage$variance_bcf), ]
summ <- aggregate(variance_bcf ~ region, st, function(v) max(abs(v)))
names(summ)[2] <- "max_abs_variance_bcf"
print(summ, row.names = FALSE, digits = 3)
ex <- res$storage[res$storage$exception, ]
cat(sprintf("   Exceptions: %d\n", nrow(ex)))
for (i in seq_len(nrow(ex)))
  cat(sprintf("   - %s, week ending %s: reported %.1f vs expected %.1f Bcf (variance %+.1f)\n     ACTION: %s\n",
              ex$region[i], format(ex$week_ending[i]), ex$storage_bcf[i], ex$expected_bcf[i],
              ex$variance_bcf[i], ex$action[i]))

cat("\n3) Signed P&L vs ledger, mark date", format(last), "(USD; tolerance 1 USD)\n")
earlier <- res$pnl[res$pnl$mark_date < last, ]
cat(sprintf("   Earlier mark dates: %d position-weeks reconciled, %d breaks\n",
            nrow(earlier), sum(earlier$status == "BREAK")))
pn <- res$pnl[res$pnl$mark_date == last, ]
print(data.frame(position = pn$position_id, qty_mmbtu = pn$quantity_mmbtu,
                 computed_usd = round(pn$computed_pnl_usd), ledger_usd = round(pn$ledger_pnl_usd),
                 diff_usd = round(pn$difference_usd), status = pn$status), row.names = FALSE)
br <- pn[pn$status == "BREAK", ]
cat(sprintf("   Book total: computed %+.0f USD vs ledger %+.0f USD; breaks: %d\n",
            sum(pn$computed_pnl_usd), sum(pn$ledger_pnl_usd, na.rm = TRUE), nrow(br)))
for (i in seq_len(nrow(br)))
  cat(sprintf("   - %s: %s\n     ACTION: %s\n", br$position_id[i], br$diagnosis[i], br$action[i]))

# ---- preview.png ----------------------------------------------------------
navy <- "#1F2A44"; teal <- "#1A9E8F"; orange <- "#E07B24"; grey <- "#8A93A6"
png("preview.png", width = 1800, height = 900, res = 130, bg = "white")
layout(matrix(c(1, 1, 1, 2, 3, 4), nrow = 2, byrow = TRUE), heights = c(0.13, 0.87))
par(mar = c(0, 0, 0, 0))
plot.new()
text(0.01, 0.68, "Weekly regional gas balance: pipeline inflows, storage check, P&L reconciliation",
     adj = 0, cex = 1.45, font = 2, col = navy)
text(0.01, 0.22, "SYNTHETIC DATA - illustrative reimplementation, not market data or an empirical result",
     adj = 0, cex = 0.95, col = orange, font = 2)

# Panel 1: net pipeline inflow by region (latest week)
par(mar = c(4.5, 8.5, 3, 1.5))
o <- order(ni_last$net_inflow_bcfd)
v <- ni_last$net_inflow_bcfd[o]
bp <- barplot(v, names.arg = ni_last$region[o], horiz = TRUE, las = 1, border = NA,
              col = ifelse(v >= 0, teal, grey), xlim = range(c(0, v)) * 1.3, axes = FALSE,
              xlab = "Net pipeline inflow (Bcf/d)  - net shipper | net receiver +", cex.names = 0.9)
axis(1, at = pretty(range(c(0, v)) * 1.3), las = 1)
abline(v = 0, col = navy)
text(v, bp, sprintf("%+.1f", v), pos = ifelse(v >= 0, 4, 2), cex = 0.85, col = navy, xpd = TRUE)
title(main = paste("1. Net pipeline inflow, wk ending", format(last, "%d %b")), col.main = navy, adj = 0, cex.main = 1.05)

# Panel 2: storage reported vs expected for the exception region
reg <- if (nrow(ex)) ex$region[1] else "East"
sr <- res$storage[res$storage$region == reg, ]
par(mar = c(4.5, 4.5, 3, 1.5))
yl <- range(c(sr$storage_bcf, sr$expected_bcf), na.rm = TRUE) + c(-15, 15)
plot(sr$week_ending, sr$storage_bcf, type = "l", lwd = 2.5, col = navy, ylim = yl, las = 1,
     xlab = "Week ending (Friday)", ylab = "", xaxt = "n", bty = "l")
mtext("Working gas in storage (Bcf)", side = 2, line = 3.3, cex = 0.8)
axis.Date(1, at = sr$week_ending[c(TRUE, FALSE, FALSE)], format = "%d %b", cex.axis = 0.85)
points(sr$week_ending, sr$expected_bcf, pch = 21, bg = "white", col = teal, cex = 1.3, lwd = 2)
e <- sr[sr$exception, ]
points(e$week_ending, e$storage_bcf, pch = 19, col = orange, cex = 1.8)
segments(e$week_ending, e$expected_bcf, e$week_ending, e$storage_bcf, col = orange, lwd = 2, lty = 2)
text(e$week_ending - 1, e$storage_bcf - 4, sprintf("%+.1f Bcf vs expected", e$variance_bcf),
     adj = c(1, 1), col = orange, font = 2, cex = 0.85)
legend("topright", c("Reported", "Expected from flows", "Exception (>5 Bcf)"), bty = "n", cex = 0.85, pt.cex = 1.3,
       lty = c(1, NA, NA), lwd = c(2.5, 2, NA), pch = c(NA, 21, 19), col = c(navy, teal, orange), pt.bg = "white")
title(main = paste("2.", reg, "storage vs expected"), col.main = navy, adj = 0, cex.main = 1.05)

# Panel 3: computed vs ledger P&L by position
par(mar = c(4.5, 5, 3, 1.5))
m <- rbind(pn$computed_pnl_usd, pn$ledger_pnl_usd) / 1000
yt <- pretty(range(c(0, m)) * 1.4)
bp <- barplot(m, beside = TRUE, names.arg = pn$position_id, border = NA,
              col = c(teal, grey), ylim = range(yt), ylab = "Weekly P&L (USD thousands)",
              cex.names = 0.85, las = 1, axes = FALSE)
axis(2, at = yt, las = 1)
abline(h = 0, col = navy)
b <- which(pn$status == "BREAK")
rect(bp[1, b] - 0.6, par("usr")[3], bp[2, b] + 0.6, par("usr")[4], border = orange, lwd = 2, lty = 2)
text(mean(bp[, b]), par("usr")[4] * 0.9, "BREAK:\nsign reversed", col = orange, font = 2, cex = 0.8)
legend("topright", c("Computed: qty x mark change", "Ledger"), fill = c(teal, grey), border = NA,
       bty = "n", cex = 0.8)
title(main = paste("3. Signed P&L vs ledger,", format(last, "%d %b")), col.main = navy, adj = 0, cex.main = 1.05)
invisible(dev.off())
cat("\nWrote preview.png (synthetic data)\n")
