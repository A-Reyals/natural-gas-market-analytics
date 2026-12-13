# tests_scenarios.R -- run from the project root:  Rscript --vanilla tests_scenarios.R
# Checks for scenarios.R (balance bridge, corridor outage counterfactual, exception controls).
# Same minimal base-R harness as tests.R; exits with status 1 if any check fails.
Sys.setenv(TZ = "UTC")
source("analysis.R")
source("scenarios.R")

.failures <- 0L
.passed <- 0L
check <- function(name, expr) {
  ok <- tryCatch(isTRUE(expr), error = function(e) {
    message("  error: ", conditionMessage(e)); FALSE
  })
  if (ok) {
    .passed <<- .passed + 1L
    cat("PASS ", name, "\n", sep = "")
  } else {
    .failures <<- .failures + 1L
    cat("FAIL ", name, "\n", sep = "")
  }
}
throws <- function(expr) inherits(tryCatch({ force(expr); NULL }, error = function(e) e), "error")
near <- function(a, b, tol = 1e-8) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = tol))

d <- make_synthetic_data()
res <- run_pipeline(d)
wk <- sort(unique(d$flows$week_ending))

# ---- 1. Regional balance bridge (Bcf) ---------------------------------------
br <- balance_bridge(d, "East", wk[1], wk[10])
val <- function(b, s) b$bcf[b$step == s]
check("bridge: steps in audit order",
      identical(br$step, c("Opening stock", "Production", "Pipeline receipts", "Pipeline deliveries",
                           "Demand", "Flow-implied closing", "Reported closing", "Unexplained residual")))
check("bridge: opening and reported closing are the reported inventories",
      near(val(br, "Opening stock"), 620) && near(val(br, "Reported closing"), 511.3))
check("bridge: flows are 7 x daily rates summed over weeks after the opening week",
      { f <- d$fundamentals[d$fundamentals$region == "East" & d$fundamentals$week_ending > wk[1], ]
        near(val(br, "Production"), 7 * sum(f$production_bcfd)) && near(val(br, "Demand"), -7 * sum(f$demand_bcfd)) })
check("bridge: deliveries negative, receipts non-negative",
      val(br, "Pipeline deliveries") <= 0 && val(br, "Pipeline receipts") >= 0)
check("bridge: flow-implied closing = opening + components",
      near(val(br, "Flow-implied closing"), sum(br$bcf[1:5])))
check("bridge: residual = reported - implied = sum of weekly storage variances",
      { s <- res$storage[res$storage$region == "East", ]
        near(val(br, "Unexplained residual"), val(br, "Reported closing") - val(br, "Flow-implied closing")) &&
          near(val(br, "Unexplained residual"), sum(s$variance_bcf, na.rm = TRUE), 1e-6) })
check("bridge: measure column drives a waterfall",
      identical(br$measure, c("absolute", rep("relative", 4), "total", "absolute", "relative")))
check("bridge: rejects unknown region and a window with no flow weeks",
      throws(balance_bridge(d, "Atlantis", wk[1], wk[10])) && throws(balance_bridge(d, "East", wk[3], wk[3])))

# ---- 2. Corridor outage counterfactual (Bcf/d) ------------------------------
alt <- c("Line 1", "Line 4")                       # South Central -> Midwest -> East
sc <- outage_scenario(d$flows, "Line 2", wk[3], outage_weeks = 2, cut_frac = 0.6,
                      recovery_weeks = 2, alt_route = alt, headroom = 0.10)
w <- sc$weekly
base2 <- d$flows$flow_bcfd[d$flows$pipeline == "Line 2"]
check("outage: cut profile is full cut, then linear recovery, then normal",
      near(w$cut_frac, c(0, 0, 0.6, 0.6, 0.4, 0.2, 0, 0, 0, 0)))
check("outage: lost volume = cut x base corridor flow",
      near(w$lost_bcfd, w$cut_frac * base2))
check("outage: capacity = (1 + headroom) x max observed flow on each route leg",
      near(sc$capacity$capacity_bcfd[sc$capacity$pipeline == "Line 4"],
           1.1 * max(d$flows$flow_bcfd[d$flows$pipeline == "Line 4"])))
check("outage: reroute limited by the tightest leg's spare capacity and by the loss",
      all(w$rerouted_bcfd <= w$spare_bcfd + 1e-12) && all(w$rerouted_bcfd <= w$lost_bcfd + 1e-12) &&
        near(w$rerouted_bcfd, pmin(w$lost_bcfd, w$spare_bcfd)))
check("outage: unserved = lost - rerouted",
      near(w$unserved_bcfd, w$lost_bcfd - w$rerouted_bcfd))
check("outage: counterfactual flows keep schema, cut the corridor and add reroute to every leg",
      { cf <- sc$flows; identical(names(cf), names(d$flows)) && nrow(cf) == nrow(d$flows) &&
          near(cf$flow_bcfd[cf$pipeline == "Line 2"], base2 - w$lost_bcfd) &&
          near(cf$flow_bcfd[cf$pipeline == "Line 4"], d$flows$flow_bcfd[d$flows$pipeline == "Line 4"] + w$rerouted_bcfd) &&
          near(cf$flow_bcfd[cf$pipeline == "Line 1"], d$flows$flow_bcfd[d$flows$pipeline == "Line 1"] + w$rerouted_bcfd) })
check("outage: untouched pipelines unchanged",
      { cf <- sc$flows; k <- !cf$pipeline %in% c("Line 1", "Line 2", "Line 4")
        identical(cf$flow_bcfd[k], d$flows$flow_bcfd[k]) })
check("outage: no alternative route means nothing rerouted",
      { s0 <- outage_scenario(d$flows, "Line 2", wk[3], 2, 0.6, 2)
        all(s0$weekly$rerouted_bcfd == 0) && near(s0$weekly$unserved_bcfd, s0$weekly$lost_bcfd) })
check("outage: rejects a route that does not join the corridor endpoints",
      throws(outage_scenario(d$flows, "Line 2", wk[3], 2, 0.6, 2, alt_route = c("Line 1", "Line 3"))) &&
        throws(outage_scenario(d$flows, "Line 2", wk[3], 2, 0.6, 2, alt_route = "Line 2")))
check("outage: rejects bad cut, opening-week start and a window past the data",
      throws(outage_scenario(d$flows, "Line 2", wk[3], 2, 1.2)) &&
        throws(outage_scenario(d$flows, "Line 2", wk[1], 2, 0.5)) &&
        throws(outage_scenario(d$flows, "Line 2", wk[9], 2, 0.5, 2)) &&
        throws(outage_scenario(d$flows, "Line 9", wk[3], 2, 0.5)))

# ---- 3. Stock impact at both endpoints (Bcf) --------------------------------
im <- stock_impact(d, sc)
at <- function(r, i = 10) im[im$region == r & im$week_ending == wk[i], ]
check("impact: conservation, regional stock deltas sum to zero every week",
      all(abs(tapply(im$delta_stock_bcf, im$week_ending, sum)) < 1e-9))
check("impact: destination loses and origin keeps 7 x unserved volume",
      near(at("East")$delta_stock_bcf, -7 * sum(w$unserved_bcfd)) &&
        near(at("South Central")$delta_stock_bcf, 7 * sum(w$unserved_bcfd)))
check("impact: transit region on the reroute is unchanged; off-route regions untouched",
      all(abs(im$delta_stock_bcf[im$region %in% c("Midwest", "Mountain", "Pacific")]) < 1e-9))
check("impact: no change at the opening week; counterfactual = reported + cumulative delta",
      all(im$delta_stock_bcf[im$week_ending == wk[1]] == 0) &&
        near(im$counterfactual_bcf, im$reported_bcf + im$delta_stock_bcf))
check("impact: cumulative stock delta = 7 x running sum of net-inflow change",
      { e <- im[im$region == "East", ]; near(e$delta_stock_bcf, 7 * cumsum(c(0, e$delta_net_bcfd[-1]))) })
check("impact: bridge on counterfactual flows moves receipts by exactly the destination impact",
      { b0 <- balance_bridge(d, "East", wk[1], wk[10]); b1 <- balance_bridge(d, "East", wk[1], wk[10], sc$flows)
        near(b1$bcf[b1$step == "Pipeline receipts"] - b0$bcf[b0$step == "Pipeline receipts"], at("East")$delta_stock_bcf) })

# ---- 4. Exception pairing across corridor endpoints -------------------------
pr <- pair_exceptions(res$storage, d$flows, 5)
check("pairing: the planted East exception is checked against both connected regions",
      setequal(pr$counterparty, c("Midwest", "South Central")) && all(pr$region == "East"))
check("pairing: no offsetting counterparty, so the planted East shortfall is unpaired",
      !any(pr$paired))
check("pairing: an unrecorded outage (stocks move, flow ledger does not) is flagged at both ends and paired",
      { s0 <- outage_scenario(d$flows, "Line 2", wk[3], 2, 0.6, 2)
        i0 <- stock_impact(d, s0)
        st <- data.frame(week_ending = i0$week_ending, region = i0$region, storage_bcf = i0$counterfactual_bcf)
        sv <- storage_vs_expected(res$balance, st, 5)
        p <- pair_exceptions(sv, d$flows, 5)
        q <- p[p$week_ending == wk[3] & p$region == "East" & p$counterparty == "South Central", ]
        nrow(q) == 1 && q$paired && sum(sv$exception & sv$week_ending == wk[3]) == 2 })
check("pairing: empty result when there are no exceptions",
      nrow(pair_exceptions(transform(res$storage, exception = FALSE), d$flows, 5)) == 0)

# ---- 5. Corridor volume stress grid -----------------------------------------
g <- stress_grid(d, "Line 2", wk[3], cut_fracs = c(0.25, 0.5, 1), durations = c(1, 3),
                 recovery_weeks = 2, alt_route = alt, headroom = 0.10)
check("stress: one row per cut x duration", nrow(g) == 6 && setequal(g$cut_frac, c(0.25, 0.5, 1)))
check("stress: endpoint impacts conserve and equal minus unserved volume",
      near(g$destination_bcf, -g$origin_bcf) && near(g$destination_bcf, -(g$lost_bcf - g$rerouted_bcf)))
check("stress: deeper or longer outages never reduce the destination loss",
      { a <- g[order(g$outage_weeks, g$cut_frac), ]
        all(diff(a$destination_bcf[a$outage_weeks == 1]) <= 1e-12) &&
          all(g$destination_bcf[g$outage_weeks == 3] <= g$destination_bcf[g$outage_weeks == 1] + 1e-12) })
check("stress: grid row reproduces the single scenario",
      { s1 <- outage_scenario(d$flows, "Line 2", wk[3], 3, 0.5, 2, alt, 0.10)
        near(g$destination_bcf[g$cut_frac == 0.5 & g$outage_weeks == 3],
             stock_impact(d, s1)$delta_stock_bcf[im$region == "East" & im$week_ending == wk[10]]) })
check("stress: reroute share between 0 and 1", all(g$reroute_share >= 0 & g$reroute_share <= 1))

# ---- 6. Ledger correction, retest and control register ----------------------
cx <- correct_sign_reversals(d$ledger, res$pnl)
re <- reconcile_pnl(d$positions, d$marks, cx$ledger, 1)
check("correction: one journal entry for the planted sign reversal, adjustment = -difference",
      nrow(cx$journal) == 1 && cx$journal$position_id == d$planted$pnl_position &&
        near(cx$journal$adjustment_usd, -res$pnl$difference_usd[res$pnl$status == "BREAK"]) &&
        near(cx$journal$ledger_after_usd, cx$journal$ledger_before_usd + cx$journal$adjustment_usd))
check("correction: retest after correction reconciles every position-week",
      all(re$status == "OK") && nrow(re) == nrow(res$pnl))
check("correction: only the corrected row changes",
      sum(cx$ledger$ledger_pnl_usd != d$ledger$ledger_pnl_usd) == 1)
check("correction: unexplained breaks are never auto-corrected",
      { l3 <- d$ledger; l3$ledger_pnl_usd[1] <- l3$ledger_pnl_usd[1] + 500
        p3 <- reconcile_pnl(d$positions, d$marks, l3, 1); c3 <- correct_sign_reversals(l3, p3)
        nrow(c3$journal) == 1 && identical(c3$ledger$ledger_pnl_usd[1], l3$ledger_pnl_usd[1]) })
check("correction: no breaks gives an empty journal and an unchanged ledger",
      { c0 <- correct_sign_reversals(cx$ledger, re); nrow(c0$journal) == 0 && identical(c0$ledger, cx$ledger) })

reg <- control_register(res, re, cx$journal, pr, im, sc)
check("register: six controls with ids C1-C6", identical(reg$id, paste0("C", 1:6)))
check("register: storage exception stays open (no plug), P&L break corrected and retested, rest pass",
      reg$status[reg$id == "C2"] == "Open" && reg$status[reg$id == "C3"] == "Corrected, retest passed" &&
        all(reg$status[!reg$id %in% c("C2", "C3")] == "Pass"))
check("register: P&L control stays open when the retest still breaks",
      control_register(res, res$pnl, cx$journal[0, ], pr, im, sc)$status[3] == "Open")
check("register: reroute result reports weekly utilisation of spare, never a cross-week max/min",
      grepl("^peak 100% of weekly spare used", reg$result[reg$id == "C6"]))
check("register: every non-pass control carries an action and a retest rule",
      all(nchar(reg$action[reg$status != "Pass"]) > 0) && all(nchar(reg$retest) > 0))

cat(sprintf("\n%d passed, %d failed\n", .passed, .failures))
if (.failures > 0) quit(status = 1)
