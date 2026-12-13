# tests.R -- run from the project root:  Rscript --vanilla tests.R
# Minimal base-R test harness; exits with status 1 if any check fails.
Sys.setenv(TZ = "UTC")
source("analysis.R")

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

w1 <- as.Date("2026-01-02")  # a Friday
w2 <- w1 + 7

# ---- 1. Pipeline flows -> regional net inflow (Bcf/d) ---------------------
flows <- data.frame(
  week_ending = c(w1, w1, w1),
  pipeline    = c("P1", "P2", "P3"),
  from_region = c("South Central", "South Central", "Midwest"),
  to_region   = c("Midwest", "East", "East"),
  flow_bcfd   = c(2.0, 1.5, 0.5),
  stringsAsFactors = FALSE
)
ni <- pipeline_net_inflow(flows)
get_ni <- function(r) ni$net_inflow_bcfd[ni$region == r]
check("net inflow: receiving region positive", isTRUE(all.equal(get_ni("East"), 2.0)))
check("net inflow: transit region nets receipts minus deliveries", isTRUE(all.equal(get_ni("Midwest"), 1.5)))
check("net inflow: supply region negative", isTRUE(all.equal(get_ni("South Central"), -3.5)))
check("net inflow: conserved across regions (sums to zero)", abs(sum(ni$net_inflow_bcfd)) < 1e-12)
check("net inflow: receipts and deliveries reported separately",
      all(c("receipts_bcfd", "deliveries_bcfd") %in% names(ni)) &&
        isTRUE(all.equal(ni$receipts_bcfd[ni$region == "Midwest"], 2.0)))
check("net inflow: rejects negative flows", throws(pipeline_net_inflow(transform(flows, flow_bcfd = -1))))
check("net inflow: rejects a pipeline that starts and ends in the same region",
      throws(pipeline_net_inflow(transform(flows, to_region = from_region))))
check("net inflow: rejects missing columns", throws(pipeline_net_inflow(flows[, -5])))

# ---- 2. Regional balance -> implied weekly storage change (Bcf) -----------
fund <- data.frame(
  week_ending = c(w1, w1, w1),
  region = c("East", "Midwest", "South Central"),
  production_bcfd = c(1.0, 0.0, 6.0),
  demand_bcfd = c(2.5, 1.0, 2.0),
  stringsAsFactors = FALSE
)
bal <- regional_balance(ni, fund)
eb <- bal[bal$region == "East", ]
check("balance: production + net inflow - demand (Bcf/d)", isTRUE(all.equal(eb$balance_bcfd, 0.5)))
check("balance: weekly implied change = 7 x daily balance (Bcf)", isTRUE(all.equal(eb$implied_change_bcf, 3.5)))
check("balance: region with no pipeline rows treated as zero inflow",
      {
        f2 <- rbind(fund, data.frame(week_ending = w1, region = "Pacific", production_bcfd = 1,
                                     demand_bcfd = 1, stringsAsFactors = FALSE))
        b2 <- regional_balance(ni, f2)
        isTRUE(all.equal(b2$net_inflow_bcfd[b2$region == "Pacific"], 0))
      })

# ---- 3. Storage vs expected -------------------------------------------------
bal2 <- data.frame(week_ending = c(w1, w2, w1, w2), region = c("East", "East", "Midwest", "Midwest"),
                   implied_change_bcf = c(3.5, -10, 2, -4), stringsAsFactors = FALSE)
stor <- data.frame(week_ending = c(w1, w2, w1, w2), region = c("East", "East", "Midwest", "Midwest"),
                   storage_bcf = c(500, 484, 300, 296.5), stringsAsFactors = FALSE)
sv <- storage_vs_expected(bal2, stor, tolerance_bcf = 3)
e2 <- sv[sv$region == "East" & sv$week_ending == w2, ]
m2 <- sv[sv$region == "Midwest" & sv$week_ending == w2, ]
check("storage: expected = prior reported inventory + implied change", isTRUE(all.equal(e2$expected_bcf, 490)))
check("storage: variance = reported - expected (signed)", isTRUE(all.equal(e2$variance_bcf, -6)))
check("storage: exception flagged when |variance| > tolerance", isTRUE(e2$exception) && !isTRUE(m2$exception))
check("storage: first week has no prior so no expectation and no flag",
      is.na(sv$expected_bcf[sv$region == "East" & sv$week_ending == w1]) &&
        identical(sv$exception[sv$region == "East" & sv$week_ending == w1], FALSE))
check("storage: unsorted input gives same answer",
      { sv2 <- storage_vs_expected(bal2[4:1, ], stor[c(2, 4, 1, 3), ], 3)
        isTRUE(all.equal(sv2$variance_bcf[sv2$region == "East" & sv2$week_ending == w2], -6)) })
check("storage: rejects non-positive tolerance", throws(storage_vs_expected(bal2, stor, 0)))
check("storage: exception carries a plain-language action",
      nchar(e2$action) > 0 && grepl("withdrew more", e2$action))

# ---- 4. Signed P&L vs ledger ------------------------------------------------
positions <- data.frame(position_id = c("L1", "S1", "S2"), hub = c("HubA", "HubA", "HubB"),
                        quantity_mmbtu = c(10000, -5000, -20000), stringsAsFactors = FALSE)
marks <- data.frame(hub = c("HubA", "HubA", "HubB", "HubB"), mark_date = c(w1, w2, w1, w2),
                    price_usd_mmbtu = c(3.00, 3.20, 2.50, 2.40), stringsAsFactors = FALSE)
ledger <- data.frame(position_id = c("L1", "S1", "S2"), mark_date = c(w2, w2, w2),
                     ledger_pnl_usd = c(2000, 1000, 2000), stringsAsFactors = FALSE)
rc <- reconcile_pnl(positions, marks, ledger, tolerance_usd = 1)
row <- function(id) rc[rc$position_id == id, ]
check("pnl: long gains when mark rises (qty x change in mark)", isTRUE(all.equal(row("L1")$computed_pnl_usd, 2000)))
check("pnl: short loses when mark rises", isTRUE(all.equal(row("S1")$computed_pnl_usd, -1000)))
check("pnl: short gains when mark falls", isTRUE(all.equal(row("S2")$computed_pnl_usd, 2000)))
check("pnl: matching ledger rows are OK", row("L1")$status == "OK" && row("S2")$status == "OK")
check("pnl: sign-reversed ledger row is a BREAK diagnosed as sign reversal",
      row("S1")$status == "BREAK" && grepl("sign", row("S1")$diagnosis, ignore.case = TRUE))
check("pnl: break carries an actionable next step", grepl("long/short", row("S1")$action))
check("pnl: difference = ledger - computed", isTRUE(all.equal(row("S1")$difference_usd, 2000)))
check("pnl: missing ledger entry is reported, not silently dropped",
      { r2 <- reconcile_pnl(positions, marks, ledger[1:2, ], 1)
        r2$status[r2$position_id == "S2"] == "BREAK" && grepl("missing", r2$diagnosis[r2$position_id == "S2"], ignore.case = TRUE) })
check("pnl: other differences diagnosed as unexplained",
      { l3 <- ledger; l3$ledger_pnl_usd[3] <- 2500
        r3 <- reconcile_pnl(positions, marks, l3, 1)
        grepl("unexplained", r3$diagnosis[r3$position_id == "S2"], ignore.case = TRUE) })
check("pnl: within-tolerance rounding is OK",
      { l4 <- ledger; l4$ledger_pnl_usd[1] <- 2000.4
        reconcile_pnl(positions, marks, l4, 1)$status[1] == "OK" })
check("pnl: missing prior mark is an error, not a zero P&L",
      throws(reconcile_pnl(positions, marks[-1, ], ledger, 1)))

# ---- 4b. Reconciliation completeness and input integrity --------------------
w3 <- w2 + 7
marks3 <- rbind(marks, data.frame(hub = c("HubA", "HubB"), mark_date = c(w3, w3),
                                  price_usd_mmbtu = c(3.10, 2.45), stringsAsFactors = FALSE))
check("pnl: expected dates come from marks; a whole missing ledger date is reported",
      { r <- reconcile_pnl(positions, marks3, ledger, 1)   # ledger has w2 only
        nrow(r) == 6 && all(r$mark_date %in% c(w2, w3)) &&
          all(r$status[r$mark_date == w3] == "BREAK") &&
          all(grepl("missing", r$diagnosis[r$mark_date == w3], ignore.case = TRUE)) })
check("pnl: first mark date is the initial mark, not a P&L date",
      { r <- reconcile_pnl(positions, marks3, ledger, 1); !any(r$mark_date == w1) })
check("pnl: empty ledger still lists every position x date as missing",
      { r <- reconcile_pnl(positions, marks, ledger[0, ], 1)
        nrow(r) == 3 && all(r$status == "BREAK") && all(grepl("missing", r$diagnosis, ignore.case = TRUE)) })
check("pnl: rejects ledger rows for unknown positions",
      throws(reconcile_pnl(positions, marks, rbind(ledger, data.frame(position_id = "X9", mark_date = w2,
                                                                     ledger_pnl_usd = 5)), 1)))
check("pnl: rejects ledger rows on dates with no P&L period",
      throws(reconcile_pnl(positions, marks, rbind(ledger, data.frame(position_id = "L1", mark_date = w1,
                                                                     ledger_pnl_usd = 0)), 1)))
check("pnl: rejects duplicate ledger rows", throws(reconcile_pnl(positions, marks, ledger[c(1, 1, 2, 3), ], 1)))
check("pnl: rejects duplicate marks", throws(reconcile_pnl(positions, marks[c(1, 1, 2, 3, 4), ], ledger, 1)))
check("pnl: rejects duplicate position IDs", throws(reconcile_pnl(positions[c(1, 1, 2, 3), ], marks, ledger, 1)))
check("pnl: rejects non-finite marks",
      throws(reconcile_pnl(positions, transform(marks, price_usd_mmbtu = c(3, NA, 2.5, 2.4)), ledger, 1)) &&
        throws(reconcile_pnl(positions, transform(marks, price_usd_mmbtu = c(3, Inf, 2.5, 2.4)), ledger, 1)))
check("pnl: rejects marks that are not weekly",
      throws(reconcile_pnl(positions, transform(marks, mark_date = c(w1, w2 + 7, w1, w2 + 7)),
                           transform(ledger, mark_date = w2 + 7), 1)))
check("pnl: rejects a position whose hub has no marks",
      throws(reconcile_pnl(transform(positions, hub = c("HubA", "HubA", "HubC")), marks, ledger, 1)))

# ---- 4c. Duplicate region-week inputs ---------------------------------------
check("balance: rejects duplicate region-week fundamentals", throws(regional_balance(ni, fund[c(1, 1, 2, 3), ])))
check("balance: rejects duplicate region-week net inflow", throws(regional_balance(ni[c(1, 1, 2, 3), ], fund)))
check("storage: rejects duplicate region-week storage", throws(storage_vs_expected(bal2, stor[c(1, 1, 2, 3, 4), ], 3)))
check("storage: rejects duplicate region-week balance", throws(storage_vs_expected(bal2[c(1, 1, 2, 3, 4), ], stor, 3)))

# ---- 5. Synthetic demo data end-to-end --------------------------------------
d <- make_synthetic_data()
check("synthetic: weeks end on Fridays", all(weekdays(unique(d$flows$week_ending)) == "Friday"))
check("synthetic: deterministic", identical(d, make_synthetic_data()))
res <- run_pipeline(d)
check("synthetic: exactly one storage exception, injected in the planted region/week",
      sum(res$storage$exception) == 1 &&
        res$storage$region[res$storage$exception] == d$planted$storage_region &&
        res$storage$week_ending[res$storage$exception] == d$planted$storage_week)
check("synthetic: exactly one P&L break, the planted sign reversal",
      sum(res$pnl$status == "BREAK") == 1 &&
        res$pnl$position_id[res$pnl$status == "BREAK"] == d$planted$pnl_position &&
        grepl("sign", res$pnl$diagnosis[res$pnl$status == "BREAK"], ignore.case = TRUE))
check("synthetic: ledger covers every expected position x mark date",
      nrow(res$pnl) == nrow(d$positions) * (length(unique(d$marks$mark_date)) - 1) &&
        !any(grepl("missing", res$pnl$diagnosis, ignore.case = TRUE)))
check("synthetic: applying the suggested ledger correction resolves the planted break",
      { b <- res$pnl[res$pnl$status == "BREAK", ]
        l2 <- d$ledger
        i <- l2$position_id == b$position_id & l2$mark_date == b$mark_date
        l2$ledger_pnl_usd[i] <- l2$ledger_pnl_usd[i] - b$difference_usd
        all(reconcile_pnl(d$positions, d$marks, l2, 1)$status == "OK") })
check("synthetic: pipeline flows conserve gas every week",
      all(abs(tapply(res$net_inflow$net_inflow_bcfd, res$net_inflow$week_ending, sum)) < 1e-9))

cat(sprintf("\n%d passed, %d failed\n", .passed, .failures))
if (.failures > 0) quit(status = 1)
