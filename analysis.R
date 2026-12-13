# analysis.R -- weekly regional natural-gas operating balance and P&L reconciliation.
# Function definitions only; see demo.R for a run on SYNTHETIC data and tests.R for checks.
# Base R only. Units used throughout:
#   flows, production, demand, balance ........ Bcf/d (average over the 7-day week)
#   storage inventory, implied change, variance  Bcf   (end-of-week inventory)
#   quantity .................................. MMBtu (signed: + long, - short)
#   marks ..................................... USD/MMBtu
#   P&L ....................................... USD
# Dates: `week_ending` / `mark_date` are the Friday that closes each 7-day week.

require_cols <- function(df, cols, what) {
  missing <- setdiff(cols, names(df))
  if (length(missing)) stop(what, " is missing column(s): ", paste(missing, collapse = ", "))
  invisible(TRUE)
}

reject_duplicates <- function(df, cols, what) {
  if (anyDuplicated(df[, cols, drop = FALSE]))
    stop(what, " has duplicate ", paste(cols, collapse = " x "), " rows")
  invisible(TRUE)
}

# 1. Pipeline flows -> regional receipts, deliveries and net inflow (Bcf/d).
#    Each row is one pipeline moving gas from one region into another in a week.
pipeline_net_inflow <- function(flows) {
  require_cols(flows, c("week_ending", "pipeline", "from_region", "to_region", "flow_bcfd"), "flows")
  if (any(is.na(flows$flow_bcfd)) || any(flows$flow_bcfd < 0))
    stop("flow_bcfd must be non-negative; record direction with from_region/to_region")
  if (any(flows$from_region == flows$to_region))
    stop("a pipeline row must cross a regional boundary (from_region != to_region)")
  weeks <- sort(unique(flows$week_ending))
  regions <- sort(unique(c(flows$from_region, flows$to_region)))
  grid <- expand.grid(week_ending = weeks, region = regions, stringsAsFactors = FALSE)
  key <- function(w, r) paste(as.character(w), r)
  rec <- tapply(flows$flow_bcfd, key(flows$week_ending, flows$to_region), sum)
  del <- tapply(flows$flow_bcfd, key(flows$week_ending, flows$from_region), sum)
  k <- key(grid$week_ending, grid$region)
  grid$receipts_bcfd <- ifelse(is.na(rec[k]), 0, rec[k])
  grid$deliveries_bcfd <- ifelse(is.na(del[k]), 0, del[k])
  grid$net_inflow_bcfd <- grid$receipts_bcfd - grid$deliveries_bcfd
  grid$week_ending <- as.Date(grid$week_ending)
  grid <- grid[order(grid$week_ending, grid$region), ]
  rownames(grid) <- NULL
  grid
}

# 2. Regional balance: production + net pipeline inflow - demand (Bcf/d);
#    implied storage change over the week = 7 x balance (Bcf). Positive = injection.
regional_balance <- function(net_inflow, fundamentals) {
  require_cols(fundamentals, c("week_ending", "region", "production_bcfd", "demand_bcfd"), "fundamentals")
  require_cols(net_inflow, c("week_ending", "region", "net_inflow_bcfd"), "net_inflow")
  reject_duplicates(fundamentals, c("week_ending", "region"), "fundamentals")
  reject_duplicates(net_inflow, c("week_ending", "region"), "net_inflow")
  b <- merge(fundamentals, net_inflow[, c("week_ending", "region", "net_inflow_bcfd")],
             by = c("week_ending", "region"), all.x = TRUE)
  b$net_inflow_bcfd[is.na(b$net_inflow_bcfd)] <- 0
  b$balance_bcfd <- b$production_bcfd + b$net_inflow_bcfd - b$demand_bcfd
  b$implied_change_bcf <- 7 * b$balance_bcfd
  b <- b[order(b$region, b$week_ending), ]
  rownames(b) <- NULL
  b
}

# 3. Storage vs expected: expected = last week's reported inventory + this week's
#    implied change. variance = reported - expected. Flag |variance| > tolerance.
storage_vs_expected <- function(balance, storage, tolerance_bcf) {
  require_cols(balance, c("week_ending", "region", "implied_change_bcf"), "balance")
  require_cols(storage, c("week_ending", "region", "storage_bcf"), "storage")
  if (!is.numeric(tolerance_bcf) || length(tolerance_bcf) != 1 || tolerance_bcf <= 0)
    stop("tolerance_bcf must be a single positive number (Bcf)")
  reject_duplicates(balance, c("week_ending", "region"), "balance")
  reject_duplicates(storage, c("week_ending", "region"), "storage")
  s <- merge(storage, balance[, c("week_ending", "region", "implied_change_bcf")],
             by = c("week_ending", "region"), all.x = TRUE)
  s <- s[order(s$region, s$week_ending), ]
  prior <- ave(s$storage_bcf, s$region, FUN = function(x) c(NA, head(x, -1)))
  prior_week <- ave(as.numeric(s$week_ending), s$region, FUN = function(x) c(NA, head(x, -1)))
  prior[!is.na(prior_week) & (as.numeric(s$week_ending) - prior_week) != 7] <- NA  # gap in history
  s$expected_bcf <- prior + s$implied_change_bcf
  s$variance_bcf <- s$storage_bcf - s$expected_bcf
  s$exception <- !is.na(s$variance_bcf) & abs(s$variance_bcf) > tolerance_bcf
  s$action <- ""
  neg <- s$exception & s$variance_bcf < 0
  pos <- s$exception & s$variance_bcf > 0
  s$action[neg] <- sprintf(
    "%s withdrew more (or injected less) than the flow balance implies by %.1f Bcf: check for unreported pipeline deliveries out of the region, an under-forecast of demand, or a storage-report revision before relying on the balance.",
    s$region[neg], -s$variance_bcf[neg])
  s$action[pos] <- sprintf(
    "%s withdrew less (or injected more) than the flow balance implies by %.1f Bcf: check for unreported pipeline receipts, an over-forecast of demand, or a storage-report revision before relying on the balance.",
    s$region[pos], s$variance_bcf[pos])
  rownames(s) <- NULL
  s
}

# 4. Signed P&L vs ledger. computed P&L = signed quantity (MMBtu) x
#    (mark at mark_date - previous mark for the same hub) (USD/MMBtu).
#    Positions are held fixed over the whole mark history. Expected P&L dates are
#    every mark date of the position's hub after its first (initial) mark, and marks
#    must be exactly 7 days apart. Every position is reconciled on every expected
#    date, so absent ledger rows (even a whole missing date) are breaks. Ledger rows
#    for unknown positions or non-P&L dates, duplicates and non-finite marks are errors.
reconcile_pnl <- function(positions, marks, ledger, tolerance_usd) {
  require_cols(positions, c("position_id", "hub", "quantity_mmbtu"), "positions")
  require_cols(marks, c("hub", "mark_date", "price_usd_mmbtu"), "marks")
  require_cols(ledger, c("position_id", "mark_date", "ledger_pnl_usd"), "ledger")
  if (!is.numeric(tolerance_usd) || length(tolerance_usd) != 1 || tolerance_usd < 0)
    stop("tolerance_usd must be a single non-negative number (USD)")
  reject_duplicates(positions, "position_id", "positions")
  reject_duplicates(marks, c("hub", "mark_date"), "marks")
  reject_duplicates(ledger, c("position_id", "mark_date"), "ledger")
  if (!is.numeric(marks$price_usd_mmbtu) || any(!is.finite(marks$price_usd_mmbtu)))
    stop("price_usd_mmbtu must be finite for every mark")
  marks$mark_date <- as.Date(marks$mark_date)
  ledger$mark_date <- as.Date(ledger$mark_date)
  if (any(is.na(marks$mark_date)) || any(is.na(ledger$mark_date))) stop("mark_date must not be NA")
  hubs <- unique(positions$hub)
  no_marks <- setdiff(hubs, marks$hub)
  if (length(no_marks)) stop("no marks for hub(s): ", paste(no_marks, collapse = ", "))
  expected <- do.call(rbind, lapply(hubs, function(h) {
    dts <- sort(marks$mark_date[marks$hub == h])
    if (any(diff(as.numeric(dts)) != 7))
      stop("marks for ", h, " must be weekly (successive mark dates exactly 7 days apart)")
    if (length(dts) < 2) stop("no prior mark for ", h, "; need at least two weekly marks to compute P&L")
    data.frame(hub = h, mark_date = dts[-1], stringsAsFactors = FALSE)
  }))
  out <- merge(positions, expected, by = "hub")
  orphan_id <- setdiff(ledger$position_id, positions$position_id)
  if (length(orphan_id)) stop("ledger rows for unknown position(s): ", paste(orphan_id, collapse = ", "))
  lk <- paste(ledger$position_id, ledger$mark_date)
  orphan_dt <- !(lk %in% paste(out$position_id, out$mark_date))
  if (any(orphan_dt))
    stop("ledger rows on dates with no P&L period for the position's hub: ", paste(lk[orphan_dt], collapse = "; "))
  mark_change <- function(hub, d) {
    m <- marks[marks$hub == hub, ]
    m$price_usd_mmbtu[m$mark_date == d] - m$price_usd_mmbtu[m$mark_date == d - 7]
  }
  out$mark_change_usd_mmbtu <- mapply(mark_change, out$hub, out$mark_date, USE.NAMES = FALSE)
  out$computed_pnl_usd <- out$quantity_mmbtu * out$mark_change_usd_mmbtu
  out <- merge(out, ledger[, c("position_id", "mark_date", "ledger_pnl_usd")],
               by = c("position_id", "mark_date"), all.x = TRUE)
  out$difference_usd <- out$ledger_pnl_usd - out$computed_pnl_usd
  missing <- is.na(out$ledger_pnl_usd)
  ok <- !missing & abs(out$difference_usd) <= tolerance_usd
  flipped <- !missing & !ok & abs(out$computed_pnl_usd) > tolerance_usd &
    abs(out$ledger_pnl_usd + out$computed_pnl_usd) <= tolerance_usd
  out$status <- ifelse(ok, "OK", "BREAK")
  out$diagnosis <- ifelse(ok, "Agrees within tolerance",
                   ifelse(missing, "Missing ledger entry",
                   ifelse(flipped, "Sign reversed: ledger P&L is the negative of the computed P&L",
                          "Unexplained difference")))
  direction <- ifelse(out$quantity_mmbtu >= 0, "long", "short")
  out$action <- ifelse(ok, "",
    ifelse(missing, sprintf("Book the missing %s P&L for %s or confirm the position was closed.",
                            format(out$mark_date), out$position_id),
    ifelse(flipped, sprintf(
      "Check the long/short flag on %s (system shows %s %s MMBtu); if the position is %s, correct the ledger by %+.0f USD.",
      out$position_id, direction, format(abs(out$quantity_mmbtu), big.mark = ","), direction,
      -out$difference_usd),
      sprintf("Re-pull both %s marks and the traded quantity for %s; difference is %+.0f USD.",
              out$hub, out$position_id, out$difference_usd))))
  out <- out[order(out$mark_date, out$position_id), ]
  rownames(out) <- NULL
  out
}

# 5. Deterministic SYNTHETIC data (no RNG, no external files). Winter withdrawal
#    season; one storage exception and one P&L sign reversal are planted on purpose.
make_synthetic_data <- function(n_weeks = 10, first_week = as.Date("2026-01-09")) {
  weeks <- first_week + 7 * (seq_len(n_weeks) - 1)
  regions <- c("East", "Midwest", "Mountain", "Pacific", "South Central")
  k <- seq_len(n_weeks)
  pipes <- data.frame(
    pipeline = c("Line 1", "Line 2", "Line 3", "Line 4", "Line 5", "Line 6"),
    from_region = c("South Central", "South Central", "Mountain", "Midwest", "Mountain", "South Central"),
    to_region = c("Midwest", "East", "Midwest", "East", "Pacific", "Pacific"),
    base_bcfd = c(6.0, 5.0, 2.5, 3.0, 2.0, 1.0), stringsAsFactors = FALSE)
  flows <- do.call(rbind, lapply(seq_len(nrow(pipes)), function(i) data.frame(
    week_ending = weeks, pipeline = pipes$pipeline[i], from_region = pipes$from_region[i],
    to_region = pipes$to_region[i],
    flow_bcfd = round(pipes$base_bcfd[i] * (1 + 0.06 * sin(k * 0.9 + i)), 2),
    stringsAsFactors = FALSE)))
  ni <- pipeline_net_inflow(flows)
  production <- c(East = 4.0, Midwest = 0.5, Mountain = 6.0, Pacific = 0.4, "South Central" = 13.0)
  # Target withdrawal rate (Bcf/d) tapers as winter ends; demand is set so the balance hits it.
  withdraw_base <- c(East = 2.2, Midwest = 2.6, Mountain = 0.6, Pacific = 0.7, "South Central" = 2.0)
  fund <- do.call(rbind, lapply(seq_along(regions), function(j) {
    r <- regions[j]
    net <- ni$net_inflow_bcfd[ni$region == r]
    withdraw <- withdraw_base[[r]] * (1.15 - 0.09 * (k - 1)) + 0.25 * sin(k * 1.3 + j)
    data.frame(week_ending = weeks, region = r, production_bcfd = production[[r]],
               demand_bcfd = round(production[[r]] + net + withdraw, 2), stringsAsFactors = FALSE)
  }))
  bal <- regional_balance(ni, fund)
  start <- c(East = 620, Midwest = 760, Mountain = 190, Pacific = 230, "South Central" = 900)
  planted_region <- "East"; planted_week <- weeks[7]; planted_gap_bcf <- -12
  storage <- do.call(rbind, lapply(seq_along(regions), function(j) {
    r <- regions[j]
    ch <- bal$implied_change_bcf[bal$region == r][order(bal$week_ending[bal$region == r])]
    noise <- round(0.8 * sin(k * 1.7 + 2 * j), 1)  # reporting noise, well inside tolerance
    noise[1] <- 0
    shock <- ifelse(r == planted_region & weeks == planted_week, planted_gap_bcf, 0)
    inv <- numeric(n_weeks); inv[1] <- start[[r]]
    for (t in 2:n_weeks) inv[t] <- inv[t - 1] + ch[t] + noise[t] + shock[t]
    data.frame(week_ending = weeks, region = r, storage_bcf = round(inv, 1), stringsAsFactors = FALSE)
  }))
  hubs <- c("Hub A (supply area)", "Hub B (market area)")
  marks <- data.frame(
    hub = rep(hubs, each = n_weeks), mark_date = rep(weeks, 2),
    price_usd_mmbtu = round(c(3.10 + 0.25 * sin(k * 0.8), 3.60 + 0.30 * sin(k * 0.8 + 0.4)), 3),
    stringsAsFactors = FALSE)
  positions <- data.frame(
    position_id = c("POS-01", "POS-02", "POS-03", "POS-04"),
    hub = c(hubs[1], hubs[2], hubs[1], hubs[2]),
    quantity_mmbtu = c(50000, -30000, -20000, 40000), stringsAsFactors = FALSE)
  last <- weeks[n_weeks]
  # Positions are held all period, so the ledger books every week after the first mark.
  ledger <- do.call(rbind, lapply(weeks[-1], function(w) {
    pnl <- sapply(seq_len(nrow(positions)), function(i) {
      m <- marks[marks$hub == positions$hub[i], ]
      positions$quantity_mmbtu[i] *
        (m$price_usd_mmbtu[m$mark_date == w] - m$price_usd_mmbtu[m$mark_date == w - 7])
    })
    data.frame(position_id = positions$position_id, mark_date = w,
               ledger_pnl_usd = round(pnl, 2), stringsAsFactors = FALSE)
  }))
  planted_position <- "POS-02"  # sign reversal on the latest mark date only
  i <- ledger$position_id == planted_position & ledger$mark_date == last
  ledger$ledger_pnl_usd[i] <- -ledger$ledger_pnl_usd[i]
  list(flows = flows, fundamentals = fund, storage = storage, marks = marks,
       positions = positions, ledger = ledger,
       planted = list(storage_region = planted_region, storage_week = planted_week,
                      storage_gap_bcf = planted_gap_bcf, pnl_position = planted_position))
}

# 6. End-to-end pipeline.
run_pipeline <- function(d, storage_tolerance_bcf = 5, pnl_tolerance_usd = 1) {
  ni <- pipeline_net_inflow(d$flows)
  bal <- regional_balance(ni, d$fundamentals)
  list(net_inflow = ni, balance = bal,
       storage = storage_vs_expected(bal, d$storage, storage_tolerance_bcf),
       pnl = reconcile_pnl(d$positions, d$marks, d$ledger, pnl_tolerance_usd))
}
