# scenarios.R -- regional balance bridge, corridor outage counterfactuals and exception controls.
# Source after analysis.R. Function definitions only; tests in tests_scenarios.R. Base R only.
# Units follow analysis.R: flows Bcf/d (7-day weekly average), stocks and stock impacts Bcf,
# P&L USD. All scenario parameters are ILLUSTRATIVE assumptions applied to synthetic data.

# 1. Regional balance bridge over a window of whole weeks (Bcf).
#    Opening = reported stock at `from_week`; flows are those of the weeks after it, up to
#    and including `to_week` (the week that ends at the closing report).
balance_bridge <- function(d, region, from_week, to_week, flows = d$flows) {
  if (!region %in% d$fundamentals$region) stop("unknown region: ", region)
  from_week <- as.Date(from_week); to_week <- as.Date(to_week)
  if (to_week <= from_week) stop("to_week must be after from_week")
  ni <- pipeline_net_inflow(flows)
  ni <- ni[ni$region == region & ni$week_ending > from_week & ni$week_ending <= to_week, ]
  f <- d$fundamentals[d$fundamentals$region == region &
                        d$fundamentals$week_ending > from_week & d$fundamentals$week_ending <= to_week, ]
  n_weeks <- as.numeric(to_week - from_week) / 7
  if (nrow(f) != n_weeks || nrow(ni) != n_weeks) stop("window must contain complete weekly data")
  st <- d$storage[d$storage$region == region, ]
  opening <- st$storage_bcf[st$week_ending == from_week]
  closing <- st$storage_bcf[st$week_ending == to_week]
  if (length(opening) != 1 || length(closing) != 1) stop("reported stock missing at a window endpoint")
  comp <- c(7 * sum(f$production_bcfd), 7 * sum(ni$receipts_bcfd),
            -7 * sum(ni$deliveries_bcfd), -7 * sum(f$demand_bcfd))
  implied <- opening + sum(comp)
  data.frame(region = region,
             step = c("Opening stock", "Production", "Pipeline receipts", "Pipeline deliveries",
                      "Demand", "Flow-implied closing", "Reported closing", "Unexplained residual"),
             bcf = c(opening, comp, implied, closing, closing - implied),
             measure = c("absolute", rep("relative", 4), "total", "absolute", "relative"),
             stringsAsFactors = FALSE)
}

# 2. Counterfactual corridor outage with linear recovery and a capacity-limited reroute.
#    Assumptions (illustrative): the corridor loses `cut_frac` of its observed flow for
#    `outage_weeks`, then recovers linearly over `recovery_weeks`. Each pipeline's capacity is
#    (1 + headroom) x its maximum observed weekly flow. Lost gas may move along `alt_route`
#    (an ordered chain of pipelines joining the corridor's endpoints) up to the tightest leg's
#    spare capacity. Production and demand are held fixed: storage absorbs every change.
outage_scenario <- function(flows, pipeline, start_week, outage_weeks, cut_frac,
                            recovery_weeks = 0, alt_route = character(), headroom = 0.10) {
  require_cols(flows, c("week_ending", "pipeline", "from_region", "to_region", "flow_bcfd"), "flows")
  reject_duplicates(flows, c("week_ending", "pipeline"), "flows")
  if (!pipeline %in% flows$pipeline) stop("unknown pipeline: ", pipeline)
  if (!is.numeric(cut_frac) || length(cut_frac) != 1 || cut_frac <= 0 || cut_frac > 1)
    stop("cut_frac must be in (0, 1]")
  if (outage_weeks < 1 || recovery_weeks < 0 || headroom < 0) stop("invalid outage/recovery/headroom")
  weeks <- sort(unique(flows$week_ending))
  s <- match(as.Date(start_week), weeks)
  if (is.na(s) || s == 1) stop("start_week must be a data week after the opening week")
  if (s + outage_weeks + recovery_weeks - 1 > length(weeks)) stop("outage and recovery run past the data")
  # route validation: a chain from the corridor's origin to its destination, excluding the corridor
  ends <- unique(flows[flows$pipeline == pipeline, c("from_region", "to_region")])
  legs <- lapply(alt_route, function(p) unique(flows[flows$pipeline == p, c("from_region", "to_region")]))
  if (length(alt_route)) {
    if (pipeline %in% alt_route || any(vapply(legs, nrow, 1L) != 1)) stop("alt_route must list other known pipelines")
    from <- vapply(legs, function(l) l$from_region, ""); to <- vapply(legs, function(l) l$to_region, "")
    if (from[1] != ends$from_region || to[length(to)] != ends$to_region ||
        (length(legs) > 1 && any(head(to, -1) != from[-1])))
      stop("alt_route must be a connected chain from ", ends$from_region, " to ", ends$to_region)
  }
  k <- seq_along(weeks) - s
  cut <- ifelse(k >= 0 & k < outage_weeks, cut_frac,
         ifelse(k >= outage_weeks & k < outage_weeks + recovery_weeks,
                cut_frac * (1 - (k - outage_weeks + 1) / (recovery_weeks + 1)), 0))
  flow_of <- function(p) flows$flow_bcfd[flows$pipeline == p][order(flows$week_ending[flows$pipeline == p])]
  route <- unique(c(pipeline, alt_route))
  cap <- data.frame(pipeline = route, capacity_bcfd = (1 + headroom) * vapply(route, function(p) max(flow_of(p)), 0),
                    stringsAsFactors = FALSE)
  lost <- cut * flow_of(pipeline)
  spare <- if (length(alt_route))
    Reduce(pmin, lapply(alt_route, function(p) cap$capacity_bcfd[cap$pipeline == p] - flow_of(p))) else 0 * lost
  rerouted <- pmax(0, pmin(lost, spare))
  cf <- flows
  for (p in route) {
    i <- which(cf$pipeline == p); i <- i[order(cf$week_ending[i])]
    cf$flow_bcfd[i] <- cf$flow_bcfd[i] + if (p == pipeline) -lost else rerouted
  }
  list(flows = cf, capacity = cap,
       weekly = data.frame(week_ending = weeks, cut_frac = cut, lost_bcfd = lost, spare_bcfd = spare,
                           rerouted_bcfd = rerouted, unserved_bcfd = lost - rerouted),
       pipeline = pipeline, endpoints = c(from = ends$from_region, to = ends$to_region))
}

# 3. Stock impact (Bcf) of a scenario at every region. delta_stock = 7 x running sum of the
#    change in net inflow for weeks after the opening report (the opening stock is reported).
stock_impact <- function(d, scenario) {
  base <- pipeline_net_inflow(d$flows); alt <- pipeline_net_inflow(scenario$flows)
  m <- merge(base[, c("week_ending", "region", "net_inflow_bcfd")],
             alt[, c("week_ending", "region", "net_inflow_bcfd")], by = c("week_ending", "region"),
             suffixes = c("_base", "_scenario"))
  m$delta_net_bcfd <- m$net_inflow_bcfd_scenario - m$net_inflow_bcfd_base
  m <- m[order(m$region, m$week_ending), ]
  first <- min(m$week_ending)
  m$delta_stock_bcf <- ave(ifelse(m$week_ending == first, 0, 7 * m$delta_net_bcfd), m$region, FUN = cumsum)
  m <- merge(m, d$storage[, c("week_ending", "region", "storage_bcf")], by = c("week_ending", "region"))
  names(m)[names(m) == "storage_bcf"] <- "reported_bcf"
  m$counterfactual_bcf <- m$reported_bcf + m$delta_stock_bcf
  m <- m[order(m$region, m$week_ending),
         c("week_ending", "region", "delta_net_bcfd", "delta_stock_bcf", "reported_bcf", "counterfactual_bcf")]
  rownames(m) <- NULL
  m
}

# 4. Pair each storage exception with regions joined to it by a pipeline in that week.
#    paired = the counterparty is also an exception, of opposite sign, and the two variances
#    offset within tolerance -- the footprint of a misrecorded transfer between them. An
#    unpaired exception points to a cause inside the region (demand, report revision).
pair_exceptions <- function(sv, flows, tolerance_bcf) {
  ex <- sv[sv$exception, ]
  out <- do.call(rbind, lapply(seq_len(nrow(ex)), function(i) {
    f <- flows[flows$week_ending == ex$week_ending[i] &
                 (flows$from_region == ex$region[i] | flows$to_region == ex$region[i]), ]
    cp <- sort(unique(setdiff(c(f$from_region, f$to_region), ex$region[i])))
    if (!length(cp)) return(NULL)
    cv <- vapply(cp, function(r) {
      v <- sv$variance_bcf[sv$region == r & sv$week_ending == ex$week_ending[i]]
      if (length(v) == 1) v else NA_real_ }, 0)
    data.frame(week_ending = ex$week_ending[i], region = ex$region[i], variance_bcf = ex$variance_bcf[i],
               counterparty = cp, counter_variance_bcf = unname(cv),
               offset_bcf = ex$variance_bcf[i] + unname(cv), stringsAsFactors = FALSE)
  }))
  if (is.null(out))
    return(data.frame(week_ending = as.Date(character()), region = character(), variance_bcf = numeric(),
                      counterparty = character(), counter_variance_bcf = numeric(), offset_bcf = numeric(),
                      paired = logical()))
  out$paired <- !is.na(out$counter_variance_bcf) & abs(out$counter_variance_bcf) > tolerance_bcf &
    sign(out$counter_variance_bcf) == -sign(out$variance_bcf) & abs(out$offset_bcf) <= tolerance_bcf
  rownames(out) <- NULL
  out
}

# 5. Corridor volume stress: cut depth x outage duration, same start, recovery and route.
#    Endpoint impacts are the closing-week cumulative stock changes (Bcf).
stress_grid <- function(d, pipeline, start_week, cut_fracs, durations, recovery_weeks = 0,
                        alt_route = character(), headroom = 0.10) {
  grid <- expand.grid(cut_frac = cut_fracs, outage_weeks = durations)
  last <- max(d$flows$week_ending)
  rows <- lapply(seq_len(nrow(grid)), function(i) {
    s <- outage_scenario(d$flows, pipeline, start_week, grid$outage_weeks[i], grid$cut_frac[i],
                         recovery_weeks, alt_route, headroom)
    im <- stock_impact(d, s); fin <- im[im$week_ending == last, ]
    lost <- 7 * sum(s$weekly$lost_bcfd); rer <- 7 * sum(s$weekly$rerouted_bcfd)
    data.frame(cut_frac = grid$cut_frac[i], outage_weeks = grid$outage_weeks[i],
               lost_bcf = lost, rerouted_bcf = rer, reroute_share = if (lost > 0) rer / lost else 0,
               origin_bcf = fin$delta_stock_bcf[fin$region == s$endpoints[["from"]]],
               destination_bcf = fin$delta_stock_bcf[fin$region == s$endpoints[["to"]]],
               destination_min_bcf = min(im$counterfactual_bcf[im$region == s$endpoints[["to"]]]))
  })
  do.call(rbind, rows)
}

# 6. Ledger correction journal: reverse ONLY breaks diagnosed as sign reversals. Missing
#    entries and unexplained differences need source evidence and are left untouched.
correct_sign_reversals <- function(ledger, pnl) {
  b <- pnl[pnl$status == "BREAK" & grepl("^Sign reversed", pnl$diagnosis), ]
  out <- ledger
  j <- match(paste(b$position_id, b$mark_date), paste(ledger$position_id, as.Date(ledger$mark_date)))
  before <- ledger$ledger_pnl_usd[j]
  out$ledger_pnl_usd[j] <- before - b$difference_usd
  list(ledger = out,
       journal = data.frame(position_id = b$position_id, mark_date = b$mark_date,
                            ledger_before_usd = before, adjustment_usd = -b$difference_usd,
                            ledger_after_usd = out$ledger_pnl_usd[j],
                            reason = rep("Sign reversal: ledger posted the negative of the computed P&L", nrow(b)),
                            stringsAsFactors = FALSE))
}

# 7. Exception control register: what was tested, against what tolerance, the result,
#    status (Pass / Open / Corrected, retest passed), next action and the retest rule.
control_register <- function(res, retest_pnl, journal, pairs, impact, scenario,
                             storage_tolerance_bcf = 5, pnl_tolerance_usd = 1) {
  ni <- res$net_inflow; s <- res$storage; ex <- s[s$exception, ]
  cons <- max(abs(tapply(ni$net_inflow_bcfd, ni$week_ending, sum)))
  scen <- max(abs(tapply(impact$delta_stock_bcf, impact$week_ending, sum)))
  w <- scenario$weekly
  breaks0 <- sum(res$pnl$status == "BREAK"); breaks1 <- sum(retest_pnl$status == "BREAK")
  missing <- sum(grepl("Missing", res$pnl$diagnosis))
  unpaired <- if (nrow(ex)) paste(sprintf("%s %s %+.1f Bcf (%s)", ex$region, format(ex$week_ending, "%d %b"),
    ex$variance_bcf, vapply(seq_len(nrow(ex)), function(i) {
      p <- pairs[pairs$region == ex$region[i] & pairs$week_ending == ex$week_ending[i], ]
      if (any(p$paired)) paste("paired with", paste(p$counterparty[p$paired], collapse = ", "))
      else "no offsetting counterparty" }, "")), collapse = "; ") else "none"
  pass <- function(ok) ifelse(ok, "Pass", "Open")
  data.frame(
    id = paste0("C", 1:6),
    control = c("Pipeline flow conservation", "Storage vs flow-implied stock", "P&L vs ledger",
                "Ledger completeness", "Scenario conservation", "Reroute within spare capacity"),
    tolerance = c("|sum of regional net inflow| < 1e-9 Bcf/d each week",
                  sprintf("|variance| <= %g Bcf per region-week", storage_tolerance_bcf),
                  sprintf("|ledger - computed| <= USD %g per position-week", pnl_tolerance_usd),
                  "every position x mark date booked", "|sum of regional stock deltas| < 1e-9 Bcf",
                  "rerouted <= tightest leg spare, every week"),
    result = c(sprintf("max imbalance %.1e Bcf/d", cons),
               sprintf("%d exception(s): %s", nrow(ex), unpaired),
               sprintf("%d break(s); %d journal correction(s); %d break(s) on retest", breaks0, nrow(journal), breaks1),
               sprintf("%d missing of %d", missing, nrow(res$pnl)),
               sprintf("max imbalance %.1e Bcf", scen),
               { u <- ifelse(w$spare_bcfd > 0, w$rerouted_bcfd / w$spare_bcfd, 0)
                 sprintf("peak %.0f%% of weekly spare used; max reroute %.2f Bcf/d", 100 * max(u), max(w$rerouted_bcfd)) }),
    status = c(pass(cons < 1e-9), pass(nrow(ex) == 0),
               if (breaks0 == 0) "Pass" else if (breaks1 == 0 && nrow(journal) > 0) "Corrected, retest passed" else "Open",
               pass(missing == 0), pass(scen < 1e-9), pass(all(w$rerouted_bcfd <= w$spare_bcfd + 1e-12))),
    action = c("", if (nrow(ex)) "Obtain the storage-report revision or demand/meter evidence for the region; post no balancing plug." else "",
               if (breaks1 > 0) "Investigate remaining breaks with the trade ticket; do not auto-correct." else
                 if (breaks0 > 0) "Confirm the short flag against the original booking before releasing the journal." else "",
               "", "", ""),
    retest = c("Rerun on every new flow file", "Rerun storage check after evidence; close only when |variance| <= tolerance",
               "Rerun reconcile_pnl on the corrected ledger; close only at zero breaks",
               "Rerun with each mark date", "Rerun with each scenario", "Rerun when capacities change"),
    stringsAsFactors = FALSE)
}
