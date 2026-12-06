# FIN305 Risk Management for Business | Questions 1-3
# Run this file once from the RStudio project or with Rscript.
# Q1 and Q2 use base R. Q3 requires rugarch.
# The four source CSVs under data/ are the only data inputs.
# Each question uses the objects calculated earlier in the same run.
# CSV/, Figures/ and the hand-off table are generated for review and reporting.

find_project_root <- function(marker = "305risk-R.Rproj") {
  starts <- getwd()

  # Rscript supplies the script filename as a --file argument.
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(file_arg)) {
    script_path <- sub("^--file=", "", file_arg[1])
    if (!file.exists(script_path)) {
      # Some R launchers represent spaces in commandArgs() as ~+~.
      script_path <- gsub("~+~", " ", script_path, fixed = TRUE)
    }
    starts <- c(dirname(normalizePath(script_path, mustWork = TRUE)), starts)
  }

  # Prefer the actual sourced file over a calling wrapper or working directory.
  ofile <- unlist(lapply(sys.frames(), function(frame) frame$ofile))
  if (length(ofile)) {
    starts <- c(dirname(normalizePath(tail(ofile, 1L), mustWork = TRUE)), starts)
  }

  for (candidate in unique(starts)) {
    candidate <- normalizePath(candidate, winslash = "/", mustWork = TRUE)
    repeat {
      if (file.exists(file.path(candidate, marker))) return(candidate)
      parent <- dirname(candidate)
      if (parent == candidate) break
      candidate <- parent
    }
  }

  stop("Cannot find the project root. Open 305risk-R.Rproj, or keep this script inside the project folder.")
}

# The project marker defines one root for Q1, Q2 and Q3.
# Source data are stored under the repository root data/ folder.
root <- find_project_root()
data_dir <- file.path(root, "data")
out_dir <- root
csv_dir <- file.path(out_dir, "CSV")
fig_dir <- file.path(out_dir, "Figures")
handoff_dir <- file.path(out_dir, "handoff")
required_inputs <- c("csmar_adjusted_long.csv", "trading_calendar.csv",
                     "treasury_3m_quotes.csv", "csi300_close.csv")
missing_inputs <- required_inputs[!file.exists(file.path(data_dir, required_inputs))]
if (length(missing_inputs)) {
  stop("Missing source CSVs under data/: ", paste(missing_inputs, collapse = ", "))
}
if (!requireNamespace("rugarch", quietly = TRUE)) {
  stop("Install rugarch once in RStudio: install.packages('rugarch')")
}
dir.create(csv_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(handoff_dir, showWarnings = FALSE, recursive = TRUE)

read_input <- function(filename) {
  read.csv(
    file.path(data_dir, filename),
    stringsAsFactors = FALSE,
    check.names = FALSE,
    fileEncoding = "UTF-8-BOM"
  )
}

write_output <- function(x, filename) {
  write.csv(
    x, file.path(csv_dir, filename),
    row.names = FALSE, na = "", fileEncoding = "UTF-8"
  )
}

run_q1 <- function() {
  days <- 252
  weight_cap <- 0.30
  set.seed(3052026, kind = "Mersenne-Twister",
           normal.kind = "Inversion", sample.kind = "Rejection")

  symbols <- c("000651", "002032", "600060", "600690", "600839")
  assets <- c("Gree Electric", "Supor", "Hisense Visual Technology",
              "Haier Smart Home", "Sichuan Changhong")
  n_assets <- length(assets)

  ## 1. Rebuild daily returns from original CSMAR inputs --------

  raw <- read_input("csmar_adjusted_long.csv")
  calendar <- read_input("trading_calendar.csv")
  quotes <- read_input("treasury_3m_quotes.csv")

  raw$Date <- as.Date(raw$TradingDate)
  raw$Symbol6 <- sprintf("%06d", as.integer(raw$Symbol))
  raw$Filling <- as.numeric(raw$Filling)
  raw$StateCode <- as.numeric(raw$StateCode)
  raw$AdjustedClose <- as.numeric(raw$ClosePrice)

  calendar$Date <- as.Date(calendar$Date)
  calendar$SessionIndex <- as.numeric(calendar$SessionIndex)
  calendar <- calendar[order(calendar$Date), ]
  calendar <- calendar[!duplicated(calendar$Date), ]
  calendar_dates_all <- calendar$Date
  session_all <- calendar$SessionIndex

  # The first calendar row (31 Dec 2009) is retained only as the
  # previous-price baseline. The analysed period starts on 4 Jan 2010.
  panel_all <- data.frame(Date = calendar_dates_all)
  price_all <- matrix(NA_real_, nrow = length(calendar_dates_all),
                      ncol = n_assets, dimnames = list(NULL, assets))
  simple_all <- price_all
  log_all <- price_all
  eligible_all <- matrix(FALSE, nrow = length(calendar_dates_all),
                         ncol = n_assets, dimnames = list(NULL, assets))

  for (j in seq_along(symbols)) {
    z <- raw[raw$Symbol6 == symbols[j], ]
    z <- z[order(z$Date), ]
    match_idx <- match(calendar_dates_all, z$Date)

    px <- z$AdjustedClose[match_idx]
    filling <- z$Filling[match_idx]
    state <- z$StateCode[match_idx]

    normal_today <- !is.na(filling) & filling == 0 &
                    !is.na(state) & state == 0 &
                    is.finite(px) & px > 0
    normal_previous <- c(FALSE, head(normal_today, -1))
    previous_px <- c(NA_real_, head(px, -1))

    eligible <- normal_today & normal_previous &
                is.finite(previous_px) & previous_px > 0

    simple <- rep(NA_real_, length(px))
    logret <- rep(NA_real_, length(px))
    simple[eligible] <- px[eligible] / previous_px[eligible] - 1
    logret[eligible] <- log(px[eligible] / previous_px[eligible])

    price_all[, j] <- px
    simple_all[, j] <- simple
    log_all[, j] <- logret
    eligible_all[, j] <- eligible
  }

  colnames(price_all) <- paste0(assets, "_AdjustedClose")
  colnames(simple_all) <- paste0(assets, "_SimpleReturn")
  colnames(log_all) <- paste0(assets, "_LogReturn")

  # Exclude the 31 Dec 2009 baseline row from the reported sample.
  sample_rows <- which(calendar_dates_all >= as.Date("2010-01-01"))
  sample_dates <- calendar_dates_all[sample_rows]
  sample_sessions <- session_all[sample_rows]
  price_mat <- price_all[sample_rows, , drop = FALSE]
  simple_mat <- simple_all[sample_rows, , drop = FALSE]
  log_mat <- log_all[sample_rows, , drop = FALSE]
  eligible_mat <- eligible_all[sample_rows, , drop = FALSE]

  common_sample <- complete.cases(simple_mat)
  common_n <- sum(common_sample)
  sample_years <- as.integer(format(max(sample_dates), "%Y")) -
                  as.integer(format(min(sample_dates[common_sample]), "%Y")) + 1L

  if (common_n < 2520) {
    stop("The common sample contains fewer than 2,520 non-missing observations.")
  }
  if (sample_years < 15) {
    stop("The common sample does not cover at least 15 calendar years.")
  }
  if (any(!is.finite(simple_mat[common_sample, ]))) {
    stop("Non-finite stock returns found in the common sample.")
  }

  ## 2. Rebuild risk-free daily returns in R ---------------------

  quotes$QuoteDate <- as.Date(quotes$QuoteDate)
  quotes$AnnualYieldPct <- as.numeric(quotes$AnnualYieldPct)
  quotes <- quotes[order(quotes$QuoteDate), ]
  quotes <- quotes[!duplicated(quotes$QuoteDate, fromLast = TRUE), ]

  # Use the latest available quote strictly before each return date.
  # This reproduces the lagged quote alignment in the supplied source data.
  quote_index <- findInterval(
    as.numeric(sample_dates - 1),
    as.numeric(quotes$QuoteDate)
  )
  if (any(quote_index < 1)) {
    stop("No Treasury-bill quote is available before at least one sample date.")
  }
  rf_quote_date <- quotes$QuoteDate[quote_index]
  rf_annual_yield_pct <- quotes$AnnualYieldPct[quote_index]
  rf_daily <- (1 + rf_annual_yield_pct / 100)^(1 / days) - 1

  if (any(rf_quote_date >= sample_dates)) {
    stop("Risk-free quote alignment error: a quote date is not earlier than its return date.")
  }
  if (any(!is.finite(rf_daily))) {
    stop("Non-finite daily risk-free returns found.")
  }

  ## 3. Descriptive statistics ----------------------------------

  R <- simple_mat[common_sample, , drop = FALSE]
  log_R <- log_mat[common_sample, , drop = FALSE]
  rf_common <- rf_daily[common_sample]
  common_dates <- sample_dates[common_sample]
  common_sessions <- sample_sessions[common_sample]

  # AC1 uses only adjacent market-session pairs inside the common sample.
  # This avoids pairing observations separated by a suspension or a missing day.
  adjacent_pair_index <- which(diff(common_sessions) == 1)

  skewness_fn <- function(x) {
    x <- x[is.finite(x)]
    m <- mean(x)
    second_moment <- mean((x - m)^2)
    if (length(x) < 3 || second_moment <= 0) return(NA_real_)
    mean((x - m)^3) / second_moment^(3 / 2)
  }

  kurtosis_fn <- function(x) {
    x <- x[is.finite(x)]
    m <- mean(x)
    second_moment <- mean((x - m)^2)
    if (length(x) < 4 || second_moment <= 0) return(NA_real_)
    mean((x - m)^4) / second_moment^2
  }

  ac1_adjacent <- function(x) {
    if (length(adjacent_pair_index) < 2) return(c(AC1 = NA_real_, AC1_Pairs = 0))
    x1 <- x[adjacent_pair_index]
    x2 <- x[adjacent_pair_index + 1]
    ok <- is.finite(x1) & is.finite(x2)
    if (sum(ok) < 2 || sd(x1[ok]) == 0 || sd(x2[ok]) == 0) {
      return(c(AC1 = NA_real_, AC1_Pairs = sum(ok)))
    }
    c(AC1 = cor(x1[ok], x2[ok]), AC1_Pairs = sum(ok))
  }

  describe_one <- function(x, label, symbol_label) {
    x <- x[is.finite(x)]
    ac <- ac1_adjacent(x)
    c(
      Asset = label,
      Symbol = symbol_label,
      N = length(x),
      Mean = mean(x),
      Median = median(x),
      StdDev = sd(x),
      Skewness = skewness_fn(x),
      Kurtosis = kurtosis_fn(x),
      ExcessKurtosis = kurtosis_fn(x) - 3,
      Minimum = min(x),
      Q1 = unname(quantile(x, 0.25, names = FALSE)),
      Q3 = unname(quantile(x, 0.75, names = FALSE)),
      Maximum = max(x),
      AC1 = unname(ac["AC1"]),
      AC1_Pairs = unname(ac["AC1_Pairs"])
    )
  }

  # The helper above receives the common-sample vector, so adjacent_pair_index
  # is valid for both stock and risk-free series.
  simple_stats_rows <- lapply(seq_along(assets), function(j) {
    describe_one(R[, j], assets[j], symbols[j])
  })
  simple_stats_rows[[length(simple_stats_rows) + 1]] <-
    describe_one(rf_common, "Risk-free (3M Chinese T-bill)", "3M-T-bill")

  simple_stats <- as.data.frame(do.call(rbind, simple_stats_rows),
                                stringsAsFactors = FALSE)
  numeric_stats <- setdiff(names(simple_stats), c("Asset", "Symbol"))
  simple_stats[numeric_stats] <- lapply(simple_stats[numeric_stats], as.numeric)
  write_output(simple_stats, "Q1a_descriptive_statistics.csv")

  log_stats_rows <- lapply(seq_along(assets), function(j) {
    describe_one(log_R[, j], assets[j], symbols[j])
  })
  log_stats <- as.data.frame(do.call(rbind, log_stats_rows),
                              stringsAsFactors = FALSE)
  log_stats[numeric_stats] <- lapply(log_stats[numeric_stats], as.numeric)
  write_output(log_stats, "Q1a_log_descriptive_statistics.csv")

  ## 4. Export full input/return panel (3,643 trading dates) -----

  full_output <- data.frame(Date = sample_dates)
  for (j in seq_along(assets)) {
    full_output[[paste0(assets[j], "_AdjustedClose")]] <- price_mat[, j]
    full_output[[paste0(assets[j], "_SimpleReturn")]] <- simple_mat[, j]
    full_output[[paste0(assets[j], "_LogReturn")]] <- log_mat[, j]
    full_output[[paste0(assets[j], "_ReturnEligible")]] <- eligible_mat[, j]
  }
  full_output$RfAnnualYieldPct <- rf_annual_yield_pct
  full_output$RfQuoteDate <- rf_quote_date
  full_output$RfDailyReturn <- rf_daily
  full_output$CommonSample <- common_sample
  write_output(full_output, "Q1_returns_and_prices.csv")

  ## 5. Portfolio moments and analytical unconstrained solutions --

  mu <- colMeans(R)
  S <- cov(R)
  if (qr(S)$rank < n_assets) stop("The sample covariance matrix is singular.")
  Sinv <- solve(S)
  ones <- rep(1, n_assets)
  rf_mean <- mean(rf_common)
  rf_annual_pct <- rf_mean * days * 100

  port_return <- function(w) as.numeric(sum(w * mu))
  port_variance <- function(w) as.numeric(crossprod(w, S %*% w))
  port_volatility <- function(w) sqrt(max(port_variance(w), 0))
  port_sharpe <- function(w) (port_return(w) - rf_mean) / port_volatility(w)

  w_gmv <- as.numeric(Sinv %*% ones)
  w_gmv <- w_gmv / sum(w_gmv)

  excess <- mu - rf_mean
  direction <- as.numeric(Sinv %*% excess)
  if (abs(sum(direction)) < 1e-12) {
    stop("Tangency portfolio normalisation is undefined.")
  }
  w_tangency <- direction / sum(direction)

  make_metrics <- function(name, w) {
    rd <- port_return(w)
    vd <- port_volatility(w)
    sr <- (rd - rf_mean) / vd
    data.frame(
      Portfolio = name,
      ExpectedReturnDaily = rd,
      VolatilityDaily = vd,
      SharpeDaily = sr,
      ExpectedReturnAnnualPct = rd * days * 100,
      VolatilityAnnualPct = vd * sqrt(days) * 100,
      SharpeAnnual = sr * sqrt(days)
    )
  }

  metrics_unconstrained <- rbind(
    make_metrics("GMV_Unconstrained", w_gmv),
    make_metrics("Tangency_Unconstrained", w_tangency)
  )

  ## 6. 10,000 broad random portfolios ---------------------------

  # Equal-weight centre plus zero-sum Gaussian perturbations.
  # This produces fully invested portfolios and allows short positions.
  random_count <- 10000
  Z <- matrix(rnorm(random_count * n_assets, mean = 0, sd = 0.75),
              nrow = random_count, ncol = n_assets)
  random_weights <- sweep(Z - rowMeans(Z), 2, rep(1 / n_assets, n_assets), "+")

  random_return <- as.numeric(random_weights %*% mu)
  random_volatility <- sqrt(rowSums((random_weights %*% S) * random_weights))
  random_sharpe <- (random_return - rf_mean) / random_volatility

  random_portfolios <- data.frame(
    PortfolioID = seq_len(random_count),
    ExpectedReturnDaily = random_return,
    VolatilityDaily = random_volatility,
    SharpeDaily = random_sharpe,
    ExpectedReturnAnnualPct = random_return * days * 100,
    VolatilityAnnualPct = random_volatility * sqrt(days) * 100,
    SharpeAnnual = random_sharpe * sqrt(days)
  )
  for (j in seq_along(assets)) {
    random_portfolios[[paste0("Weight_", symbols[j])]] <- random_weights[, j]
  }
  write_output(random_portfolios, "Q1b_random_10000_portfolios.csv")

  i_random_gmv <- which.min(random_volatility)
  i_random_tan <- which.max(random_sharpe)
  make_extreme_row <- function(label, i = NA_integer_, w) {
    if (!is.na(i)) {
      rd <- random_return[i]
      vd <- random_volatility[i]
      sr <- random_sharpe[i]
    } else {
      rd <- port_return(w)
      vd <- port_volatility(w)
      sr <- port_sharpe(w)
    }
    row <- data.frame(
      Portfolio = label,
      ExpectedReturnDaily = rd,
      VolatilityDaily = vd,
      SharpeDaily = sr,
      ExpectedReturnAnnualPct = rd * days * 100,
      VolatilityAnnualPct = vd * sqrt(days) * 100,
      SharpeAnnual = sr * sqrt(days)
    )
    weight_row <- as.data.frame(as.list(as.numeric(w)))
    names(weight_row) <- paste0("Weight_", symbols)
    cbind(row, weight_row)
  }

  random_extremes <- rbind(
    make_extreme_row("Random_minimum_volatility", i_random_gmv,
                     random_weights[i_random_gmv, ]),
    make_extreme_row("Analytical_GMV", w = w_gmv),
    make_extreme_row("Random_maximum_Sharpe", i_random_tan,
                     random_weights[i_random_tan, ]),
    make_extreme_row("Analytical_Tangency", w = w_tangency)
  )
  write_output(random_extremes, "Q1b_random_extremes_vs_analytical.csv")

  ## 7. Efficient frontier helper and unconstrained frontier ------

  # Solve min w'Sw subject to Cw=b. Return NULL if constraints are
  # linearly dependent or the system cannot be solved.
  eq_min <- function(C, b) {
    C <- as.matrix(C)
    if (qr(t(C), tol = 1e-10)$rank < nrow(C)) return(NULL)
    middle <- C %*% Sinv %*% t(C)
    answer <- tryCatch(
      Sinv %*% t(C) %*% solve(middle, as.numeric(b)),
      error = function(e) NULL
    )
    if (is.null(answer)) return(NULL)
    as.numeric(answer)
  }

  target_unconstrained <- seq(
    from = port_return(w_gmv),
    to = max(mu) * 1.10,
    length.out = 400
  )
  # Extend the display frontier to the highest simulated return. The original
  # target grid still controls the detail plots and the CAL's plotting range.
  last_detail_target <- tail(target_unconstrained, 1)
  target_full <- target_unconstrained
  if (max(random_return) > last_detail_target) {
    target_full <- c(target_full,
      seq(last_detail_target, max(random_return), length.out = 121L)[-1L])
  }
  frontier_u_weights <- matrix(NA_real_, nrow = length(target_full),
                               ncol = n_assets)
  for (k in seq_along(target_full)) {
    target <- target_full[k]
    C <- rbind(ones, mu / max(abs(mu)))
    b <- c(1, target / max(abs(mu)))
    w <- eq_min(C, b)
    if (!is.null(w)) frontier_u_weights[k, ] <- w
  }
  valid_frontier <- complete.cases(frontier_u_weights)
  frontier_u_weights <- frontier_u_weights[valid_frontier, , drop = FALSE]

  frontier_table <- function(W, type_label) {
    ret <- as.numeric(W %*% mu)
    vol <- sqrt(rowSums((W %*% S) * W))
    data.frame(
      Type = type_label,
      RetDaily = ret,
      VolDaily = vol,
      SharpeAnnual = ((ret - rf_mean) / vol) * sqrt(days),
      RetAnnualPct = ret * days * 100,
      VolAnnualPct = vol * sqrt(days) * 100
    )
  }
  frontier_u_full <- frontier_table(frontier_u_weights, "Unconstrained")
  frontier_u <- frontier_u_full[target_full[valid_frontier] <= last_detail_target, , drop = FALSE]
  stopifnot(max(frontier_u_full$RetDaily) >= max(random_return) - 1e-12)

  ## 8. Constrained GMV/tangency and frontier --------------------

  # Enumerate all active faces: each weight is free, fixed at zero,
  # or fixed at the 30% upper bound.
  faces <- as.matrix(expand.grid(rep(list(0:2), n_assets)))

  bounded_gmv <- function() {
    best_w <- NULL
    best_variance <- Inf

    for (i in seq_len(nrow(faces))) {
      active <- which(faces[i, ] != 0)
      C <- matrix(ones, nrow = 1)
      b <- 1

      if (length(active) > 0) {
        C <- rbind(C, diag(n_assets)[active, , drop = FALSE])
        b <- c(b, ifelse(faces[i, active] == 1, 0, weight_cap))
      }

      w <- eq_min(C, b)
      if (is.null(w)) next
      if (min(w) < -1e-8 || max(w) > weight_cap + 1e-8) next

      v <- port_variance(w)
      if (v < best_variance) {
        best_w <- w
        best_variance <- v
      }
    }

    if (is.null(best_w)) stop("No feasible constrained GMV portfolio found.")
    best_w
  }

  # Tangency transformation: y = w / ((mu-rf)'w).
  # Minimise y'Sy subject to e'y=1, y>=0 and y_i<=cap*sum(y).
  bounded_tangency <- function() {
    e <- excess / max(abs(excess))
    best_y <- NULL
    best_variance <- Inf

    for (i in seq_len(nrow(faces))) {
      lower_active <- which(faces[i, ] == 1)
      upper_active <- which(faces[i, ] == 2)

      C <- matrix(e, nrow = 1)
      if (length(lower_active) > 0) {
        C <- rbind(C, diag(n_assets)[lower_active, , drop = FALSE])
      }
      if (length(upper_active) > 0) {
        upper_rows <- diag(n_assets)[upper_active, , drop = FALSE] -
                      weight_cap * matrix(1, nrow = length(upper_active),
                                          ncol = n_assets)
        C <- rbind(C, upper_rows)
      }

      b <- c(1, rep(0, length(lower_active) + length(upper_active)))
      y <- eq_min(C, b)
      if (is.null(y)) next
      if (min(y) < -1e-8 ||
          max(y - weight_cap * sum(y)) > 1e-8) next

      v <- port_variance(y)
      if (v < best_variance) {
        best_y <- y
        best_variance <- v
      }
    }

    if (is.null(best_y) || sum(best_y) <= 0) {
      stop("No feasible constrained tangency portfolio found.")
    }
    w <- best_y / sum(best_y)
    w[abs(w) < 1e-12] <- 0
    w
  }

  w_gmv_c <- bounded_gmv()
  w_tangency_c <- bounded_tangency()

  metrics <- rbind(
    metrics_unconstrained,
    make_metrics("GMV_Constrained", w_gmv_c),
    make_metrics("Tangency_Constrained", w_tangency_c),
    data.frame(
      Portfolio = "RiskFree",
      ExpectedReturnDaily = rf_mean,
      VolatilityDaily = 0,
      SharpeDaily = NA_real_,
      ExpectedReturnAnnualPct = rf_annual_pct,
      VolatilityAnnualPct = 0,
      SharpeAnnual = NA_real_
    )
  )

  weights_out <- data.frame(
    Asset = assets,
    Symbol = symbols,
    GMV_Unconstrained = w_gmv,
    Tangency_Unconstrained = w_tangency,
    GMV_Constrained = w_gmv_c,
    Tangency_Constrained = w_tangency_c
  )

  # Constrained frontier target range: GMV to the maximum-return feasible
  # portfolio under the 30% cap.
  max_return_weights <- rep(0, n_assets)
  remaining_weight <- 1
  for (j in order(mu, decreasing = TRUE)) {
    allocation <- min(weight_cap, remaining_weight)
    max_return_weights[j] <- allocation
    remaining_weight <- remaining_weight - allocation
  }

  target_constrained <- seq(
    from = port_return(w_gmv_c),
    to = port_return(max_return_weights),
    length.out = 200
  )
  frontier_c_weights <- matrix(NA_real_, nrow = length(target_constrained),
                               ncol = n_assets)

  for (k in seq_along(target_constrained)) {
    target <- target_constrained[k]
    best_w <- NULL
    best_variance <- Inf

    for (i in seq_len(nrow(faces))) {
      active <- which(faces[i, ] != 0)
      C <- rbind(ones, mu / max(abs(mu)))
      b <- c(1, target / max(abs(mu)))

      if (length(active) > 0) {
        C <- rbind(C, diag(n_assets)[active, , drop = FALSE])
        b <- c(b, ifelse(faces[i, active] == 1, 0, weight_cap))
      }

      w <- eq_min(C, b)
      if (is.null(w)) next
      if (min(w) < -1e-8 || max(w) > weight_cap + 1e-8) next

      v <- port_variance(w)
      if (v < best_variance) {
        best_w <- w
        best_variance <- v
      }
    }

    if (!is.null(best_w)) frontier_c_weights[k, ] <- best_w
  }

  frontier_c_weights <- frontier_c_weights[complete.cases(frontier_c_weights), ,
                                           drop = FALSE]
  if (nrow(frontier_c_weights) < 2) {
    stop("The constrained efficient frontier could not be constructed.")
  }
  frontier_c <- frontier_table(frontier_c_weights, "Constrained")

  ## 9. CAL, portfolio tables and frontier CSV ------------------

  metrics$RiskFreeAnnualPct <- rf_annual_pct
  write_output(metrics, "Q1_portfolio_metrics.csv")
  write_output(weights_out, "Q1_portfolio_weights.csv")

  frontiers_out <- rbind(frontier_u_full, frontier_c)
  write_output(frontiers_out, "Q1_efficient_frontiers.csv")

  random_vol_annual <- random_volatility * sqrt(days) * 100
  frontier_vol_annual <- c(frontier_u$VolAnnualPct, frontier_c$VolAnnualPct)
  x_max <- max(c(random_vol_annual, frontier_vol_annual,
                 metrics$VolatilityAnnualPct), na.rm = TRUE) * 1.05
  cal_x <- seq(0, x_max, length.out = 300)
  tangency_annual_sr <- metrics$SharpeAnnual[
    metrics$Portfolio == "Tangency_Unconstrained"
  ]
  cal <- data.frame(
    VolAnnualPct = cal_x,
    RetAnnualPct = rf_annual_pct + tangency_annual_sr * cal_x
  )
  write_output(cal, "Q1b_capital_allocation_line.csv")

  ## 10. Figure 1: common-sample return series -------------------

  plot_matrix <- matrix(NA_real_, nrow = length(sample_dates), ncol = 6)
  for (j in seq_along(assets)) {
    x <- simple_mat[, j] * 100
    x[!common_sample] <- NA_real_
    plot_matrix[, j] <- x
  }
  rf_plot <- rf_daily * 100
  rf_plot[!common_sample] <- NA_real_
  plot_matrix[, 6] <- rf_plot

  png(file.path(fig_dir, "Figure1_return_series.png"),
      width = 1800, height = 1900, res = 160, bg = "white")
  old_par <- par(no.readonly = TRUE)
  par(mfrow = c(6, 1), mar = c(1.7, 4.6, 1.7, 1.0),
      oma = c(2.5, 0, 2.5, 0), family = "sans", las = 1,
      mgp = c(2.7, 0.7, 0))
  panel_titles <- c(
    "Gree Electric (000651)",
    "Supor (002032)",
    "Hisense Visual Technology (600060)",
    "Haier Smart Home (600690)",
    "Sichuan Changhong (600839)",
    "3-month Chinese Treasury-bill proxy"
  )
  for (j in seq_len(6)) {
    y <- plot_matrix[, j]
    plot(sample_dates, y, type = "n",
         xlim = range(sample_dates),
         ylim = range(y, finite = TRUE),
         xlab = "", ylab = "Daily return (%)",
         main = panel_titles[j], cex.main = 0.9)
    abline(h = pretty(y, n = 5), col = "#E8EDF1", lwd = 0.7)
    lines(sample_dates, y,
          col = if (j == 6) "#C46B28" else "#176B87",
          lwd = 0.55)
    if (j == 6) axis.Date(1, at = pretty(sample_dates, n = 8), format = "%Y")
  }
  mtext(
    sprintf("Figure 1. Daily simple returns on the %s-date common sample (2010-2024)",
            format(common_n, big.mark = ",")),
    side = 3, outer = TRUE, font = 2, cex = 1.15
  )
  par(old_par)
  dev.off()

  ## 11. Figure 2: unconstrained frontier, random portfolios and CAL

  random_ret_annual <- random_return * days * 100
  frontier_u_x <- frontier_u$VolAnnualPct
  frontier_u_y <- frontier_u$RetAnnualPct

  png(file.path(fig_dir, "Figure2_frontier_CAL.png"),
      width = 2300, height = 1300, res = 180, bg = "white")
  par(oma = c(0, 0, 2.5, 0))
  layout(matrix(c(1, 2), nrow = 1), widths = c(1.05, 1))
  par(mar = c(4.5, 4.8, 2.2, 1), family = "sans", las = 1)

  # Keep the original 10,000 portfolios and all numerical outputs.
  # Show the full distribution beside a focused view of the efficient frontier.
  plot_unconstrained <- function(x_range, y_range, panel_title, frontier = frontier_u) {
    plot(random_vol_annual, random_ret_annual,
         pch = 16, cex = 0.35, col = adjustcolor("#176B87", 0.28),
         xlim = x_range, ylim = y_range,
         xlab = "Annualised volatility (%)",
         ylab = "Annualised expected return (%)", main = panel_title)
    grid(col = "#E8EDF1")
    lines(frontier$VolAnnualPct, frontier$RetAnnualPct,
          col = "#176B87", lwd = 2.4)
    lines(cal$VolAnnualPct, cal$RetAnnualPct,
          col = "#C46B28", lty = 2, lwd = 2)
    points(metrics$VolatilityAnnualPct[1], metrics$ExpectedReturnAnnualPct[1],
           pch = 24, col = "#203449", bg = "#176B87", cex = 1.5)
    points(metrics$VolatilityAnnualPct[2], metrics$ExpectedReturnAnnualPct[2],
           pch = 23, col = "#203449", bg = "#E2B54B", cex = 1.5)
    points(0, rf_annual_pct, pch = 21, col = "#39754C", bg = "#39754C", cex = 1.2)
  }
  full_y <- range(c(random_ret_annual, frontier_u_full$RetAnnualPct, cal$RetAnnualPct,
                    metrics$ExpectedReturnAnnualPct), finite = TRUE)
  full_x <- c(0, max(c(random_vol_annual, frontier_u_full$VolAnnualPct, cal$VolAnnualPct),
                    finite = TRUE) * 1.02)
  plot_unconstrained(full_x, full_y, "(a) All 10,000 random portfolios", frontier_u_full)
  legend("topleft",
         c("Efficient frontier", "CAL", "Random portfolios", "GMV", "Tangency", "Risk-free"),
         col = c("#176B87", "#C46B28", "#6D9E98", "#203449", "#203449", "#39754C"),
         lty = c(1, 2, NA, NA, NA, NA), pch = c(NA, NA, 16, 24, 23, 21),
         pt.bg = c(NA, NA, NA, "#176B87", "#E2B54B", "#39754C"),
         bty = "n", cex = 0.72)

  detail_x <- range(c(frontier_u_x, metrics$VolatilityAnnualPct[1:2]))
  detail_y <- range(c(frontier_u_y, metrics$ExpectedReturnAnnualPct[1:2]))
  detail_x <- detail_x + c(-0.15, 0.20)
  detail_y <- detail_y + c(-0.40, 0.40)
  plot_unconstrained(detail_x, detail_y, "(b) Detail around GMV and tangency")
  text(metrics$VolatilityAnnualPct[1], metrics$ExpectedReturnAnnualPct[1],
       "GMV", pos = 4, offset = 0.6, cex = 0.8)
  text(metrics$VolatilityAnnualPct[2], metrics$ExpectedReturnAnnualPct[2],
       "Tangency", pos = 4, offset = 0.6, cex = 0.8)
  mtext("Figure 2. Unconstrained efficient frontier and capital allocation line",
        side = 3, outer = TRUE, font = 2, cex = 1.1)
  dev.off()

  ## 12. Figure 3: constrained vs unconstrained frontiers ---------

  all_frontier_x <- c(frontier_u$VolAnnualPct, frontier_c$VolAnnualPct,
                      metrics$VolatilityAnnualPct[1:4])
  all_frontier_y <- c(frontier_u$RetAnnualPct, frontier_c$RetAnnualPct,
                      metrics$ExpectedReturnAnnualPct[1:4])

  plot_frontier_comparison <- function(xlim, ylim, title_text) {
    plot(NA, xlim = xlim, ylim = ylim,
         xlab = "Annualised volatility (%)",
         ylab = "Annualised expected return (%)",
         main = title_text)
    grid(col = "#E8EDF1")
    # Correct coordinate order for both frontiers: x = volatility, y = return.
    lines(frontier_u$VolAnnualPct, frontier_u$RetAnnualPct,
          col = "#176B87", lwd = 2.3)
    lines(frontier_c$VolAnnualPct, frontier_c$RetAnnualPct,
          col = "#C46B28", lty = 2, lwd = 2.3)
    points(metrics$VolatilityAnnualPct[1], metrics$ExpectedReturnAnnualPct[1],
           pch = 21, col = "#203449", bg = "#176B87", cex = 1.35)
    points(metrics$VolatilityAnnualPct[2], metrics$ExpectedReturnAnnualPct[2],
           pch = 23, col = "#203449", bg = "#E2B54B", cex = 1.3)
    points(metrics$VolatilityAnnualPct[4], metrics$ExpectedReturnAnnualPct[4],
           pch = 24, col = "#203449", bg = "#C46B28", cex = 1.3)
  }

  png(file.path(fig_dir, "Figure3_constrained_frontiers.png"),
      width = 2300, height = 1250, res = 180, bg = "white")
  par(oma = c(0, 0, 2.5, 0))
  layout(matrix(c(1, 2), nrow = 1), widths = c(1.15, 1))
  par(mar = c(4.5, 4.8, 2.3, 1), family = "sans", las = 1)
  x_pad <- max(diff(range(all_frontier_x, finite = TRUE)) * 0.04, 0.15)
  y_pad <- max(diff(range(all_frontier_y, finite = TRUE)) * 0.06, 0.10)
  plot_frontier_comparison(
    range(all_frontier_x, finite = TRUE) + c(-x_pad, x_pad),
    range(all_frontier_y, finite = TRUE) + c(-y_pad, y_pad),
    "(a) Full frontier comparison"
  )

  zoom_x <- range(c(frontier_c$VolAnnualPct,
                    metrics$VolatilityAnnualPct[c(1, 2, 4)]), finite = TRUE)
  zoom_y <- range(c(frontier_c$RetAnnualPct,
                    metrics$ExpectedReturnAnnualPct[c(1, 2, 4)]), finite = TRUE)
  zoom_x_pad <- max(diff(zoom_x) * 0.18, 0.12)
  zoom_y_pad <- max(diff(zoom_y) * 0.18, 0.08)
  plot_frontier_comparison(
    zoom_x + c(-zoom_x_pad, zoom_x_pad),
    zoom_y + c(-zoom_y_pad, zoom_y_pad),
    "(b) Detail around the constrained frontier"
  )
  mtext("Figure 3. Constrained versus unconstrained efficient frontiers",
        side = 3, outer = TRUE, font = 2, cex = 1.15)
  legend("bottomright",
         c("Unconstrained frontier", "Constrained frontier (0 <= wi <= 0.30)",
           "GMV", "Unconstrained tangency", "Constrained tangency"),
         col = c("#176B87", "#C46B28", "#203449", "#203449", "#203449"),
         lty = c(1, 2, NA, NA, NA),
         pch = c(NA, NA, 21, 23, 24),
         pt.bg = c(NA, NA, "#176B87", "#E2B54B", "#C46B28"),
         bty = "n", cex = 0.78)
  dev.off()

  ## 13. Numerical self-checks and session information -----------

  check_values <- c(
    weights_sum_to_one = max(abs(colSums(
      as.matrix(weights_out[, c("GMV_Unconstrained", "Tangency_Unconstrained",
                                "GMV_Constrained", "Tangency_Constrained")])
    ) - 1)) < 1e-8,
    constrained_weights_within_bounds =
      min(c(w_gmv_c, w_tangency_c)) >= -1e-8 &&
      max(c(w_gmv_c, w_tangency_c)) <= weight_cap + 1e-8,
    gmv_unchanged_when_unconstrained_gmv_is_feasible =
      max(abs(w_gmv_c - w_gmv)) < 1e-7,
    constrained_tangency_sharpe_not_higher =
      port_sharpe(w_tangency_c) <= port_sharpe(w_tangency) + 1e-8,
    cal_passes_through_tangency =
      abs(
        rf_annual_pct +
          tangency_annual_sr * metrics$VolatilityAnnualPct[2] -
          metrics$ExpectedReturnAnnualPct[2]
      ) < 1e-7,
    all_frontier_weights_fully_invested =
      max(abs(rowSums(frontier_u_weights) - 1)) < 1e-7 &&
      max(abs(rowSums(frontier_c_weights) - 1)) < 1e-7,
    full_data_output_has_all_market_dates = nrow(full_output) == length(sample_dates),
    rf_quotes_precede_return_dates = all(rf_quote_date < sample_dates),
    common_sample_meets_observation_requirement = common_n >= 2520,
    common_sample_covers_at_least_15_calendar_years = sample_years >= 15,
    random_portfolio_count_is_10000 = nrow(random_portfolios) == 10000
  )

  checks <- data.frame(
    Check = names(check_values),
    Passed = as.logical(check_values),
    stringsAsFactors = FALSE
  )
  checks$Detail <- c(
    "All four portfolio weight vectors sum to one.",
    "Constrained portfolio weights satisfy 0 <= wi <= 0.30.",
    "The unconstrained GMV already satisfies the imposed bounds.",
    "The constrained tangency Sharpe ratio does not exceed the unconstrained one.",
    "The CAL passes through the unconstrained tangency portfolio.",
    "All retained frontier points are fully invested.",
    paste("Full output dates:", nrow(full_output)),
    "Every risk-free quote date is strictly earlier than its return date.",
    paste("Common sample observations:", common_n),
    paste("Calendar-year coverage:", sample_years),
    "Exactly 10,000 random portfolios are generated and exported."
  )
  write_output(checks, "Q1_self_checks.csv")

  cat("\n================ FIN305 Q1 RUN SUMMARY ================\n")
  cat("Sample dates:", as.character(min(sample_dates)), "to",
      as.character(max(sample_dates)), "\n")
  cat("All market trading dates exported:", nrow(full_output), "\n")
  cat("Common-sample observations:", common_n, "\n")
  cat("Adjacent common-sample pairs used for AC1:", length(adjacent_pair_index), "\n")
  cat("Annualised risk-free rate (%):", round(rf_annual_pct, 6), "\n\n")
  print(metrics, row.names = FALSE, digits = 6)
  cat("\nPortfolio weights:\n")
  print(weights_out, row.names = FALSE, digits = 6)
  cat("\nSelf-checks:\n")
  print(checks, row.names = FALSE)
  if (!all(checks$Passed)) {
    stop("At least one numerical self-check failed. See CSV/Q1_self_checks.csv.")
  }

  capture.output(sessionInfo(), file = file.path(out_dir, "sessionInfo.txt"))
  cat("\nAll Q1 outputs were written to:\n", out_dir, "\n")
  cat("R session information saved to sessionInfo.txt\n")
  cat("========================================================\n")

  # Preserve the original dates and gaps; never fill missing market sessions here.
  handoff <- data.frame(
    ObsIndex = seq_along(common_dates),
    Date = common_dates,
    SessionIndex = common_sessions,
    SessionGapFromPreviousObs = c(NA_integer_, diff(common_sessions))
  )
  stock_returns <- as.data.frame(R)
  names(stock_returns) <- paste0("r_", symbols)
  handoff <- cbind(handoff, stock_returns)
  handoff$RfQuoteDate <- rf_quote_date[common_sample]
  handoff$RfAnnualYieldPct <- rf_annual_yield_pct[common_sample]
  handoff$RfDailyReturn <- rf_common
  handoff$GMV_Unconstrained <- as.numeric(R %*% w_gmv)
  handoff$Tangency_Unconstrained <- as.numeric(R %*% w_tangency)

  stopifnot(!anyDuplicated(handoff$Date), all(diff(handoff$SessionIndex) > 0))
  write.csv(handoff, file.path(handoff_dir, "Q2_Q3_handoff.csv"),
            row.names = FALSE, na = "", fileEncoding = "UTF-8")
  cat("\nHand-off rows:", nrow(handoff),
      "; market-session gaps:", sum(handoff$SessionGapFromPreviousObs > 1, na.rm = TRUE),
      "\nSaved to handoff/Q2_Q3_handoff.csv.\n")

  list(returns = R, weights = w_tangency, symbols = symbols,
       assets = assets, handoff = handoff)
}

run_q2 <- function(q1) {
  settings <- list(initial_window = 1000L, full_simulations = 200000L,
                   backtest_simulations = 40000L, sensitivity_simulations = 20000L,
                   seed_full = 3052001L, seed_backtest = 3052002L,
                   confidence_full = 0.95, confidence_backtest = 0.90,
                   test_alpha = 0.05)
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  symbols <- q1$symbols
  asset_names <- q1$assets

  ## 1. Validate the Q1 sample and fixed tangency weights ------------------
  handoff <- q1$handoff
  weights <- q1$weights
  X <- q1$returns
  dates <- as.Date(handoff$Date)
  session_index <- as.integer(handoff$SessionIndex)
  N <- nrow(X)
  D <- ncol(X)
  portfolio <- as.numeric(X %*% weights)
  stopifnot(N == 3258L, D == 5L, all(is.finite(X)), all(is.finite(weights)),
            abs(sum(weights) - 1) < 1e-12, any(weights < 0),
            !anyNA(dates), !anyDuplicated(dates), all(diff(dates) > 0),
            all(diff(session_index) > 0),
            max(abs(portfolio - handoff$Tangency_Unconstrained)) < 1e-12)
  gaps <- c(NA_integer_, diff(session_index))
  stopifnot(identical(as.integer(handoff$ObsIndex), seq_len(N)),
            identical(as.integer(handoff$SessionGapFromPreviousObs), gaps))

  ## 2. Gaussian copula with empirical marginal distributions --------------
  # Average ranks handle ties. Division by n+1 keeps scores away from 0 and 1.
  # The dependence estimator is normal-score correlation, not a claimed exact MPLE.
  fit_gaussian_copula <- function(returns) {
    n <- nrow(returns)
    U <- apply(returns, 2, rank, ties.method = "average") / (n + 1)
    Z <- matrix(qnorm(U), nrow = n, ncol = ncol(returns))
    correlation <- cor(Z)
    minimum_eigenvalue <- min(eigen(correlation, symmetric = TRUE, only.values = TRUE)$values)
    if (!all(is.finite(Z)) || minimum_eigenvalue <= 0) stop("Invalid Gaussian copula fit.")
    list(correlation = correlation, supports = lapply(seq_len(ncol(returns)),
         function(j) sort(returns[, j])), n = n, minimum_eigenvalue = minimum_eigenvalue)
  }

  # Antithetic normals reduce Monte Carlo noise. These draws contain no return data.
  normal_draws <- function(number, dimension, seed) {
    stopifnot(number %% 2L == 0L)
    set.seed(seed)
    positive <- matrix(rnorm(number / 2L * dimension), ncol = dimension, byrow = TRUE)
    rbind(positive, -positive)
  }
  balanced_subset <- function(total, number) {
    stopifnot(number <= total, number %% 2L == 0L)
    c(seq_len(number / 2L), total / 2L + seq_len(number / 2L))
  }

  simulate_portfolio <- function(fit, normals, weights) {
    # chol() returns U with U' U = correlation; row vectors multiply U on the right.
    uniforms <- matrix(pnorm(normals %*% chol(fit$correlation)), ncol = length(weights))
    simulated <- numeric(nrow(normals))
    for (j in seq_along(weights)) {
      # Exact inverse empirical CDF: order statistic ceil(n*u), including tied values.
      index <- pmax.int(1L, pmin.int(fit$n, ceiling(fit$n * uniforms[, j])))
      simulated <- simulated + weights[j] * fit$supports[[j]][index]
    }
    simulated
  }
  loss_var <- function(returns, confidence) {
    -as.numeric(quantile(returns, 1 - confidence, type = 1, names = FALSE))
  }

  fit_full <- fit_gaussian_copula(X)
  correlation_out <- data.frame(Symbol = symbols, Asset = asset_names,
                                fit_full$correlation, check.names = FALSE)
  names(correlation_out)[-(1:2)] <- symbols
  write_output(correlation_out, "Q2a_gaussian_copula_correlation.csv")

  ## 3. Q2(b): daily-return 95% loss VaR under three methods ----------------
  z_full <- normal_draws(settings$full_simulations, D, settings$seed_full)
  simulated_full <- simulate_portfolio(fit_full, z_full, weights)
  copula_var <- loss_var(simulated_full, settings$confidence_full)
  normal_var <- -mean(portfolio) + qnorm(settings$confidence_full) * sd(portfolio)
  historical_var <- loss_var(portfolio, settings$confidence_full)
  comparison <- data.frame(
    Method = c("Gaussian_copula_empirical_margins", "Variance_covariance_normal", "Historical_simulation"),
    Confidence = settings$confidence_full,
    LossVaR = c(copula_var, normal_var, historical_var),
    LossVaRPct = 100 * c(copula_var, normal_var, historical_var),
    MeanDaily = c(mean(simulated_full), rep(mean(portfolio), 2)),
    SDDaily = c(sd(simulated_full), rep(sd(portfolio), 2)),
    Simulations = c(settings$full_simulations, NA_integer_, NA_integer_))
  write_output(comparison, "Q2b_VaR95_comparison.csv")
  convergence <- data.frame(Simulations = c(10000L, 50000L, 100000L, settings$full_simulations))
  convergence$LossVaR <- vapply(convergence$Simulations, function(number) {
    loss_var(simulated_full[balanced_subset(settings$full_simulations, number)], 0.95)
  }, numeric(1))
  convergence$LossVaRPct <- convergence$LossVaR * 100
  convergence$DifferenceFromLargestRunPctPoints <- (convergence$LossVaR - copula_var) * 100
  write_output(convergence, "Q2b_MC_convergence.csv")

  ## 4. Q2(c): refit on an expanding window; forecast the next retained row -
  # Every forecast uses observations 1:(target-1), refitting BOTH marginal ECDFs
  # and Gaussian dependence. Q1 portfolio weights stay fixed, as required.
  # Common random numbers are reused across windows, independently of all data.
  # Market-session gaps are carried through; no dates or returns are filled here.
  z_back <- normal_draws(settings$backtest_simulations, D, settings$seed_backtest)
  sensitivity_index <- balanced_subset(settings$backtest_simulations,
                                        settings$sensitivity_simulations)
  targets <- seq.int(settings$initial_window + 1L, N)
  M <- length(targets)
  forecast_var <- sensitivity_var <- min_eigenvalues <- numeric(M)
  started <- proc.time()[["elapsed"]]
  cat("Starting", M, "expanding-window forecasts with", nrow(z_back), "simulations each.\n")
  for (k in seq_along(targets)) {
    target <- targets[k]
    training <- X[seq_len(target - 1L), , drop = FALSE]
    fitted <- fit_gaussian_copula(training)
    simulated <- simulate_portfolio(fitted, z_back, weights)
    forecast_var[k] <- loss_var(simulated, settings$confidence_backtest)
    sensitivity_var[k] <- loss_var(simulated[sensitivity_index], settings$confidence_backtest)
    min_eigenvalues[k] <- fitted$minimum_eigenvalue
    if (k %% 100L == 0L || k == M) {
      cat(sprintf("Forecasts %d/%d; elapsed %.1f seconds\n", k, M, proc.time()[["elapsed"]] - started))
      flush.console()
    }
  }
  actual <- portfolio[targets]
  breach <- actual < -forecast_var
  sensitivity_breach <- actual < -sensitivity_var
  forecasts <- data.frame(
    ForecastObsIndex = targets, ForecastDate = dates[targets],
    TrainStartObsIndex = 1L, TrainEndObsIndex = targets - 1L,
    TrainEndDate = dates[targets - 1L], TrainingObservations = targets - 1L,
    SessionIndex = session_index[targets], SessionGapFromPreviousObs = gaps[targets],
    CrossesMarketGap = gaps[targets] > 1L,
    VaR90 = forecast_var, VaR90Pct = forecast_var * 100,
    ActualReturn = actual, ActualReturnPct = actual * 100, Breach = breach,
    VaR90_Sensitivity = sensitivity_var,
    Breach_Sensitivity = sensitivity_breach,
    CopulaMinEigenvalue = min_eigenvalues)
  write_output(forecasts, "Q2c_expanding_window_forecasts.csv")

  # Nominal breach probability for the backtest and its expected-count curve.
  p0 <- 1 - settings$confidence_backtest
  binomial_row <- function(breaches, simulations) {
    test <- binom.test(sum(breaches), length(breaches), p = p0,
                       alternative = "two.sided", conf.level = 0.95)
    data.frame(Simulations = simulations, Forecasts = length(breaches),
               Breaches = sum(breaches), ExpectedBreaches = p0 * length(breaches),
               BreachRate = mean(breaches), BreachRatePct = mean(breaches) * 100,
               NullBreachProbability = p0, PValue = test$p.value,
               CI95Lower = test$conf.int[1], CI95Upper = test$conf.int[2],
               SignificanceLevel = settings$test_alpha,
               RejectAt5Pct = test$p.value < settings$test_alpha)
  }
  backtest <- binomial_row(breach, settings$backtest_simulations)
  write_output(backtest, "Q2c_binomial_backtest.csv")
  sensitivity <- rbind(binomial_row(sensitivity_breach, settings$sensitivity_simulations), backtest)
  sensitivity$ForecastsWithDifferentBreach <- sum(breach != sensitivity_breach)
  write_output(sensitivity, "Q2c_MC_sensitivity.csv")
  yearly <- aggregate(cbind(Breaches = as.integer(breach), Forecasts = rep(1L, M)),
                      by = list(Year = format(dates[targets], "%Y")), FUN = sum)
  yearly$BreachRatePct <- 100 * yearly$Breaches / yearly$Forecasts
  write_output(yearly, "Q2c_breaches_by_year.csv")

  # Descriptive diagnostic. Only pair forecasts on adjacent market sessions.
  previous <- which(diff(forecasts$SessionIndex) == 1L)
  pairs <- table(factor(breach[previous], levels = c(FALSE, TRUE)),
                 factor(breach[previous + 1L], levels = c(FALSE, TRUE)))
  adjacent_breaches <- data.frame(
    PreviousBreach = c(FALSE, TRUE),
    AdjacentPairs = as.integer(rowSums(pairs)),
    NextBreaches = as.integer(pairs[, "TRUE"])
  )
  adjacent_breaches$NextBreachRatePct <- with(
    adjacent_breaches, ifelse(AdjacentPairs > 0, 100 * NextBreaches / AdjacentPairs, NA_real_)
  )
  stopifnot(sum(adjacent_breaches$AdjacentPairs) == length(previous),
            sum(adjacent_breaches$NextBreaches) == sum(breach[previous + 1L]))
  write_output(adjacent_breaches, "Q2c_adjacent_breaches.csv")

  ## 5. Figures -----------------------------------------------------------
  png(file.path(fig_dir, "Q2a_copula_correlation.png"), width = 1400, height = 1200, res = 170)
  par(mar = c(4.5, 4.5, 3.5, 1), family = "sans")
  image(seq_len(D), seq_len(D), fit_full$correlation, zlim = c(0, 1),
        col = colorRampPalette(c("#F4F8FA", "#137C8B"))(100),
        axes = FALSE, xlab = "Stock code", ylab = "",
        main = "Figure 4. Gaussian Copula Normal-Score Correlation")
  axis(1, at = seq_len(D), labels = symbols)
  axis(2, at = seq_len(D), labels = symbols, las = 1)
  for (i in seq_len(D)) for (j in seq_len(D)) {
    text(i, j, sprintf("%.3f", fit_full$correlation[i, j]),
         col = if (fit_full$correlation[i, j] > 0.70) "white" else "#17333F")
  }
  box()
  dev.off()
  png(file.path(fig_dir, "Q2b_VaR95_comparison.png"), width = 1500, height = 1000, res = 170)
  par(mar = c(5, 5, 3, 1), family = "sans", las = 1)
  b <- barplot(comparison$LossVaRPct, names.arg = c("Copula", "Normal covariance", "Historical"),
               col = c("#137C8B", "#C27735", "#496778"),
               ylim = c(0, max(comparison$LossVaRPct) * 1.17),
               ylab = "Loss VaR (% of portfolio value)",
               main = "Figure 5. Daily 95% VaR Comparison: Tangency Portfolio")
  text(b, comparison$LossVaRPct, sprintf("%.3f%%", comparison$LossVaRPct), pos = 3)
  dev.off()
  png(file.path(fig_dir, "Q2c_expanding_window_backtest.png"), width = 2000, height = 1500, res = 170)
  par(mfrow = c(2, 1), mar = c(4, 5, 3, 1), family = "sans", las = 1)
  # NA separators prevent drawing invented return/forecast paths across missing dates.
  plot_dates <- sort(unique(c(dates[targets], dates[targets][gaps[targets] > 1L] - 1L)))
  plot_actual <- plot_threshold <- rep(NA_real_, length(plot_dates))
  plot_actual[match(dates[targets], plot_dates)] <- actual * 100
  plot_threshold[match(dates[targets], plot_dates)] <- -forecast_var * 100
  plot(plot_dates, plot_actual, type = "l", col = "#536977", lwd = 0.6,
       xlab = "Forecast date", ylab = "Daily return / threshold (%)",
       main = "Figure 6. Expanding-Window 90% VaR Backtest")
  lines(plot_dates, plot_threshold, col = "#B45331", lwd = 1.0)
  points(dates[targets][breach], actual[breach] * 100, pch = 16, cex = 0.40, col = "#B45331")
  legend("topright", c("Actual return", "Negative VaR threshold / breaches"),
         col = c("#536977", "#B45331"), lty = 1, bty = "n", cex = 0.8)
  plot(dates[targets], cumsum(breach), type = "s", col = "#137C8B", lwd = 1.5,
       ylim = range(c(cumsum(breach), p0 * seq_len(M))),
       xlab = "Forecast date", ylab = "Cumulative breaches",
       main = sprintf("%d breaches / %d forecasts; exact binomial p = %.4g", sum(breach), M, backtest$PValue))
  lines(dates[targets], p0 * seq_len(M), type = "s", col = "#C27735", lty = 2, lwd = 1.5)
  legend("topleft", c("Observed", sprintf("Expected at %.0f%%", 100 * p0)), col = c("#137C8B", "#C27735"),
         lty = c(1, 2), bty = "n", cex = 0.8)
  dev.off()

  ## 6. Settings, invariants and reproducibility ---------------------------
  run_settings <- data.frame(
    Setting = c(names(settings), "input_source", "sample_rows", "sample_start", "sample_end",
                "first_forecast", "last_forecast", "quantile_type", "copula_estimator",
                "gap_policy", "random_number_design", "backtest_runtime_seconds"),
    Value = c(unlist(settings), "Q1 outputs from the same run", N,
              as.character(min(dates)), as.character(max(dates)),
              as.character(min(dates[targets])), as.character(max(dates[targets])),
              "1: inverse empirical CDF", "Normal-score rank correlation",
              "Next retained observation; original dates/session gaps preserved",
              "Antithetic normals; common random numbers across windows",
              round(proc.time()[["elapsed"]] - started, 2)))
  write_output(run_settings, "Q2_run_settings.csv")
  q2_checks <- c(
    approved_common_sample_3258_rows = N == 3258L,
    fixed_unconstrained_weights_sum_to_one = abs(sum(weights) - 1) < 1e-12,
    negative_tangency_weight_preserved = any(weights < 0),
    portfolio_matches_Q1_handoff = max(abs(portfolio - handoff$Tangency_Unconstrained)) < 1e-12,
    dates_unique_and_sorted = !anyDuplicated(dates) && all(diff(dates) > 0),
    original_market_session_gaps_preserved = sum(gaps > 1L, na.rm = TRUE) == 58L,
    correlation_symmetric = max(abs(fit_full$correlation - t(fit_full$correlation))) < 1e-12,
    correlation_unit_diagonal = max(abs(diag(fit_full$correlation) - 1)) < 1e-12,
    all_copula_fits_positive_definite = min(c(fit_full$minimum_eigenvalue, min_eigenvalues)) > 0,
    three_95pct_VaRs_finite_and_positive = nrow(comparison) == 3L && all(is.finite(comparison$LossVaR)) && all(comparison$LossVaR > 0),
    initial_estimation_window_1000 = forecasts$TrainingObservations[1] == 1000L,
    expanding_window_adds_one_observation = all(diff(forecasts$TrainingObservations) == 1L),
    each_training_window_ends_before_target = all(forecasts$TrainEndObsIndex == forecasts$ForecastObsIndex - 1L),
    no_forecast_date_in_training = all(forecasts$TrainEndDate < forecasts$ForecastDate),
    exactly_2258_forecasts = nrow(forecasts) == 2258L,
    correct_first_forecast_date = as.character(forecasts$ForecastDate[1]) == "2014-07-17",
    forecast_output_dates_match_targets = identical(forecasts$ForecastDate, dates[targets]),
    all_90pct_forecasts_finite_and_positive = all(is.finite(forecast_var)) && all(forecast_var > 0),
    breaches_use_actual_return_below_negative_VaR = identical(forecasts$Breach, forecasts$ActualReturn < -forecasts$VaR90),
    binomial_null_probability_is_10pct = abs(backtest$NullBreachProbability - 0.10) < 1e-12,
    all_forecasts_included_in_binomial_test = backtest$Forecasts == M && backtest$Breaches == sum(breach),
    yearly_counts_reconcile = sum(yearly$Breaches) == sum(breach) && sum(yearly$Forecasts) == M,
    MC_sensitivity_same_5pct_test_decision = length(unique(sensitivity$RejectAt5Pct)) == 1L)
  write_output(data.frame(Check = names(q2_checks), Passed = unname(q2_checks)), "Q2_self_checks.csv")
  capture.output(sessionInfo(), file = file.path(root, "sessionInfo_Q2.txt"))
  cat("\nQ2(b) 95% loss VaR comparison:\n"); print(comparison, row.names = FALSE)
  cat("\nQ2(c) exact two-sided binomial test:\n"); print(backtest, row.names = FALSE)
  cat("\nSelf-checks:", sum(q2_checks), "/", length(q2_checks), "TRUE\n")
  if (!all(q2_checks)) stop("A Q2 self-check failed. Inspect Q2_self_checks.csv before reporting results.")
  comparison
}

run_q3 <- function(q1, q2_comparison) {
  # Q3(a): GARCH(1,1) estimation and conditional volatility
  # ============================================================================

  # Read the fixed-weight returns produced by Q1 in this run.
  dat <- q1$handoff
  needed <- c("Date", "GMV_Unconstrained", "Tangency_Unconstrained",
              "SessionGapFromPreviousObs")
  missing_cols <- setdiff(needed, names(dat))
  if (length(missing_cols) > 0) {
    stop("Missing columns: ", paste(missing_cols, collapse = ", "))
  }

  dat$Date <- as.Date(dat$Date)
  if (anyNA(dat$Date)) stop("Date conversion failed.")
  if (anyDuplicated(dat$Date)) stop("Duplicate dates detected.")
  if (is.unsorted(dat$Date, strictly = TRUE)) stop("Dates must be in ascending order.")

  returns <- as.matrix(dat[, c("GMV_Unconstrained", "Tangency_Unconstrained")])
  if (any(!is.finite(returns))) stop("Portfolio returns have missing/non-finite values.")
  if (nrow(returns) < 1000) stop("Insufficient sample observations.")

  # IMPORTANT: Data are decimal daily SIMPLE returns (e.g. 0.01 = 1%).
  # We fit models to returns expressed in PERCENT for numerical stability.
  # Therefore: rugarch sigma output is percentage points per observed step.
  gmv_pct <- 100 * returns[, 1]
  tan_pct <- 100 * returns[, 2]

  n_gap <- sum(dat$SessionGapFromPreviousObs > 1, na.rm = TRUE)
  cat("Number of common-sample observations:", nrow(dat), "\n")
  cat("Non-adjacent common-sample observation pairs:", n_gap, "\n")
  cat("WARNING: The standard GARCH fit treats the next usable row as the next\n",
      "model step even when full-market trading sessions were omitted.\n",
      "Document this limitation and agree on a common convention with the group.\n\n", sep = "")

  # STEP 3. Specify a standard GARCH(1,1) with Normal innovations ----
  # r_t = mu + epsilon_t
  # epsilon_t = sigma_t * z_t, z_t ~ N(0,1)
  # sigma_t^2 = omega + alpha * epsilon_(t-1)^2 + beta * sigma_(t-1)^2
  # This distributional assumption also aligns with Q3(c)'s Normal VaR.
  spec <- rugarch::ugarchspec(
    variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
    mean.model = list(armaOrder = c(0, 0), include.mean = TRUE),
    distribution.model = "norm"
  )

  # STEP 4. Estimate one model for EACH unconstrained portfolio ------
  fit_gmv <- rugarch::ugarchfit(spec = spec, data = gmv_pct, solver = "hybrid")
  fit_tan <- rugarch::ugarchfit(spec = spec, data = tan_pct, solver = "hybrid")

  conv_gmv <- fit_gmv@fit$convergence
  conv_tan <- fit_tan@fit$convergence
  # Stop BEFORE saving any Q3 outputs if either fit has not converged.
  # This prevents an unsuccessful rerun from overwriting valid earlier results.
  if (length(conv_gmv) != 1L || length(conv_tan) != 1L ||
      !is.finite(as.numeric(conv_gmv)) || !is.finite(as.numeric(conv_tan)) ||
      as.integer(conv_gmv) != 0L || as.integer(conv_tan) != 0L) {
    stop("Q3(a) stopped: at least one GARCH model did not converge. ",
         "Previously saved Q3 results have not been overwritten.")
  }

  # STEP 5. Export coefficient estimates (omega, alpha1, beta1, mu) -
  parameter_table <- function(fit, portfolio) {
    pars <- fit@fit$coef
    mat <- fit@fit$matcoef
    if (is.null(mat)) {
      return(data.frame(Portfolio = portfolio,
                        Parameter = names(pars), Estimate = as.numeric(pars),
                        StdError = NA_real_, tValue = NA_real_, pValue = NA_real_))
    }
    data.frame(Portfolio = portfolio,
               Parameter = rownames(mat),
               Estimate = unname(mat[, 1]),
               StdError = unname(mat[, 2]),
               tValue = unname(mat[, 3]),
               pValue = unname(mat[, 4]),
               row.names = NULL)
  }
  parameters <- rbind(parameter_table(fit_gmv, "GMV_Unconstrained"),
                      parameter_table(fit_tan, "Tangency_Unconstrained"))

  # STEP 6. Conditional volatility for all observed dates -----------
  # rugarch::sigma(...) is in % units because input returns were x100.
  sigma_gmv_pct <- as.numeric(rugarch::sigma(fit_gmv))
  sigma_tan_pct <- as.numeric(rugarch::sigma(fit_tan))
  volatility_table <- data.frame(
    Date = dat$Date,
    SessionGapFromPreviousObs = dat$SessionGapFromPreviousObs,
    GMV_Return = returns[, 1],
    Tangency_Return = returns[, 2],
    GMV_ConditionalVolatility = sigma_gmv_pct / 100,
    Tangency_ConditionalVolatility = sigma_tan_pct / 100
  )
  # ConditionalVolatility is in DECIMALS (0.02 = 2% daily).

  # Diagnostic: alpha + beta measures shock/volatility persistence.
  diagnostic_table <- function(fit, name, vol_pct) {
    cf <- fit@fit$coef
    data.frame(
      Portfolio = name,
      N = length(vol_pct),
      ConvergenceCode = fit@fit$convergence,
      Alpha = unname(cf["alpha1"]),
      Beta = unname(cf["beta1"]),
      AlphaPlusBeta = unname(cf["alpha1"] + cf["beta1"]),
      AverageConditionalVolatilityPct = mean(vol_pct),
      MaxConditionalVolatilityPct = max(vol_pct)
    )
  }
  diagnostics <- rbind(
    diagnostic_table(fit_gmv, "GMV_Unconstrained", sigma_gmv_pct),
    diagnostic_table(fit_tan, "Tangency_Unconstrained", sigma_tan_pct)
  )

  # STEP 7. Save the three tables and Figure to project folders ------
  write.csv(parameters, file.path(csv_dir, "Q3a_GARCH_parameters.csv"), row.names = FALSE)
  write.csv(volatility_table, file.path(csv_dir, "Q3a_GARCH_conditional_volatility.csv"), row.names = FALSE)
  write.csv(diagnostics, file.path(csv_dir, "Q3a_GARCH_diagnostics.csv"), row.names = FALSE)

  # PLOT-ONLY CHANGE: do not draw a line across omitted MARKET trading sessions.
  # The GARCH fit and numerical results stay unchanged: consecutive usable
  # observations are still treated as consecutive model steps by rugarch.
  png(file.path(fig_dir, "Q3a_GARCH_conditional_volatility.png"),
      width = 1800, height = 850, res = 170)
  par(mar = c(6, 4.2, 4, 2))
  plot(dat$Date, sigma_gmv_pct, type = "n",
       ylim = range(c(sigma_gmv_pct, sigma_tan_pct)),
       xlab = "Date", ylab = "Conditional volatility (% per observation)",
       main = "Figure 7. GARCH(1,1) Conditional Volatility: GMV vs Tangency")
  # Draw ONLY links with adjacent market trading sessions (gap == 1).
  # Holidays/weekends are not breaks if the exchange's session gap is 1.
  link_idx <- which(seq_along(dat$Date) > 1L &
                      !is.na(dat$SessionGapFromPreviousObs) &
                      dat$SessionGapFromPreviousObs == 1)
  segments(dat$Date[link_idx - 1L], sigma_gmv_pct[link_idx - 1L],
           dat$Date[link_idx], sigma_gmv_pct[link_idx],
           col = "#2D6BA3", lwd = 1.2)
  segments(dat$Date[link_idx - 1L], sigma_tan_pct[link_idx - 1L],
           dat$Date[link_idx], sigma_tan_pct[link_idx],
           col = "#C97028", lwd = 1.1)
  # Mark isolated observations and the first valid day after a break.
  break_starts <- c(1L, which(dat$SessionGapFromPreviousObs > 1))
  points(dat$Date[break_starts], sigma_gmv_pct[break_starts],
         col = "#2D6BA3", pch = 16, cex = 0.22)
  points(dat$Date[break_starts], sigma_tan_pct[break_starts],
         col = "#C97028", pch = 16, cex = 0.22)
  grid()
  legend("topright", legend = c("Unconstrained GMV", "Unconstrained Tangency"),
         col = c("#2D6BA3", "#C97028"), lty = 1, lwd = 1.5, bty = "n")
  mtext("Line gaps show omitted trading sessions; GARCH uses consecutive retained observations.",
        side = 1, line = 4.5, cex = 0.65, col = "#505050")
  dev.off()

  cat("\n============ GARCH PARAMETERS ============\n")
  print(parameters, row.names = FALSE)
  cat("\n============ DIAGNOSTICS ============\n")
  print(diagnostics, row.names = FALSE)
  cat("\nFinished Q3(a). Files saved to CSV/ and Figures/.\n")


  # ============================================================================
  # Q3(b): CSI 300 market regimes and GARCH conditional volatility
  # ============================================================================

  # Use conditional volatility from Q3(a) in memory and read the CSI 300 input.
  idx <- read.csv(file.path(data_dir, "csi300_close.csv"),
                  stringsAsFactors = FALSE, colClasses = c(IndexCode = "character"))
  vol <- volatility_table

  stopifnot(all(c("Date", "IndexClose") %in% names(idx)))
  stopifnot(all(c("Date", "GMV_ConditionalVolatility",
                  "Tangency_ConditionalVolatility") %in% names(vol)))
  idx$Date <- as.Date(idx$Date)
  vol$Date <- as.Date(vol$Date)
  idx$IndexClose <- as.numeric(idx$IndexClose)
  if (anyNA(idx$Date) || anyNA(vol$Date)) stop("Dates could not be parsed.")
  if (anyDuplicated(idx$Date) || anyDuplicated(vol$Date)) stop("Duplicate dates detected.")
  if (anyNA(idx$IndexClose) || any(idx$IndexClose <= 0)) stop("Invalid index closes.")
  if (anyNA(vol$GMV_ConditionalVolatility) ||
      anyNA(vol$Tangency_ConditionalVolatility) ||
      any(vol$GMV_ConditionalVolatility < 0) ||
      any(vol$Tangency_ConditionalVolatility < 0)) {
    stop("Invalid or missing GARCH conditional volatilities.")
  }
  idx <- idx[order(idx$Date), ]
  vol <- vol[order(vol$Date), ]

  # 3. Convert DAILY CSI 300 closes to MONTH-END closes -------------
  # Month-end is the LAST AVAILABLE TRADING DAY of a calendar month.
  idx$Month <- as.Date(paste0(format(idx$Date, "%Y-%m"), "-01"))
  last_in_month <- !duplicated(idx$Month, fromLast = TRUE)
  monthends <- idx[last_in_month, c("Month", "Date", "IndexClose")]
  names(monthends) <- c("Month", "MonthEndTradeDate", "MonthEndClose")
  row.names(monthends) <- NULL

  # Check month sequence is complete (no calendar months missing).
  expected_months <- seq(from = min(monthends$Month),
                         to = max(monthends$Month), by = "month")
  if (!identical(as.character(monthends$Month), as.character(expected_months))) {
    stop("CSI 300 series has a missing month; inspect index data first.")
  }
  if (nrow(monthends) < 14) stop("Not enough history to classify market regimes.")

  # 4. Define regime for month t using PREVIOUS 12 MONTHS as of t-1 -
  # Example: January 2010 uses return from Dec 2008 close to Dec 2009 close.
  # If previous 12-month cumulative return > 0: Up-market.
  # Otherwise (<= 0): Down-market.
  i <- 14:nrow(monthends)
  regimes <- data.frame(
    Month = monthends$Month[i],
    SignalDate = monthends$MonthEndTradeDate[i - 1],
    StartDate = monthends$MonthEndTradeDate[i - 13],
    Prior12MReturn = monthends$MonthEndClose[i - 1] /
      monthends$MonthEndClose[i - 13] - 1
  )
  regimes$Regime <- ifelse(regimes$Prior12MReturn > 0,
                           "Up-market", "Down-market")

  # 5. Assign each GARCH observation the PREDETERMINED regime --------
  vol$Month <- as.Date(paste0(format(vol$Date, "%Y-%m"), "-01"))
  matched <- match(vol$Month, regimes$Month)
  if (anyNA(matched)) {
    stop("Some GARCH dates do not have a regime. Check index date coverage.")
  }
  vol$Regime <- regimes$Regime[matched]
  vol$Prior12MReturn <- regimes$Prior12MReturn[matched]

  # Q3(a) saved volatility as a DECIMAL: multiply by 100 for % units.
  vol$GMV_VolatilityPct <- 100 * vol$GMV_ConditionalVolatility
  vol$Tangency_VolatilityPct <- 100 * vol$Tangency_ConditionalVolatility

  # 6. Produce per-portfolio, per-regime summary ---------------------
  summarize_group <- function(x, group_name, portfolio_name) {
    data.frame(
      Portfolio = portfolio_name,
      Regime = group_name,
      N_Days = length(x),
      MeanVolPct = mean(x),
      MedianVolPct = median(x),
      SDVolPct = sd(x),
      MaxVolPct = max(x)
    )
  }
  rows <- list()
  for (portfolio in c("GMV", "Tangency")) {
    v <- vol[[paste0(portfolio, "_VolatilityPct")]]
    for (regime in c("Up-market", "Down-market")) {
      x <- v[vol$Regime == regime]
      if (length(x) == 0L) stop("There are no days in regime: ", regime)
      rows[[length(rows) + 1L]] <- summarize_group(x, regime, portfolio)
    }
  }
  summary_table <- do.call(rbind, rows)
  row.names(summary_table) <- NULL

  comparison <- do.call(rbind, lapply(c("GMV", "Tangency"), function(p) {
    up <- summary_table$MeanVolPct[summary_table$Portfolio == p &
                                     summary_table$Regime == "Up-market"]
    down <- summary_table$MeanVolPct[summary_table$Portfolio == p &
                                       summary_table$Regime == "Down-market"]
    data.frame(Portfolio = p, UpMeanVolPct = up, DownMeanVolPct = down,
               DownMinusUpPctPoints = down - up,
               DownToUpRatio = down / up)
  }))
  
  # Q3(b): Sensitivity analysis excluding 2015 observations
  # Keep the original full-sample GARCH volatility estimates.
  keep <- format(vol$Date, "%Y") != "2015"
  
  sensitivity_2015 <- do.call(rbind, lapply(
    c("GMV", "Tangency"),
    function(p) {
      x <- vol[[paste0(p, "_VolatilityPct")]]
      up <- mean(x[keep & vol$Regime == "Up-market"])
      down <- mean(x[keep & vol$Regime == "Down-market"])
      
      data.frame(
        Portfolio = p,
        UpMeanVolPct = up,
        DownMeanVolPct = down,
        UpMinusDownPctPoints = up - down
      )
    }
  ))
  
  write_output(
    sensitivity_2015,
    "Q3b_sensitivity_excluding_2015.csv"
  )
  
  # 7. Save results and a boxplot -------------------------------------
  write.csv(regimes, file.path(csv_dir, "Q3b_CSI300_monthly_regimes.csv"), row.names = FALSE)
  write.csv(vol, file.path(csv_dir, "Q3b_daily_regime_volatility.csv"), row.names = FALSE)
  write.csv(summary_table, file.path(csv_dir, "Q3b_regime_volatility_summary.csv"), row.names = FALSE)
  write.csv(comparison, file.path(csv_dir, "Q3b_regime_volatility_comparison.csv"), row.names = FALSE)

  # Boxplots: daily in-sample conditional volatility by pre-defined regime.
  # Plot-only note: outlying observations are omitted VISUALLY by outline=FALSE,
  # but remain included in all summary statistics and the underlying data.
  png(file.path(fig_dir, "Q3b_volatility_by_market_regime.png"),
      width = 1600, height = 900, res = 160)
  par(mar = c(6.4, 5, 4, 2))
  boxplot(
    vol$GMV_VolatilityPct[vol$Regime == "Up-market"],
    vol$GMV_VolatilityPct[vol$Regime == "Down-market"],
    vol$Tangency_VolatilityPct[vol$Regime == "Up-market"],
    vol$Tangency_VolatilityPct[vol$Regime == "Down-market"],
    names = c("GMV\nUp", "GMV\nDown", "Tangency\nUp", "Tangency\nDown"),
    col = c("#B5CCE6", "#E7C4A9", "#B5CCE6", "#E7C4A9"),
    ylab = "Conditional volatility (% per usable observation)",
    main = "Figure 8. GARCH Volatility by Prior-12-Month CSI 300 Regime",
    outline = FALSE
  )
  grid(nx = NA, ny = NULL)
  mtext("Outliers are omitted from the display only; summary statistics include all observations.",
        side = 1, line = 5.4, cex = 0.67, col = "#505050")
  dev.off()

  cat("\n=== Q3(b) monthly regime counts ===\n")
  print(table(regimes$Regime))
  cat("\n=== Q3(b) observation regime counts ===\n")
  print(table(vol$Regime))
  cat("\n=== Q3(b) volatility summary (%) ===\n")
  print(summary_table, row.names = FALSE)
  cat("\n=== Down-market vs up-market comparison ===\n")
  print(comparison, row.names = FALSE)
  cat("\nQ3(b) finished. Outputs saved to CSV/ and Figures/.\n")


  # ============================================================================
  # Q3(c): Next-step 95% GARCH-Normal VaR for Tangency
  # ============================================================================
  # IMPORTANT: 'fit_tan' from Q3(a) already uses precisely the required inputs,
  # spec, and solver. Reuse it to guarantee a single set of parameter estimates.
  # This section must follow Q3(a); it cannot be run by itself in an empty session.

  if (as.integer(fit_tan@fit$convergence) != 0L) {
    stop("Q3(c) cannot forecast: Tangency GARCH did not converge.")
  }

  # 3. Forecast conditional mean and volatility ONE STEP ahead ------
  forecast <- rugarch::ugarchforecast(fit_tan, n.ahead = 1)
  mean_next_pct <- as.numeric(rugarch::fitted(forecast))[1]
  sigma_next_pct <- as.numeric(rugarch::sigma(forecast))[1]
  if (!is.finite(mean_next_pct) || !is.finite(sigma_next_pct) || sigma_next_pct <= 0) {
    stop("Invalid next-step GARCH forecast.")
  }

  # 4. Normal 1-day 95% VaR (loss is expressed as a positive number) -
  # Fifth percentile of PORTFOLIO RETURN = mu + z_0.05 * sigma.
  # VaR is the negative of this return quantile.
  confidence <- 0.95
  normal_z <- qnorm(1 - confidence) # approximately -1.644854
  return_quantile_pct <- mean_next_pct + normal_z * sigma_next_pct
  var95_loss_pct <- -return_quantile_pct
  if (var95_loss_pct < 0) {
    warning("Calculated loss VaR is negative: check the sign convention.")
  }

  result <- data.frame(
    Portfolio = "Tangency_Unconstrained",
    LastObservedDate = as.character(tail(dat$Date, 1)),
    ForecastHorizon = "One next usable observation after last sample date",
    ConfidenceLevel = confidence,
    NextMeanReturnPct = mean_next_pct,
    NextConditionalVolPct = sigma_next_pct,
    NormalZ05 = normal_z,
    ReturnFifthPercentilePct = return_quantile_pct,
    VaR95LossPct = var95_loss_pct,
    VaR95LossDecimal = var95_loss_pct / 100,
    GARCHConvergenceCode = as.integer(fit_tan@fit$convergence)
  )

  # Use the freshly calculated Q2(b) table for the same portfolio and horizon.
  q2_var <- q2_comparison
  required_q2_cols <- c("Method", "Confidence", "LossVaR", "LossVaRPct")
  if (!all(required_q2_cols %in% names(q2_var))) {
    stop("Q2(b) comparison is missing a required column: ",
         paste(setdiff(required_q2_cols, names(q2_var)), collapse = ", "))
  }
  expected_methods <- c("Gaussian_copula_empirical_margins",
                        "Variance_covariance_normal",
                        "Historical_simulation")
  if (!all(expected_methods %in% q2_var$Method)) {
    stop("Q2(b) comparison is missing one of the three expected VaR methods.")
  }
  q2_var <- q2_var[match(expected_methods, q2_var$Method), , drop = FALSE]
  if (any(!is.finite(q2_var$Confidence)) ||
      any(abs(q2_var$Confidence - 0.95) > 1e-10)) {
    stop("All three Q2(b) VaR estimates must be at the 95% confidence level.")
  }
  if (any(!is.finite(q2_var$LossVaR)) ||
      any(!is.finite(q2_var$LossVaRPct)) ||
      any(q2_var$LossVaR < 0) ||
      any(abs(q2_var$LossVaRPct - 100*q2_var$LossVaR) > 1e-7)) {
    stop("Q2(b) comparison has inconsistent VaR sign or decimal/percentage units.")
  }
  q2_copula_VaR95Pct <- q2_var$LossVaRPct[1]
  q2_variance_covariance_VaR95Pct <- q2_var$LossVaRPct[2]
  q2_historical_VaR95Pct <- q2_var$LossVaRPct[3]
  cat("\nVerified Q2(b) 95% VaR produced in this run.\n")

  var_comparison <- data.frame(
    Method = c("Copula (Q2b)", "Variance-Covariance (Q2b)",
               "Historical Simulation (Q2b)", "GARCH-Normal (Q3c)"),
    VaR95LossPct = c(q2_copula_VaR95Pct,
                     q2_variance_covariance_VaR95Pct,
                     q2_historical_VaR95Pct,
                     var95_loss_pct)
  )
  var_comparison$DifferenceFromGARCHPctPoints <- var_comparison$VaR95LossPct - var95_loss_pct

  # 6. Save and print ------------------------------------------------
  write.csv(result, file.path(csv_dir, "Q3c_GARCH_nextday_VaR.csv"), row.names = FALSE)
  # Keep only the official, fully populated comparison table.
  write.csv(var_comparison, file.path(csv_dir, "Q3c_VaR_comparison.csv"), row.names = FALSE)

  cat("\n=== Q3(c): 1-step-ahead Tangency GARCH(1,1) ===\n")
  cat("Last observed date: ", as.character(tail(dat$Date, 1)), "\n", sep = "")
  cat(sprintf("Forecast mean: %.6f%%\n", mean_next_pct))
  cat(sprintf("Forecast conditional volatility: %.6f%%\n", sigma_next_pct))
  cat(sprintf("One-model-step 95%% GARCH-normal loss VaR: %.6f%%\n", var95_loss_pct))
  cat("\n=== VaR comparison with Q2(b) ===\n")
  print(var_comparison, row.names = FALSE)
  cat("\nQ3(c) finished. Outputs saved in CSV/.\n")
  cat("NOTE: This is a ONE-STEP forecast in usable-observation time; actual next trading day is not guaranteed.\n")
  cat("NOTE: Q2's unconditional VaR methods may use a different information set; explain this when comparing.\n")

  # ============================================================================
  # FINAL RUN SUMMARY
  # ============================================================================
  cat("\n===========================================================\n")
  cat("FIN305 Q3 (a)+(b)+(c) finished.\n")
  cat("Results were saved in CSV/ and Figures/.\n")
  cat(sprintf("Cleaned sample: %d observations; %d non-adjacent pairs.\n",
              nrow(dat), n_gap))
  cat(sprintf("Q3(b) GMV down-minus-up mean volatility: %.6f percentage points.\n",
              comparison$DownMinusUpPctPoints[comparison$Portfolio == "GMV"]))
  cat(sprintf("Q3(b) Tangency down-minus-up mean volatility: %.6f percentage points.\n",
              comparison$DownMinusUpPctPoints[comparison$Portfolio == "Tangency"]))
  cat(sprintf("Q3(c) Tangency one-step 95%% loss VaR: %.6f%%.\n", var95_loss_pct))
  cat("===========================================================\n")

  # Record the environment used for this successful Q3 run.
  # Leave Q1's existing sessionInfo.txt untouched.
  session_path <- file.path(root, "sessionInfo_Q3.txt")
  session_lines <- c(
    "FIN305 Q3 runtime environment",
    paste0("Run time: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
    paste0("rugarch version: ", as.character(utils::packageVersion("rugarch"))),
    "",
    capture.output(utils::sessionInfo())
  )
  writeLines(session_lines, con = session_path, useBytes = TRUE)
  cat("Q3 run environment saved to: ", session_path, "\n", sep = "")
}

# Single entry point. Question outputs must be generated in this order.
q1 <- run_q1()
q2_comparison <- run_q2(q1)
run_q3(q1, q2_comparison)
