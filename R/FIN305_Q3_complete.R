# ============================================================================
# FIN305 Risk Management for Business | Question 3 (a), (b), (c) -- COMPLETE
# Integrated from the three Q3 scripts already run successfully in RStudio.
# Model / output conventions are kept consistent with those original scripts.
#
# HOW TO RUN (Windows / RStudio):
#   1. Open 305risk-R.Rproj (the project root, NOT its R/ folder).
#   2. Save THIS file as R/FIN305_Q3_complete.R.
#   3. In RStudio, open the file and click Source once.
#   4. Check the Console, CSV/ and Figures/ output folders.
#
# Prerequisite (first run only, in the RStudio Console):
#   install.packages("rugarch")
#
# INPUT FILES (from Q1 / the group repository):
#   handoff/Q2_Q3_handoff.csv
#   data/csi300_close.csv
#
# OUTPUT FILES (same names as the individual working scripts):
#   CSV/Q3a_GARCH_parameters.csv
#   CSV/Q3a_GARCH_diagnostics.csv
#   CSV/Q3a_GARCH_conditional_volatility.csv
#   Figures/Q3a_GARCH_conditional_volatility.png
#   CSV/Q3b_CSI300_monthly_regimes.csv
#   CSV/Q3b_daily_regime_volatility.csv
#   CSV/Q3b_regime_volatility_summary.csv
#   CSV/Q3b_regime_volatility_comparison.csv
#   Figures/Q3b_volatility_by_market_regime.png
#   CSV/Q3c_GARCH_nextday_VaR.csv
#   CSV/Q3c_VaR_comparison.csv (reads CSV/Q2b_VaR95_comparison.csv)
#   sessionInfo_Q3.txt (Q3's R and rugarch runtime environment)
#
# KEY METHODOLOGICAL NOTES:
#   - Input portfolio returns are daily SIMPLE returns expressed as DECIMALS;
#     rugarch models the same returns x100 (percent) for numerical stability.
#   - Q3(a) estimates separate GARCH(1,1) models for UNCONSTRAINED GMV and
#     UNCONSTRAINED Tangency (Q1 fixed-weight portfolios).
#   - Q3(b) classifies each month from the CSI300's PRIOR 12-month return as
#     of the preceding month-end (not from the current month's return).
#   - Q3(c) REUSES the Tangency fit from Q3(a) rather than re-estimating.
#   - The Q1 handoff contains 3,258 usable returns; no missing sessions are
#     imputed. Standard GARCH treats successive usable observations as
#     successive model steps irrespective of the elapsed session gap.
#     Conditional volatility is recursively updated with fixed full-sample
#     coefficient estimates (not expanding-window parameter re-estimation).
#     Document these limitations; figures avoid connecting omitted sessions.
#   - Three Q2(b) 1-day 95% positive-loss VaR figures were supplied by teammates:
#       Copula 2.616%, Variance-Covariance 2.807%, Historical Simulation 2.571%.
#     The Q2(c) 8.15% breach rate is a different statistic and is NOT VaR.
#   - These scripts reproduce the original model choices; no new robustness
#     specification or external data are introduced here.
# ============================================================================

# ============================================================================
# Q3(a): GARCH(1,1) estimation and conditional volatility
# ============================================================================

# STEP 1. Confirm RStudio project and package ----------------------
if (!file.exists("305risk-R.Rproj")) {
  stop("Project root not found. Open 305risk-R.Rproj first, then run this script.")
}
if (!requireNamespace("rugarch", quietly = TRUE)) {
  stop("Missing package 'rugarch'. In the Console, run: install.packages('rugarch')")
}

# STEP 2. Read the fixed-weight daily returns from Q1 -------------
input_file <- "handoff/Q2_Q3_handoff.csv"
if (!file.exists(input_file)) stop("Cannot find: ", input_file)

dat <- read.csv(input_file, stringsAsFactors = FALSE)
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
dir.create("CSV", showWarnings = FALSE, recursive = TRUE)
dir.create("Figures", showWarnings = FALSE, recursive = TRUE)
write.csv(parameters, "CSV/Q3a_GARCH_parameters.csv", row.names = FALSE)
write.csv(volatility_table, "CSV/Q3a_GARCH_conditional_volatility.csv", row.names = FALSE)
write.csv(diagnostics, "CSV/Q3a_GARCH_diagnostics.csv", row.names = FALSE)

# PLOT-ONLY CHANGE: do not draw a line across omitted MARKET trading sessions.
# The GARCH fit and numerical results stay unchanged: consecutive usable
# observations are still treated as consecutive model steps by rugarch.
png("Figures/Q3a_GARCH_conditional_volatility.png",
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

# 1. Verify project and input files --------------------------------
if (!file.exists("305risk-R.Rproj")) {
  stop("Open the 305risk-R.Rproj project in RStudio, then run this script.")
}
idx_file <- "data/csi300_close.csv"
vol_file <- "CSV/Q3a_GARCH_conditional_volatility.csv"
for (path in c(idx_file, vol_file)) {
  if (!file.exists(path)) stop("Required file is missing: ", path)
}

# 2. Read, validate, and sort the index and GARCH results ----------
idx <- read.csv(idx_file, stringsAsFactors = FALSE,
                colClasses = c(IndexCode = "character"))
vol <- read.csv(vol_file, stringsAsFactors = FALSE)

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

# 7. Save results and a boxplot -------------------------------------
dir.create("CSV", recursive = TRUE, showWarnings = FALSE)
dir.create("Figures", recursive = TRUE, showWarnings = FALSE)
write.csv(regimes, "CSV/Q3b_CSI300_monthly_regimes.csv", row.names = FALSE)
write.csv(vol, "CSV/Q3b_daily_regime_volatility.csv", row.names = FALSE)
write.csv(summary_table, "CSV/Q3b_regime_volatility_summary.csv", row.names = FALSE)
write.csv(comparison, "CSV/Q3b_regime_volatility_comparison.csv", row.names = FALSE)

# Boxplots: daily in-sample conditional volatility by pre-defined regime.
# Plot-only note: outlying observations are omitted VISUALLY by outline=FALSE,
# but remain included in all summary statistics and the underlying data.
png("Figures/Q3b_volatility_by_market_regime.png",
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

# 5. Read Q2(b)'s source CSV (unconstrained tangency, 1-day 95% positive loss VaR).
# Save the teammate's original Q2b_VaR95_comparison.csv inside the project CSV/
# folder. Do not use Q2(c)'s 8.15% 90%-VaR breach frequency in this table.
q2_file <- "CSV/Q2b_VaR95_comparison.csv"
if (!file.exists(q2_file)) {
  stop("Missing CSV/Q2b_VaR95_comparison.csv. Copy your Q2 teammate's file ",
       "into the project's CSV folder and run Source again.")
}
q2_var <- read.csv(q2_file, stringsAsFactors = FALSE, check.names = FALSE)
required_q2_cols <- c("Method", "Confidence", "LossVaR", "LossVaRPct")
if (!all(required_q2_cols %in% names(q2_var))) {
  stop("Q2(b) CSV is missing a required column: ",
       paste(setdiff(required_q2_cols, names(q2_var)), collapse = ", "))
}
expected_methods <- c("Gaussian_copula_empirical_margins",
                      "Variance_covariance_normal",
                      "Historical_simulation")
if (!all(expected_methods %in% q2_var$Method)) {
  stop("Q2(b) CSV is missing one of the three expected VaR methods.")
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
  stop("Q2(b) CSV has inconsistent VaR sign or decimal/percentage units.")
}
q2_copula_VaR95Pct <- q2_var$LossVaRPct[1]
q2_variance_covariance_VaR95Pct <- q2_var$LossVaRPct[2]
q2_historical_VaR95Pct <- q2_var$LossVaRPct[3]
cat("\nVerified Q2(b) 95% VaR input loaded from: ", q2_file, "\n", sep = "")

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
dir.create("CSV", showWarnings = FALSE, recursive = TRUE)
write.csv(result, "CSV/Q3c_GARCH_nextday_VaR.csv", row.names = FALSE)
# Keep only the official, fully populated comparison table.
write.csv(var_comparison, "CSV/Q3c_VaR_comparison.csv", row.names = FALSE)
# Remove a stale template from earlier runs, if present.
legacy_template <- "CSV/Q3c_VaR_comparison_template.csv"
if (file.exists(legacy_template) && !file.remove(legacy_template)) {
  warning("Could not remove obsolete file: ", legacy_template)
}

cat("\n=== Q3(c): 1-step-ahead Tangency GARCH(1,1) ===\n")
cat("Last observed date: ", as.character(tail(dat$Date, 1)), "\n", sep = "")
cat(sprintf("Forecast mean: %.6f%%\n", mean_next_pct))
cat(sprintf("Forecast conditional volatility: %.6f%%\n", sigma_next_pct))
cat(sprintf("One-model-step 95%% GARCH-normal loss VaR: %.6f%%\n", var95_loss_pct))
cat("\n=== VaR comparison (Q2(b) teammates' figures included) ===\n")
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
cat("Q2(b) 95% VaR figures loaded from the teammate CSV; full independent audit of Q2 is still needed.\n")
cat("===========================================================\n")

# Record the environment used for this successful Q3 run.
# Leave Q1's existing sessionInfo.txt untouched.
session_path <- "sessionInfo_Q3.txt"
session_lines <- c(
  "FIN305 Q3 runtime environment",
  paste0("Run time: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
  paste0("rugarch version: ", as.character(utils::packageVersion("rugarch"))),
  "",
  capture.output(utils::sessionInfo())
)
writeLines(session_lines, con = session_path, useBytes = TRUE)
cat("Q3 run environment saved to: ", session_path, "\n", sep = "")
