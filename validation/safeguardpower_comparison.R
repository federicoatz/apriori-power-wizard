## validation/safeguardpower_comparison.R
## -----------------------------------------------------------------------
## Numerical comparison between the Wizard's safeguard implementation and
## safeguardpower 0.2.  The external package supports independent-groups d
## and Pearson's r.  It uses a one-tailed replication test by default, so
## the comparison reports both a matched one-tailed Wizard calculation and
## the Wizard's two-tailed manuscript setting.  These must not be conflated.
##
## The comparison was run against safeguardpower commit
## 4a08f7276a1e7823f1031e1d9b79a019b612b92f.  One reproducible installation
## route is:
##
##   git clone https://github.com/GiulioCostantini/safeguardpower.git
##   git -C safeguardpower checkout 4a08f7276a1e7823f1031e1d9b79a019b612b92f
##   R CMD INSTALL safeguardpower
##
## Usage from the project root:
##   Rscript validation/safeguardpower_comparison.R
## -----------------------------------------------------------------------

if (!requireNamespace("safeguardpower", quietly = TRUE)) {
  stop("safeguardpower 0.2 is required; see the installation note above.")
}
if (as.character(utils::packageVersion("safeguardpower")) != "0.2") {
  stop("This audit requires safeguardpower 0.2.")
}
## Version 0.2 calls dependency functions without namespace qualification,
## so attaching the package (and its Depends packages) is required.
suppressPackageStartupMessages(library(safeguardpower))

source("global.R")

ALPHA <- 0.05
TARGET_POWER <- 0.80
GAMMA <- 0.80

rows <- list()

add_d <- function(case, d, n1, n2, interpretation = "overlap") {
  wizard <- safeguard_ci_d(d, n1, n2, GAMMA, one_sided = TRUE)
  external <- suppressWarnings(
    safeguardpower::safeguard.d(d, n1, n2, ALPHA, TARGET_POWER, GAMMA)
  )

  ## The Wizard's solver accepts a positive effect magnitude; "greater"
  ## therefore gives the one-tailed requirement for either direction.
  wizard_matched_n <- power_two_means_n(
    abs(wizard$d_safeguard), ALPHA, TARGET_POWER,
    alternative = "greater"
  )$n_total
  wizard_two_sided_n <- power_two_means_n(
    abs(wizard$d_safeguard), ALPHA, TARGET_POWER,
    alternative = "two.sided"
  )$n_total

  rows[[length(rows) + 1L]] <<- data.frame(
    case = case,
    metric = "d",
    estimate = d,
    original_n1 = n1,
    original_n2 = n2,
    wizard_bound = wizard$d_safeguard,
    safeguardpower_bound = unname(external["Lower_d"]),
    wizard_n_matched_one_tailed = wizard_matched_n,
    safeguardpower_n_one_tailed = unname(external["N_required"]),
    wizard_n_two_tailed = wizard_two_sided_n,
    interpretation = interpretation,
    stringsAsFactors = FALSE
  )
}

add_r <- function(case, r, n, interpretation = "overlap") {
  wizard <- safeguard_ci_r(r, n, GAMMA, one_sided = TRUE)
  external <- suppressWarnings(
    safeguardpower::safeguard.r(r, n, ALPHA, TARGET_POWER, GAMMA)
  )

  wizard_matched_n <- power_correlation_n(
    abs(wizard$r_safeguard), ALPHA, TARGET_POWER,
    alternative = "greater"
  )$n_total
  wizard_two_sided_n <- power_correlation_n(
    abs(wizard$r_safeguard), ALPHA, TARGET_POWER,
    alternative = "two.sided"
  )$n_total

  rows[[length(rows) + 1L]] <<- data.frame(
    case = case,
    metric = "r",
    estimate = r,
    original_n1 = n,
    original_n2 = NA_real_,
    wizard_bound = wizard$r_safeguard,
    safeguardpower_bound = unname(external["Lower_r"]),
    wizard_n_matched_one_tailed = wizard_matched_n,
    safeguardpower_n_one_tailed = unname(external["N_required"]),
    wizard_n_two_tailed = wizard_two_sided_n,
    interpretation = interpretation,
    stringsAsFactors = FALSE
  )
}

## Overlap.  The d rows are examples documented by the external package;
## the r rows include one manuscript case, two values spanning the package's
## supported range, and one negative estimate (safeguard.r, unlike
## safeguard.d, takes the limit toward the null for either sign).
add_d("d_0.40_n40_n40", 0.40, 40, 40)
add_d("d_0.70_n25_n25", 0.70, 25, 25)
add_d("d_1.50_n10_n10", 1.50, 10, 10)
add_r("r_0.22_n944", 0.22, 944)
add_r("r_0.40_n100", 0.40, 100)
add_r("r_0.516_n55", 0.516, 55)
add_r("r_-0.40_n100_negative_sign", -0.40, 100)

## Direction diagnostic.  safeguardpower::safeguard.d() always takes the
## lower confidence limit.  For a negative d this moves away from zero, so
## it cannot validate the Wizard's sign-invariant, toward-null property.
add_d("negative_d_direction_diagnostic", -0.40, 50, 50,
      interpretation = "non-equivalent direction rule")

results <- do.call(rbind, rows)

## Stroop audit.  The manuscript's declared route treats the original total
## N=100 as two notional arms of 50.  This gives 2.81745 (reported as 2.82).
## The discrepant 2.89 is reproduced only by entering 100 in each arm, which
## doubles the original N for that independent-groups approximation.
stroop_d <- (110.3 - 63.3) / sqrt((18.8^2 + 10.8^2) / 2)
stroop_declared <- safeguard_ci_d(stroop_d, 50, 50, GAMMA)$d_safeguard
stroop_doubled <- safeguard_ci_d(stroop_d, 100, 100, GAMMA)$d_safeguard

stopifnot(round(stroop_declared, 2) == 2.82)
stopifnot(round(stroop_doubled, 2) == 2.89)

output <- "validation/safeguardpower_comparison_results.csv"
utils::write.csv(results, output, row.names = FALSE, na = "")

cat("A Priori Power Analysis Wizard -- safeguardpower comparison\n")
cat("App version:", APP_VERSION, "\n")
cat("safeguardpower version:", as.character(utils::packageVersion("safeguardpower")), "\n\n")
print(results, row.names = FALSE, digits = 7)
cat(sprintf("\nStroop d from reported means/SDs: %.12f\n", stroop_d))
cat(sprintf("Declared route (n1=n2=50): %.12f -> 2.82\n", stroop_declared))
cat(sprintf("Doubled-N diagnostic (n1=n2=100): %.12f -> 2.89\n", stroop_doubled))
cat("\nWrote", output, "\n")
