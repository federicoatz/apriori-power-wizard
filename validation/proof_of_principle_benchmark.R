## proof_of_principle_benchmark.R
## -----------------------------------------------------------------------
## Minimal scenario-based functional benchmark used in the manuscript.
## It evaluates software capabilities, not user performance.
##
## Requirements beyond the locked application environment:
##   WebPower 0.9.5 (the version recorded in the manuscript audit)
##
## Run from the repository root after restoring the project environment:
##   Rscript validation/proof_of_principle_benchmark.R
## -----------------------------------------------------------------------

if (!file.exists("app.R")) {
  stop("Run this script from the repository root.")
}

source("global.R")

if (!requireNamespace("WebPower", quietly = TRUE)) {
  stop("WebPower 0.9.5 is required for the external comparisons.")
}
if (utils::packageVersion("WebPower") != "0.9.5") {
  stop("This benchmark is versioned for WebPower 0.9.5; installed version is ",
       utils::packageVersion("WebPower"), ".")
}

# Confirm that the complete routing set still maps as recorded.
routes <- utils::read.csv("validation/scenario_benchmark.csv",
                          stringsAsFactors = FALSE, na.strings = "")
route_pass <- vapply(seq_len(nrow(routes)), function(i) {
  x <- routes[i, ]
  got <- recommend_family(x$dh_unit, x$dh_outcome,
                          x$dh_continuous, x$dh_binary)
  expected <- if (identical(x$expected_family, "unsupported")) {
    NA_character_
  } else {
    x$expected_family
  }
  if (is.na(expected)) is.na(got) else identical(got, expected)
}, logical(1))

if (!all(route_pass)) {
  stop("Routing benchmark failed for: ",
       paste(routes$scenario[!route_pass], collapse = ", "))
}

# Scenario 1: independent groups, standardized SESOI d = 0.35.
dictator_wizard <- power_two_means_n(
  d = 0.35, sig_level = 0.05, power = 0.80,
  alternative = "two.sided", allocation_ratio = 1
)
dictator_pwr <- pwr::pwr.t.test(
  d = 0.35, sig.level = 0.05, power = 0.80,
  type = "two.sample", alternative = "two.sided"
)
dictator_webpower <- WebPower::wp.t(
  n1 = NULL, n2 = NULL, d = 0.35, alpha = 0.05, power = 0.80,
  type = "two.sample", alternative = "two.sided"
)

# Scenario 2: two-arm clustered design, d = 0.40, m = 4, ICC = 0.10.
public_goods_wizard <- power_clustered_n(
  d = 0.40, icc = 0.10, cluster_size = 4,
  sig_level = 0.05, power = 0.80, alternative = "two.sided"
)
public_goods_webpower <- WebPower::wp.crt2arm(
  n = 4, f = 0.40, J = NULL, icc = 0.10,
  power = 0.80, alpha = 0.05, alternative = "two.sided"
)

# Scenario 3: four repeated measures in two groups, within x between
# interaction, f = 0.25, rho = 0.60, epsilon = 1.
learning_wizard <- power_rm_anova_n(
  m = 4, f_target = 0.25, rho = 0.60,
  effect = "interaction", n_groups = 2, eps = 1,
  sig_level = 0.05, power = 0.80
)

# WebPower's wp.rmanova() parameterization has lambda = f^2*N*epsilon and
# does not expose rho or the multiplier m/(1-rho). Entering the Wizard's
# f unchanged is therefore not an equivalent analysis. The deterministic
# conversion below gives the f on WebPower's scale for the same lambda.
learning_f_webpower <- 0.25 * sqrt(4 / (1 - 0.60))
learning_webpower_unconverted <- WebPower::wp.rmanova(
  n = NULL, ng = 2, nm = 4, f = 0.25, nscor = 1,
  alpha = 0.05, power = 0.80, type = 2
)
learning_webpower_equivalent <- WebPower::wp.rmanova(
  n = NULL, ng = 2, nm = 4, f = learning_f_webpower, nscor = 1,
  alpha = 0.05, power = 0.80, type = 2
)

results <- data.frame(
  scenario = c(
    "dictator", "public_goods", "learning_rounds_unconverted",
    "learning_rounds_equivalent"
  ),
  wizard_result = c(
    dictator_wizard$n_total,
    public_goods_wizard$n_clusters_total,
    learning_wizard$n_total,
    learning_wizard$n_total
  ),
  wizard_unit = c(
    "participants_total", "clusters_total",
    "participants_total", "participants_total"
  ),
  external_engine = c("pwr 1.3.0 / WebPower 0.9.5", "WebPower 0.9.5",
                      "WebPower 0.9.5", "WebPower 0.9.5"),
  external_continuous_result = c(
    dictator_webpower$n,
    public_goods_webpower$J,
    learning_webpower_unconverted$n,
    learning_webpower_equivalent$n
  ),
  comparison = c(
    "direct agreement after per-group rounding",
    "direct agreement after whole-cluster rounding",
    "not equivalent: effect-size parameterizations differ",
    "agreement after declared deterministic transformation and balanced-group rounding"
  ),
  stringsAsFactors = FALSE
)

cat("A Priori Power Analysis Wizard -- proof-of-principle benchmark\n")
cat("App version:", APP_VERSION, "\n")
cat("WebPower version:", as.character(utils::packageVersion("WebPower")), "\n")
cat("Routing scenarios:", sum(route_pass), "/", length(route_pass), "passed\n\n")
print(results, row.names = FALSE)

cat("\nReference details\n")
cat(sprintf("dictator: pwr fractional n/group = %.12f; Wizard total N = %d; achieved power = %.12f\n",
            dictator_pwr$n, dictator_wizard$n_total,
            dictator_wizard$power_achieved))
cat(sprintf("public_goods: WebPower fractional clusters = %.12f; Wizard clusters = %d; total N = %d; achieved power = %.12f\n",
            public_goods_webpower$J, public_goods_wizard$n_clusters_total,
            public_goods_wizard$n_total,
            public_goods_wizard$power_achieved))
cat(sprintf("learning_rounds: transformed WebPower f = %.12f; WebPower fractional N = %.12f; Wizard balanced total N = %d; achieved power = %.12f\n",
            learning_f_webpower, learning_webpower_equivalent$n,
            learning_wizard$n_total, learning_wizard$power_achieved))

