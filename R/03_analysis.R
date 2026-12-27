###############################################################################
# 03_analysis.R
#
#   Part 1  Prepare the data for the models
#   Part 2  Estimate the four linear probability models
#   Part 3  Check whether the models are appropriate
#   Part 4  Table 1: regression results
#   Part 5  Table 2: voting patterns and within-participant tests
#   Part 6  Tests by travel frequency
#
# The analysis is exploratory and was not preregistered.
#
# Input:  data/processed/echoes_votes.rds (from 01_data.R)
# Output: output/tables/ (the figures are made in 02_descriptives.R)
###############################################################################
# Run R/00_setup.R first (loads all packages), or run everything with masterfile.R.

df <- readRDS("data/processed/echoes_votes.rds")

# Thousands separator for the tables: 1234 -> "1,234"
format_n <- function(x) format(x, big.mark = ",", trim = TRUE)


###############################################################################
# Part 1: Prepare the data
###############################################################################

# ---- 1.1 Respondents with two zero amounts ----
# Nobody pays more in this group, so a vote against the tax proposal cannot be
# explained by its cost.
df_zero <- df %>%
  filter(zero_arm) %>%
  mutate(country_f   = factor(country_name),
         age_f       = factor(age),
         education_f = factor(education),
         female      = as.numeric(gender == 2),
         village     = as.numeric(rural == 2))

# ---- 1.2 First ballot: one row per respondent ----
# The first vote is not influenced by an earlier vote. "tax" is the randomised
# treatment: 1 = tax proposal shown first, 0 = fare proposal shown first.
df_first <- df_zero %>%
  mutate(no = first_no, tax = tax_first) %>%
  select(id, no, tax, country_f, age_f, education_f, female, village)

# ---- 1.3 Both ballots: two rows per respondent ----
df_tax_votes <- df_zero %>%
  transmute(id, no = tax_no, tax = 1, second = 1 - tax_first)     # tax vote is second if the fare came first

df_fare_votes <- df_zero %>%
  transmute(id, no = fare_no, tax = 0, second = tax_first)        # fare vote is second if the tax came first

df_both <- bind_rows(df_tax_votes, df_fare_votes)


###############################################################################
# Part 2: Estimate the models
###############################################################################
# Linear probability models: the coefficient of "tax" is the difference in the
# share of votes against the investment (0.01 = 1 percentage point).

# (1) First ballot, no controls. This is the simple difference between two groups.
model_1 <- lm(no ~ tax, data = df_first)

# (2) First ballot with country and demographic controls
model_2 <- lm(no ~ tax + country_f + age_f + education_f + female + village, data = df_first)

# (3) Both ballots
model_3 <- lm(no ~ tax + second, data = df_both)

# (4) Both ballots: does the difference depend on the position?
model_4 <- lm(no ~ tax * second, data = df_both)


###############################################################################
# Part 3: Check whether the models are appropriate
###############################################################################
# The outcome is 0 or 1. Some textbook OLS assumptions therefore cannot hold. For
# each one we look at the data and say how the analysis deals with it.

# ---- 3.1 Do the countries have enough observations? ----
check_country <- df_first %>%
  group_by(country_f) %>%
  summarise(n = n(), fare_first = sum(tax == 0), tax_first = sum(tax == 1), votes_against = sum(no), .groups = "drop") %>%
  arrange(n)
print(as.data.frame(check_country))

# Most countries have about 100 respondents. Malta (43) and Cyprus (48) have fewer,
# and Hungary has only one vote against. This is too little for a separate estimate
# in each country, so we do not report any. Countries only enter as controls.

# ---- 3.2 Did the randomisation work? ----
# Table A1 compares the characteristics one by one. Here we test them together:
# they should not predict which proposal came first.
model_order   <- lm(tax ~ country_f + age_f + education_f + female + village, data = df_first)
model_order_0 <- lm(tax ~ 1, data = df_first)
check_balance <- waldtest(model_order_0, model_order, vcov = vcovHC(model_order, type = "HC1"))
print(check_balance)

# The characteristics do not predict the order (p = .61), as expected under random
# assignment.

# ---- 3.3 Linearity: are the predicted probabilities between 0 and 1? ----
# All regressors are 0/1 variables, so no straight line is imposed on a continuous
# variable. Models 1 and 4 simply reproduce the group means. A linear model with
# many controls can still predict values below 0 or above 1.
range(fitted(model_1))
range(fitted(model_2))
share_outside <- mean(fitted(model_2) < 0 | fitted(model_2) > 1)
share_outside

# Model 1 stays within the range. Model 2 predicts slightly negative values for
# 3.7% of the respondents. We therefore compare it with a logit model in 3.9.

# ---- 3.4 Homoskedasticity ----
# With a 0/1 outcome the variance is p(1 - p). It changes with the predicted
# probability, so we expect heteroskedasticity. Breusch-Pagan test:
check_bp_1 <- bptest(model_1)
check_bp_2 <- bptest(model_2)
print(check_bp_1)
print(check_bp_2)

# Both tests reject constant variance (p < .001). Classical standard errors are not
# valid here. Models 1 and 2 use heteroskedasticity-robust standard errors (HC1).

# ---- 3.5 Independence: two votes by the same person ----
check_correlation <- cor(df_zero$fare_no, df_zero$tax_no)
check_correlation

# The two votes are clearly correlated (r = .56). In models 3 and 4 the rows are not
# independent, so we cluster the standard errors by respondent.

# ---- 3.6 Normality of the residuals ----
check_shapiro <- shapiro.test(residuals(model_1))
print(check_shapiro)
skewness <- mean(residuals(model_1)^3) / mean(residuals(model_1)^2)^1.5
skewness

# The residuals are not normal, and they cannot be with a 0/1 outcome. The estimates
# themselves do not need normality. The tests rely on the central limit theorem,
# which is reasonable with 1,564 and 1,475 respondents and 139 and 187 votes against.
# We also check the p-value without any distributional assumption. We shuffle the
# order of the proposals 10,000 times and count how often the difference is as
# large as the one we observe.
set.seed(2026)
observed_difference <- mean(df_first$no[df_first$tax == 1]) - mean(df_first$no[df_first$tax == 0])
shuffled_difference <- replicate(10000, {
  tax_shuffled <- sample(df_first$tax)
  mean(df_first$no[tax_shuffled == 1]) - mean(df_first$no[tax_shuffled == 0])
})
p_permutation <- (1 + sum(abs(shuffled_difference) >= abs(observed_difference))) / (10000 + 1)
p_permutation

# The permutation test leads to the same conclusion as model 1 (both p < .001).

# ---- 3.7 Multicollinearity ----
# Variance inflation factor of "tax": how much of the treatment do the controls explain?
vif_tax <- 1 / (1 - summary(model_order)$r.squared)
vif_tax

# The value is close to 1 (1.01): the controls are almost unrelated to the treatment
# and do not inflate its standard error.

# ---- 3.8 Does one country drive the result? ----
# Estimate model 2 again 31 times and leave out one country each time
countries <- levels(df_first$country_f)
check_leave_one_out <- data.frame(country = countries, estimate = NA, p_value = NA)
for (i in seq_along(countries)) {
  df_without  <- df_first %>% filter(country_f != countries[i]) %>% droplevels()
  model_loo   <- lm(no ~ tax + country_f + age_f + education_f + female + village, data = df_without)
  se_loo      <- sqrt(vcovHC(model_loo, type = "HC1")["tax", "tax"])
  check_leave_one_out$estimate[i] <- coef(model_loo)[["tax"]]
  check_leave_one_out$p_value[i]  <- 2 * pnorm(-abs(coef(model_loo)[["tax"]] / se_loo))
}
print(check_leave_one_out %>% arrange(estimate), digits = 3)

# The estimate stays between 2.9 and 4.0 percentage points, and p is at most .011
# (without Poland). No single country drives the result.

# ---- 3.9 Would a logit model give a different answer? ----
model_logit <- glm(no ~ tax + country_f + age_f + education_f + female + village, data = df_first, family = binomial)

# Average marginal effect: everybody sees the tax first minus everybody sees the fare first
probability_tax  <- predict(model_logit, newdata = mutate(df_first, tax = 1), type = "response")
probability_fare <- predict(model_logit, newdata = mutate(df_first, tax = 0), type = "response")
logit_effect     <- mean(probability_tax - probability_fare)
logit_p          <- summary(model_logit)$coefficients["tax", "Pr(>|z|)"]
c(linear = coef(model_2)[["tax"]], logit = logit_effect, logit_p = logit_p)

# Almost the same: 3.5 percentage points in the linear model and 3.4 in the logit
# model (p = .002).


###############################################################################
# Part 4: Table 1, regression results
###############################################################################

# ---- 4.1 Standard errors ----
# Models 1 and 2: one row per respondent -> heteroskedasticity-robust (HC1)
vcov_1 <- vcovHC(model_1, type = "HC1")
vcov_2 <- vcovHC(model_2, type = "HC1")
# Models 3 and 4: two rows per respondent -> clustered by respondent
vcov_3 <- vcovCL(model_3, cluster = df_both$id, type = "HC1")
vcov_4 <- vcovCL(model_4, cluster = df_both$id, type = "HC1")

# ---- 4.2 Collect the estimates ----
# Returns estimate, standard error, 95% confidence interval and two-sided p-value
get_estimates <- function(model, vcov) {
  estimate <- coef(model)
  se       <- sqrt(diag(vcov))
  data.frame(term     = names(estimate),
             estimate = unname(estimate),
             se       = unname(se),
             lower    = unname(estimate - qnorm(0.975) * se),
             upper    = unname(estimate + qnorm(0.975) * se),
             p_value  = unname(2 * pnorm(-abs(estimate / se))))
}

results_1 <- get_estimates(model_1, vcov_1)
results_2 <- get_estimates(model_2, vcov_2)
results_3 <- get_estimates(model_3, vcov_3)
results_4 <- get_estimates(model_4, vcov_4)

table_1 <- bind_rows(`1` = results_1, `2` = results_2, `3` = results_3, `4` = results_4, .id = "model") %>%
  filter(term %in% c("tax", "second", "tax:second", "(Intercept)"))   # controls are not shown

# ---- 4.3 Rename and format ----
table_1 <- table_1 %>%
  mutate(stars     = case_when(p_value < .001 ~ "$^{***}$", p_value < .01 ~ "$^{**}$", p_value < .05 ~ "$^{*}$", TRUE ~ ""),
         estimate_text = paste0(sub("-", "$-$", sprintf("%.3f", estimate)), stars),
         se_text       = sprintf("(%.3f)", se),
         label = recode(term,
                        "tax"         = "Tax proposal",
                        "second"      = "Second ballot",
                        "tax:second"  = "Tax proposal $\\times$ second ballot",
                        "(Intercept)" = "Constant"))

# One line with the four estimates and one line with the four standard errors
make_rows <- function(row_label) {
  estimates <- c("", "", "", "")
  ses       <- c("", "", "", "")
  selected  <- table_1 %>% filter(label == row_label)
  estimates[as.numeric(selected$model)] <- selected$estimate_text
  ses[as.numeric(selected$model)]       <- selected$se_text
  c(paste0(row_label, " & ", paste(estimates, collapse = " & "), "\\\\"),
    paste0("& ", paste(ses, collapse = " & "), "\\\\"))
}

observations <- c(nobs(model_1), nobs(model_2), nobs(model_3), nobs(model_4))
r_squared    <- c(summary(model_1)$r.squared, summary(model_2)$r.squared, summary(model_3)$r.squared, summary(model_4)$r.squared)
respondents  <- c(rep(n_distinct(df_first$id), 2), rep(n_distinct(df_both$id), 2))

# ---- 4.4 Write the LaTeX table ----
writeLines(c(
  "\\begin{tabular*}{\\linewidth}{@{\\extracolsep{\\fill}}lcccc@{}}",
  "\\toprule",
  "& \\multicolumn{2}{c}{First ballot} & \\multicolumn{2}{c}{Both ballots}\\\\",
  "\\cmidrule(lr){2-3}\\cmidrule(l){4-5}",
  "& (1) & (2) & (3) & (4)\\\\",
  "\\midrule",
  make_rows("Tax proposal"),
  make_rows("Second ballot"),
  make_rows("Tax proposal $\\times$ second ballot"),
  make_rows("Constant"),
  "\\midrule",
  "Country indicators & No & Yes & No & No\\\\",
  "Demographic controls & No & Yes & No & No\\\\",
  paste0("Observations & ", paste(format_n(observations), collapse = " & "), "\\\\"),
  paste0("Respondents & ", paste(format_n(respondents), collapse = " & "), "\\\\"),
  paste0("$R^2$ & ", paste(sprintf("%.3f", r_squared), collapse = " & "), "\\\\"),
  "\\bottomrule",
  "\\end{tabular*}"), "output/tables/table1_ols.tex")


###############################################################################
# Part 5: Table 2, voting patterns of the same respondents
###############################################################################

# ---- 5.1 Select the variables ----
df_table_2 <- df_zero %>%
  transmute(id,
            first_proposal = ifelse(tax_first == 1, "Tax", "Fare"),
            pattern = case_when(fare_no == 0 & tax_no == 0 ~ "accept_both",
                                fare_no == 0 & tax_no == 1 ~ "reject_tax_only",
                                fare_no == 1 & tax_no == 0 ~ "reject_fare_only",
                                fare_no == 1 & tax_no == 1 ~ "reject_both"))

# ---- 5.2 Count the patterns ----
table_2 <- df_table_2 %>%
  count(first_proposal, pattern) %>%
  pivot_wider(names_from = pattern, values_from = n) %>%
  select(first_proposal, accept_both, reject_tax_only, reject_fare_only, reject_both) %>%
  mutate(total = accept_both + reject_tax_only + reject_fare_only + reject_both)

table_2_total <- table_2 %>%
  summarise(first_proposal = "Total", across(-first_proposal, sum))

# ---- 5.3 Write the LaTeX table ----
rows_2 <- bind_rows(table_2, table_2_total) %>%
  mutate(row = paste0(first_proposal, " & ", format_n(accept_both), " & ", format_n(reject_tax_only), " & ",
                      format_n(reject_fare_only), " & ", format_n(reject_both), " & ", format_n(total), "\\\\"))

shares <- 100 * unlist(table_2_total[, -1]) / table_2_total$total
row_shares <- paste0("Share (\\%) & ", paste(sprintf("%.1f", shares), collapse = " & "), "\\\\")

writeLines(c(
  "\\begin{tabular*}{\\linewidth}{@{\\extracolsep{\\fill}}lrrrrr@{}}",
  "\\toprule",
  "First proposal & Accept both & Reject tax only & Reject fare only & Reject both & Total\\\\",
  "\\midrule",
  rows_2$row[1:2],
  "\\midrule",
  rows_2$row[3],
  row_shares,
  "\\bottomrule",
  "\\end{tabular*}"), "output/tables/table2_patterns.tex")

# ---- 5.4 McNemar's test: rejecting only the tax vs only the fare ----
# The same person votes twice, so we need a test for paired data. It only uses
# respondents who voted differently on the two proposals. The chi-squared version
# needs about 25 of them; we have 290.

votes_paired <- table(fare_no = df_zero$fare_no, tax_no = df_zero$tax_no)
print(votes_paired)
test_mcnemar <- mcnemar.test(votes_paired, correct = TRUE)
print(test_mcnemar)

# ---- 5.5 Exact tests by order ----
# These groups are smaller, so we use the exact binomial version
fare_first <- table_2 %>% filter(first_proposal == "Fare")
tax_first  <- table_2 %>% filter(first_proposal == "Tax")
test_fare_first <- binom.test(fare_first$reject_tax_only, fare_first$reject_tax_only + fare_first$reject_fare_only)
test_tax_first  <- binom.test(tax_first$reject_tax_only,  tax_first$reject_tax_only  + tax_first$reject_fare_only)
print(test_fare_first)
print(test_tax_first)

# ---- 5.6 Shares quoted in the text ----
ratio_tax_fare        <- table_2_total$reject_tax_only / table_2_total$reject_fare_only
share_tax_rejecters   <- 100 * table_2_total$reject_tax_only  / (table_2_total$reject_tax_only  + table_2_total$reject_both)
share_fare_rejecters  <- 100 * table_2_total$reject_fare_only / (table_2_total$reject_fare_only + table_2_total$reject_both)


###############################################################################
# Part 6: Tests by travel frequency
###############################################################################

# ---- 6.1 Same respondents as in Figure 3, two rows per respondent ----
# Local public transport, and fare and tax amount with the same rank
df_same_rank <- df %>%
  filter(!is.na(use), fare_rank == tax_rank) %>%
  mutate(rank = fare_rank)

df_travel_tax <- df_same_rank %>%
  transmute(id, use, rank, no = tax_no, tax = 1, second = 1 - tax_first)
df_travel_fare <- df_same_rank %>%
  transmute(id, use, rank, no = fare_no, tax = 0, second = tax_first)

df_travel <- bind_rows(df_travel_tax, df_travel_fare) %>%
  mutate(occasional = as.numeric(use == "1-4 trips"),    # reference group: rare users
         frequent   = as.numeric(use == "5+ trips"))

# All models below have two rows per respondent: standard errors clustered by respondent

# ---- 6.2 Frequent users at zero ----
df_frequent_zero    <- df_travel %>% filter(use == "5+ trips", rank == 0)
model_frequent_zero <- lm(no ~ tax + second, data = df_frequent_zero)
vcov_frequent_zero  <- vcovCL(model_frequent_zero, cluster = df_frequent_zero$id, type = "HC1")
results_frequent_zero <- get_estimates(model_frequent_zero, vcov_frequent_zero) %>% filter(term == "tax")
print(results_frequent_zero, digits = 3)

# ---- 6.3 Frequent users at positive amounts, all levels together ----
df_frequent_positive    <- df_travel %>% filter(use == "5+ trips", rank > 0)
model_frequent_positive <- lm(no ~ tax + second + factor(rank), data = df_frequent_positive)
vcov_frequent_positive  <- vcovCL(model_frequent_positive, cluster = df_frequent_positive$id, type = "HC1")
results_frequent_positive <- get_estimates(model_frequent_positive, vcov_frequent_positive) %>% filter(term == "tax")
print(results_frequent_positive, digits = 3)

# ---- 6.4 Frequent vs rare users: zero compared with the lowest positive amount ----
# First the difference between frequent and rare users at each of the two levels
df_level_0 <- df_travel %>% filter(rank == 0)
df_level_1 <- df_travel %>% filter(rank == 1)
model_level_0 <- lm(no ~ tax * frequent + tax * occasional + second, data = df_level_0)
model_level_1 <- lm(no ~ tax * frequent + tax * occasional + second, data = df_level_1)
gap_level_0 <- coef(model_level_0)[["tax:frequent"]]
gap_level_1 <- coef(model_level_1)[["tax:frequent"]]

# Then one model with both levels. The triple interaction is the change between them.
df_two_levels    <- df_travel %>% filter(rank <= 1) %>% mutate(positive = rank)
model_two_levels <- lm(no ~ (tax * frequent + tax * occasional + second) * positive, data = df_two_levels)
vcov_two_levels  <- vcovCL(model_two_levels, cluster = df_two_levels$id, type = "HC1")
results_two_levels <- get_estimates(model_two_levels, vcov_two_levels) %>% filter(term == "tax:frequent:positive")
print(results_two_levels, digits = 3)

message("03_analysis.R done.")
