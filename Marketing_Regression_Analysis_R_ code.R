
# ============================================================
# INDIVIDUAL MARKETING ANALYTICS PROJECT
# SECTION 3: DATA PREPARATION AND EXPLORATORY ANALYSIS
# Dataset: News Popularity in Multiple Social Media Platforms
# ============================================================


# ============================================================
# STEP 1: INSTALL AND LOAD PACKAGES
# ============================================================

# Run this installation line only if packages are missing.
packages <- c(
  "tidyverse",
  "lubridate",
  "broom",
  "car",
  "lmtest",
  "sandwich", "modelsummary", "moments"
)

missing_packages <- packages[
  !sapply(packages, requireNamespace, quietly = TRUE)
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

library(tidyverse)
library(lubridate)
library(broom)
library(car)
library(lmtest)
library(sandwich)


# ============================================================
# STEP 2: IMPORT THE ORIGINAL DATASET
# ============================================================

news_raw <- read_csv(
  "C:/Users/nnwoy/Downloads/news+popularity+in+multiple+social+media+platforms/Data/News_Final.csv",
  show_col_types = FALSE
)
# Examine the original dataset
dim(news_raw)
names(news_raw)
str(news_raw)
head(news_raw, 3)

# Starting sample size
n_start <- nrow(news_raw)

cat("\nSTARTING SAMPLE SIZE:", n_start, "\n")


# ============================================================
# STEP 3: CORRECT VARIABLE TYPES
# ============================================================


news <- news_raw %>%
  mutate(
    Topic = as.factor(Topic),
    Source = as.factor(Source),
    
    PublishDate = as.POSIXct(
      PublishDate,
      format = "%Y-%m-%d %H:%M",
      tz = "UTC"
    )
  )

# Check missing dates
sum(is.na(news$PublishDate))

# Check actual date range
range(news$PublishDate, na.rm = TRUE)

# Examine earliest 20 dates
news %>%
  arrange(PublishDate) %>%
  select(PublishDate, IDLink) %>%
  head(20)

# Confirm variable types
str(news)

# Topic categories
levels(news$Topic)

# Number of publishing sources
nlevels(news$Source)

# Check date conversion
cat("\nMISSING DATES AFTER CONVERSION:\n")
print(sum(is.na(news$PublishDate)))

cat("\nDATE RANGE:\n")
print(range(news$PublishDate, na.rm = TRUE))


# ============================================================
# STEP 4: CHECK MISSING VALUES
# ============================================================

missing_before <- tibble(
  Variable = names(news),
  Missing_Count = colSums(is.na(news)),
  Missing_Percentage = round(
    100 * colMeans(is.na(news)), 2
  )
)

cat("\nTABLE 1: MISSING VALUES BEFORE CLEANING\n")
print(missing_before, n = Inf)


# ============================================================
# STEP 5: CHECK INVALID FACEBOOK VALUES
# ============================================================

# Count unavailable Facebook popularity scores
invalid_fb <- sum(
  news$Facebook == -1,
  na.rm = TRUE
)

invalid_fb_pct <- round(
  100 * invalid_fb / nrow(news), 2
)

cat("\nINVALID FACEBOOK VALUES:\n")
cat("Count:", invalid_fb, "\n")
cat("Percentage:", invalid_fb_pct, "%\n")

# Recode -1 as missing
news <- news %>%
  mutate(
    Facebook = na_if(Facebook, -1)
  )

# Check for any other negative values
cat("\nOTHER NEGATIVE FACEBOOK VALUES:\n")
print(sum(news$Facebook < 0, na.rm = TRUE))

# Examine headline sentiment
cat("\nHEADLINE SENTIMENT SUMMARY:\n")
print(summary(news$SentimentHeadline))

# Check values outside expected sentiment range
invalid_sentiment <- sum(
  news$SentimentHeadline < -1 |
    news$SentimentHeadline > 1,
  na.rm = TRUE
)

cat("\nINVALID SENTIMENT VALUES:\n")
print(invalid_sentiment)


# ============================================================
# STEP 6: IDENTIFY AND REMOVE EXACT DUPLICATES
# ============================================================

duplicate_rows <- sum(duplicated(news))

duplicate_ids <- sum(
  duplicated(news$IDLink)
)

cat("\nDUPLICATE CHECK:\n")
cat("Exact duplicate rows:", duplicate_rows, "\n")
cat("Repeated IDLink values:", duplicate_ids, "\n")

# Remove only exact duplicate rows
news <- news %>%
  distinct()

cat("\nROWS AFTER REMOVING EXACT DUPLICATES:\n")
print(nrow(news))

# Recheck duplicate IDs
cat("\nREMAINING DUPLICATE IDS:\n")
print(sum(duplicated(news$IDLink)))


# ============================================================
# STEP 7: EXAMINE FACEBOOK OUTLIERS
# ============================================================

cat("\nFACEBOOK DESCRIPTIVE STATISTICS:\n")
print(summary(news$Facebook))

cat("\nFACEBOOK QUANTILES:\n")
print(
  quantile(
    news$Facebook,
    probs = c(.25, .50, .75, .95, .99, .999),
    na.rm = TRUE
  )
)

# Calculate IQR
fb_q <- quantile(
  news$Facebook,
  c(.25, .75),
  na.rm = TRUE
)

fb_iqr <- IQR(
  news$Facebook,
  na.rm = TRUE
)

upper_fence <- fb_q[2] + 1.5 * fb_iqr

high_outliers <- sum(
  news$Facebook > upper_fence,
  na.rm = TRUE
)

cat("\nFACEBOOK OUTLIER RESULTS:\n")
cat("Upper IQR fence:", upper_fence, "\n")
cat("High outliers:", high_outliers, "\n")

# Do not delete genuine extreme observations


# ============================================================
# STEP 8: LOG TRANSFORM FACEBOOK POPULARITY
# ============================================================

news <- news %>%
  mutate(
    log_Facebook = if_else(
      Facebook >= 0,
      log1p(Facebook),
      NA_real_
    )
  )

cat("\nLOG FACEBOOK SUMMARY:\n")
print(summary(news$log_Facebook))

# Figure 1: Raw vs log popularity
par(mfrow = c(1, 2))

hist(
  news$Facebook,
  breaks = 60,
  main = "Raw Facebook Popularity",
  xlab = "Facebook popularity",
  col = "lightblue"
)

hist(
  news$log_Facebook,
  breaks = 60,
  main = "Log Facebook Popularity",
  xlab = "log(Facebook + 1)",
  col = "lightgreen"
)

par(mfrow = c(1, 1))


# ============================================================
# STEP 9: RECODE TOPIC
# ============================================================

news <- news %>%
  mutate(
    Topic = factor(
      Topic,
      levels = c(
        "economy",
        "microsoft",
        "obama",
        "palestine"
      )
    )
  )

cat("\nTOPIC REFERENCE CATEGORY:\n")
print(levels(news$Topic))

# Economy is the reference category


# ============================================================
# STEP 10: RECODE PUBLISHING SOURCE
# ============================================================

# Preserve missing publishers as Unknown
news <- news %>%
  mutate(
    Source_clean = as.character(Source),
    Source_clean = if_else(
      is.na(Source_clean) |
        trimws(Source_clean) == "",
      "Unknown",
      Source_clean
    )
  )

# Count publishing sources
source_counts <- news %>%
  count(Source_clean, sort = TRUE)

cat("\nTOP 20 PUBLISHING SOURCES:\n")
print(head(source_counts, 20))

# Retain the 20 most frequent known publishers
top_sources <- source_counts %>%
  filter(Source_clean != "Unknown") %>%
  slice_head(n = 20) %>%
  pull(Source_clean)

# Group remaining publishers into Other
news <- news %>%
  mutate(
    Source_grp = case_when(
      Source_clean == "Unknown" ~ "Unknown",
      Source_clean %in% top_sources ~ Source_clean,
      TRUE ~ "Other"
    ),
    Source_grp = factor(Source_grp)
  )

# Set Bloomberg as reference
if ("Bloomberg" %in% levels(news$Source_grp)) {
  news$Source_grp <- relevel(
    news$Source_grp,
    ref = "Bloomberg"
  )
}

cat("\nSOURCE GROUP CATEGORIES:\n")
print(levels(news$Source_grp))

cat("\nSOURCE GROUP DISTRIBUTION:\n")
print(
  news %>%
    count(Source_grp, sort = TRUE) %>%
    mutate(
      Percentage = round(100 * n / sum(n), 2)
    ),
  n = Inf
)


# ============================================================
# STEP 11: BUILD FINAL ANALYSIS DATASET
# ============================================================

# Variables needed for the regression
model_vars <- c(
  "log_Facebook",
  "SentimentHeadline",
  "Topic",
  "Source_grp"
)

# Flag complete observations
news <- news %>%
  mutate(
    complete_case = if_all(
      all_of(model_vars),
      ~ !is.na(.x)
    )
  )

# Remove invalid sentiment observations too
news <- news %>%
  mutate(
    complete_case = complete_case &
      SentimentHeadline >= -1 &
      SentimentHeadline <= 1
  )

# Final analysis dataset
analysis_data <- news %>%
  filter(complete_case) %>%
  droplevels()

# Sample flow
sample_flow <- tibble(
  Step = c(
    "Original observations",
    "After removing exact duplicates",
    "Valid Facebook observations",
    "Final regression observations"
  ),
  N = c(
    n_start,
    nrow(news),
    sum(!is.na(news$Facebook)),
    nrow(analysis_data)
  )
) %>%
  mutate(
    Percentage_of_Original = round(
      100 * N / n_start, 2
    )
  )

cat("\nTABLE 2: SAMPLE FLOW\n")
print(sample_flow, n = Inf)

cat("\nFINAL ANALYSIS SAMPLE SIZE:\n")
print(nrow(analysis_data))


# ============================================================
# STEP 12: CHECK EXCLUSION PATTERNS
# ============================================================

# Percentage excluded by topic
topic_exclusion <- news %>%
  group_by(Topic) %>%
  summarise(
    N = n(),
    Excluded_Percentage = round(
      100 * mean(!complete_case), 2
    ),
    .groups = "drop"
  )

cat("\nTABLE 3: EXCLUSION BY TOPIC\n")
print(topic_exclusion, n = Inf)

# Percentage excluded by source group
source_exclusion <- news %>%
  group_by(Source_grp) %>%
  summarise(
    N = n(),
    Excluded_Percentage = round(
      100 * mean(!complete_case), 2
    ),
    .groups = "drop"
  ) %>%
  arrange(desc(Excluded_Percentage))

cat("\nTABLE 4: EXCLUSION BY SOURCE\n")
print(source_exclusion, n = Inf)


# ============================================================
# STEP 13: DESCRIPTIVE STATISTICS
# ============================================================

cat("\nFACEBOOK SUMMARY:\n")
print(summary(analysis_data$Facebook))

cat("\nLOG FACEBOOK SUMMARY:\n")
print(summary(analysis_data$log_Facebook))

cat("\nHEADLINE SENTIMENT SUMMARY:\n")
print(summary(analysis_data$SentimentHeadline))

# Topic distribution
topic_distribution <- analysis_data %>%
  count(Topic) %>%
  mutate(
    Percentage = round(
      100 * n / sum(n), 2
    )
  )

cat("\nTABLE 5: TOPIC DISTRIBUTION\n")
print(topic_distribution, n = Inf)

# Source distribution
source_distribution <- analysis_data %>%
  count(Source_grp, sort = TRUE) %>%
  mutate(
    Percentage = round(
      100 * n / sum(n), 2
    )
  )

cat("\nTABLE 6: SOURCE DISTRIBUTION\n")
print(source_distribution, n = Inf)


# ============================================================
# STEP 14: EXPLORATORY DATA VISUALIZATIONS
# ============================================================

# Figure 2: Headline sentiment
hist(
  analysis_data$SentimentHeadline,
  breaks = 50,
  main = "Distribution of Headline Sentiment",
  xlab = "Headline sentiment score",
  col = "lightblue"
)

# Figure 3: Facebook popularity by topic
boxplot(
  log_Facebook ~ Topic,
  data = analysis_data,
  main = "Facebook Popularity by News Topic",
  xlab = "News Topic",
  ylab = "log(Facebook + 1)",
  col = "lightgreen",
  las = 2
)

# Figure 4: Raw Facebook popularity
boxplot(
  analysis_data$Facebook,
  main = "Raw Facebook Popularity",
  ylab = "Facebook popularity",
  col = "lightblue"
)


# ============================================================
# STEP 15: SAVE CLEAN DATASET AND RESULTS
# ============================================================

# Save final dataset
saveRDS(
  analysis_data,
  "analysis_data.rds"
)

# Export as CSV
write_csv(
  analysis_data,
  "analysis_data_clean.csv"
)

# Save summary tables
write_csv(missing_before, "missing_values.csv")
write_csv(sample_flow, "sample_flow.csv")
write_csv(topic_distribution, "topic_distribution.csv")
write_csv(source_distribution, "source_distribution.csv")
write_csv(topic_exclusion, "topic_exclusion.csv")
write_csv(source_exclusion, "source_exclusion.csv")

cat("\n========================================\n")
cat("DATA PREPARATION COMPLETED SUCCESSFULLY\n")
cat("Final observations:", nrow(analysis_data), "\n")
cat("========================================\n")

# ==================================================
# SECTION 5: MULTIPLE LINEAR REGRESSION ANALYSIS
# ==================================================

library(tidyverse)
library(broom)
library(lmtest)
library(sandwich)
library(modelsummary)

# Load your cleaned dataset
analysis_data <- readRDS("analysis_data.rds")

# Confirm sample size
nrow(analysis_data)

# Confirm reference categories
levels(analysis_data$Topic)
levels(analysis_data$Source_grp)

# MODEL 1: Headline sentiment only
model1 <- lm(
  log_Facebook ~ SentimentHeadline,
  data = analysis_data
)

# MODEL 2: Add news topic
model2 <- lm(
  log_Facebook ~ SentimentHeadline + Topic,
  data = analysis_data
)

# MODEL 3: Add publishing source
model3 <- lm(
  log_Facebook ~ SentimentHeadline +
    Topic + Source_grp,
  data = analysis_data
)

# Display individual model results
summary(model1)
summary(model2)
summary(model3)

# Compare model fit
model_comparison <- bind_rows(
  glance(model1) %>% mutate(Model = "Model 1"),
  glance(model2) %>% mutate(Model = "Model 2"),
  glance(model3) %>% mutate(Model = "Model 3")
) %>%
  transmute(
    Model,
    N = nobs(model1),
    R_squared = round(r.squared, 4),
    Adjusted_R2 = round(adj.r.squared, 4),
    F_statistic = round(statistic, 3),
    DF_model = df,
    DF_residual = df.residual,
    P_value = format.pval(p.value, digits = 3)
  )

print(model_comparison, n = Inf)

# Test whether additional predictors improve fit
anova(model1, model2, model3)

# ==================================================
# REGRESSION TABLE: COEFFICIENTS AND STANDARD ERRORS
# ==================================================

# Install once if needed:
# install.packages("modelsummary")

library(modelsummary)

modelsummary(
  list(
    "Model 1" = model1,
    "Model 2" = model2,
    "Model 3" = model3
  ),
  estimate = "{estimate}{stars}",
  statistic = "({std.error})",
  fmt = 4,
  stars = c(
    "*" = 0.05,
    "**" = 0.01,
    "***" = 0.001
  ),
  gof_map = c(
    "nobs",
    "r.squared",
    "adj.r.squared"
  ),
  output = "markdown"
)

# ==================================================
# ROBUST STANDARD ERRORS AND CONFIDENCE INTERVALS
# ==================================================

# HC3 heteroskedasticity-robust covariance matrix
robust_vcov <- vcovHC(model3, type = "HC3")

# Robust coefficient tests
robust_results <- coeftest(
  model3,
  vcov. = robust_vcov
)

print(robust_results)

# Robust 95% confidence intervals
robust_ci <- coefci(
  model3,
  vcov. = robust_vcov,
  level = 0.95
)

print(robust_ci)

# Clean robust results table
robust_table <- tibble(
  Predictor = rownames(robust_results),
  Coefficient = robust_results[, 1],
  Robust_SE = robust_results[, 2],
  T_value = robust_results[, 3],
  P_value = robust_results[, 4],
  CI_lower = robust_ci[, 1],
  CI_upper = robust_ci[, 2]
)

print(robust_table, n = Inf)

# Export tables
write_csv(model_comparison,
          "model_comparison.csv")

write_csv(robust_table,
          "regression_robust_results.csv")

# Calculate coefficient-based percentage differences
effects <- tidy(model3) %>%
  mutate(
    Percent_difference = round(
      100 * (exp(estimate) - 1), 2
    )
  )

print(effects, n = Inf)

# Calculate headline sentiment effect
# for a 0.1-unit increase
sentiment_beta <- coef(model3)["SentimentHeadline"]

effect_01 <- 100 * (
  exp(sentiment_beta * 0.1) - 1
)

cat(
  "Percentage difference for 0.1-unit",
  "increase in headline sentiment:",
  round(effect_01, 2), "%\n"
)

# Joint significance of Topic and Source
drop1(model3, test = "F")

# ==================================================
# SECTION 7: REGRESSION DIAGNOSTICS
# ==================================================

library(car)
library(lmtest)
library(sandwich)
library(broom)
library(dplyr)
library(moments)

# 1. LINEARITY
# Residuals versus fitted values
plot(model3, which = 1)

# 2. NORMALITY OF RESIDUALS
# Q-Q plot
plot(model3, which = 2)

# Calculate skewness and kurtosis
# Install once if necessary:
# install.packages("moments")
library(moments)

resid_values <- residuals(model3)

cat("Residual skewness:\n")
print(skewness(resid_values))

cat("Residual kurtosis:\n")
print(kurtosis(resid_values))

# 3. HOMOSCEDASTICITY
# Scale-Location plot
plot(model3, which = 3)

# Breusch-Pagan test
bp_result <- bptest(model3)
print(bp_result)

# Compare ordinary and robust SEs
cat("Ordinary standard errors:\n")
print(coeftest(model3))

cat("HC3 robust standard errors:\n")
print(coeftest(
  model3,
  vcov. = vcovHC(model3, type = "HC3")
))

# 4. INFLUENTIAL OBSERVATIONS
# Cook's distance
plot(model3, which = 4)

cooks <- cooks.distance(model3)

threshold <- 4 / nobs(model3)

cat("Cook's distance threshold:\n")
print(threshold)

cat("Number exceeding threshold:\n")
print(sum(cooks > threshold, na.rm = TRUE))

cat("Maximum Cook's distance:\n")
print(max(cooks, na.rm = TRUE))

# Leverage
leverage <- hatvalues(model3)

cat("Maximum leverage:\n")
print(max(leverage))

# 5. MULTICOLLINEARITY
vif_results <- car::vif(model3)

print(vif_results)

# For categorical predictors, inspect adjusted GVIF
if (is.matrix(vif_results)) {
  adjusted_gvif <- vif_results[, "GVIF^(1/(2*Df))"]
  print(adjusted_gvif)
}

# Check Topic and Source relationship
topic_source_table <- table(
  analysis_data$Topic,
  analysis_data$Source_grp
)

print(topic_source_table)

# 6. DEPENDENCE BETWEEN OBSERVATIONS
# News posts may be clustered by publisher and date.
# Durbin-Watson is meaningful only after defining
# a justified time ordering; it is not run here
# on arbitrary dataset row order.

# 7. MODEL FIT COMPARISON
cat("Model 1 adjusted R-squared:\n")
print(summary(model1)$adj.r.squared)

cat("Model 2 adjusted R-squared:\n")
print(summary(model2)$adj.r.squared)

cat("Model 3 adjusted R-squared:\n")
print(summary(model3)$adj.r.squared)

cat("DIAGNOSTICS COMPLETED\n")






# ============================================================
# RUBRIC SUPPLEMENT: VERIFY DATES AND DEPENDENCE / INFLUENCE
# Run after the existing model objects have been created.
# Do not report numerical findings until this code is executed.
# ============================================================
cat("\nEARLIEST DATES (CHECK ORIGINAL STRINGS):\n")
print(news_raw %>% select(PublishDate, IDLink) %>% arrange(PublishDate) %>% head(20))
cat("\nPARSED DATE RANGE AND MISSING DATES:\n")
print(range(news$PublishDate, na.rm=TRUE))
print(sum(is.na(news$PublishDate)))

# Ensure model3 is an lm fitted on analysis_data before running.
if (exists("model3") && inherits(model3, "lm")) {
  cat("\nHC3 INFERENCE:\n")
  print(lmtest::coeftest(model3, vcov.=sandwich::vcovHC(model3, type="HC3")))
  # Source_grp includes an enormous Other group; this is only a sensitivity check.
  # A small number of publisher groups limits cluster-robust reliability.
  cat("\nCLUSTERED BY SOURCE GROUP (SENSITIVITY ONLY):\n")
  print(lmtest::coeftest(model3, vcov.=sandwich::vcovCL(model3, cluster=analysis_data$Source_grp, type="HC1")))
  cat("\nCOOKS DISTANCE SCREEN:\n")
  cd <- cooks.distance(model3)
  print(c(n_above_4_over_n=sum(cd > 4/length(cd)), max_cooks=max(cd)))
  cat("\nREFIT WITHOUT FLAGGED CASES (SENSITIVITY ONLY):\n")
  refit <- update(model3, data=analysis_data[cd <= 4/length(cd), , drop=FALSE])
  print(coef(refit)[intersect(c("SentimentHeadline","Topicmicrosoft","Topicobama","Topicpalestine"), names(coef(refit)))])
}

# ============================================================
# COMPLETED SENSITIVITY ANALYSES (LECTURER FEEDBACK)
# ============================================================
analysis_data$day <- as.Date(analysis_data$PublishDate, tz="UTC")
analysis_data$month <- factor(format(analysis_data$PublishDate, "%Y-%m", tz="UTC"))
stopifnot(nrow(analysis_data) == nobs(model3), !anyNA(analysis_data$day))
extract_sensitivity <- function(label, fit, cluster=NULL) {
  if (is.null(cluster)) {
    V <- sandwich::vcovHC(fit, type="HC3")
    df <- df.residual(fit)
  } else {
    V <- sandwich::vcovCL(fit, cluster=cluster, type="HC1", cadjust=TRUE)
    df <- length(unique(cluster))-1
  }
  b <- unname(coef(fit)["SentimentHeadline"])
  se <- sqrt(V["SentimentHeadline", "SentimentHeadline"])
  q <- qt(.975, df)
  tibble(Analysis=label, N=nobs(fit), Beta=b, SE=se,
         p=2*pt(-abs(b/se), df), Lower=b-q*se, Upper=b+q*se,
         R2=summary(fit)$r.squared)
}
cd <- cooks.distance(model3)
cutoff <- quantile(analysis_data$Facebook, .99)
fit_cook <- update(model3, data=analysis_data[cd <= 4/nobs(model3), ])
fit_top <- update(model3, data=analysis_data[analysis_data$Facebook <= cutoff, ])
fit_month <- update(model3, . ~ . + month, data=analysis_data)
sensitivity_results <- bind_rows(
  extract_sensitivity("Baseline HC3", model3),
  extract_sensitivity("Exclude Cook flags", fit_cook),
  extract_sensitivity("Exclude top 1% popularity", fit_top),
  extract_sensitivity("Publisher clusters", model3, analysis_data$Source_clean),
  extract_sensitivity("Date clusters", model3, analysis_data$day),
  extract_sensitivity("Month controls", fit_month)
)
print(sensitivity_results, n=Inf, width=Inf)
write_csv(sensitivity_results, "Sensitivity_Results_R.csv")
print(c(publisher_clusters=n_distinct(analysis_data$Source_clean),
        day_clusters=n_distinct(analysis_data$day), months=n_distinct(analysis_data$month),
        top_cutoff=cutoff, cook_flags=sum(cd>4/nobs(model3))))
# Exact conditional geometric-mean ratio for a 0.1-unit increase
print(100*expm1(.1*c(sensitivity_results$Beta[1],
                    sensitivity_results$Lower[1], sensitivity_results$Upper[1])))
# Exclusions are sensitivity checks, not replacements for the primary model.
getwd()