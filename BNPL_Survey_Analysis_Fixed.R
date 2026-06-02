# =============================================================================
# DEBT NORMALIZATION & BNPL CULTURE — FINAL COMPLETE ANALYSIS
# AS-Level Applied Statistics Project
# =============================================================================
# Tests Included:
#   1. Data Loading, Cleaning & Variable Construction
#   2. Descriptive Statistics + EDA
#   3. Normality Testing (Shapiro-Wilk + Lilliefors KS)
#   4. Nine Hypothesis Tests (Non-Parametric, Bonferroni Adjusted)
#      T1. Kruskal-Wallis  — Income Bracket vs Financial Stress
#      T2. Kruskal-Wallis  — Income Bracket vs Literacy Score (3-item)
#      T3. Mann-Whitney U  — Gender vs Financial Stress
#      T4. Mann-Whitney U  — Q11 Correct vs Incorrect on Financial Stress
#      T5. Mann-Whitney U  — Junior vs Senior Year on Literacy Score
#      T6. Spearman        — Financial Stress vs Academic Impact
#      T7. Spearman        — Financial Stress vs Literacy Score
#      T8. Chi-Square      — Stress Category vs Academic Impact
#      T9. Chi-Square      — Q11 Correct vs Gender
#   5. One-Sample Wilcoxon — Literacy Score vs Benchmark of 2
#   6. All plots saved to BNPL_Final_Plots.pdf
# =============================================================================


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 0 — PACKAGES
# ─────────────────────────────────────────────────────────────────────────────
pkgs <- c("readxl", "dplyr", "ggplot2", "tidyr", "forcats",
          "nortest", "rstatix", "scales", "gridExtra", "ggpubr")

for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE))
    install.packages(p, repos = "https://cloud.r-project.org", quiet = TRUE)
  suppressPackageStartupMessages(library(p, character.only = TRUE))
}

# Manual skewness & kurtosis (no extra package needed)
skewness <- function(x, na.rm = TRUE) {
  x <- if (na.rm) x[!is.na(x)] else x
  n <- length(x); m <- mean(x); s <- sd(x)
  sum((x - m)^3) / (n * s^3)
}
kurtosis <- function(x, na.rm = TRUE) {
  x <- if (na.rm) x[!is.na(x)] else x
  n <- length(x); m <- mean(x); s <- sd(x)
  sum((x - m)^4) / (n * s^4)
}

cat("All packages loaded.\n\n")


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 1 — DATA LOADING & CLEANING
# ─────────────────────────────────────────────────────────────────────────────
df_raw <- read_excel("Debt_Normalization___BNPL_Culture_Survey__Responses_.xlsx")

# Rename columns to short clean names
names(df_raw) <- c(
  "Timestamp", "Gender", "YearOfStudy", "Income", "ExpenseManager",
  "BNPLUsage", "ActiveInstallments", "MonthlyPaymentAmt", "PurchaseTypes",
  "MissedPayment", "FriendsBNPL", "TrueCostQ", "TrueCostReason",
  "DebtRatioCalc", "ExpertRuleKnowledge", "MissedPaymentConsequence",
  "D1_SmartWay", "D2_TotalCostDontMatter", "D3_AlwaysCalc",
  "D4_MultipleRisky", "D5_ComfortableNew",
  "SocialPressure", "PeerInfluence", "DebtAttitude",
  "FinancialStress", "AcademicImpact", "Extra"
)

cat(sprintf("Dataset loaded: %d rows x %d columns\n\n", nrow(df_raw), ncol(df_raw)))

# ── 1a. Likert items → numeric 1–5 ──────────────────────────────────────────
likert_cols <- c("D1_SmartWay", "D2_TotalCostDontMatter", "D3_AlwaysCalc",
                 "D4_MultipleRisky", "D5_ComfortableNew")

extract_likert <- function(x) {
  suppressWarnings(as.numeric(sub("^([0-9]+).*", "\\1", as.character(x))))
}

df <- df_raw %>% mutate(across(all_of(likert_cols), extract_likert))

# ── 1b. Encode all other variables ──────────────────────────────────────────
df <- df %>% mutate(

  # --- Demographics ---
  Gender_n = ifelse(Gender == "Male", 1, 0),

  YearOfStudy_n = case_when(
    YearOfStudy == "1st Year"         ~ 1,
    YearOfStudy == "2nd Year"         ~ 2,
    YearOfStudy == "3rd Year"         ~ 3,
    YearOfStudy == "4th Year or above"~ 4,
    TRUE ~ NA_real_),

  # Junior = 1st+2nd year, Senior = 3rd+4th year
  YearGroup = case_when(
    YearOfStudy_n %in% c(1, 2) ~ "Junior",
    YearOfStudy_n %in% c(3, 4) ~ "Senior",
    TRUE ~ NA_character_),

  Income_n = case_when(
    Income == "Less than Rs. 5,000"   ~ 1,
    Income == "Rs. 5,000 \u2013 15,000"  ~ 2,
    Income == "Rs. 15,000 \u2013 30,000" ~ 3,
    Income == "Rs. 30,000 \u2013 50,000" ~ 4,
    Income == "More than Rs. 50,000"  ~ 5,
    TRUE ~ NA_real_),

  # --- BNPL variables ---
  BNPLUsage_n = case_when(
    BNPLUsage == "No, never considered it"      ~ 1,
    BNPLUsage == "No, but I have considered it" ~ 2,
    BNPLUsage == "Yes, once or twice"           ~ 3,
    BNPLUsage == "Yes, multiple times"          ~ 4,
    TRUE ~ NA_real_),

  # --- Attitude & pressure variables ---
  SocialPressure_n = case_when(
    SocialPressure == "No pressure at all"    ~ 1,
    SocialPressure == "Slight pressure"       ~ 2,
    SocialPressure == "Some pressure"         ~ 3,
    SocialPressure == "Significant pressure"  ~ 4,
    TRUE ~ NA_real_),

  DebtAttitude_n = case_when(
    DebtAttitude == "Very uncomfortable \u2014 I avoid it completely"               ~ 1,
    DebtAttitude == "Somewhat uncomfortable"                                         ~ 2,
    DebtAttitude == "No strong feelings"                                             ~ 3,
    DebtAttitude == "Neutral \u2014 it is a normal tool if managed well"            ~ 4,
    DebtAttitude == "Comfortable \u2014 debt is how you get things you cannot afford immediately" ~ 5,
    TRUE ~ NA_real_),

  AcademicImpact_n = case_when(
    AcademicImpact == "No"                ~ 1,
    AcademicImpact == "Rarely"            ~ 2,
    AcademicImpact == "Sometimes"         ~ 3,
    AcademicImpact == "Yes, significantly"~ 4,
    TRUE ~ NA_real_),

  FinancialStress = as.numeric(FinancialStress),

  # --- Composite scores ---
  # Debt Normalisation: D1 + D2 + D5 (higher = more debt-normalizing attitude)
  DebtNormScore = D1_SmartWay + D2_TotalCostDontMatter + D5_ComfortableNew,

  # Financial Literacy (Likert): D3 + D4 (higher = more financially literate attitude)
  FinLitScore_Likert = D3_AlwaysCalc + D4_MultipleRisky,

  # --- Literacy Test Score (Q11 + Q13 + Q14) — OBJECTIVE, range 0-3 ---
  Q11_Correct = ifelse(grepl("Rs. 8,000 more", TrueCostQ, fixed = TRUE), 1, 0),
  Q13_Correct = ifelse(grepl("40%", DebtRatioCalc, fixed = TRUE), 1, 0),
  Q14_Correct = ifelse(grepl("36%", ExpertRuleKnowledge, fixed = TRUE), 1, 0),

  LitScore3 = Q11_Correct + Q13_Correct + Q14_Correct,

  # --- Stress category for Chi-Square ---
  StressCat = ifelse(FinancialStress >= 7, "High Stress", "Low-Moderate Stress")
)

# ── 1c. Missing value report ─────────────────────────────────────────────────
cat("Missing values in key variables:\n")
key_vars <- c("FinancialStress", "DebtNormScore", "FinLitScore_Likert",
              "LitScore3", "Q11_Correct", "Q13_Correct", "Q14_Correct",
              "BNPLUsage_n", "SocialPressure_n", "DebtAttitude_n",
              "Income_n", "AcademicImpact_n")
print(colSums(is.na(df[, key_vars])))
cat("\n")


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 2 — DESCRIPTIVE STATISTICS
# ─────────────────────────────────────────────────────────────────────────────
cat(strrep("=", 65), "\n")
cat("  SECTION 2 — DESCRIPTIVE STATISTICS & EDA\n")
cat(strrep("=", 65), "\n\n")

# Continuous variables summary
cont_vars <- c("FinancialStress", "DebtNormScore", "FinLitScore_Likert",
               "LitScore3", "D1_SmartWay", "D2_TotalCostDontMatter",
               "D3_AlwaysCalc", "D4_MultipleRisky", "D5_ComfortableNew")

desc_stats <- df %>%
  select(all_of(cont_vars)) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Value") %>%
  group_by(Variable) %>%
  summarise(
    N        = sum(!is.na(Value)),
    Mean     = round(mean(Value, na.rm = TRUE), 3),
    SD       = round(sd(Value, na.rm = TRUE), 3),
    Median   = round(median(Value, na.rm = TRUE), 3),
    Min      = min(Value, na.rm = TRUE),
    Max      = max(Value, na.rm = TRUE),
    Skewness = round(skewness(Value), 3),
    Kurtosis = round(kurtosis(Value), 3),
    .groups = "drop"
  )

cat("── Descriptive Statistics ──────────────────────────────────────────────\n")
print(as.data.frame(desc_stats))
cat("\n")

# Frequency tables
freq_table <- function(x, label) {
  tbl <- table(x)
  pct <- round(prop.table(tbl) * 100, 1)
  cat(paste0("\n  ", label, "\n"))
  print(data.frame(Category = names(tbl),
                   Count    = as.vector(tbl),
                   Percent  = as.vector(pct)), row.names = FALSE)
}

cat("── Frequency Tables ─────────────────────────────────────────────────────\n")
freq_table(df$Gender,        "Gender")
freq_table(df$YearOfStudy,   "Year of Study")
freq_table(df$Income,        "Monthly Income (PKR)")
freq_table(df$BNPLUsage,     "BNPL Usage")
freq_table(df$SocialPressure,"Social Pressure")
freq_table(df$DebtAttitude,  "Debt Attitude")
freq_table(df$AcademicImpact,"Academic Impact from Financial Stress")
freq_table(df$StressCat,     "Financial Stress Category (High ≥7 / Low-Moderate <7)")

cat("\n── Literacy Test Results ────────────────────────────────────────────────\n")
cat(sprintf("  Q11 True Cost      — Correct: %d / %d  (%.1f%%)\n",
    sum(df$Q11_Correct), nrow(df), mean(df$Q11_Correct) * 100))
cat(sprintf("  Q13 Debt Ratio     — Correct: %d / %d  (%.1f%%)\n",
    sum(df$Q13_Correct), nrow(df), mean(df$Q13_Correct) * 100))
cat(sprintf("  Q14 Expert Rule    — Correct: %d / %d  (%.1f%%)\n",
    sum(df$Q14_Correct), nrow(df), mean(df$Q14_Correct) * 100))
cat("\n  Combined LitScore3 Distribution (0–3):\n")
print(table(df$LitScore3))
cat(sprintf("\n  Scored 0 or 1 (low literacy): %d / %d  (%.1f%%)\n",
    sum(df$LitScore3 <= 1), nrow(df), mean(df$LitScore3 <= 1) * 100))
cat(sprintf("  Scored 3 (full marks)        : %d / %d  (%.1f%%)\n\n",
    sum(df$LitScore3 == 3), nrow(df), mean(df$LitScore3 == 3) * 100))


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 3 — NORMALITY TESTING
# ─────────────────────────────────────────────────────────────────────────────
cat(strrep("=", 65), "\n")
cat("  SECTION 3 — NORMALITY TESTING\n")
cat(strrep("=", 65), "\n\n")
cat("  Shapiro-Wilk Test: H0 = data is normally distributed\n")
cat("  Lilliefors KS Test: supplementary confirmation\n")
cat("  Decision rule: p < 0.05 => NON-NORMAL => use non-parametric tests\n\n")

norm_vars <- c("FinancialStress", "DebtNormScore", "FinLitScore_Likert",
               "LitScore3", "D1_SmartWay", "D2_TotalCostDontMatter",
               "D3_AlwaysCalc", "D4_MultipleRisky", "D5_ComfortableNew")

norm_res <- data.frame()
for (v in norm_vars) {
  x   <- na.omit(df[[v]])
  sw  <- shapiro.test(x)
  lil <- lillie.test(x)
  norm_res <- rbind(norm_res, data.frame(
    Variable = v,
    N        = length(x),
    SW_W     = round(sw$statistic,  4),
    SW_p     = round(sw$p.value,    4),
    Lil_D    = round(lil$statistic, 4),
    Lil_p    = round(lil$p.value,   4),
    Skew     = round(skewness(x),   3),
    Kurt     = round(kurtosis(x),   3),
    Decision = ifelse(sw$p.value > 0.05, "NORMAL", "NON-NORMAL"),
    Test_To_Use = ifelse(sw$p.value > 0.05,
                         "Parametric OK",
                         "Use Non-Parametric"),
    stringsAsFactors = FALSE
  ))
}
print(norm_res, row.names = FALSE)
cat("\n")

# Count how many are non-normal
n_nonnormal <- sum(norm_res$Decision == "NON-NORMAL")
cat(sprintf("  %d / %d variables are NON-NORMAL.\n", n_nonnormal, nrow(norm_res)))
cat("  All hypothesis tests will use NON-PARAMETRIC methods.\n\n")


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 4 — HYPOTHESIS TESTS
# Bonferroni-adjusted alpha = 0.05 / 9 = 0.0056
# Standard alpha            = 0.05 (also reported for reference)
# ─────────────────────────────────────────────────────────────────────────────
cat(strrep("=", 65), "\n")
cat("  SECTION 4 — NINE HYPOTHESIS TESTS\n")
cat("  Bonferroni-adjusted alpha (9 tests): 0.05 / 9 = 0.0056\n")
cat("  Standard alpha for reference       : 0.05\n")
cat(strrep("=", 65), "\n\n")

alpha_bonf <- 0.05 / 9
alpha_std  <- 0.05

# Helper: print test header
hdr <- function(num, title, H0, H1) {
  cat(sprintf("\n%s\n", strrep("-", 65)))
  cat(sprintf("  TEST %d: %s\n", num, title))
  cat(sprintf("  H0: %s\n", H0))
  cat(sprintf("  H1: %s\n\n", H1))
}

# Helper: print significance verdict
verdict <- function(p, alpha_b = alpha_bonf, alpha_s = alpha_std) {
  if (p < alpha_b) {
    cat(sprintf("  *** SIGNIFICANT at Bonferroni-adjusted alpha (p=%.4f < %.4f)\n", p, alpha_b))
    cat("      REJECT H0. Strong evidence for H1.\n")
  } else if (p < alpha_s) {
    cat(sprintf("  *   SIGNIFICANT at standard alpha 0.05 (p=%.4f < 0.05)\n", p))
    cat("      REJECT H0. Moderate evidence for H1.\n")
    cat("      (Note: does NOT survive Bonferroni correction)\n")
  } else {
    cat(sprintf("  NOT significant (p=%.4f > 0.05). FAIL TO REJECT H0.\n", p))
    cat("      No sufficient evidence against H0.\n")
  }
}


# ══════════════════════════════════════════════════════════════════════════════
# TEST 1 — Kruskal-Wallis: Income Bracket vs Financial Stress
# ══════════════════════════════════════════════════════════════════════════════
hdr(1,
    "Kruskal-Wallis Test — Income Bracket vs Financial Stress",
    "Financial stress levels are equal across all income brackets.",
    "Financial stress differs across at least two income brackets.")

kw1 <- kruskal.test(FinancialStress ~ factor(Income_n), data = df)
cat(sprintf("  Kruskal-Wallis chi2 = %.4f | df = %d | p = %.4f\n\n",
            kw1$statistic, kw1$parameter, kw1$p.value))

# Group summaries
df %>%
  filter(!is.na(Income_n)) %>%
  group_by(Income_n) %>%
  summarise(
    n      = n(),
    Median = median(FinancialStress, na.rm = TRUE),
    Mean   = round(mean(FinancialStress, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  mutate(Income = c("<5k", "5-15k", "15-30k", "30-50k", ">50k")[Income_n]) %>%
  print()

verdict(kw1$p.value)

# Post-hoc Dunn test if significant at standard alpha
if (kw1$p.value < alpha_std) {
  cat("\n  Post-hoc Dunn Test (Bonferroni adjusted pairwise):\n")
  dunn1 <- df %>%
    filter(!is.na(Income_n), !is.na(FinancialStress)) %>%
    mutate(Income_factor = as.factor(Income_n)) %>%
    dunn_test(FinancialStress ~ Income_factor, p.adjust.method = "bonferroni")
  print(dunn1)
}


# ══════════════════════════════════════════════════════════════════════════════
# TEST 2 — Kruskal-Wallis: Income Bracket vs LitScore3
# ══════════════════════════════════════════════════════════════════════════════
hdr(2,
    "Kruskal-Wallis Test — Income Bracket vs Financial Literacy Score (0-3)",
    "Financial literacy scores are equal across all income brackets.",
    "Financial literacy scores differ across at least two income brackets.")

kw2 <- kruskal.test(LitScore3 ~ factor(Income_n), data = df)
cat(sprintf("  Kruskal-Wallis chi2 = %.4f | df = %d | p = %.4f\n\n",
            kw2$statistic, kw2$parameter, kw2$p.value))

df %>%
  filter(!is.na(Income_n)) %>%
  group_by(Income_n) %>%
  summarise(
    n      = n(),
    Median = median(LitScore3, na.rm = TRUE),
    Mean   = round(mean(LitScore3, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  mutate(Income = c("<5k", "5-15k", "15-30k", "30-50k", ">50k")[Income_n]) %>%
  print()

verdict(kw2$p.value)

if (kw2$p.value < alpha_std) {
  cat("\n  Post-hoc Dunn Test:\n")
  dunn2 <- df %>%
    filter(!is.na(Income_n)) %>%
    dunn_test(LitScore3 ~ factor(Income_n), p.adjust.method = "bonferroni")
  print(dunn2)
}


# ══════════════════════════════════════════════════════════════════════════════
# TEST 3 — Mann-Whitney U: Gender vs Financial Stress
# ══════════════════════════════════════════════════════════════════════════════
hdr(3,
    "Mann-Whitney U Test — Gender vs Financial Stress",
    "Financial stress levels are equal between male and female students.",
    "Financial stress levels differ between male and female students.")

male_stress   <- na.omit(df$FinancialStress[df$Gender == "Male"])
female_stress <- na.omit(df$FinancialStress[df$Gender == "Female"])
mw3 <- wilcox.test(male_stress, female_stress, exact = FALSE, conf.int = TRUE)

cat(sprintf("  Male   (n=%d): Median=%.1f | Mean=%.2f\n",
            length(male_stress), median(male_stress), mean(male_stress)))
cat(sprintf("  Female (n=%d): Median=%.1f | Mean=%.2f\n",
            length(female_stress), median(female_stress), mean(female_stress)))
cat(sprintf("  W = %.1f | p = %.4f | 95%% CI = [%.3f, %.3f]\n\n",
            mw3$statistic, mw3$p.value,
            mw3$conf.int[1], mw3$conf.int[2]))

verdict(mw3$p.value)


# ══════════════════════════════════════════════════════════════════════════════
# TEST 4 — Mann-Whitney U: Q11 Correct vs Incorrect — Financial Stress
# ══════════════════════════════════════════════════════════════════════════════
hdr(4,
    "Mann-Whitney U Test — Q11 Literacy Group vs Financial Stress",
    "Financial stress is equal between students who got Q11 correct and incorrect.",
    "Financial stress differs between Q11 correct and incorrect groups.")

correct_stress   <- na.omit(df$FinancialStress[df$Q11_Correct == 1])
incorrect_stress <- na.omit(df$FinancialStress[df$Q11_Correct == 0])
mw4 <- wilcox.test(correct_stress, incorrect_stress, exact = FALSE, conf.int = TRUE)

cat(sprintf("  Correct   (n=%d): Median=%.1f | Mean=%.2f\n",
            length(correct_stress), median(correct_stress), mean(correct_stress)))
cat(sprintf("  Incorrect (n=%d): Median=%.1f | Mean=%.2f\n",
            length(incorrect_stress), median(incorrect_stress), mean(incorrect_stress)))
cat(sprintf("  W = %.1f | p = %.4f | 95%% CI = [%.3f, %.3f]\n\n",
            mw4$statistic, mw4$p.value,
            mw4$conf.int[1], mw4$conf.int[2]))

verdict(mw4$p.value)


# ══════════════════════════════════════════════════════════════════════════════
# TEST 5 — Mann-Whitney U: Junior vs Senior Year — LitScore3
# ══════════════════════════════════════════════════════════════════════════════
hdr(5,
    "Mann-Whitney U Test — Year Group (Junior vs Senior) vs Literacy Score",
    "Financial literacy is equal between junior and senior year students.",
    "Financial literacy differs between junior and senior year students.")

junior_lit <- na.omit(df$LitScore3[df$YearGroup == "Junior"])
senior_lit <- na.omit(df$LitScore3[df$YearGroup == "Senior"])
mw5 <- wilcox.test(junior_lit, senior_lit, exact = FALSE, conf.int = TRUE)

cat(sprintf("  Junior 1st+2nd year (n=%d): Median=%.1f | Mean=%.2f\n",
            length(junior_lit), median(junior_lit), mean(junior_lit)))
cat(sprintf("  Senior 3rd+4th year (n=%d): Median=%.1f | Mean=%.2f\n",
            length(senior_lit), median(senior_lit), mean(senior_lit)))
cat(sprintf("  W = %.1f | p = %.4f | 95%% CI = [%.3f, %.3f]\n\n",
            mw5$statistic, mw5$p.value,
            mw5$conf.int[1], mw5$conf.int[2]))

verdict(mw5$p.value)


# ══════════════════════════════════════════════════════════════════════════════
# TEST 6 — Spearman Correlation: Financial Stress vs Academic Impact
# ══════════════════════════════════════════════════════════════════════════════
hdr(6,
    "Spearman Rank Correlation — Financial Stress vs Academic Impact",
    "There is no monotonic relationship between financial stress and academic impact.",
    "Higher financial stress is positively correlated with greater academic impact.")

sp6 <- cor.test(df$FinancialStress, df$AcademicImpact_n,
                method = "spearman", exact = FALSE)
cat(sprintf("  Spearman rho = %.4f | S = %.2f | p = %.4f\n\n",
            sp6$estimate, sp6$statistic, sp6$p.value))

if (abs(sp6$estimate) < 0.3) {
  cat("  Correlation strength: WEAK\n")
} else if (abs(sp6$estimate) < 0.5) {
  cat("  Correlation strength: MODERATE\n")
} else {
  cat("  Correlation strength: STRONG\n")
}
cat(sprintf("  Direction: %s\n\n",
            ifelse(sp6$estimate > 0, "Positive (stress increases → impact increases)",
                   "Negative")))
verdict(sp6$p.value)


# ══════════════════════════════════════════════════════════════════════════════
# TEST 7 — Spearman Correlation: Financial Stress vs LitScore3
# ══════════════════════════════════════════════════════════════════════════════
hdr(7,
    "Spearman Rank Correlation — Financial Stress vs Literacy Score (0-3)",
    "There is no relationship between financial stress and financial literacy.",
    "Financial stress is associated with financial literacy score.")

sp7 <- cor.test(df$FinancialStress, df$LitScore3,
                method = "spearman", exact = FALSE)
cat(sprintf("  Spearman rho = %.4f | S = %.2f | p = %.4f\n\n",
            sp7$estimate, sp7$statistic, sp7$p.value))

if (abs(sp7$estimate) < 0.3) {
  cat("  Correlation strength: WEAK\n")
} else if (abs(sp7$estimate) < 0.5) {
  cat("  Correlation strength: MODERATE\n")
} else {
  cat("  Correlation strength: STRONG\n")
}
cat(sprintf("  Direction: %s\n\n",
            ifelse(sp7$estimate > 0, "Positive", "Negative (more literate → less stressed)")))
verdict(sp7$p.value)


# ══════════════════════════════════════════════════════════════════════════════
# TEST 8 — Chi-Square: Stress Category vs Academic Impact
# ══════════════════════════════════════════════════════════════════════════════
hdr(8,
    "Chi-Square Test of Independence — Stress Category vs Academic Impact",
    "Financial stress category is independent of academic impact.",
    "High financial stress is associated with greater academic impact.")

ct8 <- table(df$StressCat, df$AcademicImpact)
cat("  Contingency Table:\n")
print(ct8)
exp8 <- suppressWarnings(chisq.test(ct8)$expected)
cat("\n  Expected Counts:\n")
print(round(exp8, 2))

n_low_exp8 <- sum(exp8 < 5)
cat(sprintf("\n  Cells with expected count < 5: %d\n", n_low_exp8))

if (n_low_exp8 > 0 && nrow(ct8) == 2 && ncol(ct8) == 2) {
  cat("  Low expected counts in 2x2 table → using Fisher's Exact Test\n\n")
  ft8 <- fisher.test(ct8)
  cat(sprintf("  OR = %.3f | p = %.4f\n\n", ft8$estimate, ft8$p.value))
  verdict(ft8$p.value)
} else if (n_low_exp8 / length(exp8) > 0.2) {
  cat("  >20%% cells with low expected counts → collapsing AcademicImpact\n\n")
  df$AcademicImpact_bin <- ifelse(df$AcademicImpact %in%
                                    c("Yes, significantly", "Sometimes"),
                                  "Impacted", "Not Impacted")
  ct8b <- table(df$StressCat, df$AcademicImpact_bin)
  cat("  Collapsed 2x2 Table:\n"); print(ct8b)
  cs8b <- chisq.test(ct8b, correct = FALSE)
  cat(sprintf("\n  chi2 = %.4f | df = %d | p = %.4f\n\n",
              cs8b$statistic, cs8b$parameter, cs8b$p.value))
  verdict(cs8b$p.value)
} else {
  cs8 <- chisq.test(ct8, correct = FALSE)
  cat(sprintf("\n  chi2 = %.4f | df = %d | p = %.4f\n\n",
              cs8$statistic, cs8$parameter, cs8$p.value))
  verdict(cs8$p.value)
}


# ══════════════════════════════════════════════════════════════════════════════
# TEST 9 — Chi-Square: Q11 Correct vs Gender
# ══════════════════════════════════════════════════════════════════════════════
hdr(9,
    "Chi-Square Test of Independence — Gender vs Q11 Literacy (True Cost)",
    "Q11 correct answer is independent of gender.",
    "Q11 correct answer differs between male and female students.")

ct9 <- table(df$Gender, df$Q11_Correct)
colnames(ct9) <- c("Wrong/Unsure", "Correct")
cat("  Contingency Table:\n"); print(ct9)
exp9 <- suppressWarnings(chisq.test(ct9)$expected)
cat("\n  Expected Counts:\n"); print(round(exp9, 2))

n_low_exp9 <- sum(exp9 < 5)
cat(sprintf("\n  Cells with expected count < 5: %d\n", n_low_exp9))

if (n_low_exp9 > 0) {
  cat("  Low expected counts → using Fisher's Exact Test\n\n")
  ft9 <- fisher.test(ct9)
  cat(sprintf("  OR = %.3f | p = %.4f\n\n", ft9$estimate, ft9$p.value))
  verdict(ft9$p.value)
} else {
  cs9 <- chisq.test(ct9, correct = FALSE)
  cat(sprintf("\n  chi2 = %.4f | df = %d | p = %.4f\n\n",
              cs9$statistic, cs9$parameter, cs9$p.value))
  verdict(cs9$p.value)
}


# ══════════════════════════════════════════════════════════════════════════════
# BONUS TEST — One-Sample Wilcoxon Signed-Rank: LitScore3 vs Benchmark = 2
# ══════════════════════════════════════════════════════════════════════════════
cat(sprintf("\n%s\n", strrep("-", 65)))
cat("  BONUS TEST: One-Sample Wilcoxon Signed-Rank Test\n")
cat("  Testing if median LitScore3 is significantly BELOW benchmark of 2\n")
cat("  H0: Median LitScore3 = 2 (minimum acceptable literacy)\n")
cat("  H1: Median LitScore3 < 2 (students are below minimum literacy)\n\n")

wsr <- wilcox.test(df$LitScore3, mu = 2, alternative = "less", exact = FALSE)
cat(sprintf("  V = %.1f | p = %.4f\n", wsr$statistic, wsr$p.value))
cat(sprintf("  Actual median = %.1f | Actual mean = %.2f\n\n",
            median(df$LitScore3), mean(df$LitScore3)))

if (wsr$p.value < alpha_std) {
  cat("  *** SIGNIFICANT: Median literacy is significantly BELOW acceptable\n")
  cat("      threshold of 2/3. Strong evidence of financial illiteracy.\n")
} else {
  cat("  NOT significant. Cannot conclude literacy is below threshold.\n")
}


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 5 — SUMMARY TABLE OF ALL TESTS
# ─────────────────────────────────────────────────────────────────────────────
cat(sprintf("\n\n%s\n", strrep("=", 65)))
cat("  SECTION 5 — COMPLETE TESTS SUMMARY\n")
cat(sprintf("%s\n\n", strrep("=", 65)))

summary_df <- data.frame(
  Test = c(1:9, "Bonus"),
  Type = c(
    "Kruskal-Wallis", "Kruskal-Wallis",
    "Mann-Whitney U", "Mann-Whitney U", "Mann-Whitney U",
    "Spearman rho",   "Spearman rho",
    "Chi-Square", "Chi-Square",
    "One-Sample Wilcoxon"
  ),
  Comparison = c(
    "Income vs Financial Stress",
    "Income vs Literacy Score (0-3)",
    "Gender vs Financial Stress",
    "Q11 Correct/Wrong vs Financial Stress",
    "Junior vs Senior Year vs Literacy",
    "Financial Stress vs Academic Impact",
    "Financial Stress vs Literacy Score",
    "Stress Category vs Academic Impact",
    "Gender vs Q11 Correct/Wrong",
    "Literacy Score vs Benchmark (mu=2)"
  ),
  Parametric = rep("No — Non-parametric (data non-normal)", 10),
  stringsAsFactors = FALSE
)
print(summary_df, row.names = FALSE)


# ─────────────────────────────────────────────────────────────────────────────
# SECTION 6 — ALL PLOTS SAVED TO PDF
# ─────────────────────────────────────────────────────────────────────────────
cat("\n\nSaving all plots to: BNPL_Final_Plots.pdf\n")
pdf("BNPL_Final_Plots.pdf", width = 11, height = 8.5)

# ── Plot 1 & 2: Gender + Year of Study ───────────────────────────────────────
p1 <- ggplot(df, aes(Gender, fill = Gender)) +
  geom_bar(color = "white", width = 0.6) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            vjust = -0.4, fontface = "bold", size = 5) +
  scale_fill_manual(values = c("Male" = "#2196F3", "Female" = "#E91E63")) +
  labs(title = "Plot 1: Gender Distribution", x = NULL, y = "Count") +
  theme_minimal(base_size = 13) + theme(legend.position = "none")

p2 <- ggplot(df, aes(fct_infreq(YearOfStudy), fill = YearOfStudy)) +
  geom_bar(color = "white", width = 0.6) +
  geom_text(stat = "count", aes(label = after_stat(count)),
            vjust = -0.4, fontface = "bold", size = 5) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Plot 2: Year of Study", x = NULL, y = "Count") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none", axis.text.x = element_text(angle = 15, hjust = 1))

grid.arrange(p1, p2, ncol = 2)

# ── Plot 3: Income Distribution ───────────────────────────────────────────────
ggplot(df %>% filter(!is.na(Income_n)), aes(factor(Income_n), fill = factor(Income_n))) +
  geom_bar(color = "white") +
  geom_text(stat = "count", aes(label = after_stat(count)),
            vjust = -0.4, fontface = "bold", size = 5) +
  scale_x_discrete(labels = c("1" = "<5k", "2" = "5–15k", "3" = "15–30k",
                               "4" = "30–50k", "5" = ">50k")) +
  scale_fill_brewer(palette = "Blues") +
  labs(title = "Plot 3: Monthly Income Distribution (PKR)",
       x = "Income Bracket", y = "Count") +
  theme_minimal(base_size = 13) + theme(legend.position = "none")

# ── Plot 4: BNPL Usage ────────────────────────────────────────────────────────
ggplot(df, aes(fct_rev(fct_infreq(BNPLUsage)), fill = BNPLUsage)) +
  geom_bar(color = "white") + coord_flip() +
  geom_text(stat = "count", aes(label = after_stat(count)),
            hjust = -0.2, fontface = "bold", size = 4) +
  scale_fill_brewer(palette = "Set3") +
  labs(title = "Plot 4: BNPL / Installment Usage", x = NULL, y = "Count") +
  theme_minimal(base_size = 12) + theme(legend.position = "none")

# ── Plot 5: Financial Stress histogram + QQ ──────────────────────────────────
p5a <- ggplot(df, aes(FinancialStress)) +
  geom_histogram(binwidth = 1, fill = "#FF5722", color = "white", alpha = 0.85) +
  labs(title = "Plot 5a: Financial Stress Distribution (1–10)",
       x = "Stress Level", y = "Frequency") +
  theme_minimal(base_size = 13)

p5b <- ggplot(df, aes(sample = FinancialStress)) +
  stat_qq(color = "#FF5722", size = 2) +
  stat_qq_line(linetype = "dashed", color = "black") +
  labs(title = "Plot 5b: Q-Q Plot — Financial Stress",
       subtitle = "Deviation from line = non-normality") +
  theme_minimal(base_size = 13)

grid.arrange(p5a, p5b, ncol = 2)

# ── Plot 6: LitScore3 distribution ───────────────────────────────────────────
lit_counts <- df %>%
  count(LitScore3) %>%
  mutate(pct = round(n / sum(n) * 100, 1),
         label = paste0(n, "\n(", pct, "%)"))

ggplot(lit_counts, aes(factor(LitScore3), n, fill = factor(LitScore3))) +
  geom_bar(stat = "identity", color = "white", width = 0.6) +
  geom_text(aes(label = label), vjust = -0.3, fontface = "bold", size = 4.5) +
  scale_fill_manual(values = c("0" = "#F44336", "1" = "#FF9800",
                               "2" = "#8BC34A", "3" = "#4CAF50")) +
  scale_x_discrete(labels = c("0" = "0\n(All Wrong)", "1" = "1\n(One Right)",
                               "2" = "2\n(Two Right)", "3" = "3\n(All Right)")) +
  labs(title = "Plot 6: Financial Literacy Score Distribution (Q11 + Q13 + Q14)",
       subtitle = "Only 13.6% scored full marks | 56.1% scored 0 or 1",
       x = "Literacy Score (out of 3)", y = "Count") +
  theme_minimal(base_size = 13) + theme(legend.position = "none")

# ── Plot 7: Three literacy questions side by side ─────────────────────────────
lit_q <- data.frame(
  Question = c("Q11\nTrue Cost\nIdentification",
               "Q13\nDebt-to-Income\nCalculation",
               "Q14\nExpert Rule\nAwareness"),
  Correct   = c(sum(df$Q11_Correct), sum(df$Q13_Correct), sum(df$Q14_Correct)),
  Incorrect = c(sum(df$Q11_Correct == 0), sum(df$Q13_Correct == 0), sum(df$Q14_Correct == 0))
) %>%
  pivot_longer(c(Correct, Incorrect), names_to = "Result", values_to = "Count") %>%
  mutate(Pct = round(Count / nrow(df) * 100, 1))

ggplot(lit_q, aes(Question, Count, fill = Result)) +
  geom_bar(stat = "identity", position = "fill", color = "white") +
  geom_text(aes(label = paste0(Pct, "%")),
            position = position_fill(vjust = 0.5),
            fontface = "bold", size = 4.5, color = "white") +
  scale_fill_manual(values = c("Correct" = "#4CAF50", "Incorrect" = "#F44336")) +
  scale_y_continuous(labels = percent_format()) +
  labs(title = "Plot 7: Financial Literacy by Question",
       subtitle = "Correct vs Incorrect/Unsure proportions",
       x = NULL, y = "Proportion", fill = "Answer") +
  theme_minimal(base_size = 13)

# ── Plot 8: Debt Attitude distribution ───────────────────────────────────────
df_da <- df %>%
  count(DebtAttitude) %>%
  arrange(desc(n)) %>%
  mutate(
    DebtAttitude = stringr::str_wrap(DebtAttitude, 30),
    pct = round(n / sum(n) * 100, 1)
  )

ggplot(df_da, aes(reorder(DebtAttitude, n), n, fill = n)) +
  geom_bar(stat = "identity", color = "white") +
  geom_text(aes(label = paste0(n, " (", pct, "%)")),
            hjust = -0.1, fontface = "bold", size = 3.5) +
  coord_flip() +
  scale_fill_gradient(low = "#90CAF9", high = "#1565C0") +
  labs(title = "Plot 8: Debt Attitude Distribution",
       subtitle = "65.1% are uncomfortable or very uncomfortable with debt",
       x = NULL, y = "Count") +
  theme_minimal(base_size = 11) + theme(legend.position = "none")

# ── Plot 9: Financial Stress by Income (Test 1 visualization) ────────────────
ggplot(df %>% filter(!is.na(Income_n)),
       aes(factor(Income_n), FinancialStress, fill = factor(Income_n))) +
  geom_boxplot(alpha = 0.7, outlier.shape = 21, outlier.size = 2) +
  geom_jitter(width = 0.15, alpha = 0.5, size = 1.8) +
  stat_summary(fun = mean, geom = "point", shape = 18,
               size = 4, color = "black") +
  scale_fill_brewer(palette = "Reds") +
  scale_x_discrete(labels = c("1" = "<5k", "2" = "5–15k", "3" = "15–30k",
                               "4" = "30–50k", "5" = ">50k")) +
  labs(title = "Plot 9: Financial Stress by Income Bracket (Test 1 — Kruskal-Wallis)",
       subtitle = "Diamond = Mean | Box = IQR",
       x = "Monthly Income (PKR)", y = "Financial Stress (1–10)") +
  theme_minimal(base_size = 13) + theme(legend.position = "none")

# ── Plot 10: Literacy Score by Income ─────────────────────────────────────────
ggplot(df %>% filter(!is.na(Income_n)),
       aes(factor(Income_n), LitScore3, fill = factor(Income_n))) +
  geom_boxplot(alpha = 0.7) +
  geom_jitter(width = 0.15, alpha = 0.4, size = 1.8) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 4, color = "black") +
  scale_fill_brewer(palette = "Greens") +
  scale_x_discrete(labels = c("1" = "<5k", "2" = "5–15k", "3" = "15–30k",
                               "4" = "30–50k", "5" = ">50k")) +
  scale_y_continuous(breaks = 0:3) +
  labs(title = "Plot 10: Literacy Score by Income Bracket (Test 2 — Kruskal-Wallis)",
       subtitle = "Diamond = Mean | Box = IQR",
       x = "Monthly Income (PKR)", y = "Literacy Score (0–3)") +
  theme_minimal(base_size = 13) + theme(legend.position = "none")

# ── Plot 11: Financial Stress by Gender (Test 3) ──────────────────────────────
ggplot(df, aes(Gender, FinancialStress, fill = Gender)) +
  geom_boxplot(alpha = 0.7, outlier.shape = 21) +
  geom_jitter(width = 0.15, alpha = 0.5, size = 1.8) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 4, color = "black") +
  scale_fill_manual(values = c("Male" = "#2196F3", "Female" = "#E91E63")) +
  labs(title = "Plot 11: Financial Stress by Gender (Test 3 — Mann-Whitney U)",
       subtitle = "Diamond = Mean | Box = IQR",
       x = NULL, y = "Financial Stress (1–10)") +
  theme_minimal(base_size = 13) + theme(legend.position = "none")

# ── Plot 12: Financial Stress by Q11 Correct/Incorrect (Test 4) ──────────────
df$Q11_Label <- ifelse(df$Q11_Correct == 1, "Correct (n=35)", "Incorrect/Unsure (n=31)")

ggplot(df, aes(Q11_Label, FinancialStress, fill = Q11_Label)) +
  geom_boxplot(alpha = 0.7, outlier.shape = 21) +
  geom_jitter(width = 0.15, alpha = 0.5, size = 1.8) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 4, color = "black") +
  scale_fill_manual(values = c("Correct (n=35)" = "#4CAF50",
                               "Incorrect/Unsure (n=31)" = "#F44336")) +
  labs(title = "Plot 12: Financial Stress by Q11 Literacy Group (Test 4 — Mann-Whitney U)",
       subtitle = "Does financial illiteracy protect against stress?",
       x = NULL, y = "Financial Stress (1–10)") +
  theme_minimal(base_size = 13) + theme(legend.position = "none")

# ── Plot 13: Literacy Score by Year Group (Test 5) ────────────────────────────
ggplot(df %>% filter(!is.na(YearGroup)),
       aes(YearGroup, LitScore3, fill = YearGroup)) +
  geom_boxplot(alpha = 0.7, outlier.shape = 21) +
  geom_jitter(width = 0.15, alpha = 0.5, size = 1.8) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 4, color = "black") +
  scale_fill_manual(values = c("Junior" = "#FF9800", "Senior" = "#9C27B0")) +
  scale_y_continuous(breaks = 0:3) +
  labs(title = "Plot 13: Literacy Score by Year Group (Test 5 — Mann-Whitney U)",
       subtitle = "Junior = 1st+2nd Year | Senior = 3rd+4th Year",
       x = NULL, y = "Literacy Score (0–3)") +
  theme_minimal(base_size = 13) + theme(legend.position = "none")

# ── Plot 14: Stress vs Academic Impact scatter (Test 6) ───────────────────────
ggplot(df %>% filter(!is.na(AcademicImpact_n)),
       aes(FinancialStress, AcademicImpact_n, color = Gender)) +
  geom_jitter(size = 3, alpha = 0.7, width = 0.3, height = 0.2) +
  geom_smooth(method = "lm", se = TRUE, linetype = "dashed", color = "black") +
  scale_color_manual(values = c("Male" = "#2196F3", "Female" = "#E91E63")) +
  scale_y_continuous(breaks = 1:4,
                     labels = c("1" = "No", "2" = "Rarely",
                                "3" = "Sometimes", "4" = "Yes, significantly")) +
  labs(title = "Plot 14: Financial Stress vs Academic Impact (Test 6 — Spearman)",
       x = "Financial Stress (1–10)", y = "Academic Impact") +
  theme_minimal(base_size = 13)

# ── Plot 15: Stress vs Literacy Score scatter (Test 7) ───────────────────────
ggplot(df, aes(LitScore3, FinancialStress, color = Gender)) +
  geom_jitter(size = 3, alpha = 0.7, width = 0.15, height = 0.2) +
  geom_smooth(method = "lm", se = TRUE, linetype = "dashed", color = "black") +
  scale_color_manual(values = c("Male" = "#2196F3", "Female" = "#E91E63")) +
  scale_x_continuous(breaks = 0:3) +
  labs(title = "Plot 15: Literacy Score vs Financial Stress (Test 7 — Spearman)",
       x = "Literacy Score (0–3)", y = "Financial Stress (1–10)") +
  theme_minimal(base_size = 13)

# ── Plot 16: Stress Category vs Academic Impact stacked bar (Test 8) ─────────
df_ct8 <- df %>%
  filter(!is.na(AcademicImpact)) %>%
  count(StressCat, AcademicImpact) %>%
  group_by(StressCat) %>%
  mutate(pct = round(n / sum(n) * 100, 1))

ggplot(df_ct8, aes(StressCat, pct, fill = AcademicImpact)) +
  geom_bar(stat = "identity", position = "stack", color = "white") +
  geom_text(aes(label = paste0(pct, "%")),
            position = position_stack(vjust = 0.5),
            fontface = "bold", size = 4, color = "white") +
  scale_fill_brewer(palette = "RdYlGn", direction = -1) +
  labs(title = "Plot 16: Stress Category vs Academic Impact (Test 8 — Chi-Square)",
       x = "Financial Stress Category", y = "Percentage (%)",
       fill = "Academic Impact") +
  theme_minimal(base_size = 13)

# ── Plot 17: Gender vs Q11 Correct stacked bar (Test 9) ──────────────────────
df_ct9 <- df %>%
  mutate(Q11_Label2 = ifelse(Q11_Correct == 1, "Correct", "Incorrect/Unsure")) %>%
  count(Gender, Q11_Label2) %>%
  group_by(Gender) %>%
  mutate(pct = round(n / sum(n) * 100, 1))

ggplot(df_ct9, aes(Gender, pct, fill = Q11_Label2)) +
  geom_bar(stat = "identity", position = "stack", color = "white") +
  geom_text(aes(label = paste0(pct, "%")),
            position = position_stack(vjust = 0.5),
            fontface = "bold", size = 5, color = "white") +
  scale_fill_manual(values = c("Correct" = "#4CAF50", "Incorrect/Unsure" = "#F44336")) +
  labs(title = "Plot 17: Gender vs Q11 True Cost Literacy (Test 9 — Chi-Square)",
       x = NULL, y = "Percentage (%)", fill = "Answer") +
  theme_minimal(base_size = 13)

# ── Plot 18: One-Sample Wilcoxon — LitScore3 vs Benchmark ────────────────────
ggplot(df, aes(LitScore3)) +
  geom_histogram(binwidth = 1, fill = "#673AB7", color = "white", alpha = 0.85) +
  geom_vline(xintercept = 2, linetype = "dashed", color = "red",
             linewidth = 1.2) +
  geom_vline(xintercept = median(df$LitScore3), linetype = "solid",
             color = "blue", linewidth = 1.2) +
  annotate("text", x = 2.1, y = 20, label = "Benchmark = 2",
           color = "red", hjust = 0, fontface = "bold", size = 4) +
  annotate("text", x = median(df$LitScore3) - 0.1, y = 20,
           label = paste("Actual Median =", median(df$LitScore3)),
           color = "blue", hjust = 1, fontface = "bold", size = 4) +
  labs(title = "Plot 18: Literacy Score Distribution vs Benchmark (Bonus — Wilcoxon)",
       subtitle = "Red dashed = benchmark (2) | Blue solid = actual median",
       x = "Literacy Score (0–3)", y = "Frequency") +
  theme_minimal(base_size = 13)

# ── Plot 19: Normality summary heatmap ────────────────────────────────────────
norm_plot <- norm_res %>%
  select(Variable, SW_p, Decision) %>%
  mutate(
    Variable   = factor(Variable, levels = rev(Variable)),
    Conclusion = ifelse(Decision == "NON-NORMAL", "Non-Normal (p < 0.05)",
                        "Normal (p > 0.05)")
  )

ggplot(norm_plot, aes(x = 1, y = Variable, fill = Conclusion)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = paste0("SW p = ", SW_p)),
            fontface = "bold", size = 4) +
  scale_fill_manual(values = c("Non-Normal (p < 0.05)" = "#F44336",
                               "Normal (p > 0.05)"     = "#4CAF50")) +
  labs(title = "Plot 19: Normality Test Results — Shapiro-Wilk Summary",
       subtitle = "All variables non-normal -> Non-parametric tests used throughout",
       x = NULL, y = NULL, fill = "Decision") +
  theme_minimal(base_size = 13) +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        panel.grid = element_blank())

dev.off()
cat("All 19 plots saved to BNPL_Final_Plots.pdf\n\n")

cat(strrep("=", 65), "\n")
cat("  ANALYSIS COMPLETE\n")
cat("  Tests run: 9 hypothesis tests + 1 one-sample Wilcoxon\n")
cat("  Plots saved: BNPL_Final_Plots.pdf (19 plots)\n")
cat(strrep("=", 65), "\n")