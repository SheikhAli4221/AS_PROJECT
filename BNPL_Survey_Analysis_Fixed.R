# =============================================================================
# DEBT NORMALIZATION & BNPL CULTURE SURVEY — APPLIED STATISTICS PROJECT
# =============================================================================
# Analysis Pipeline:
#   1. Data Loading & Cleaning
#   2. Exploratory Data Analysis (EDA)
#   3. Normality Testing
#   4. Top 5 Parametric / Non-Parametric Hypothesis Tests (Bonferroni Adjusted)
# =============================================================================

# ── 0. INSTALL & LOAD PACKAGES ──────────────────────────────────────────────
pkgs <- c("readxl","dplyr","ggplot2","tidyr","forcats","nortest",
          "rstatix","ggpubr","scales","gridExtra")
for (p in pkgs) {
  if (!requireNamespace(p, quietly=TRUE))
    install.packages(p, repos="https://cloud.r-project.org", quiet=TRUE)
  suppressPackageStartupMessages(library(p, character.only=TRUE))
}

# Manual skewness / kurtosis (avoids 'moments' package dependency)
skewness <- function(x, na.rm=TRUE) {
  x <- if(na.rm) x[!is.na(x)] else x
  n <- length(x); m <- mean(x); s <- sd(x)
  sum((x-m)^3) / (n*s^3)
}
kurtosis <- function(x, na.rm=TRUE) {
  x <- if(na.rm) x[!is.na(x)] else x
  n <- length(x); m <- mean(x); s <- sd(x)
  sum((x-m)^4) / (n*s^4)
}

cat("All packages loaded.\n\n")

# ── 1. DATA LOADING & CLEANING ───────────────────────────────────────────────
df_raw <- read_excel("Debt_Normalization___BNPL_Culture_Survey__Responses_.xlsx")

names(df_raw) <- c(
  "Timestamp","Gender","YearOfStudy","Income","ExpenseManager",
  "BNPLUsage","ActiveInstallments","MonthlyPaymentAmt","PurchaseTypes",
  "MissedPayment","FriendsBNPL","TrueCostQ","TrueCostReason",
  "DebtRatioCalc","ExpertRuleKnowledge","MissedPaymentConsequence",
  "D1_SmartWay","D2_TotalCostDontMatter","D3_AlwaysCalc",
  "D4_MultipleRisky","D5_ComfortableNew",
  "SocialPressure","PeerInfluence","DebtAttitude",
  "FinancialStress","AcademicImpact","Extra"
)

cat(sprintf("Dataset: %d rows x %d columns\n\n", nrow(df_raw), ncol(df_raw)))

# ── 1a. Encode Likert items as numeric 1–5 ──────────────────────────────────
likert_cols <- c("D1_SmartWay","D2_TotalCostDontMatter","D3_AlwaysCalc",
                 "D4_MultipleRisky","D5_ComfortableNew")

extract_likert <- function(x) {
  suppressWarnings(as.numeric(sub("^([0-9]+).*","\\1",as.character(x))))
}

df <- df_raw %>% mutate(across(all_of(likert_cols), extract_likert))

# ── 1b. Ordinal / categorical encoding ─────────────────────────────────────
df <- df %>% mutate(
  Gender_n = ifelse(Gender=="Male",1,0),
  YearOfStudy_n = case_when(
    YearOfStudy=="1st Year"~1, YearOfStudy=="2nd Year"~2,
    YearOfStudy=="3rd Year"~3, YearOfStudy=="4th Year or above"~4,
    TRUE~NA_real_),
  Income_n = case_when(
    Income=="Less than Rs. 5,000"~1, Income=="Rs. 5,000 \u2013 15,000"~2,
    Income=="Rs. 15,000 \u2013 30,000"~3, Income=="Rs. 30,000 \u2013 50,000"~4,
    Income=="More than Rs. 50,000"~5, TRUE~NA_real_),
  BNPLUsage_n = case_when(
    BNPLUsage=="No, never considered it"~1,
    BNPLUsage=="No, but I have considered it"~2,
    BNPLUsage=="Yes, once or twice"~3,
    BNPLUsage=="Yes, multiple times"~4, TRUE~NA_real_),
  SocialPressure_n = case_when(
    SocialPressure=="No pressure at all"~1, SocialPressure=="Slight pressure"~2,
    SocialPressure=="Some pressure"~3, SocialPressure=="Significant pressure"~4,
    TRUE~NA_real_),
  DebtAttitude_n = case_when(
    DebtAttitude=="Very uncomfortable \u2014 I avoid it completely"~1,
    DebtAttitude=="Somewhat uncomfortable"~2,
    DebtAttitude=="No strong feelings"~3,
    DebtAttitude=="Neutral \u2014 it is a normal tool if managed well"~4,
    DebtAttitude=="Comfortable \u2014 debt is how you get things you cannot afford immediately"~5,
    TRUE~NA_real_),
  AcademicImpact_n = case_when(
    AcademicImpact=="No"~1, AcademicImpact=="Rarely"~2,
    AcademicImpact=="Sometimes"~3, AcademicImpact=="Yes, significantly"~4,
    TRUE~NA_real_),
  FinancialStress  = as.numeric(FinancialStress),
  DebtNormScore    = D1_SmartWay + D2_TotalCostDontMatter + D5_ComfortableNew,
  FinLitScore      = D3_AlwaysCalc + D4_MultipleRisky,
  TrueCostCorrect  = ifelse(grepl("Rs. 8,000 more", TrueCostQ, fixed=TRUE),1,0)
)

cat("Missing values in key variables:\n")
key_vars <- c("FinancialStress","DebtNormScore","FinLitScore",
              "D1_SmartWay","D2_TotalCostDontMatter","D3_AlwaysCalc",
              "D4_MultipleRisky","D5_ComfortableNew","BNPLUsage_n",
              "SocialPressure_n","DebtAttitude_n","Income_n")
print(colSums(is.na(df[,key_vars])))
cat("\n")

# ══════════════════════════════════════════════════════════════════════════════
# 2. EXPLORATORY DATA ANALYSIS
# ══════════════════════════════════════════════════════════════════════════════
cat("══════════════════════════════════════════════\n")
cat("  SECTION 2 — EXPLORATORY DATA ANALYSIS\n")
cat("══════════════════════════════════════════════\n\n")

continuous_vars <- c("FinancialStress","DebtNormScore","FinLitScore",
                     "D1_SmartWay","D2_TotalCostDontMatter","D3_AlwaysCalc",
                     "D4_MultipleRisky","D5_ComfortableNew")

cat("── Descriptive Statistics ──────────────────────────────────────────\n")
desc_stats <- df %>%
  select(all_of(continuous_vars)) %>%
  pivot_longer(everything(), names_to="Variable", values_to="Value") %>%
  group_by(Variable) %>%
  summarise(
    N        = sum(!is.na(Value)),
    Mean     = round(mean(Value,na.rm=TRUE),3),
    SD       = round(sd(Value,na.rm=TRUE),3),
    Median   = round(median(Value,na.rm=TRUE),3),
    Min      = min(Value,na.rm=TRUE),
    Max      = max(Value,na.rm=TRUE),
    Skewness = round(skewness(Value),3),
    Kurtosis = round(kurtosis(Value),3),
    .groups="drop"
  )
print(as.data.frame(desc_stats))
cat("\n")

cat("── Frequency Tables ────────────────────────────────────────────────\n")
freq_table <- function(x, label) {
  tbl <- table(x); pct <- round(prop.table(tbl)*100,1)
  cat(paste0("\n  ",label,"\n"))
  print(data.frame(Category=names(tbl), Count=as.vector(tbl),
                   Percent=as.vector(pct)), row.names=FALSE)
}
freq_table(df$Gender,        "Gender")
freq_table(df$YearOfStudy,   "Year of Study")
freq_table(df$Income,        "Monthly Income (PKR)")
freq_table(df$BNPLUsage,     "BNPL Usage")
freq_table(df$SocialPressure,"Social Pressure")
freq_table(df$DebtAttitude,  "Debt Attitude")
freq_table(df$AcademicImpact,"Academic Impact from Financial Stress")

cat("\n── Cross-tab: Gender × BNPL Usage ──────────────────────────────────\n")
print(table(df$Gender, df$BNPLUsage))

cat(sprintf("\n── True Cost Literacy: Correct=%d  Wrong/Unsure=%d (of %d)\n\n",
            sum(df$TrueCostCorrect,na.rm=TRUE),
            sum(!df$TrueCostCorrect,na.rm=TRUE), nrow(df)))

# ── PLOTS ────────────────────────────────────────────────────────────────────
cat("── Saving plots to: BNPL_EDA_Plots.pdf ────────────────────────────\n\n")
pdf("BNPL_EDA_Plots.pdf", width=11, height=8.5)

# 1. Gender & Year
p1 <- ggplot(df, aes(Gender, fill=Gender)) +
  geom_bar(color="white", width=0.6) +
  geom_text(stat="count", aes(label=after_stat(count)), vjust=-0.4, fontface="bold") +
  scale_fill_manual(values=c("Male"="#2196F3","Female"="#E91E63")) +
  labs(title="1. Gender Distribution", x=NULL, y="Count") +
  theme_minimal(base_size=13) + theme(legend.position="none")

p2 <- ggplot(df, aes(fct_infreq(YearOfStudy), fill=YearOfStudy)) +
  geom_bar(color="white", width=0.6) +
  geom_text(stat="count", aes(label=after_stat(count)), vjust=-0.4, fontface="bold") +
  scale_fill_brewer(palette="Set2") +
  labs(title="2. Year of Study", x=NULL, y="Count") +
  theme_minimal(base_size=13) + theme(legend.position="none",
    axis.text.x=element_text(angle=15,hjust=1))
grid.arrange(p1, p2, ncol=2)

# 2. Income
ggplot(df, aes(factor(Income_n), fill=factor(Income_n))) +
  geom_bar(color="white") +
  geom_text(stat="count", aes(label=after_stat(count)), vjust=-0.4, fontface="bold") +
  scale_x_discrete(labels=c("1"="<5k","2"="5–15k","3"="15–30k","4"="30–50k","5"=">50k")) +
  scale_fill_brewer(palette="Blues") +
  labs(title="3. Monthly Income (PKR)", x="Income Bracket", y="Count") +
  theme_minimal(base_size=13) + theme(legend.position="none")

# 3. BNPL Usage
ggplot(df, aes(fct_rev(fct_infreq(BNPLUsage)), fill=BNPLUsage)) +
  geom_bar(color="white") + coord_flip() +
  geom_text(stat="count", aes(label=after_stat(count)), hjust=-0.2, fontface="bold") +
  scale_fill_brewer(palette="Set3") +
  labs(title="4. BNPL / Installment Usage", x=NULL, y="Count") +
  theme_minimal(base_size=12) + theme(legend.position="none")

# 4. Financial Stress histogram + QQ
p5a <- ggplot(df, aes(FinancialStress)) +
  geom_histogram(binwidth=1, fill="#FF5722", color="white", alpha=0.85) +
  labs(title="5a. Financial Stress (1–10)", x="Stress Level", y="Freq") +
  theme_minimal(base_size=13)
p5b <- ggplot(df, aes(sample=FinancialStress)) +
  stat_qq(color="#FF5722", size=2) + stat_qq_line(linetype="dashed") +
  labs(title="5b. Q-Q: Financial Stress") + theme_minimal(base_size=13)
grid.arrange(p5a, p5b, ncol=2)

# 5. Debt Norm Score
p6a <- ggplot(df, aes(DebtNormScore)) +
  geom_histogram(binwidth=1, fill="#9C27B0", color="white", alpha=0.85) +
  labs(title="6a. Debt Normalisation Score (3–15)", x="Score", y="Freq") +
  theme_minimal(base_size=13)
p6b <- ggplot(df, aes(sample=DebtNormScore)) +
  stat_qq(color="#9C27B0", size=2) + stat_qq_line(linetype="dashed") +
  labs(title="6b. Q-Q: Debt Norm Score") + theme_minimal(base_size=13)
grid.arrange(p6a, p6b, ncol=2)

# 6. Financial Literacy Score
p7a <- ggplot(df, aes(FinLitScore)) +
  geom_histogram(binwidth=1, fill="#009688", color="white", alpha=0.85) +
  labs(title="7a. Financial Literacy Score (2–10)", x="Score", y="Freq") +
  theme_minimal(base_size=13)
p7b <- ggplot(df, aes(sample=FinLitScore)) +
  stat_qq(color="#009688", size=2) + stat_qq_line(linetype="dashed") +
  labs(title="7b. Q-Q: Fin Literacy Score") + theme_minimal(base_size=13)
grid.arrange(p7a, p7b, ncol=2)

# 7. Likert boxplots
df_lik <- df %>% select(all_of(likert_cols)) %>%
  pivot_longer(everything(), names_to="Item", values_to="Score") %>%
  mutate(Item=recode(Item,
    D1_SmartWay="D1\nSmart Way",
    D2_TotalCostDontMatter="D2\nTotal Cost\nDoesn't Matter",
    D3_AlwaysCalc="D3\nAlways\nCalculate",
    D4_MultipleRisky="D4\nMultiple\nRisky",
    D5_ComfortableNew="D5\nComfortable\nNew"))
ggplot(df_lik, aes(Item, Score, fill=Item)) +
  geom_boxplot(alpha=0.7, outlier.color="red", width=0.5) +
  stat_summary(fun=mean, geom="point", shape=18, size=3, color="black") +
  scale_fill_brewer(palette="Set2") +
  scale_y_continuous(breaks=1:5, labels=c("1\n(SD)","2","3\n(N)","4","5\n(SA)")) +
  labs(title="8. Likert Items D1–D5", subtitle="Diamond=Mean | Box=IQR",
       x=NULL, y="Score") +
  theme_minimal(base_size=13) + theme(legend.position="none")

# 8. Debt Norm by Gender
ggplot(df, aes(Gender, DebtNormScore, fill=Gender)) +
  geom_boxplot(alpha=0.7, outlier.shape=21) +
  geom_jitter(width=0.15, alpha=0.5, size=1.5) +
  scale_fill_manual(values=c("Male"="#2196F3","Female"="#E91E63")) +
  labs(title="9. Debt Normalisation Score by Gender", x=NULL, y="Score") +
  theme_minimal(base_size=13) + theme(legend.position="none")

# 9. Financial Stress by BNPL Usage
ggplot(df %>% filter(!is.na(BNPLUsage_n)),
       aes(factor(BNPLUsage_n), FinancialStress, fill=factor(BNPLUsage_n))) +
  geom_boxplot(alpha=0.7) + geom_jitter(width=0.12, alpha=0.4, size=1.5) +
  scale_fill_brewer(palette="Oranges") +
  scale_x_discrete(labels=c("1"="Never\nConsidered","2"="Considered\nOnly",
                             "3"="Used\n1-2x","4"="Used\nMultiple")) +
  labs(title="10. Financial Stress by BNPL Usage", x="BNPL Usage",
       y="Financial Stress (1–10)") +
  theme_minimal(base_size=13) + theme(legend.position="none")

# 10. Social Pressure heatmap
cross_tab <- df %>%
  filter(!is.na(SocialPressure_n), !is.na(DebtAttitude_n)) %>%
  count(SocialPressure, DebtAttitude) %>%
  mutate(
    SP = factor(SocialPressure,
      levels=c("No pressure at all","Slight pressure","Some pressure","Significant pressure")),
    DA = factor(DebtAttitude,
      levels=c("Very uncomfortable \u2014 I avoid it completely",
               "Somewhat uncomfortable","No strong feelings",
               "Neutral \u2014 it is a normal tool if managed well",
               "Comfortable \u2014 debt is how you get things you cannot afford immediately"))
  )
ggplot(cross_tab, aes(SP, DA, fill=n)) +
  geom_tile(color="white", linewidth=0.5) +
  geom_text(aes(label=n), fontface="bold", size=4) +
  scale_fill_gradient(low="#FFF9C4", high="#F44336") +
  scale_x_discrete(labels=function(x) stringr::str_wrap(x,10)) +
  scale_y_discrete(labels=function(x) stringr::str_wrap(x,22)) +
  labs(title="11. Social Pressure × Debt Attitude Heatmap",
       x="Social Pressure", y="Debt Attitude", fill="Count") +
  theme_minimal(base_size=11) + theme(axis.text.x=element_text(angle=20,hjust=1))

# 11. Scatter: Debt Norm vs Financial Stress
ggplot(df, aes(DebtNormScore, FinancialStress, color=Gender)) +
  geom_jitter(size=2.5, alpha=0.7, width=0.2, height=0.2) +
  geom_smooth(method="lm", se=TRUE, linetype="dashed") +
  scale_color_manual(values=c("Male"="#2196F3","Female"="#E91E63")) +
  labs(title="12. Debt Normalisation Score vs Financial Stress",
       x="Debt Normalisation Score (3–15)", y="Financial Stress (1–10)") +
  theme_minimal(base_size=13)

# 12. True Cost by Gender (stacked bar)
df_tc <- df %>% mutate(TCLabel=ifelse(TrueCostCorrect==1,"Correct","Incorrect/Unsure"))
ggplot(df_tc, aes(Gender, fill=TCLabel)) +
  geom_bar(position="fill", color="white") +
  scale_y_continuous(labels=percent_format()) +
  scale_fill_manual(values=c("Correct"="#4CAF50","Incorrect/Unsure"="#F44336")) +
  labs(title="13. True Cost Literacy by Gender",
       x=NULL, y="Proportion", fill="Answer") +
  theme_minimal(base_size=13)

dev.off()
cat("Plots saved to BNPL_EDA_Plots.pdf\n\n")

# ══════════════════════════════════════════════════════════════════════════════
# 3. NORMALITY TESTING
# ══════════════════════════════════════════════════════════════════════════════
cat("══════════════════════════════════════════════\n")
cat("  SECTION 3 — NORMALITY TESTING\n")
cat("══════════════════════════════════════════════\n\n")
cat("  Shapiro-Wilk (n<50): H0 = data is normal\n")
cat("  Lilliefors KS test:  supplementary check\n\n")

norm_vars <- continuous_vars
norm_res  <- data.frame()
for (v in norm_vars) {
  x <- na.omit(df[[v]])
  sw  <- shapiro.test(x)
  lil <- lillie.test(x)
  norm_res <- rbind(norm_res, data.frame(
    Variable = v, N = length(x),
    SW_W  = round(sw$statistic,4), SW_p  = round(sw$p.value,4),
    Lil_D = round(lil$statistic,4), Lil_p = round(lil$p.value,4),
    Skew  = round(skewness(x),3),  Kurt  = round(kurtosis(x),3),
    Normal = ifelse(sw$p.value>0.05,"YES","NO"),
    stringsAsFactors=FALSE))
}
print(norm_res, row.names=FALSE)

cat("\n  p > 0.05  => Normal (parametric OK)\n")
cat("  p <= 0.05 => Non-normal (use non-parametric)\n\n")

# ══════════════════════════════════════════════════════════════════════════════
# 4. HYPOTHESIS TESTS (TOP 5 SELECTED — BONFERRONI ADJUSTED)
# ══════════════════════════════════════════════════════════════════════════════
cat("══════════════════════════════════════════════\n")
cat("  SECTION 4 — HYPOTHESIS TESTS (TOP 5)\n")
cat("  Bonferroni Adjusted Alpha Threshold: 0.01\n")
cat("══════════════════════════════════════════════\n\n")

alpha_adj <- 0.01  # 0.05 / 5 tests 

section_header <- function(n, title, H0, H1) {
  cat(sprintf("\n%s\n", strrep("─",60)))
  cat(sprintf("  TEST %s: %s\n", n, title))
  cat(sprintf("  H0: %s\n  H1: %s\n\n", H0, H1))
}

# ─── TEST 1: Kruskal-Wallis — Financial Stress ~ BNPL Usage ──────────────
section_header("1","Kruskal-Wallis Test (Financial Stress across BNPL Usage Groups)",
  "Financial Stress is equal across all BNPL usage groups.",
  "Financial Stress differs across at least two BNPL usage groups.")

kw1 <- kruskal.test(FinancialStress ~ factor(BNPLUsage_n), data=df)
cat(sprintf("  chi2=%.4f | df=%d | p=%.4f\n",
            kw1$statistic, kw1$parameter, kw1$p.value))
df %>% filter(!is.na(BNPLUsage_n),!is.na(FinancialStress)) %>%
  group_by(BNPLUsage_n) %>%
  summarise(n=n(), Median=median(FinancialStress),
            Mean=round(mean(FinancialStress),2), .groups="drop") %>%
  mutate(Label=c("Never considered","Considered only","Used 1-2x","Used multiple")[BNPLUsage_n]) %>%
  print()

if (kw1$p.value < alpha_adj) {
  cat("  RESULT: SIGNIFICANT — Reject H0 at adjusted alpha = 0.01. Running Dunn Post-Hoc Test:\n\n")
  dunn1 <- df %>% filter(!is.na(BNPLUsage_n),!is.na(FinancialStress)) %>%
    dunn_test(FinancialStress~factor(BNPLUsage_n), p.adjust.method="bonferroni")
  print(dunn1)
} else { 
  cat(sprintf("  RESULT: NOT significant at adjusted alpha = 0.01 (p = %.4f > 0.01). Fail to reject H0.\n", kw1$p.value)) 
}

# ─── TEST 2: Spearman — Social Pressure ↔ Debt Normalisation ─────────────
section_header("2","Spearman Rank Correlation (Social Pressure vs Debt Normalization)",
  "No monotonic relationship between Social Pressure and Debt Normalisation.",
  "Higher Social Pressure is positively correlated with Debt Normalisation.")

sp2 <- cor.test(df$SocialPressure_n, df$DebtNormScore, method="spearman", exact=FALSE)
cat(sprintf("  rho=%.4f | S=%.2f | p=%.4f\n", sp2$estimate, sp2$statistic, sp2$p.value))

if (sp2$p.value < alpha_adj) {
  cat(sprintf("  RESULT: SIGNIFICANT (%s correlation) at alpha = 0.01. H0 rejected.\n",
          ifelse(sp2$estimate>0,"positive","negative")))
} else { 
  cat(sprintf("  RESULT: NOT significant at adjusted alpha = 0.01 (p = %.4f > 0.01). Fail to reject H0.\n", sp2$p.value)) 
}

# ─── TEST 3: Spearman — Financial Stress ↔ Debt Attitude ─────────────────
section_header("3","Spearman Correlation (Financial Stress vs Debt Attitude)",
  "No relationship between Financial Stress and Debt Attitude.",
  "Financial Stress is associated with Debt Attitude mindset.")

sp3 <- cor.test(df$FinancialStress, df$DebtAttitude_n, method="spearman", exact=FALSE)
cat(sprintf("  rho=%.4f | S=%.2f | p=%.4f\n", sp3$estimate, sp3$statistic, sp3$p.value))

if (sp3$p.value < alpha_adj) {
  cat("  RESULT: SIGNIFICANT at alpha = 0.01. H0 rejected.\n")
} else { 
  cat(sprintf("  RESULT: NOT significant at adjusted alpha = 0.01 (p = %.4f > 0.01). Fail to reject H0.\n", sp3$p.value)) 
}

# ─── TEST 4: Chi-Square / Fisher — Gender × True Cost Literacy ───────────
section_header("4","Chi-Square / Fisher's Exact Test (Gender vs Financial Literacy)",
  "Financial literacy (True Cost Q) is independent of gender.",
  "True Cost literacy differs between genders.")

ct4 <- table(df$Gender, df$TrueCostCorrect)
colnames(ct4) <- c("Wrong/Unsure","Correct")
cat("  Contingency Table:\n"); print(ct4)
exp4 <- suppressWarnings(chisq.test(ct4)$expected)
cat("\n  Expected counts:\n"); print(round(exp4,2))

if (any(exp4<5)) {
  cat("\n  Low expected counts (< 5) detected => Preferring Fisher's Exact Test\n")
  ft4 <- fisher.test(ct4)
  cat(sprintf("  OR=%.3f | p=%.4f\n", ft4$estimate, ft4$p.value))
  if (ft4$p.value < alpha_adj) {
    cat("  RESULT: SIGNIFICANT at alpha = 0.01. H0 rejected.\n")
  } else { cat(sprintf("  RESULT: NOT significant at adjusted alpha = 0.01 (p = %.4f). Fail to reject H0.\n", ft4$p.value)) }
} else {
  cs4 <- chisq.test(ct4, correct=FALSE)
  cat(sprintf("\n  chi2=%.4f | df=%d | p=%.4f\n",cs4$statistic,cs4$parameter,cs4$p.value))
  if (cs4$p.value < alpha_adj) {
    cat("  RESULT: SIGNIFICANT at alpha = 0.01. H0 rejected.\n")
  } else { cat(sprintf("  RESULT: NOT significant at adjusted alpha = 0.01 (p = %.4f). Fail to reject H0.\n", cs4$p.value)) }
}

# ─── TEST 5: Mann-Whitney U — Debt Normalisation Score ~ Gender ───────────
section_header("5","Mann-Whitney U Test (Debt Normalization Score across Genders)",
  "Median Debt Normalisation Score is equal across genders.",
  "Median Debt Normalisation Score differs between males and females.")

male_dns   <- na.omit(df$DebtNormScore[df$Gender=="Male"])
female_dns <- na.omit(df$DebtNormScore[df$Gender=="Female"])
mw5 <- wilcox.test(male_dns, female_dns, exact=FALSE, conf.int=TRUE)
cat(sprintf("  Male   (n=%d): Median=%.1f, Mean=%.2f\n",
            length(male_dns), median(male_dns), mean(male_dns)))
cat(sprintf("  Female (n=%d): Median=%.1f, Mean=%.2f\n",
            length(female_dns), median(female_dns), mean(female_dns)))
cat(sprintf("  W=%.1f | p=%.4f | 95%%CI=[%.3f,%.3f]\n",
            mw5$statistic, mw5$p.value, mw5$conf.int[1], mw5$conf.int[2]))

if (mw5$p.value < alpha_adj) {
  cat("  RESULT: SIGNIFICANT — Reject H0 at alpha = 0.01. Gender affects Debt Normalisation.\n")
} else { 
  cat(sprintf("  RESULT: NOT significant at adjusted alpha = 0.01 (p = %.4f > 0.01). Fail to reject H0.\n", mw5$p.value)) 
}


# ══════════════════════════════════════════════════════════════════════════════
# 5. SUMMARY TABLE
# ══════════════════════════════════════════════════════════════════════════════
cat(sprintf("\n%s\n", strrep("═",60)))
cat("  SECTION 5 — TESTS SUMMARY (TOP 5 DESIGNED FOR PANEL PRESENTATION)\n")
cat(sprintf("%s\n\n", strrep("═",60)))

summ <- data.frame(
  Test = 1:5,
  Comparison = c(
    "Financial Stress ~ BNPL Usage",
    "Social Pressure x Debt Norm Score",
    "Financial Stress x Debt Attitude",
    "Gender x True Cost Literacy",
    "Debt Norm Score ~ Gender"
  ),
  Test_Used = c(
    "Kruskal-Wallis (non-param)",
    "Spearman rho (non-param)",
    "Spearman rho (non-param)",
    "Chi-Square / Fisher's Exact",
    "Mann-Whitney U (non-param)"
  ),
  Why_Chosen_For_Presentation = c(
    "Demonstrates critical impact of structural choices on health metric (Stress)",
    "Highlights modern external psychosocial drivers on financial behavior",
    "Shows direct interplay between current baseline stress and personal values",
    "Verifies demographic shifts in financial math accuracy profiles",
    "Tests traditional variance indicators against newly normalized scores"
  ),
  stringsAsFactors=FALSE
)
print(summ, row.names=FALSE)

cat(sprintf("\n%s\n", strrep("═",60)))
cat("  ANALYSIS COMPLETE — TOP 5 CHOSEN COMPLETED\n")
cat("  Output Plots Saved: BNPL_EDA_Plots.pdf\n")
cat(sprintf("%s\n", strrep("═",60)))