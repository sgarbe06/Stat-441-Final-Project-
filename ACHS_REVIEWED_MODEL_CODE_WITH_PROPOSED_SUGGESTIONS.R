library(dplyr)
library(car)
library(emmeans)
library(ggplot2)
library(tidyverse)
library(gt)


# Part 1: model specification and variable selection
raw <- read.csv(file.choose())
nrow(raw)                                   # 46869 employees in the file
sum(is.na(raw$Gender))                      # 7406 missing gender



raw <- read.csv(file.choose())

# ==========================================================
# 1. ORIGINAL DATA PREPARATION
# ==========================================================

 dat <- raw |>
   select(-c(First_Name, Middle_Initial, Last_Name)) |>
   mutate(region = case_when(
     City %in% c("HARTFORD","WETHERSFIELD","NEWINGTON","ROCKY HILL",
                 "MANCHESTER","WINDSOR LOCKS","ENFIELD","WEST HARTFORD") ~ "Hartford Metro",
     City %in% c("FARMINGTON","MIDDLETOWN","CHESHIRE","NEW BRITAIN","WATERBURY") ~ "Central CT",
     City %in% c("STORRS","WILLIMANTIC","DANIELSON") ~ "Northeast CT",
     City %in% c("NEW HAVEN","DANBURY","BRIDGEPORT","NORWALK",
                 "STAMFORD","WINSTED","GROTON","NORWICH") ~ "Southern CT",
     TRUE ~ "Other")) |>
   filter(!is.na(Gender), Gender != "", Annual_Rate > 0) |>
   mutate(across(c(Gender, region, Union), factor),
          region = relevel(region, ref = "Central CT"),
          Union  = relevel(Union, ref = "Correctional Officers (NP-4)"),
          lrate  = log(Annual_Rate),
          ot_k   = Overtime / 1000) |>
   filter(!Annual_Rate < 5000)


# ==========================================================
# 2. ALTERNATIVE DATA PREPARATION
# ==========================================================

# Retain employees regardless of gender availability.
# Exclude annual rates below $5,000.
# Keep monetary variables on their original scale.

# Alternative data preparation
dat_2 <- raw |>
  select(-c(First_Name, Middle_Initial, Last_Name)) |>
  filter(Annual_Rate >= 5000) |>
  mutate(across(c(Gender, Union), factor))




# ==========================================================
# 3. PROPOSED ALTERNATIVE MODELS
# ==========================================================

# Original Model — R² ≈ 66.4%
M1 <- lm(lrate ~ Seniority + ot_k + Gender + region + Union, data = dat)
summary(M1)

# Alternative 2 — R² = 75.98%
M2 <- lm(Total_Gross ~ Annual_Rate + Fringe + Seniority, data = dat_2)
summary(M2)

# Alternative 3 — R² = 82.13%
M3 <- lm(Total_Gross ~ Annual_Rate + Fringe + Seniority + Union, data = dat_2)
summary(M3)



`# ==========================================================
# 4. MODEL COMPARISON
# ==========================================================


# Original model comparison
results <- data.frame(
  Model = c("Alternative 1", "Alternative 2"),
  R2 = c(summary(M2)$r.squared,
         summary(M3)$r.squared),
  Adjusted_R2 = c(summary(M1)$adj.r.squared,
                  summary(M2)$adj.r.squared)
)

print(results)

# Test the contribution of Union
anova(M1, M2)


# Proposed alternative models — Total Gross
# Alternative 2: R² = 75.98%
# Alternative 3: R² = 82.13%
# Improvement with Union: +6.15 percentage points

results_2 <- data.frame(
  Model = c("Alternative 2", "Alternative 3"),
  R2 = c(summary(M2)$r.squared,
         summary(M3)$r.squared),
  Adjusted_R2 = c(summary(M2)$adj.r.squared,
                  summary(M3)$adj.r.squared)
)

print(results_2)

# Test the contribution of Union to Total Gross
anova(M2, M3)


# ==========================================================
# 4. MODEL COMPARISON
# ==========================================================

# Original Model — R² = approximately 66.4%
results <- data.frame(
  Model = "Original Model",
  R2 = summary(M1)$r.squared,
  Adjusted_R2 = summary(M1)$adj.r.squared
)

print(results)


# Proposed alternative models — Total Gross
# Alternative 2: R² = 75.98%
# Alternative 3: R² = 82.13%
# Improvement with Union: +6.15 percentage points

results_2 <- data.frame(
  Model = c("Alternative 2", "Alternative 3"),
  R2 = c(summary(M2)$r.squared,
         summary(M3)$r.squared),
  Adjusted_R2 = c(summary(M2)$adj.r.squared,
                  summary(M3)$adj.r.squared)
)

print(results_2)


# Summary of all three models
print(rbind(results, results_2))


# Test the contribution of Union to Total Gross
anova(M2, M3)


# ==========================================================
# 5. R-SQUARED COMPARISON
# ==========================================================

ggplot(results, aes(R2 * 100, Model, fill = Model)) +
  geom_col(width = 0.35) +
  geom_text(aes(label = sprintf("%.2f%%", R2 * 100)),
            hjust = -0.15, size = 4.5) +
  scale_fill_manual(values = c("#3478C4", "#16A34A")) +
  scale_x_continuous(limits = c(0, 100)) +
  labs(title = "Total Gross — Alternative Models",
       x = expression(R^2~"(%)"), y = NULL) +
  theme_minimal() +
  theme(legend.position = "none",
        panel.grid.major.y = element_blank())



####################################################################################################

#Alternative comparison with Orignal

#####################################################################################################333


results <- tibble(
  Model = c(
    "Original Model",
    "Without Union",
    "With Union"
  ),
  R2 = c(0.6640, 0.7598, 0.8213)
) %>%
  mutate(Model = reorder(Model, R2))

ggplot(results, aes(y = Model, color = Model)) +
  geom_segment(
    aes(x = 0, xend = R2 * 100, yend = Model),
    linewidth = 4.5,
    lineend = "round"
  ) +
  geom_text(
    aes(
      x = R2 * 100 + 3,
      label = sprintf("%.2f%%", R2 * 100)
    ),
    color = "grey25",
    hjust = 0,
    size = 4
  ) +
  scale_color_manual(
    values = c(
      "Original Model" = "#94A3B8",
      "Without Union" = "#3478C4",
      "With Union" = "#16A34A"
    )
  ) +
  scale_x_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 25),
    labels = function(x) paste0(x, "%")
  ) +
  labs(
    title = "Regression Models — R² Comparison",
    x = expression(R^2),
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(
      color = "grey92",
      linewidth = 0.25
    ),
    axis.text.y = element_text(size = 11),
    plot.title = element_text(
      face = "bold",
      hjust = 0.5,
      size = 13
    )
  )

ggsave(
  "Regression_Model_Comparison.png",
  width = 7,
  height = 2.8,
  dpi = 300,
  bg = "white"
)


#!!! Personally I prefer Without Union for simplicty of the model, less coeficient easy to explain. 


#nrow(dat)                                   # 39462
#table(dat$region)                           # 4 regions
#table(dat$Gender)
#nlevels(dat$Union)                          # 64 union groups

# models: original (without Union) and final (with Union)
base  <- lm(lrate ~ Seniority + ot_k + Gender + region, data = dat)
final <- lm(lrate ~ Seniority + ot_k + Gender + region + Union, data = dat)
formula(final)
nobs(final)                                 # 39462

s  <- summary(final)
s0 <- summary(base)

# checks
s$r.squared                                 # about 0.664
s0$r.squared                                # about 0.161
anova(base, final)                          # Union improves the fit

# Check: should overtime (ot_k) stay in the model?
final_no_ot <- lm(lrate ~ Seniority + Gender + region + Union, data = dat)
AIC(final, final_no_ot)                     # lower is better; final should be lower
BIC(final, final_no_ot)                     # lower is better; final should be lower
anova(final_no_ot, final)                   # F = 32.09, p < 0.0001

# Part 2: interpretation of coefficients and findings
# coefficients, 95% CIs, and percent change in salary
tab1 <- data.frame(s$coefficients, confint(final))
names(tab1) <- c("Estimate","Std_Error","t_value","p_value","CI_Lower","CI_Upper")
tab1$Pct_Change <- 100*(exp(tab1$Estimate) - 1)
tab1$Pct_Lower  <- 100*(exp(tab1$CI_Lower) - 1)
tab1$Pct_Upper  <- 100*(exp(tab1$CI_Upper) - 1)
tab1_main <- tab1[!grepl("^Union", rownames(tab1)), ]   # leave out the 63 union rows
exp(coef(final)[1])                         # baseline salary in dollars

# Tukey comparisons of region
tuk <- pairs(emmeans(final, ~ region), adjust = "tukey")
tuk_ci <- as.data.frame(confint(tuk))
tuk_ci$Pct_Diff  <- 100*(exp(tuk_ci$estimate) - 1)
tuk_ci$Pct_Lower <- 100*(exp(tuk_ci$lower.CL) - 1)
tuk_ci$Pct_Upper <- 100*(exp(tuk_ci$upper.CL) - 1)
tuk_ci$p.adj     <- as.data.frame(tuk)$p.value

# Part 3: numbering and referencing key figures and tables
cat("\nTable 3.1. Coefficients, 95% CIs, and percent change in salary (union terms omitted)\n")
print(round(tab1_main, 4))

cat("\nTable 3.2. Overall model fit: without Union vs. with Union\n")
print(rbind(
  Without_Union = c(R2 = s0$r.squared, Adj_R2 = s0$adj.r.squared, Residual_SE = s0$sigma, n = nobs(base)),
  With_Union    = c(R2 = s$r.squared,  Adj_R2 = s$adj.r.squared,  Residual_SE = s$sigma,  n = nobs(final))))

cat("\nTable 3.3. Type II tests for each predictor\n")
print(Anova(final, type = 2))

cat("\nTable 3.4. Tukey pairwise comparisons of region (first minus second)\n")
print(tuk_ci[, c("contrast","Pct_Diff","Pct_Lower","Pct_Upper","p.adj")])

# Figure 3.1: residual diagnostics
par(mfrow = c(1, 2))
qqnorm(resid(final), main = "Figure 3.1a. Normal Q-Q plot", cex.main = 0.9)
qqline(resid(final))
plot(fitted(final), resid(final), xlab = "Fitted", ylab = "Residual",
     main = "Figure 3.1b. Residuals vs fitted", cex.main = 0.9)
abline(h = 0)

# Optional: check the one data-error row (rate of about $1,600 but gross pay of about $433,000)
dat |> filter(Annual_Rate < 5000) |> select(Annual_Rate, Total_Gross, Union)
















########################################## Model Assessement ########################################################



# ==========================================================
# 6. MODEL ASSESSMENT — TOTAL GROSS
# ==========================================================

s2 <- summary(M2)
s3 <- summary(M3)

# R-squared, Adjusted R-squared, Residual SE, AIC and BIC

assessment <- tibble(
  Model = c("Without Union", "With Union"),
  R2 = c(s2$r.squared, s3$r.squared),
  Adjusted_R2 = c(s2$adj.r.squared, s3$adj.r.squared),
  Residual_SE = c(s2$sigma, s3$sigma),
  AIC = c(AIC(M2), AIC(M3)),
  BIC = c(BIC(M2), BIC(M3))
)

print(assessment, width = Inf)

# ==========================================================
# 7. TYPE II ANOVA
# ==========================================================

# Tests the contribution of each predictor while
# controlling for all other predictors.

cat("\nType II ANOVA — Without Union\n")
print(car::Anova(M2, type = 2))

cat("\nType II ANOVA — With Union\n")
print(car::Anova(M3, type = 2))

# ==========================================================
# 8. VIF — MULTICOLLINEARITY
# ==========================================================

# VIF measures multicollinearity among predictors.
# GVIF^(1/DF) adjusts for categorical predictors.
# Values above 5 may indicate multicollinearity.

v2 <- car::vif(M2)
v3 <- car::vif(M3)

print(v2)
print(v3)

vif_results <- bind_rows(
  tibble(
    Variable = names(v2),
    VIF = as.numeric(v2),
    Model = "Without Union"
  ),
  tibble(
    Variable = rownames(v3),
    VIF = v3[, 1]^(1 / v3[, 2]),
    Model = "With Union"
  )
)

print(vif_results)

# ==========================================================
# 9. GRAPHIC STYLE
# ==========================================================

colors <- c(
  "Without Union" = "#3478C4",
  "With Union" = "#16A34A"
)

style <- theme_minimal(base_size = 11) +
  theme(
    legend.position = "none",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(
      color = "grey93", linewidth = 0.25
    ),
    plot.title = element_text(
      face = "bold", hjust = 0.5
    ),
    strip.text = element_text(face = "bold")
  )

# ==========================================================
# FIGURE 1 — R2 AND ADJUSTED R2
# ==========================================================

assessment %>%
  select(Model, R2, Adjusted_R2) %>%
  pivot_longer(
    -Model,
    names_to = "Criterion",
    values_to = "Value"
  ) %>%
  ggplot(aes(y = Model, color = Model)) +
  geom_segment(
    aes(x = 0, xend = Value * 100, yend = Model),
    linewidth = 2.5, lineend = "round"
  ) +
  geom_text(
    aes(x = Value * 100,
        label = sprintf("%.2f%%", Value * 100)),
    hjust = -0.4, size = 3.5, color = "grey25"
  ) +
  facet_wrap(~Criterion, ncol = 1) +
  scale_color_manual(values = colors) +
  scale_x_continuous(
    limits = c(0, 110),
    breaks = seq(0, 100, 25),
    labels = function(x) paste0(x, "%")
  ) +
  labs(
    title = "Model Explanatory Power",
    x = NULL, y = NULL
  ) +
  style

# ==========================================================
# FIGURE 2 — VIF COMPARISON
# ==========================================================

ggplot(vif_results, aes(y = Variable, color = Model)) +
  geom_segment(
    aes(x = 0, xend = VIF, yend = Variable),
    linewidth = 2.5, lineend = "round"
  ) +
  geom_text(
    aes(x = VIF, label = sprintf("%.2f", VIF)),
    hjust = -0.5, size = 3.5, color = "grey25"
  ) +
  geom_vline(
    xintercept = 5,
    linetype = "dashed",
    color = "#D97706",
    linewidth = 0.4
  ) +
  facet_wrap(~Model, ncol = 2) +
  scale_color_manual(values = colors) +
  scale_x_continuous(
    limits = c(0, max(6, max(vif_results$VIF) * 1.3))
  ) +
  labs(
    title = "Multicollinearity Comparison",
    x = expression(GVIF^{1/df}),
    y = NULL,
    caption = "Dashed line: indicative threshold of 5"
  ) +
  style

# ==========================================================
# FIGURE 3 — RESIDUAL STANDARD ERROR
# ==========================================================

ggplot(assessment, aes(y = Model, color = Model)) +
  geom_segment(
    aes(x = 0, xend = Residual_SE, yend = Model),
    linewidth = 2.5, lineend = "round"
  ) +
  geom_text(
    aes(x = Residual_SE,
        label = scales::dollar(Residual_SE, accuracy = 1)),
    hjust = -0.3, size = 3.5, color = "grey25"
  ) +
  scale_color_manual(values = colors) +
  scale_x_continuous(
    limits = c(0, max(assessment$Residual_SE) * 1.3),
    labels = scales::label_dollar()
  ) +
  labs(
    title = "Residual Standard Error",
    x = NULL, y = NULL
  ) +
  style

# ==========================================================
# FIGURE 4 — AIC AND BIC
# ==========================================================

assessment %>%
  select(Model, AIC, BIC) %>%
  pivot_longer(
    -Model,
    names_to = "Criterion",
    values_to = "Value"
  ) %>%
  ggplot(aes(y = Model, color = Model)) +
  geom_segment(
    aes(x = 0, xend = Value, yend = Model),
    linewidth = 2.5, lineend = "round"
  ) +
  geom_text(
    aes(x = Value,
        label = scales::comma(Value, accuracy = 1)),
    hjust = -0.25, size = 3.5, color = "grey25"
  ) +
  facet_wrap(~Criterion, ncol = 1) +
  scale_color_manual(values = colors) +
  scale_x_continuous(
    limits = c(0, max(assessment$AIC, assessment$BIC) * 1.3),
    labels = scales::label_comma()
  ) +
  labs(
    title = "AIC and BIC Comparison",
    x = NULL, y = NULL
  ) +
  style


##########################################################33




# ==========================================================
# TYPE II ANOVA — FORMATTED TABLES
# ==========================================================

# install.packages(c("gt", "webshot2"))

library(gt)

dir.create("models_stat_images", showWarnings = FALSE)

# Function to create beautiful ANOVA tables

anova_table <- function(model, title, color) {
  
  car::Anova(model, type = 2) %>%
    as.data.frame() %>%
    tibble::rownames_to_column("Predictor") %>%
    gt() %>%
    
    tab_header(
      title = md(paste0("**", title, "**")),
      subtitle = "Response variable: Total Gross"
    ) %>%
    
    cols_label(
      Predictor = "Predictor",
      `Sum Sq` = "Sum of Squares",
      Df = "DF",
      `F value` = "F-statistic",
      `Pr(>F)` = "P-value"
    ) %>%
    
    fmt_number(
      columns = `Sum Sq`,
      decimals = 0
    ) %>%
    
    fmt_number(
      columns = `F value`,
      decimals = 2
    ) %>%
    
    fmt(
      columns = `Pr(>F)`,
      fns = function(x) {
        ifelse(x < 0.001, "< 0.001", sprintf("%.4f", x))
      }
    ) %>%
    
    sub_missing(missing_text = "—") %>%
    
    tab_style(
      style = list(
        cell_fill(color = color),
        cell_text(color = "white", weight = "bold")
      ),
      locations = cells_column_labels()
    ) %>%
    
    tab_style(
      style = cell_text(weight = "bold"),
      locations = cells_body(columns = Predictor)
    ) %>%
    
    opt_row_striping() %>%
    
    tab_options(
      table.font.names = "Times New Roman",
      table.font.size = px(16),
      heading.title.font.size = px(21),
      heading.subtitle.font.size = px(15),
      data_row.padding = px(12),
      table.width = px(850),
      table.border.top.color = color,
      table.border.bottom.color = color
    )
}

# ==========================================================
# TABLE 1 — WITHOUT UNION
# ==========================================================

ANOVA_M2 <- anova_table(
  M2,
  "Type II ANOVA — Without Union",
  "#3478C4"
)

ANOVA_M2

gtsave(
  ANOVA_M2,
  "models_stat_images/ANOVA_Without_Union.png",
  zoom = 3
)

# ==========================================================
# TABLE 2 — WITH UNION
# ==========================================================

ANOVA_M3 <- anova_table(
  M3,
  "Type II ANOVA — With Union",
  "#16A34A"
)

ANOVA_M3

gtsave(
  ANOVA_M3,
  "models_stat_images/ANOVA_With_Union.png",
  zoom = 3
)
































































































































