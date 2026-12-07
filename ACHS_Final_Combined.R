# ==========================================================
# ACHS FINAL PROJECT — Connecticut State Employee Payroll
# Arni, Carter, Hermela and Sydney
# Combined analysis: run from top to bottom in RStudio.
# ==========================================================
# Install once if needed:
# install.packages(c("tidyverse", "car", "emmeans", "scales", "patchwork", "gridExtra", "gt", "webshot2"))
library(tidyverse)
library(car)
library(emmeans)
library(scales)
library(patchwork)
library(gridExtra)
library(grid)
library(gt)

# 1. Import and prepare data
raw <- read.csv(if (file.exists("ACHS_Data.csv")) "ACHS_Data.csv" else file.choose(),
                colClasses = c("EmplId.Empl.Rcd" = "character"))
cat("Input rows:", nrow(raw), "\n")
cat("Missing gender:", sum(is.na(raw$Gender) | raw$Gender == ""), "\n")
prepared <- raw |>
  dplyr::select(-any_of(c("First_Name", "Middle_Initial", "Last_Name"))) |>
  mutate(region = case_when(
    City %in% c("HARTFORD","WETHERSFIELD","NEWINGTON","ROCKY HILL",
                "MANCHESTER","WINDSOR LOCKS","ENFIELD","WEST HARTFORD") ~ "Hartford Metro",
    City %in% c("FARMINGTON","MIDDLETOWN","CHESHIRE","NEW BRITAIN","WATERBURY") ~ "Central CT",
    City %in% c("STORRS","WILLIMANTIC","DANIELSON") ~ "Northeast CT",
    City %in% c("NEW HAVEN","DANBURY","BRIDGEPORT","NORWALK",
                "STAMFORD","WINSTED","GROTON","NORWICH") ~ "Southern CT",
    TRUE ~ "Other"))
if ("EmplId.Empl.Rcd" %in% names(prepared)) {
  prepared <- prepared |> mutate(Empl_ID = substr(EmplId.Empl.Rcd, 1, 16),
                                  empl_rcd = substr(EmplId.Empl.Rcd, 17, 32))
}
# Inspect excluded low-rate records before filtering.
print(prepared |> filter(Annual_Rate < 5000) |> dplyr::select(Annual_Rate, Total_Gross, Union))
dat <- prepared |>
  filter(!is.na(Gender), Gender != "", Annual_Rate >= 5000) |>
  mutate(across(c(Gender, region, Union), factor),
         lrate = log(Annual_Rate), ot_k = Overtime / 1000) |>
  filter(if_all(c(lrate, Seniority, ot_k, Gender, region, Union), ~ !is.na(.x))) |>
  droplevels() |>
  mutate(region = relevel(region, ref = "Central CT"),
         Union = relevel(Union, ref = "Correctional Officers (NP-4)"))
dat <- as.data.frame(dat)

# 2. Annual-rate regression models (same complete-case sample)
nrow(dat)                                   # 39462
table(dat$region)                           # 4 regions
table(dat$Gender)
nlevels(dat$Union)                          # 64 union groups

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
print(car::Anova(final, type = 2))

cat("\nTable 3.4. Tukey pairwise comparisons of region (first minus second)\n")
print(tuk_ci[, c("contrast","Pct_Diff","Pct_Lower","Pct_Upper","p.adj")])

# 3. Residual diagnostics and department check (Carter)
par(mfrow = c(1, 3))
plot(final, which = c(1, 2, 3))
par(mfrow = c(1, 1))
print(car::vif(final))
dat$res <- resid(final)
dept_means <- tapply(dat$res, dat$Department, mean, na.rm = TRUE)
cat("Number of departments:", length(dept_means), "\n")
print(summary(dept_means))
print(anova(lm(res ~ Department, data = dat)))
# Department residual differences are a screening check, not proof of independence.
boxplot(lrate ~ region, data = dat, xlab = "Region", ylab = "Log annual salary")

# 4. Exploratory data analysis (Arni)
# ==========================================================
# 1. DATA PREPARATION
# ==========================================================

# Use exactly the observations included in the final model

eda <- dat[
  match(rownames(model.frame(final)), rownames(dat)),
] %>%
  droplevels()

stopifnot(nrow(eda) == nobs(final))

N <- nrow(eda)

cat("Employees:", N, "\n")
cat("Union groups:", nlevels(eda$Union), "\n")
cat("Regions:", nlevels(eda$region), "\n")
cat("Population retained:", round(N / nrow(raw) * 100, 2), "%\n")

# Six largest unions for scatterplot colors

top_unions <- eda %>%
  count(Union, sort = TRUE) %>%
  slice_head(n = 6) %>%
  pull(Union) %>%
  as.character()

eda <- eda %>%
  mutate(
    Union_Group = if_else(
      as.character(Union) %in% top_unions,
      as.character(Union),
      "Other Unions"
    ),
    Union_Group = factor(
      Union_Group,
      levels = c(top_unions, "Other Unions")
    )
  ) %>%
  arrange(desc(Union_Group == "Other Unions"))

# ==========================================================
# 2. COLORS AND COMMON THEME
# ==========================================================

navy   <- "#14254D"
blue   <- "#3478C4"
red    <- "#D94D55"
teal   <- "#0D9488"
orange <- "#E99B35"
purple <- "#8055B5"
green  <- "#73964A"
grey   <- "#B0B0B0"

union_colors <- setNames(
  c(blue, teal, purple, orange, green, "#4CA6A8", grey),
  c(top_unions, "Other Unions")
)

gender_colors <- c(
  "F" = red,
  "M" = blue
)

region_colors <- c(
  "Central CT"     = teal,
  "Hartford Metro" = blue,
  "Northeast CT"   = orange,
  "Southern CT"    = purple,
  "Other" = grey
)

money <- label_dollar(
  scale = 0.001,
  suffix = "K",
  accuracy = 1
)

eda_theme <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold", color = navy, size = 14
    ),
    plot.subtitle = element_text(
      color = "grey40", size = 10
    ),
    axis.title = element_text(
      face = "bold", size = 10
    ),
    axis.text = element_text(
      color = "#374151", size = 10
    ),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = element_text(size = 9),
    plot.title.position = "plot",
    plot.background = element_rect(
      fill = "white", color = NA
    ),
    plot.margin = margin(12, 12, 12, 12)
  )

appendix_theme <- theme(
  plot.title = element_text(
    face = "bold", size = 21, color = navy
  ),
  plot.subtitle = element_text(
    size = 12, color = "grey35"
  ),
  plot.caption = element_text(
    size = 9, color = "grey45"
  ),
  plot.background = element_rect(
    fill = "white", color = NA
  )
)

source_caption <- paste0(
  "Source: Connecticut State Employees Payroll, FY2025",
  " | Regression sample: N = ", comma(N)
)

# ==========================================================
# 3. REUSABLE FUNCTIONS
# ==========================================================

# Skewness

skewness <- function(x) {
  
  x <- x[is.finite(x)]
  
  mean((x - mean(x))^3) /
    mean((x - mean(x))^2)^(3/2)
}

# Descriptive statistics

describe <- function(x) {
  
  x <- x[is.finite(x)]
  
  tibble(
    N = length(x),
    Minimum = min(x),
    Q1 = quantile(x, 0.25),
    Median = median(x),
    Mean = mean(x),
    Q3 = quantile(x, 0.75),
    Maximum = max(x),
    SD = sd(x),
    IQR = IQR(x),
    Skewness = skewness(x)
  )
}

# Small summary table inside a figure

make_table <- function(data, font_size = 11) {
  
  wrap_elements(
    full = tableGrob(
      data,
      rows = NULL,
      theme = ttheme_minimal(
        base_size = font_size,
        padding = unit(c(4, 5), "mm"),
        colhead = list(
          fg_params = list(
            col = "white",
            fontface = "bold"
          ),
          bg_params = list(
            fill = navy,
            col = "white"
          )
        ),
        core = list(
          fg_params = list(
            col = "#263449"
          ),
          bg_params = list(
            fill = rep(
              c("#EAF0F7", "#F8FAFC"),
              length.out = nrow(data)
            ),
            col = "white"
          )
        )
      )
    )
  )
}

# Scatterplots:
# Colors by Union
# Red overall regression line
# Pearson correlation calculated on all valid observations

scatter_union <- function(
    data, x, y, title,
    xlab, ylab,
    dollar_x = FALSE,
    dollar_y = TRUE) {
  
  plot_data <- data %>%
    filter(
      is.finite(.data[[x]]),
      is.finite(.data[[y]])
    )
  
  r <- cor(
    plot_data[[x]],
    plot_data[[y]],
    method = "pearson"
  )
  
  p <- ggplot(
    plot_data,
    aes(x = .data[[x]], y = .data[[y]])
  ) +
    geom_point(
      aes(color = Union_Group),
      alpha = 0.22,
      size = 0.65
    ) +
    geom_smooth(
      method = "lm",
      formula = y ~ x,
      color = "#C62828",
      se = FALSE,
      linewidth = 1.15
    ) +
    annotate(
      "label",
      x = Inf,
      y = Inf,
      label = paste0(
        "Pearson r = ", sprintf("%.3f", r),
        "\nn = ", comma(nrow(plot_data))
      ),
      hjust = 1.08,
      vjust = 1.15,
      color = navy,
      fill = "white",
      fontface = "bold",
      size = 3.7
    ) +
    scale_color_manual(
      values = union_colors,
      labels = label_wrap(30)
    ) +
    guides(
      color = guide_legend(
        ncol = 3,
        override.aes = list(
          alpha = 1,
          size = 3
        )
      )
    ) +
    labs(
      title = title,
      x = xlab,
      y = ylab
    ) +
    eda_theme
  
  if (dollar_x) {
    p <- p + scale_x_continuous(labels = money)
  }
  
  if (dollar_y) {
    p <- p + scale_y_continuous(labels = money)
  }
  
  p
}

# ==========================================================
# FIGURE A1: ANNUAL RATE DISTRIBUTION
# ==========================================================

annual_summary <- describe(eda$Annual_Rate)
log_summary <- describe(eda$lrate)

annual_categories <- eda %>%
  mutate(
    Rate_Group = cut(
      Annual_Rate,
      breaks = c(0, 50000, 100000, 150000, 200000, Inf),
      labels = c(
        "< $50K",
        "$50K–$99K",
        "$100K–$149K",
        "$150K–$199K",
        "$200K+"
      ),
      right = FALSE
    )
  ) %>%
  count(Rate_Group) %>%
  mutate(
    Percentage = 100 * n / N
  )

# A1a: Boxplot on the left

A1a <- ggplot(
  eda,
  aes(x = "", y = Annual_Rate)
) +
  geom_boxplot(
    fill = blue,
    color = navy,
    alpha = 0.75,
    width = 0.35,
    outlier.color = red,
    outlier.alpha = 0.20,
    outlier.size = 0.8
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 18,
    color = "#C62828",
    size = 4
  ) +
  scale_y_continuous(labels = money) +
  labs(
    title = "A. Annual Rate Boxplot",
    subtitle = paste0(
      "Median: ", dollar(annual_summary$Median),
      " | Mean: ", dollar(annual_summary$Mean)
    ),
    x = NULL,
    y = "Annual Rate ($)"
  ) +
  eda_theme +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )

# A1b: Histogram of log-transformed Annual Rate

A1b <- ggplot(eda, aes(lrate)) +
  geom_histogram(
    bins = 60,
    fill = teal,
    color = "white",
    linewidth = 0.2
  ) +
  geom_vline(
    xintercept = mean(eda$lrate),
    color = "#C62828",
    linewidth = 1,
    linetype = "dashed"
  ) +
  geom_vline(
    xintercept = median(eda$lrate),
    color = navy,
    linewidth = 0.8
  ) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "B. Log Annual Rate Distribution",
    subtitle = paste0(
      "Skewness: ",
      round(annual_summary$Skewness, 3),
      " before log | ",
      round(log_summary$Skewness, 3),
      " after log"
    ),
    x = "log(Annual Rate)",
    y = "Employees"
  ) +
  eda_theme

# A1c: Annual Rate distribution by salary category

A1c <- ggplot(
  annual_categories,
  aes(Rate_Group, Percentage, fill = Rate_Group)
) +
  geom_col(width = 0.65) +
  geom_text(
    aes(
      label = paste0(
        comma(n), "\n",
        sprintf("%.2f%%", Percentage)
      )
    ),
    vjust = -0.4,
    fontface = "bold",
    size = 3.6
  ) +
  scale_fill_manual(
    values = c(teal, blue, purple, orange, red)
  ) +
  scale_y_continuous(
    labels = label_number(suffix = "%"),
    expand = expansion(mult = c(0, 0.25))
  ) +
  labs(
    title = "C. Annual Rate Categories",
    x = "Annual Rate",
    y = "Employees (%)"
  ) +
  eda_theme +
  theme(
    legend.position = "none",
    axis.text.x = element_text(size = 9)
  )

# A1d: Descriptive statistics table

A1_table <- tibble(
  Statistic = c(
    "Employees", "Minimum", "25th Percentile",
    "Median", "Mean", "75th Percentile",
    "Maximum", "Standard Deviation",
    "Interquartile Range", "Skewness"
  ),
  `Annual Rate` = c(
    comma(N),
    dollar(annual_summary$Minimum),
    dollar(annual_summary$Q1),
    dollar(annual_summary$Median),
    dollar(annual_summary$Mean),
    dollar(annual_summary$Q3),
    dollar(annual_summary$Maximum),
    dollar(annual_summary$SD),
    dollar(annual_summary$IQR),
    sprintf("%.3f", annual_summary$Skewness)
  ),
  `Log Annual Rate` = c(
    comma(N),
    sprintf("%.3f", log_summary$Minimum),
    sprintf("%.3f", log_summary$Q1),
    sprintf("%.3f", log_summary$Median),
    sprintf("%.3f", log_summary$Mean),
    sprintf("%.3f", log_summary$Q3),
    sprintf("%.3f", log_summary$Maximum),
    sprintf("%.3f", log_summary$SD),
    sprintf("%.3f", log_summary$IQR),
    sprintf("%.3f", log_summary$Skewness)
  )
)

A1d <- make_table(A1_table, 10)

Figure_A1 <- (A1a | A1b) / (A1c | A1d) +
  plot_layout(heights = c(1, 1.15)) +
  plot_annotation(
    title = "Figure A1. Annual Rate Distribution",
    subtitle = "Salary variability and logarithmic transformation",
    caption = source_caption,
    theme = appendix_theme
  )

print(Figure_A1)

# ==========================================================
# FIGURE A2: SENIORITY, OVERTIME AND ANNUAL RATE
# ==========================================================


A2a <- scatter_union(
  eda, "Seniority", "Annual_Rate",
  "A. Seniority and Annual Rate",
  "Seniority (Years)", "Annual Rate ($)"
)

A2b <- scatter_union(
  eda, "Overtime", "Annual_Rate",
  "B. Overtime and Annual Rate",
  "Overtime ($)", "Annual Rate ($)",
  dollar_x = TRUE
)

A2c <- scatter_union(
  eda, "Seniority", "lrate",
  "C. Seniority and Log Annual Rate",
  "Seniority (Years)", "log(Annual Rate)",
  dollar_y = FALSE
)

A2d <- scatter_union(
  eda, "Overtime", "lrate",
  "D. Overtime and Log Annual Rate",
  "Overtime ($)", "log(Annual Rate)",
  dollar_x = TRUE,
  dollar_y = FALSE
)

# ----------------------------------------------------------
# SENIORITY DESCRIPTIVE SUMMARY
# ----------------------------------------------------------

seniority_summary <- eda %>%
  mutate(
    Seniority_Group = cut(
      Seniority,
      breaks = c(-Inf, 5, 10, 15, 20, 25, 30, Inf),
      labels = c(
        "<5", "5–9", "10–14",
        "15–19", "20–24", "25–29", "30+"
      ),
      right = FALSE
    )
  ) %>%
  group_by(Seniority_Group) %>%
  summarise(
    Employees = n(),
    Percentage = 100 * n() / N,
    Mean_Rate = mean(Annual_Rate),
    Median_Rate = median(Annual_Rate),
    .groups = "drop"
  )

# ----------------------------------------------------------
# OVERTIME DESCRIPTIVE SUMMARY
# ----------------------------------------------------------

overtime_summary <- eda %>%
  mutate(
    Overtime_Status = if_else(
      Overtime > 0,
      "Positive Overtime",
      "No Positive Overtime"
    )
  ) %>%
  group_by(Overtime_Status) %>%
  summarise(
    Employees = n(),
    Percentage = 100 * n() / N,
    Mean_Overtime = mean(Overtime),
    Mean_Rate = mean(Annual_Rate),
    .groups = "drop"
  )

# ----------------------------------------------------------
# CORRELATION SUMMARY TABLE
# ----------------------------------------------------------

A2_table <- tibble(
  Variable = c("Seniority", "Overtime"),
  Mean = c(
    paste0(round(mean(eda$Seniority), 2), " years"),
    dollar(mean(eda$Overtime))
  ),
  Median = c(
    paste0(median(eda$Seniority), " years"),
    dollar(median(eda$Overtime))
  ),
  `r with Annual Rate` = c(
    sprintf("%.3f", cor(eda$Seniority, eda$Annual_Rate)),
    sprintf("%.3f", cor(eda$Overtime, eda$Annual_Rate))
  ),
  `r with Log Rate` = c(
    sprintf("%.3f", cor(eda$Seniority, eda$lrate)),
    sprintf("%.3f", cor(eda$Overtime, eda$lrate))
  )
)

A2e <- make_table(A2_table, font_size = 11)

# ----------------------------------------------------------
# CORRECTED LAYOUT
# Separate scatterplots, legend and summary table
# ----------------------------------------------------------

layout_A2 <- "
AB
CD
LL
TT
"

Figure_A2 <- wrap_plots(
  A = A2a,
  B = A2b,
  C = A2c,
  D = A2d,
  L = guide_area(),
  T = A2e,
  design = layout_A2,
  heights = c(1, 1, 0.40, 0.40),
  guides = "collect"
) +
  plot_annotation(
    title = "Figure A2. Seniority, Overtime and Annual Rate",
    subtitle = paste0(
      "Pearson correlations | Red lines: overall linear regression",
      " | Colors: largest union groups"
    ),
    caption = source_caption,
    theme = appendix_theme
  ) &
  theme(
    legend.position = "bottom",
    legend.justification = "center",
    legend.text = element_text(size = 10),
    legend.key.height = unit(5, "mm"),
    legend.key.width = unit(6, "mm"),
    legend.spacing.y = unit(2, "mm"),
    legend.box.margin = margin(8, 0, 8, 0)
  )

print(Figure_A2)

# ----------------------------------------------------------
# ==========================================================
# FIGURE A3: GENDER AND ANNUAL RATE
# ==========================================================

gender_summary <- eda %>%
  group_by(Gender) %>%
  summarise(
    Employees = n(),
    Percentage = 100 * n() / N,
    Mean = mean(Annual_Rate),
    Median = median(Annual_Rate),
    Minimum = min(Annual_Rate),
    Q1 = quantile(Annual_Rate, 0.25),
    Q3 = quantile(Annual_Rate, 0.75),
    Maximum = max(Annual_Rate),
    SD = sd(Annual_Rate),
    .groups = "drop"
  )

# A3a: Gender distribution

A3a <- ggplot(
  gender_summary,
  aes(Gender, Percentage, fill = Gender)
) +
  geom_col(width = 0.5) +
  geom_text(
    aes(
      label = paste0(
        comma(Employees), "\n",
        sprintf("%.2f%%", Percentage)
      )
    ),
    vjust = -0.4,
    size = 4.5,
    fontface = "bold"
  ) +
  scale_fill_manual(values = gender_colors) +
  scale_x_discrete(
    labels = c("F" = "Female", "M" = "Male")
  ) +
  scale_y_continuous(
    labels = label_number(suffix = "%"),
    expand = expansion(mult = c(0, 0.25))
  ) +
  labs(
    title = "A. Gender Distribution",
    x = NULL,
    y = "Employees (%)"
  ) +
  eda_theme +
  theme(legend.position = "none")

# A3b: Annual Rate boxplots

A3b <- ggplot(
  eda,
  aes(Gender, Annual_Rate, fill = Gender)
) +
  geom_boxplot(
    width = 0.5,
    alpha = 0.75,
    outlier.alpha = 0.15,
    outlier.size = 0.7
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 18,
    size = 3.5,
    color = navy
  ) +
  scale_fill_manual(values = gender_colors) +
  scale_x_discrete(
    labels = c("F" = "Female", "M" = "Male")
  ) +
  scale_y_continuous(labels = money) +
  labs(
    title = "B. Annual Rate by Gender",
    subtitle = "Diamond represents the mean",
    x = NULL,
    y = "Annual Rate ($)"
  ) +
  eda_theme +
  theme(legend.position = "none")

# A3c: Mean and median Annual Rate

A3c <- gender_summary %>%
  dplyr::select(Gender, Mean, Median) %>%
  pivot_longer(
    c(Mean, Median),
    names_to = "Statistic",
    values_to = "Rate"
  ) %>%
  ggplot(
    aes(Gender, Rate, fill = Statistic)
  ) +
  geom_col(
    position = position_dodge(0.65),
    width = 0.55
  ) +
  geom_text(
    aes(label = dollar(Rate, accuracy = 1)),
    position = position_dodge(0.65),
    vjust = -0.5,
    size = 3.7,
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c("Mean" = blue, "Median" = teal)
  ) +
  scale_x_discrete(
    labels = c("F" = "Female", "M" = "Male")
  ) +
  scale_y_continuous(
    labels = money,
    expand = expansion(mult = c(0, 0.20))
  ) +
  labs(
    title = "C. Mean and Median Annual Rate",
    x = NULL,
    y = "Annual Rate ($)"
  ) +
  eda_theme

# A3d: Small descriptive statistics table

female <- gender_summary %>% filter(Gender == "F")
male   <- gender_summary %>% filter(Gender == "M")

gender_gap <- 100 * (male$Mean / female$Mean - 1)

A3_table <- tibble(
  Statistic = c(
    "Employees", "Percentage",
    "Minimum", "25th Percentile",
    "Median", "Mean", "75th Percentile",
    "Maximum", "Standard Deviation"
  ),
  Female = c(
    comma(female$Employees),
    sprintf("%.2f%%", female$Percentage),
    dollar(female$Minimum),
    dollar(female$Q1),
    dollar(female$Median),
    dollar(female$Mean),
    dollar(female$Q3),
    dollar(female$Maximum),
    dollar(female$SD)
  ),
  Male = c(
    comma(male$Employees),
    sprintf("%.2f%%", male$Percentage),
    dollar(male$Minimum),
    dollar(male$Q1),
    dollar(male$Median),
    dollar(male$Mean),
    dollar(male$Q3),
    dollar(male$Maximum),
    dollar(male$SD)
  )
)

A3d <- make_table(A3_table, 10)

Figure_A3 <- (A3a | A3b) / (A3c | A3d) +
  plot_annotation(
    title = "Figure A3. Gender and Annual Rate",
    subtitle = paste0(
      "Employee composition | Unadjusted male–female mean rate difference: ",
      sprintf("%+.2f%%", gender_gap)
    ),
    caption = source_caption,
    theme = appendix_theme
  )

print(Figure_A3)

# ==========================================================
# FIGURE A5: UNION CLASSIFICATION AND ANNUAL RATE
# ==========================================================

union_summary <- eda %>%
  group_by(Union) %>%
  summarise(
    Employees = n(),
    Percentage = 100 * n() / N,
    Mean = mean(Annual_Rate),
    Median = median(Annual_Rate),
    SD = sd(Annual_Rate),
    Minimum = min(Annual_Rate),
    Maximum = max(Annual_Rate),
    .groups = "drop"
  ) %>%
  arrange(desc(Employees))

top15 <- union_summary %>%
  slice_head(n = 15)

top15_data <- eda %>%
  filter(Union %in% top15$Union)

# Consistent Union colors across A5 panels

union15_colors <- setNames(
  grDevices::hcl.colors(15, palette = "Dark 3"),
  as.character(top15$Union)
)

union15_colors[top_unions] <- union_colors[top_unions]

# A5a: Fifteen largest unions

A5a <- ggplot(
  top15,
  aes(
    reorder(Union, Percentage),
    Percentage,
    fill = Union
  )
) +
  geom_col(width = 0.7) +
  geom_text(
    aes(
      label = paste0(
        comma(Employees),
        " (", sprintf("%.1f%%", Percentage), ")"
      )
    ),
    hjust = -0.08,
    size = 3.2
  ) +
  coord_flip() +
  scale_fill_manual(values = union15_colors) +
  scale_x_discrete(labels = label_wrap(30)) +
  scale_y_continuous(
    labels = label_number(suffix = "%"),
    expand = expansion(mult = c(0, 0.35))
  ) +
  labs(
    title = "A. Fifteen Largest Union Groups",
    x = NULL,
    y = "Employees (%)"
  ) +
  eda_theme +
  theme(
    legend.position = "none",
    axis.text.y = element_text(size = 8)
  )

# A5b: Mean Annual Rate by Union

A5b <- ggplot(
  top15,
  aes(reorder(Union, Mean), Mean, fill = Union)
) +
  geom_col(width = 0.7) +
  geom_text(
    aes(label = dollar(Mean, accuracy = 1)),
    hjust = -0.08,
    size = 3.2
  ) +
  geom_hline(
    yintercept = mean(eda$Annual_Rate),
    color = "#C62828",
    linetype = "dashed",
    linewidth = 0.9
  ) +
  coord_flip() +
  scale_fill_manual(values = union15_colors) +
  scale_x_discrete(labels = label_wrap(30)) +
  scale_y_continuous(
    labels = money,
    expand = expansion(mult = c(0, 0.30))
  ) +
  labs(
    title = "B. Mean Annual Rate by Union",
    subtitle = "Red line: overall mean Annual Rate",
    x = NULL,
    y = "Mean Annual Rate ($)"
  ) +
  eda_theme +
  theme(
    legend.position = "none",
    axis.text.y = element_text(size = 8)
  )

# A5c: Within-union distributions

A5c <- ggplot(
  top15_data,
  aes(
    reorder(Union, Annual_Rate, median),
    Annual_Rate,
    fill = Union
  )
) +
  geom_boxplot(
    alpha = 0.8,
    outlier.alpha = 0.12,
    outlier.size = 0.6
  ) +
  coord_flip() +
  scale_fill_manual(values = union15_colors) +
  scale_x_discrete(labels = label_wrap(30)) +
  scale_y_continuous(labels = money) +
  labs(
    title = "C. Within-Union Annual Rate Distributions",
    x = NULL,
    y = "Annual Rate ($)"
  ) +
  eda_theme +
  theme(
    legend.position = "none",
    axis.text.y = element_text(size = 8)
  )

# A5d: Model fit and Union summary table

R2_base  <- summary(base)$r.squared
R2_final <- summary(final)$r.squared

A5_table <- tibble(
  Statistic = c(
    "Total Employees",
    "Union Groups",
    "Employees in Top 15",
    "Top 15 Share",
    "Employees in Other Unions",
    "Overall Mean Annual Rate",
    "R² Without Union",
    "R² With Union",
    "R² Improvement"
  ),
  Value = c(
    comma(N),
    nrow(union_summary),
    comma(sum(top15$Employees)),
    sprintf("%.2f%%", sum(top15$Percentage)),
    comma(N - sum(top15$Employees)),
    dollar(mean(eda$Annual_Rate)),
    sprintf("%.2f%%", 100 * R2_base),
    sprintf("%.2f%%", 100 * R2_final),
    paste0(
      sprintf("%.2f", 100 * (R2_final - R2_base)),
      " percentage points"
    )
  )
)

A5d <- make_table(A5_table, 11)

Figure_A5 <- (A5a | A5b) / (A5c | A5d) +
  plot_annotation(
    title = "Figure A5. Union Classification and Annual Rate",
    subtitle = paste0(
      nrow(union_summary),
      " union categories | Population distribution and salary variability"
    ),
    caption = source_caption,
    theme = appendix_theme
  )

print(Figure_A5)

# ==========================================================
# FIGURE A6: ANNUAL RATE AND FINANCIAL VARIABLES
# ==========================================================


# ----------------------------------------------------------
# IDENTIFY FINANCIAL VARIABLES
# ----------------------------------------------------------

find_column <- function(candidates) {
  
  result <- intersect(candidates, names(eda))
  
  if (length(result) == 0) {
    stop(
      paste(
        "Column not found:",
        paste(candidates, collapse = ", ")
      )
    )
  }
  
  result[1]
}

sw_col <- find_column(
  c(
    "SW",
    "Salaries_and_Wages",
    "Salary_and_Wages",
    "Salary_Wages",
    "Salaries_Wages"
  )
)

other_col <- find_column(
  c("Other", "Other_Payments", "Other_Pay")
)

# ----------------------------------------------------------
# FOUR FINANCIAL SCATTERPLOTS
# ----------------------------------------------------------

A6a <- scatter_union(
  eda, sw_col, "Annual_Rate",
  "A. Salaries and Wages",
  "Salaries and Wages ($)", "Annual Rate ($)",
  dollar_x = TRUE
)

A6b <- scatter_union(
  eda, "Total_Gross", "Annual_Rate",
  "B. Total Gross",
  "Total Gross ($)", "Annual Rate ($)",
  dollar_x = TRUE
)

A6c <- scatter_union(
  eda, "Fringe", "Annual_Rate",
  "C. Fringe Benefits",
  "Fringe Benefits ($)", "Annual Rate ($)",
  dollar_x = TRUE
)

A6d <- scatter_union(
  eda, other_col, "Annual_Rate",
  "D. Other Payments",
  "Other Payments ($)", "Annual Rate ($)",
  dollar_x = TRUE
)

# ----------------------------------------------------------
# FINANCIAL DESCRIPTIVE STATISTICS
# ----------------------------------------------------------

financial_vars <- c(
  sw_col,
  "Total_Gross",
  "Fringe",
  other_col
)

financial_labels <- c(
  "Salaries and Wages",
  "Total Gross",
  "Fringe Benefits",
  "Other Payments"
)

financial_summary <- map2_dfr(
  financial_vars,
  financial_labels,
  function(v, label) {
    
    x <- eda[[v]]
    
    valid <- is.finite(x) &
      is.finite(eda$Annual_Rate)
    
    r <- cor(
      x[valid],
      eda$Annual_Rate[valid],
      method = "pearson"
    )
    
    tibble(
      Variable = label,
      Employees = sum(valid),
      Mean = mean(x[valid]),
      Median = median(x[valid]),
      SD = sd(x[valid]),
      Pearson_r = r,
      R2 = r^2
    )
  }
)

# ----------------------------------------------------------
# FINANCIAL SUMMARY TABLE
# ----------------------------------------------------------

A6_table <- financial_summary %>%
  transmute(
    Variable,
    Mean = dollar(Mean),
    Median = dollar(Median),
    `Standard Deviation` = dollar(SD),
    `Pearson r` = sprintf("%.3f", Pearson_r),
    `R²` = sprintf("%.2f%%", 100 * R2)
  )

A6e <- make_table(A6_table, font_size = 11)

# ----------------------------------------------------------
# CORRECTED LAYOUT
# Separate scatterplots, legend and summary table
# ----------------------------------------------------------

layout_A6 <- "
AB
CD
LL
TT
"

Figure_A6 <- wrap_plots(
  A = A6a,
  B = A6b,
  C = A6c,
  D = A6d,
  L = guide_area(),
  T = A6e,
  design = layout_A6,
  heights = c(1, 1, 0.40, 0.60),
  guides = "collect"
) +
  plot_annotation(
    title = "Figure A6. Annual Rate and Financial Variables",
    subtitle = paste0(
      "Pearson correlations | Red lines: overall linear regression",
      " | Colors: largest union groups"
    ),
    caption = source_caption,
    theme = appendix_theme
  ) &
  theme(
    legend.position = "bottom",
    legend.justification = "center",
    legend.text = element_text(size = 10),
    legend.key.height = unit(5, "mm"),
    legend.key.width = unit(6, "mm"),
    legend.spacing.y = unit(2, "mm"),
    legend.box.margin = margin(8, 0, 8, 0)
  )

print(Figure_A6)

# ==========================================================
# FIGURE A7: REGIONAL DISTRIBUTION AND ANNUAL RATE
# ==========================================================

region_summary <- eda %>%
  group_by(region) %>%
  summarise(
    Employees = n(),
    Percentage = 100 * n() / N,
    Minimum = min(Annual_Rate),
    Mean = mean(Annual_Rate),
    Median = median(Annual_Rate),
    SD = sd(Annual_Rate),
    Q1 = quantile(Annual_Rate, 0.25),
    Q3 = quantile(Annual_Rate, 0.75),
    Maximum = max(Annual_Rate),
    .groups = "drop"
  ) %>%
  arrange(desc(Employees))

# A7a: Employee distribution by region

A7a <- ggplot(
  region_summary,
  aes(
    reorder(region, -Percentage),
    Percentage,
    fill = region
  )
) +
  geom_col(width = 0.60) +
  geom_text(
    aes(
      label = paste0(
        comma(Employees), "\n",
        sprintf("%.2f%%", Percentage)
      )
    ),
    vjust = -0.4,
    size = 4,
    fontface = "bold"
  ) +
  scale_fill_manual(values = region_colors) +
  scale_y_continuous(
    labels = label_number(suffix = "%"),
    expand = expansion(mult = c(0, 0.23))
  ) +
  labs(
    title = "A. Employee Distribution by Region",
    x = NULL,
    y = "Employees (%)"
  ) +
  eda_theme +
  theme(legend.position = "none")

# A7b: Annual Rate distributions by region

A7b <- ggplot(
  eda,
  aes(region, Annual_Rate, fill = region)
) +
  geom_boxplot(
    width = 0.55,
    alpha = 0.8,
    outlier.alpha = 0.15,
    outlier.size = 0.7
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 18,
    color = navy,
    size = 3.5
  ) +
  scale_fill_manual(values = region_colors) +
  scale_y_continuous(labels = money) +
  labs(
    title = "B. Annual Rate by Region",
    subtitle = "Diamond represents the mean",
    x = NULL,
    y = "Annual Rate ($)"
  ) +
  eda_theme +
  theme(legend.position = "none")

# A7c: Mean Annual Rate by region

A7c <- ggplot(
  region_summary,
  aes(reorder(region, -Mean), Mean, fill = region)
) +
  geom_col(width = 0.60) +
  geom_text(
    aes(label = dollar(Mean, accuracy = 1)),
    vjust = -0.5,
    size = 3.8,
    fontface = "bold"
  ) +
  geom_hline(
    yintercept = mean(eda$Annual_Rate),
    color = "#C62828",
    linetype = "dashed",
    linewidth = 0.9
  ) +
  scale_fill_manual(values = region_colors) +
  scale_y_continuous(
    labels = money,
    expand = expansion(mult = c(0, 0.22))
  ) +
  labs(
    title = "C. Mean Annual Rate by Region",
    subtitle = "Red line: overall mean Annual Rate",
    x = NULL,
    y = "Mean Annual Rate ($)"
  ) +
  eda_theme +
  theme(legend.position = "none")

# A7d: Regional summary table

A7_table <- region_summary %>%
  transmute(
    Region = as.character(region),
    Employees = comma(Employees),
    Share = sprintf("%.2f%%", Percentage),
    Mean = dollar(Mean, accuracy = 1),
    Median = dollar(Median, accuracy = 1),
    SD = dollar(SD, accuracy = 1)
  )

A7d <- make_table(A7_table, 9)

Figure_A7 <- (A7a | A7b) / (A7c | A7d) +
  plot_annotation(
    title = "Figure A7. Regional Distribution and Annual Rate",
    subtitle = paste0(
      nrow(region_summary),
      " geographical regions | Employee distribution and salary patterns"
    ),
    caption = source_caption,
    theme = appendix_theme
  )

print(Figure_A7)

# ==========================================================
# 4. EXPORT ALL FIGURES
# ==========================================================

dir.create(
  "EDA_Appendix",
  showWarnings = FALSE
)

figures <- list(
  "Figure_A1_Annual_Rate" = Figure_A1,
  "Figure_A2_Seniority_Overtime" = Figure_A2,
  "Figure_A3_Gender" = Figure_A3,
  "Figure_A5_Union" = Figure_A5,
  "Figure_A6_Financial_Relationships" = Figure_A6,
  "Figure_A7_Region" = Figure_A7
)

for (name in names(figures)) {
  
  ggsave(
    filename = file.path(
      "EDA_Appendix",
      paste0(name, ".png")
    ),
    plot = figures[[name]],
    width = 16,
    height = ifelse(
      grepl("A2|A5|A6", name),
      13, 10
    ),
    dpi = 300,
    bg = "white"
  )
}

# ==========================================================
# 5. EXPORT ALL NUMERICAL TABLES
# ==========================================================

tables <- list(
  "Table_A1_Annual_Rate" = annual_summary,
  "Table_A1_Log_Annual_Rate" = log_summary,
  "Table_A1_Rate_Categories" = annual_categories,
  "Table_A2_Seniority" = seniority_summary,
  "Table_A2_Overtime" = overtime_summary,
  "Table_A2_Correlations" = A2_table,
  "Table_A3_Gender" = gender_summary,
  "Table_A5_Union" = union_summary,
  "Table_A5_Model_Summary" = A5_table,
  "Table_A6_Financial" = financial_summary,
  "Table_A7_Region" = region_summary
)

for (name in names(tables)) {
  
  write.csv(
    tables[[name]],
    file.path(
      "EDA_Appendix",
      paste0(name, ".csv")
    ),
    row.names = FALSE
  )
}

# ==========================================================
# 6. FINAL NUMERICAL SUMMARY FOR THE REPORT
# ==========================================================

cat("\n========================================\n")
cat("FINAL EDA SUMMARY\n")
cat("========================================\n")

cat("\n--- SAMPLE SIZE ---\n")

cat("Input records:", nrow(raw), "\n")

cat("Regression employees:", N, "\n")
cat(
  "Original population retained:",
  round(100 * N / nrow(raw), 2), "%\n"
)

cat("\n--- ANNUAL RATE ---\n")
print(annual_summary, width = Inf)

cat("\n--- LOG ANNUAL RATE ---\n")
print(log_summary, width = Inf)

cat("\n--- ANNUAL RATE CATEGORIES ---\n")
print(annual_categories)

cat("\n--- SENIORITY ---\n")
print(seniority_summary, width = Inf)

cat("\n--- OVERTIME ---\n")
print(overtime_summary, width = Inf)

cat("\n--- CORRELATIONS ---\n")
print(A2_table, width = Inf)

cat("\n--- GENDER ---\n")
print(gender_summary, width = Inf)

cat(
  "Unadjusted male–female mean Annual Rate difference:",
  round(gender_gap, 2), "%\n"
)

cat("\n--- UNION ---\n")
print(union_summary, n = Inf, width = Inf)

cat("\n--- FINANCIAL RELATIONSHIPS ---\n")
print(financial_summary, width = Inf)

cat("\n--- REGIONS ---\n")
print(region_summary, width = Inf)

cat("\n--- EXPORTED FILES ---\n")
print(list.files("EDA_Appendix"))

cat(
  "\nAll files saved in:\n",
  normalizePath("EDA_Appendix"),
  "\n"
)


# 5. Alternative models — Total Gross (different response from annual rate)
# Use the same complete cases for both nested models.
dat_2 <- prepared |> filter(Annual_Rate >= 5000) |>
  filter(if_all(c(Total_Gross, Annual_Rate, Fringe, Seniority, Union), ~ !is.na(.x))) |>
  mutate(Union = factor(Union)) |> droplevels()
M1 <- final # reuse the existing annual-rate model
M2 <- lm(Total_Gross ~ Annual_Rate + Fringe + Seniority, data = dat_2)
M3 <- lm(Total_Gross ~ Annual_Rate + Fringe + Seniority + Union, data = dat_2)
print(summary(M2))
print(summary(M3))
print(anova(M2, M3))
# Do not compare M1 and M2 with ANOVA or rank their R2 as if the response were identical.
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

p_fit <- assessment %>%
  dplyr::select(Model, R2, Adjusted_R2) %>%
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

p_vif <- ggplot(vif_results, aes(y = Variable, color = Model)) +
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

p_error <- ggplot(assessment, aes(y = Model, color = Model)) +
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

p_ic <- assessment %>%
  dplyr::select(Model, AIC, BIC) %>%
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

if (requireNamespace("webshot2", quietly = TRUE)) gtsave(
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

if (requireNamespace("webshot2", quietly = TRUE)) gtsave(
  ANOVA_M3,
  "models_stat_images/ANOVA_With_Union.png",
  zoom = 3

# Export alternative-model assessment figures once.
model_plots <- list(Model_Fit = p_fit, VIF = p_vif, Residual_SE = p_error, AIC_BIC = p_ic)
for (nm in names(model_plots)) {
  print(model_plots[[nm]])
  ggsave(file.path("models_stat_images", paste0(nm, ".png")), model_plots[[nm]], width = 8, height = 5, dpi = 300)
}
