library(tidyverse)
quali <- read.csv("~/Desktop/POL244 Tutorial/qog_2022 (1).csv", header=TRUE)

# 1.1 Examine the dataset

View(quali)
names(quali)
head(quali)
summary(quali)


# 1.5 Select the three project variables and remove missing values
# Because we remove the missing values here, we do not need
# na.rm = TRUE later.

d_qog <- quali %>%
  select(
    fi_index,
    ti_cpi,
    mad_gdppc
  ) %>%
  na.omit()


# Check the number of observations remaining

nrow(d_qog)

# ============================================================
# COMPONENT 1: DESCRIPTIVE STATISTICS
# ============================================================


# 2. Calculate the range, mean, and standard deviation
# for each of the three variables.


t_economic_freedom <- d_qog %>%
  summarise(
    Variable = "Economic Freedom Index",
    Range = round(max(fi_index) - min(fi_index), 2),
    Mean = round(mean(fi_index), 2),
    `Standard Deviation` = round(sd(fi_index), 2)
  )

t_economic_freedom

t_corruption <- d_qog %>%
  summarise(
    Variable = "Corruption Perceptions Index",
    Range = round(max(ti_cpi) - min(ti_cpi), 2),
    Mean = round(mean(ti_cpi), 2),
    `Standard Deviation` = round(sd(ti_cpi), 2)
  )

t_corruption

t_gdp <- d_qog %>%
  summarise(
    Variable = "Real GDP per Capita",
    Range = round(max(mad_gdppc) - min(mad_gdppc), 2),
    Mean = round(mean(mad_gdppc), 2),
    `Standard Deviation` = round(sd(mad_gdppc), 2)
  )

t_gdp

# Combine the three rows into one table

t_summary <- bind_rows(
  t_economic_freedom,
  t_corruption,
  t_gdp
)

t_summary

# Make the table report-ready

t_summary <- tt(
  t_summary,
  caption = "Descriptive Statistics for the Main Variables"
)

t_summary

print(t_summary_clean)

# ============================================================
# COMPONENT 2: THREE HISTOGRAMS
# ============================================================


# 3. Histogram of the Economic Freedom Index

f_economic_freedom <- d_qog %>%
  ggplot(aes(x = fi_index)) +
  geom_histogram(
    bins = 15,
    color = "black",
    fill = "lightblue"
  ) +
  labs(
    title = "Distribution of Economic Freedom Across Countries",
    x = "Economic Freedom Index",
    y = "Number of Countries"
  ) +
  theme_minimal()


print(f_economic_freedom)


# 3.1 Histogram of the Corruption Perceptions Index

f_corruption <- d_qog %>%
  ggplot(aes(x = ti_cpi)) +
  geom_histogram(
    bins = 15,
    color = "black",
    fill = "lightblue"
  ) +
  labs(
    title = "Distribution of Corruption Perceptions Across Countries",
    x = "Corruption Perceptions Index",
    y = "Number of Countries"
  ) +
  theme_minimal()


print(f_corruption)


# 3.2 Histogram of Real GDP per Capita

f_gdp <- d_qog %>%
  ggplot(aes(x = mad_gdppc)) +
  geom_histogram(
    bins = 15,
    color = "black",
    fill = "lightblue"
  ) +
  labs(
    title = "Distribution of Real GDP per Capita Across Countries",
    x = "Real GDP per Capita",
    y = "Number of Countries"
  ) +
  theme_minimal()


print(f_gdp)

# ============================================================
# COMPONENT 3: CORRELATION MATRIX
# ============================================================


# 4. Select the three variables and give them professional names

d_correlation <- d_qog %>%
  rename(
    `Economic Freedom Index` = fi_index,
    `Corruption Perceptions Index` = ti_cpi,
    `Real GDP per Capita` = mad_gdppc
  )


# Calculate and round the correlation matrix

t_correlation <- round(
  cor(d_correlation),
  2
)


# Display the correlations in the console

t_correlation


# Make the correlation matrix report-ready

t_correlation_clean <- tt(
  t_correlation,
  caption = "Correlation Matrix for the Main Variables"
)


print(t_correlation_clean)


# ============================================================
# QUESTION 4:
# MEAN AND STANDARD DEVIATION DISAGGREGATED
# BY GOVERNMENT EFFECTIVENESS
# ============================================================


d_q4 <- quali %>%
  select(
    fi_index,
    ti_cpi,
    mad_gdppc,
    wbgi_gee
  ) %>%
  na.omit()

names(d_q4)

# Create two government-effectiveness categories

d_q4 <- d_q4 %>%
  mutate(
    government_effectiveness = case_when(
      wbgi_gee <= median(wbgi_gee) ~
        "Lower Government Effectiveness",
      
      wbgi_gee > median(wbgi_gee) ~
        "Higher Government Effectiveness"
    )
  )
table(d_q4$government_effectiveness)
t_q4 <- d_q4 %>%
  group_by(government_effectiveness) %>%
  summarise(
    `Mean Economic Freedom Index` =
      round(mean(fi_index), 2),
    
    `Standard Deviation of Economic Freedom Index` =
      round(sd(fi_index), 2),
    
    `Mean Corruption Perceptions Index` =
      round(mean(ti_cpi), 2),
    
    `Standard Deviation of Corruption Perceptions Index` =
      round(sd(ti_cpi), 2),
    
    `Mean Real GDP per Capita` =
      round(mean(mad_gdppc), 2),
    
    `Standard Deviation of Real GDP per Capita` =
      round(sd(mad_gdppc), 2)
  ) %>%
  rename(
    `Government Effectiveness` =
      government_effectiveness
  )
t_q4

install.packages("tinytable")
library(tinytable)
t_q4_clean <- tinytable::tt(
  t_q4,
  caption = "Mean and Standard Deviation of the Main Variables by Government Effectiveness"
)

print(t_q4_clean)
# ============================================================
# COMPONENT 5: BIVARIATE SCATTERPLOT WITH FITTED LINE
# ============================================================
# 5. Make a scatterplot of economic freedom and
# the Corruption Perceptions Index.

f_economic_freedom_corruption <- d_qog %>%
  ggplot(
    aes(
      x = fi_index,
      y = ti_cpi
    )
  ) +
  geom_point() +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "blue"
  ) +
  labs(
    title = "Relationship Between Economic Freedom and Perceived Corruption",
    x = "Economic Freedom Index",
    y = "Corruption Perceptions Index"
  ) +
  theme_minimal()


print(f_economic_freedom_corruption)

# ============================================================
# COMPONENT 6: OLS REGRESSION ANALYSIS
# ============================================================

# ------------------------------------------------------------
# MODEL 1: BIVARIATE REGRESSION
# ------------------------------------------------------------
# Model 1 examines the relationship between economic freedom
# and the Corruption Perceptions Index without a control.

model1 <- lm(
  ti_cpi ~ fi_index,
  data = d_qog
)

summary(model1)

# ------------------------------------------------------------
# MODEL 2: MULTIVARIATE REGRESSION
# ------------------------------------------------------------
library(tidyverse)
library(modelsummary)
library(tinytable)
library(pandoc)


model2 <- lm(
  ti_cpi ~ fi_index + mad_gdppc,
  data = d_qog
)

summary(model2)


# ============================================================
# COMPONENT 7: COMPARE MODEL 1 AND MODEL 2
# ============================================================

# Put the two regression models into one object.

Models <- list(
  "Bivariate Model" = model1,
  "Multivariate Model" = model2
)


# Display regression table in R

modelsummary(
  Models,
  stars = c(
    "*" = 0.05,
    "**" = 0.01,
    "***" = 0.001
  ),
  coef_rename = c(
    "fi_index" = "Economic Freedom Index",
    "mad_gdppc" = "Real GDP per Capita",
    "(Intercept)" = "Constant"
  ),
  fmt = 5
)
# ============================================================
# COMPONENT 8: EXPORT REGRESSION TABLE TO WORD
# ============================================================

modelsummary(
  Models,
  stars = c(
    "*" = 0.05,
    "**" = 0.01,
    "***" = 0.001
  ),
  coef_rename = c(
    "fi_index" = "Economic Freedom Index",
    "mad_gdppc" = "Real GDP per Capita",
    "(Intercept)" = "Constant"
  ),
  fmt = 5,
  title = "Table 2. OLS Regression Predicting the Corruption Perceptions Index",
  output = "economic_freedom_corruption_regression.docx"
)