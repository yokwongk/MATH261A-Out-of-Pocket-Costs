library(tidyverse)
library(dplyr)

df <- read_csv(
  "C:/Users/aroon/OneDrive - sjsu.edu/MATH 261 A/hpd_2.csv",
  locale = locale(encoding = "Windows-1252"),
  show_col_types = FALSE
) |>
  filter(
    reporting_year == 2023,
    suppression_ind == "N", 
    payer_type != "Commercial + Medicare"
  )


#Regular OLS 
lm_ols = lm(median_oop_amt ~ payer_type*visit_category_name, data = df)


#Weighted OLS 
lm_wls = lm(median_oop_amt ~payer_type + visit_category_name + 
              visit_category_name:payer_type, data = df, 
            weights = visit_count)

plot(
  fitted(lm_wls),
  residuals(lm_wls),
  xlab = "Fitted Median Out-of-Pocket Amount ($)",
  ylab = "Residuals",
  main = "Residuals vs Fitted Values (WLS)",
  pch = 19,
  col = "black"
)

abline(h = 0, lty = 2, col = "red", lwd = 1.5)



plot(
  fitted(lm_ols),
  residuals(lm_ols),
  xlab = "Fitted Median Out-of-Pocket Amount ($)",
  ylab = "Residuals",
  main = "Residuals vs Fitted Values (OLS)",
  pch = 19,
  col = "black"
)

abline(h = 0, lty = 2, col = "red", lwd = 1.5)


residuals_ols <- augment(lm_ols) |>
  mutate(Model = "OLS")

residuals_wls <- augment(lm_wls) |>
  mutate(Model = "WLS")

residual_data <- bind_rows(residuals_ols, residuals_wls)

ggplot(
  residual_data,
  aes(x = .fitted, y = .resid)
) +
  geom_point(alpha = 0.15, size = 0.8) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "red"
  ) +
  facet_wrap(~ Model, nrow = 1) +
  labs(
    x = "Fitted Median Out-of-Pocket Amount ($)",
    y = "Residuals",
    title = "Residuals versus Fitted Values"
  ) +
  theme_minimal()
