
---
title: "APM1205 Linear Models Summative Assessment 2"
subtitle: "Real Estate Valuation in New Taipei City Using Multiple and Polynomial Linear Regression"
author: "Jens Athens Gumawid"
output:
  pdf_document:
    toc: true
    number_sections: true
  html_document:
    toc: true
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(
  echo = FALSE,
  warning = FALSE,
  message = FALSE,
  fig.width = 7,
  fig.height = 4.5,
  fig.align = "center"
)

library(readxl)
library(car)
library(lmtest)
library(sandwich)
library(leaps)
library(MASS)

set.seed(1205)

# Dataset
Real_estate_data_set <- read_excel("Dataset/Real estate data set.xlsx")

raw_df <- as.data.frame(Real_estate_data_set)

names(raw_df) <- c(
  "no", 
  "x1_date", 
  "x2_age", 
  "x3_mrt_dist",
  "x4_stores", 
  "x5_lat", 
  "x6_lon", 
  "y_price"
)

df <- raw_df[, c("y_price", "x1_date", "x2_age", "x3_mrt_dist", "x4_stores", "x5_lat", "x6_lon")]

n_total <- nrow(df)
train_idx <- sample(seq_len(n_total), size = floor(0.5 * n_total))
train_df <- df[train_idx, ]
val_df   <- df[-train_idx, ]
```

# Part l: Research Problem, Dataset Exploration, and Preparation 

## Research Problem

Using the **UCI Real Estate valuation Dataset** (414 real estate transactions from New Taipei City, Taiwan), this analysis explores how the house age, distance to the nearest MRT station, nearby convenience stores, transaction date, and geographic location affect house prices per unit area in New Taipei City, Taiwan?

## Response and Explanatory Variables 
* **Response variable (`y_price`):** House price of unit area (`10,000 New Taiwan Dollar / Ping)
* **Explanatory variables:**
  * `x1_date`: Transaction date in decimal year format. 
  * `x2_age`: House age in years.
  * `x3_mrt_dist`: Distance to the nearest MRT station in meters.
  * `x4_stores`: Number of convenience stores within walking distance.
  * `x5_lat`: North-South
  * `x6_lon`: East-West
  
# Part II: Diagnostic I: Unusual and Influentiall Observations

```{r part1-eda, results='asis'}
desc_tbl <- t(sapply(train_df, function(x) {
  c(Mean = mean(x), SD = sd(x), Median = median(x),
    IQR = IQR(x), Min = min(x), Max = max(x))
}))

knitr::kable(round(desc_tbl, 3), caption = "Descriptive Statistics")
cat("Total observations:", n_total, "\n")
cat("Training:", nrow(train_df), "\n")
cat("Validation:", nrow(val_df), "\n")
cat("Missing values:", sum(is.na(df)), "\n")
```

```{r part1-plots}
par(mfrow = c(2, 4), mar = c(4, 4, 2, 1))
for (nm in names(train_df)) {
  hist(train_df[[nm]], main = nm, xlab = "", col = "pink", border = "white")
}
par(mfrow = c(1, 1))

pairs(
  train_df[, c("y_price", "x2_age", "x3_mrt_dist", "x4_stores", "x5_lat", "x6_lon")],
  pch = 19,
  cex = 0.6,
  col = "darkgreen",
  main = "Scatterplot Matrix"
)
```

There are no **missing values** in the dataset. The histograms and scatterplots show that 'x3_mrt_dist' (distance to MRT) is right-skewed, while 'y_price' has some high house prices, which will be examine further in the diagnostic sections. 
# Part ll: Initial Linear Regression Model

```{r part2-ols}
fit_ols <- lm(
  y_price ~ x1_date + x2_age + x3_mrt_dist + x4_stores + x5_lat + x6_lon,
  data = train_df
)
s_ols <- summary(fit_ols)

b <- coef(fit_ols)
eq_text <- sprintf(
  "hat(Y) = %.4f %+.4f(x1_date) %+.4f(x2_age) %+.6f(x3_mrt_dist) %+.4f(x4_stores) %+.4f(x5_lat) %+.4f(x6_lon)",
  b[1], b[2], b[3], b[4], b[5], b[6], b[7]
)
cat("Estimated Regression Equation:\n", eq_text, "\n\n")

knitr::kable(round(s_ols$coefficients, 4), caption = "Initial OLS Coefficient Table")

f_val <- s_ols$fstatistic[1]
df1   <- s_ols$fstatistic[2]
df2   <- s_ols$fstatistic[3]
p_val <- pf(f_val, df1, df2, lower.tail = FALSE)

cat(sprintf(
  "\nR-squared: %.4f | Adjusted R-squared: %.4f | Residual SE: %.4f | F(%d, %d) = %.2f (p = %.4g)\n",
  s_ols$r.squared, s_ols$adj.r.squared, s_ols$sigma, df1, df2, f_val, p_val
))
```

Each slope shows how much the prices is expected to change when one predictor increases by one unit, while the other variables are kept constant. The overall $F$-test also indicates that the predictors are useful in explaining differences in house prices. However, the model may stiill have limitatiions since it only assumes a linear relationship and does not yet consider unusual observation ot changes in error variance. 

# Part III: Diagnostics l: Unusual and Influential Observations

```{r part3-influence}
n <- nrow(train_df)
p <- length(coef(fit_ols))

stud_res <- rstudent(fit_ols)
lev_vals <- hatvalues(fit_ols)
cook_d <- cooks.distance(fit_ols)
dff_vals <- dffits(fit_ols)

which(abs(stud_res) > 2.5)
which(lev_vals > 2 * p / n)
which(cook_d > 4 / n)

# Influential observations
top3 <- order(cook_d, decreasing = TRUE)[1:3]

inf_tbl <- data.frame(
  Row = top3,
  Price = train_df$y_price[top3],
  Stud_Res = stud_res[top3],
  Leverage = lev_vals[top3],
  Cooks_D = cook_d[top3],
  DFFITS = dff_vals[top3]
)

inf_tbl[-1] <- round(inf_tbl[-1], 4)

knitr::kable(inf_tbl, caption = "3 Influential Observations")
```

```{r part3-plots}
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))

plot(stud_res, type = "h", 
     main = "Externally Studentized Residuals",
     xlab = "Training Observation", 
     ylab = "Studentized Residual",
     cex.main = 0.85,
     cex.lab = 0.85,
     cex.axis = 0.85)

abline(h = c(-2, 0, 2), lty = c(2, 1, 2), 
       col = c("red", "gray", "red"))

plot(cook_d, type = "h", 
     main = "Cook's Distance",
     xlab = "Training Observation", 
     ylab = "Cook's Distance",
     cex.main = 0.85,
     cex.lab = 0.85,
     cex.axis = 0.85)

abline(h = 4 / n, lty = 2, col = "red")

par(mfrow = c(1, 1))

influencePlot(fit_ols, main = "Initial OLS Model")
```

```{r part3-sensitivity}
first_inf_row <- top3[1]

fit_no_first <- lm(
  y_price ~ x1_date + x2_age + x3_mrt_dist + x4_stores + x5_lat + x6_lon,
  data = train_df[-first_inf_row, ]
)

sens_tbl <- data.frame(
  With_Obs = coef(fit_ols),
  Without_Obs = coef(fit_no_first)
)

sens_tbl$Difference <- sens_tbl$Without_Obs - sens_tbl$With_Obs

knitr::kable(round(sens_tbl, 4),
             caption = "With vs. Without Highest Cook's D")

cat("Adjusted R-squared with observation:",
    round(summary(fit_ols)$adj.r.squared, 4), "\n")

cat("Adjusted R-squared without observation:",
    round(summary(fit_no_first)$adj.r.squared, 4), "\n")
```
**Observations**
The results shows that some unusual observations in the dataset may have an effect  on the regression model. These were identified using studentized residuals, leverage, Cook's distance, and DFFITS. By comparing the model with and without the observation with the highest Cook's distance, we can see how much it affects the model. However, we should not remove these observations immediately since they may represent actual different in house prices. 

# Part IV: Diagnostic ll: Non-Normality, Nonconstant Error Variance, and Nonlinearity

```{r part4-diag-before, comment=""}
par(mfrow = c(2, 2), mar = c(4, 4, 2.5, 1))
qqnorm(residuals(fit_ols), main = "Q-Q Plot", pch = 19, cex = 0.6)
qqline(residuals(fit_ols), col = "red", lwd = 2)

plot(fitted(fit_ols), residuals(fit_ols), main = "Residuals vs. Fitted",
     xlab = "Fitted Values", ylab = "Residuals", pch = 19, cex = 0.6)
abline(h = 0, col = "red", lty = 2)

plot(fitted(fit_ols), sqrt(abs(rstandard(fit_ols))), main = "Scale-Location Plot",
     xlab = "Fitted Values", ylab = "sqrt(|Standardized Residuals|)", pch = 19, cex = 0.6)

plot(train_df$x3_mrt_dist, residuals(fit_ols), main = "Residuals vs. MRT Distance",
     xlab = "Distance to MRT (m)", ylab = "Residuals", pch = 19, cex = 0.6)
abline(h = 0, col = "red", lty = 2)
par(mfrow = c(1, 1))

cat("Shapiro-Wilk Normality Test:\n")
print(shapiro.test(residuals(fit_ols)))

cat("\nBreusch-Pagan Heteroscedasticity Test:\n")
print(bptest(fit_ols))

crPlots(fit_ols, terms = ~ x2_age + x3_mrt_dist + x4_stores,
        main = "Component-Plus-Residual Plots (Before Transformation)")
```

```{r part4-remedies}
bc_res <- boxcox(fit_ols)

best_lambda <- bc_res$x[which.max(bc_res$y)]
cat("Best Box-Cox lambda:", round(best_lambda, 3), "\n")

train_df$log_x3 <- log(train_df$x3_mrt_dist)
val_df$log_x3 <- log(val_df$x3_mrt_dist)

fit_rem <- lm(
  y_price ~ x1_date + x2_age + log_x3 + x4_stores + x5_lat + x6_lon,
  data = train_df
)

cat("\nBreusch-Pagan Test:\n")
print(bptest(fit_rem))

hc3_results <- coeftest(
  fit_rem,
  vcov. = vcovHC(fit_rem, type = "HC3")
)

hc3_tbl <- data.frame(
  Estimate = hc3_results[, 1],
  `Robust SE` = hc3_results[, 2],
  `t value` = hc3_results[, 3],
  `Pr(>|t|)` = hc3_results[, 4],
  row.names = rownames(hc3_results),
  check.names = FALSE
)

knitr::kable(
  round(hc3_tbl, 4),
  caption = "Remedial Model with HC3 Robust Standard Errors"
)

cat("\nAdjusted R-squared Before:",
    round(summary(fit_ols)$adj.r.squared, 4))

cat("\nAdjusted R-squared After:",
    round(summary(fit_rem)$adj.r.squared, 4), "\n")
```

**Before-and-After Diagnostic Summary**
The initial results show that the residuals are not normally distributed and that the model may have some constant error variance. The plot also shows a curved pattern in `x3_mrt_dist`, suggesting that its relationship with house prices is not linear. 

# Part V: Diagnostics III: Collinearity

```{r part5-collinearity}
pred_vars <- c("x1_date", "x2_age", "log_x3", "x4_stores", "x5_lat", "x6_lon")

knitr::kable(round(cor(train_df[, pred_vars]), 3),
             caption = "Correlation Matrix")

knitr::kable(data.frame(VIF = round(vif(fit_rem), 3)),
             caption = "Variance Inflation Factors")

cond_raw <- kappa(model.matrix(fit_rem), exact = TRUE)

train_cent <- train_df
for (v in pred_vars) {
  train_cent[[v]] <- scale(train_df[[v]], center = TRUE, scale = FALSE)
}
fit_cent <- lm(y_price ~ x1_date + x2_age + log_x3 + x4_stores + x5_lat + x6_lon,
               data = train_cent)
cond_cent <- kappa(model.matrix(fit_cent), exact = TRUE)

cat("Condition number (raw):", round(cond_raw, 2), "\n")
cat("Condition number (centered):", round(cond_cent, 2), "\n")
```

**Interpretation:** 
In real state, some predictors are related to each other. For example, houses near MRT stations (`log_x3`) often have more nearby convenience stores (`x4_stores`) and similar locations (`x5_lat`, `x6_lon`). When predictors are highly related, it can make the regression results less stable and increase standard errors. 

# Part VI: Model Selection

```{r part6-selection}
sub_fit <- regsubsets(y_price ~ x1_date + x2_age + log_x3 + x4_stores + x5_lat + x6_lon,
                      data = train_df, nvmax = 6)

cand_list <- list(
  M0 = lm(y_price ~ 1, data = train_df),
  M1 = lm(y_price ~ log_x3, data = train_df),
  M2 = lm(y_price ~ x2_age + log_x3, data = train_df),
  M3 = lm(y_price ~ x2_age + log_x3 + x5_lat, data = train_df),
  M4 = lm(y_price ~ x1_date + x2_age + log_x3 + x5_lat, data = train_df),
  M5 = lm(y_price ~ x1_date + x2_age + log_x3 + x4_stores + x5_lat, data = train_df),
  M6 = lm(y_price ~ x1_date + x2_age + log_x3 + x4_stores + x5_lat + x6_lon, data = train_df)
)

n_tr <- nrow(train_df)
folds <- sample(rep(1:10, length.out = n_tr))
cv_rmse <- function(fml) {
  err <- numeric(n_tr)
  for (k in 1:10) {
    m_k <- lm(fml, data = train_df[folds != k, ])
    err[folds == k] <- train_df$y_price[folds == k] -
      predict(m_k, newdata = train_df[folds == k, ])
  }
  sqrt(mean(err^2))
}

sigma2_full <- summary(cand_list$M6)$sigma^2

sel_tbl <- do.call(rbind, lapply(names(cand_list), function(nm) {
  m <- cand_list[[nm]]
  k <- length(coef(m))
  rss <- sum(residuals(m)^2)
  aic_v <- AIC(m)
  aicc_v <- aic_v + (2 * k * (k + 1)) / max(n_tr - k - 1, 1)
  bic_v <- BIC(m)
  cp_v <- rss / sigma2_full - (n_tr - 2 * k)
  data.frame(
    Model = nm,
    k = k,
    Adj_R2 = round(summary(m)$adj.r.squared, 4),
    Cp = round(cp_v, 2),
    AIC = round(aic_v, 2),
    AICc = round(aicc_v, 2),
    BIC = round(bic_v, 2),
    CV_RMSE = round(cv_rmse(formula(m)), 3),
    stringsAsFactors = FALSE
  )
}))

knitr::kable(sel_tbl, caption = "Candidate Model Comparison")
```

**Interpretation:** 
The results evaluate model performance by considering how well the model fits the data and how many predictors it uses. BIC tends to favor simpler models since it gives a higher penalty for adding more predictors. Meanwhile, Adjusted $R^2$, Mallows'$C_p$, AIC, AICc, and CV RMSE may favor models with more predictors if they help improve the results. By comparing all these, we can choose a model that fits the data well without adding unnecessary predictors rather than relying only on individual p-values.

# Part VII: Model Averaging

```{r part7-bma}
bic_vec <- sel_tbl$BIC
names(bic_vec) <- sel_tbl$Model
delta_bic <- bic_vec - min(bic_vec)

keep_m <- names(delta_bic[delta_bic <= 6])
w_raw <- exp(-0.5 * delta_bic[keep_m])
post_w <- w_raw / sum(w_raw)

occam_tbl <- data.frame(
  Model = keep_m,
  BIC = bic_vec[keep_m],
  Delta_BIC = round(delta_bic[keep_m], 3),
  Weight = round(post_w, 4)
)
knitr::kable(occam_tbl, row.names = FALSE, caption = "Occam's Window Models (Delta BIC <= 6)")

pip_vec <- sapply(pred_vars, function(v) {
  inc <- sapply(keep_m, function(m_nm) {
    v %in% attr(terms(cand_list[[m_nm]]), "term.labels")
  })
  sum(post_w[inc])
})
knitr::kable(data.frame(Predictor = pred_vars, PIP = round(pip_vec, 4)),
             row.names = FALSE, caption = "Posterior Inclusion Probabilities")

best_nm <- names(which.min(bic_vec))
pred_best <- predict(cand_list[[best_nm]], newdata = train_df)

pred_mat <- sapply(keep_m, function(m_nm) {
  predict(cand_list[[m_nm]], newdata = train_df)
})
pred_bma <- as.numeric(pred_mat %*% post_w)

cat("Best BIC (", best_nm, ") Train RMSE:",
    round(sqrt(mean((train_df$y_price - pred_best)^2)), 4), "\n")
cat("BMA Train RMSE:",
    round(sqrt(mean((train_df$y_price - pred_bma)^2)), 4), "\n")
```

**Interpretation:** 
The results show that there can be several models that performs well, so selecting only one model may not always give best results. By using BIC, we can identify which model fits, while posterior model weights show which models have stronger support. By using Bayesian Model Averaging (BMA), it allows us to combine predictions from different models, making the results less dependent on a single model and get more reliable results.

# Part VIII: Model Validation

```{r part8-validation}
locked_fml <- formula(cand_list[[which.min(bic_vec)]])
cat("Model:", paste(deparse(locked_fml), collapse = ""), "\n\n")

fit_tr_locked <- lm(locked_fml, data = train_df)
pred_tr <- predict(fit_tr_locked, newdata = train_df)
pred_va <- predict(fit_tr_locked, newdata = val_df)

metrics_fn <- function(y, yhat) {
  c(
    RMSE = sqrt(mean((y - yhat)^2)),
    MAE = mean(abs(y - yhat)),
    Val_R2 = cor(y, yhat)^2
  )
}

knitr::kable(round(rbind(
  Training = metrics_fn(train_df$y_price, pred_tr),
  Validation = metrics_fn(val_df$y_price, pred_va)
), 4), caption = "Predictive Performance: Training vs. Validation")

fit_va_conf <- lm(locked_fml, data = val_df)
conf_tbl <- cbind(
  Estimate = coef(fit_va_conf),
  confint(fit_va_conf),
  `Pr(>|t|)` = coef(summary(fit_va_conf))[, "Pr(>|t|)"]
)
knitr::kable(round(conf_tbl, 4), caption = "Confirmatory Fit on Validation Sample")
```

**Interpretation:** 
The results from the training and validation sets help us determine if the modle can make good predictions using new data, not just the data used during model building. Comparing RMSE, MAE, and $R^2$ show how well the model performs on both sets. Using the same data for selecting and evaluating the model may lead to misleading p-values. Therefore, using a separate validation set helps provide more reliable results.

# Part IX: Polynomial Regression and Interaction Effects

```{r part9-poly}
train_df$age_c <- train_df$x2_age - mean(train_df$x2_age)
train_df$mrt_c <- train_df$log_x3 - mean(train_df$log_x3)

m_lin  <- lm(y_price ~ age_c + mrt_c, data = train_df)
m_quad <- lm(y_price ~ age_c + mrt_c + I(age_c^2) + I(mrt_c^2), data = train_df)
m_full <- lm(y_price ~ age_c + mrt_c + I(age_c^2) + I(mrt_c^2) + age_c:mrt_c,
             data = train_df)

print(anova(m_lin, m_quad, m_full))

knitr::kable(data.frame(
  Model = c("Linear", "Quadratic", "Second-Order + Interaction"),
  Adj_R2 = round(c(summary(m_lin)$adj.r.squared,
                   summary(m_quad)$adj.r.squared,
                   summary(m_full)$adj.r.squared), 4),
  AIC = round(c(AIC(m_lin), AIC(m_quad), AIC(m_full)), 2),
  BIC = round(c(BIC(m_lin), BIC(m_quad), BIC(m_full)), 2)
), caption = "Polynomial and Interaction Comparison")

b_p <- coef(m_full)
mrt_q <- quantile(train_df$mrt_c, probs = c(0.25, 0.5, 0.75))
cond_slope <- b_p["age_c"] + 2 * b_p["I(age_c^2)"] * 0 + b_p["age_c:mrt_c"] * mrt_q

knitr::kable(data.frame(
  MRT_Quartile = c("Q1 (Closer)", "Median", "Q3 (Farther)"),
  Centered_MRT = round(mrt_q, 3),
  Cond_Slope_Age = round(cond_slope, 4)
), row.names = FALSE, caption = "Conditional Slope of House Age")

age_g <- seq(min(train_df$age_c), max(train_df$age_c), length.out = 30)
mrt_g <- seq(min(train_df$mrt_c), max(train_df$mrt_c), length.out = 30)
grid_p <- expand.grid(age_c = age_g, mrt_c = mrt_g)
z_p <- matrix(predict(m_full, newdata = grid_p), nrow = length(age_g), ncol = length(mrt_g))

contour(
  age_g + mean(train_df$x2_age),
  mrt_g + mean(train_df$log_x3),
  z_p,
  xlab = "House Age (years)",
  ylab = "log(Distance to MRT)",
  main = "Age and MRT Distance"
)
```

**Interpretation:** 
The results indicate that the relationship between house prices and the predictors is not purely linear.  The inclusion of quadratic and interaction terms helps explain how the effect of house age changes depending on the distance to the nearest MRT station. The conditional slopes and plot also show that the influence of house age on housing prices varies across different property ages and MRT distances.
