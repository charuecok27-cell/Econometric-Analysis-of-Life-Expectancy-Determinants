colnames(X2015_DATASET)
# Shorten variable names
names(X2015_DATASET) <- c("countries",
                          "life_exp",     # Life expectancy
                          "infant_death", # infant deaths
                          "hepB",         # Hepatitis B
                          "bmi",          # BMI
                          "u5_deaths",    # under-five deaths
                          "hiv",          # HIV
                          "gdp",          # GDP
                          "pop"           # Population
)

#regress raw data
# Run linear model
model <- lm(life_exp ~ infant_death + hepB +
              bmi + u5_deaths + hiv + gdp + pop,
            data = X2015_DATASET)

summary(model)


###LINEARITY
##Component + Residual Plots and partial regression plots
install.packages(car)
library(car)
crPlots(model)

par(mfrow = c(1,1))   # one plot at a time

# CR plots for each predictor individually
crPlot(model, "infant_death")
crPlot(model, "hepB")
crPlot(model, "bmi")
crPlot(model, "u5_deaths")
crPlot(model, "hiv")
crPlot(model, "gdp")
crPlot(model, "pop")

par(mfrow = c(1, 1))
# --- Generate Partial Regression (Added-Variable) Plots ---
avPlots(model)

###Transformed model
df <- X2015_DATASET
X2015_DATASET$infant_death_log <- log(X2015_DATASET$infant_death + 1)
X2015_DATASET$u5_log <- log(X2015_DATASET$u5_deaths + 1)
X2015_DATASET$gdp_log <- log(X2015_DATASET$gdp)
X2015_DATASET$pop_log <- log(X2015_DATASET$pop)
X2015_DATASET$hepB_sq <- X2015_DATASET$hepB^2
X2015_DATASET$bmi_sq <- X2015_DATASET$bmi^2
X2015_DATASET$hiv_log <- log(X2015_DATASET$hiv)


model_final <- lm(
  life_exp ~ 
    infant_death_log +
  hepB_sq +
    bmi + bmi_sq +
    u5_log + 
    hiv_log +
    gdp_log +
    pop_log,
  data = X2015_DATASET
)
summary(model_final)
crPlots(model_final)

### HETEROSCEDASTICITY

# Extract residuals
residuals_raw <- residuals(model_final)

# Extract standardized residuals
std_residuals <- rstandard(model_final)

# Compute squared standardized residuals
std_residuals_sq <- std_residuals^2

# Extract fitted values (y-hat)
yhat <- fitted(model_final)

# Plot yhat vs standardized residuals squared
par(mfrow = c(1, 1))
plot(yhat, std_residuals_sq,
     xlab = "Fitted Values (ŷ)",
     ylab = "Standardized Residuals²",
     main = "ŷ vs Standardized Residuals²",
     pch = 19, col = "darkblue")
lines(lowess(yhat, std_residuals_sq),
      col = "red", lwd = 2)   # LOWESS curve

library(lmtest)
bptest (model_final)

#### NORMALITY
shapiro.test(X2015_DATASET$life_exp)
e<- residuals(model_final)
std_e <- rstandard(model_final)
shapiro.test(e)


par(mfrow = c(1, 1))   # reset to one plot
qqnorm(X2015_DATASET$life_exp,
       main = "QQ Plot of Life Expectancy",
       cex = 1.2, pch = 19)   # bigger points
qqline(X2015_DATASET$life_exp,
       col = "red", lwd = 2)


library(MASS)

df_clean <- X2015_DATASET[complete.cases(
  X2015_DATASET[, c(
    "life_exp", "infant_death_log" , "hepB_sq",
    "bmi", "bmi_sq", "u5_log", "hiv_log",
    "gdp_log", "pop_log"
  )]
), ]
nrow(df_clean)
model_final <- lm(
  life_exp ~ 
    infant_death_log +
     hepB_sq +
    bmi + bmi_sq +
    u5_log +
    hiv_log +
    gdp_log +
    pop_log,
  data = df_clean
)
summary(model_final)

## BOOTSTRAPPING
set.seed(123)

B <- 1000
y_hat <- fitted(model_final)
n  <- length(y_hat)

boot_coef <- matrix(NA, nrow = B, ncol = length(coef(model_final)))
colnames(boot_coef) <- names(coef(model_final))

for(i in 1:B){
  
  # Simulated dependent variable same length as df_clean
  y_sim <- y_hat + rnorm(n, 0, sigma(model_final))
  
  # Refit model using df_clean
  model_sim <- lm(
    y_sim ~ 
      infant_death_log +
       hepB_sq +
      bmi + bmi_sq +
      u5_log +
      hiv_log +
      gdp_log +
      pop_log,
    data = df_clean
  )
  
  boot_coef[i, ] <- coef(model_sim)
}
apply(boot_coef, 2, summary)
boot_ci <- apply(boot_coef, 2, quantile, probs = c(0.025, 0.975))
boot_ci

# bootstraping plots (adjust if needed)

par(mfrow = c(4, 3))

par(
  mfrow = c(3, 4),    # 3 rows, 4 columns = 12 slots (10 will fill)
  cex = 1.1,          # medium text & points
  mar = c(4, 4, 3, 2) # medium margins (bottom, left, top, right)
)
par(mfrow = c(1, 1))   # go back to 1 plot per page
plot(model_final)

orig_coef <- coef(model_final)

for (coef_name in colnames(boot_coef)) {
  hist(
    boot_coef[, coef_name],
    main = paste("Bootstrap Distribution:", coef_name),
    xlab = coef_name,
    col = "lightblue",
    border = "white"
  )
  abline(v = orig_coef[coef_name], col = "red", lwd = 2)
}

model_refined <- lm(
  life_exp ~ 
     infant_death_log + hepB_sq +
    bmi_sq +
    u5_log +
    hiv_log +
    gdp_log +
    pop_log,
  data = X2015_DATASET
)


m1 <- model_final
m2 <- lm(
  life_exp ~ 
    infant_death_log+ hepB_sq +
    bmi_sq +
    u5_log +
    hiv_log +
    gdp_log +
    pop_log,
  data = X2015_DATASET
)
AIC(m1, m2)
BIC(m1, m2)
summary(m1)$adj.r.squared
summary(m2)$adj.r.squared



# Install if not installed
install.packages("leaps")

library(leaps)

# Compute subset regressions including Cp
cp_results <- regsubsets(
  life_exp ~ 
    infant_death_log +
    hepB_sq +
    bmi + bmi_sq +
    u5_log +
    hiv_log +
    gdp_log +
    pop_log,
  data = df_clean,
  nbest = 1,             # best model for each size
  really.big = TRUE
)

cp_summary <- summary(cp_results)

# Display Mallows Cp for all subset models
cp_summary$cp


results_table <- data.frame(
  Variables = apply(cp_summary$which, 1, function(r) {
    paste(names(r)[r][-1], collapse = ", ")
  }),
  RSS = cp_summary$rss,
  Adj_R2 = cp_summary$adjr2,
  Cp = cp_summary$cp
)

print(results_table)
par(mfrow = c(1, 1))
plot(cp_summary$cp, type = "b",
     xlab = "Number of Predictors",
     ylab = "Mallow's Cp",
     main = "Mallow's Cp Plot")
abline(a = 0, b = 1, col = "red", lwd = 2)   # ideal Cp line (Cp = p)
best_index <- which.min(cp_summary$cp)   # row with minimum Cp
best_index
best_vars <- names(which(cp_summary$which[best_index, ]))[ -1 ]   # remove intercept column
best_vars
best_formula <- as.formula(
  paste("life_exp ~", paste(best_vars, collapse = " + "))
)

best_model <- lm(best_formula, data = df_clean)
summary(best_model)

# Install if not already installed
install.packages("car")

library(car)

vif_values <- vif(best_model)
vif_values

# Correlation matrix of predictors only
cor_matrix <- cor(X2015_DATASET[, c("hepB_sq", "bmi_sq", "u5_log", "hiv_log", "gdp_log", "pop_log")],
                  use = "complete.obs")
cor_matrix

# Design matrix from the best model
best_model <- lm(life_exp ~ hepB_sq + bmi_sq + u5_log + hiv_log + gdp_log + pop_log,
                 data = X2015_DATASET)

# BEST MODEL PREDICTORS
# ------------------------
X <- model.matrix(lm(life_exp ~ hepB_sq + bmi_sq + u5_log + hiv_log + gdp_log + pop_log,
                     data = X2015_DATASET))[, -1]   # remove intercept

# ------------------------
# 1. Correlation Matrix
# ------------------------
cor_matrix <- cor(X)
print("Correlation Matrix:")
print(cor_matrix)

# ------------------------
# 2. Eigenvalues of X'X (unscaled)
# ------------------------
eigen_XtX <- eigen(t(X) %*% X)$values
print("Eigenvalues of X'X (without intercept):")
print(eigen_XtX)

# ------------------------
# 3. Eigenvalues of Z'Z (Scaled Matrix)
# ------------------------
Z <- scale(X)  # standardize predictors
eigen_ZtZ <- eigen(t(Z) %*% Z)$values
print("Eigenvalues of Z'Z (scaled):")
print(eigen_ZtZ)

# ------------------------
# 4. Condition Indices and Condition Number
# ------------------------
condition_indices <- sqrt(max(eigen_ZtZ) / eigen_ZtZ)
names(condition_indices) <- colnames(X)
print("Condition Indices:")
print(condition_indices)

# Condition number using eigenvalues
cond_number <- sqrt(max(eigen_values) / min(eigen_values))
cond_number

library(car)
vif(best_model)

leverages <- hatvalues(best_model)
leverages
# Threshold often used: 2p/n or 3p/n (p = no. of parameters including intercept)


r_standard <- rstandard(best_model)      # Standardized residuals
r_student  <- rstudent(best_model)       # Studentized residuals
r_standard
r_student

df_betas <- dfbetas(best_model)
df_betas
# Rule of thumb: |DFBETAS| > 2/sqrt(n) indicates influence

df_fits <- dffits(best_model)
df_fits
# Threshold: |DFFITS| > 2 * sqrt(p/n)

cooks_d <- cooks.distance(best_model)
cooks_d
# Large if > 4/n

cov_ratio <- covratio(best_model)
cov_ratio
# Values outside (1 ± 3p/n) suggest influence

which(leverages > (2 * length(coef(best_model)) / nrow(X2015_DATASET)))
which(abs(r_student) > 2)
which(cooks_d > (4 / nrow(X2015_DATASET)))
which(abs(df_fits) > (2 * sqrt(length(coef(best_model)) / nrow(X2015_DATASET))))

##cook's D vs residuals
plot(rstudent(best_model), 
     cooks.distance(best_model),
     xlab = "Studentized Residuals",
     ylab = "Cook's Distance",
     main = "Cook's Distance vs Studentized Residuals",
     pch = 19, col = "blue")

abline(h = 4/(nrow(X2015_DATASET)-length(coef(best_model))), col = "red", lty = 2)
text(rstudent(best_model), cooks.distance(best_model), labels = 1:nrow(X2015_DATASET), pos = 4, cex = 0.7)

library(car)
influencePlot(best_model, 
              main = "Influence Plot for best_model")

## cook's D vs hii/(1-hii)

# Leverage (hii)
hii <- hatvalues(best_model)

length(hii)
length(cooks_d)
# Transformation h/(1-h)
h_trans <- hii / (1 - hii)

# Plot
plot(h_trans, cooks_d,
     xlab = "hii / (1 - hii)",
     ylab = "Cook's Distance",
     main = "Cook's D vs hii / (1 - hii)",
     pch = 19, col = "darkblue")

# Add cutoff line for Cook's D
abline(h = 4/(nrow(X2015_DATASET) - length(coef(best_model))), col = "red", lty = 2)

# Label points
text(h_trans, cooks_d, labels = 1:length(hii), pos = 4, cex = 0.7)

# Remove the selected observations from the dataset
X2015_DATASET_clean <- X2015_DATASET[-c(65, 129, 107, 34), ]

# Re-run the model on the cleaned dataset
model_best_clean <- lm(life_exp ~ hepB_sq + bmi_sq + u5_log +
                         hiv_log + gdp_log + pop_log,
                       data = X2015_DATASET_clean)

# Display the regression summary
summary(model_best_clean)

summary(best_model)          # Original model
summary(model_best_clean)    # After removing influentials

# Load required libraries
library(ggplot2)

anova(model_best_clean)





