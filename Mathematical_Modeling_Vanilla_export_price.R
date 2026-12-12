# ==============================================================================
# CLEAR THE R ENVIRONMENT
# ==============================================================================
rm(list = ls()) # Remove all objects, data frames, and variables from memory
graphics.off()  # Close all open graphics devices
cat("\014")     # Clear the R console

# ==============================================================================
# Load required packages
# ==============================================================================
if (!require("readxl"))   install.packages("readxl")
library(readxl)
if (!require("openxlsx")) install.packages("openxlsx")
library(openxlsx)
if (!require("dplyr"))   install.packages("dplyr")
library(dplyr)
if (!require("ggplot2"))   install.packages("ggplot2")
library(ggplot2)
if (!require("tseries"))   install.packages("tseries")
library(tseries)  # For ADF and PP stationarity tests
if (!require("e1071"))   install.packages("e1071")
library(e1071) # For Skewness and Kurtosis calculations
if (!require("evd"))   install.packages("evd")
library(evd)    # For MLE (fgev) and POT (fpot)
if (!require("lmomco"))   install.packages("lmomco")
library(lmomco) # For L-Moments (lmoms / pargev)
if (!require("rugarch"))   install.packages("rugarch")
library(rugarch) # For GARCH analysis

# ==============================================================================
#           Import the "Unit Price Dynamics (USD/kg)" dataset
# ==============================================================================

# Import the Excel file into an R data frame
dossier <- "/Users/........."
nom_fichier <- "Madagascar_vanilla_export_price_data.csv"
chemin_complet <- file.path(dossier, nom_fichier)
Vanilla_export_price_data <- read.csv(chemin_complet, sep = ";", header = TRUE)
names(Vanilla_export_price_data)

Vanilla_export_price_data <- Vanilla_export_price_data %>%
  mutate(
    Monthly_Negative_Log_Return = - (log(Unit_price_per_Kg_USD) - log(lag(Unit_price_per_Kg_USD)))
  )

# Drop the row containing NA (first observation)
Vanilla_export_price_data <- Vanilla_export_price_data %>%
  filter(!is.na(Monthly_Negative_Log_Return))


# ==============================================================================
#                             TIME SERIES & HISTOGRAMS
# ==============================================================================

# ====== Plot 1: Monthly Negative Log Return
Vanilla_export_price_data$Date <- as.Date(paste(Vanilla_export_price_data$Year, 
                                                Vanilla_export_price_data$Month, 
                                        "01", sep = "-"))

# The histogram of Monthly Negative Log Return
ggplot(Vanilla_export_price_data, aes(x = Date, y = Monthly_Negative_Log_Return)) +
  geom_segment(aes(x = Date, xend = Date, y = 0, yend = Monthly_Negative_Log_Return), 
               color = "blue", linewidth = 0.5) +
  scale_x_date(
    date_breaks = "10 years", 
    date_labels = "%Y",
    limits = c(as.Date("1995-01-01"), as.Date("2025-12-31"))
  ) +
  scale_y_continuous(
    breaks = seq(-2, 2, by = 0.5) 
  ) +
  labs(
    title = "",
    x = "Year",
    y = "Monthly Negative Log Return"
  ) +
  theme_bw() + 
  theme(
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank(),
    axis.text = element_text(color = "black", size = 10),
    axis.title = element_text(color = "black", size = 10)
  )


# ====== Plot 2: Unit Price Dynamics (USD)

# Create the Date column in Date format if not already created
Vanilla_export_price_data$Date <- as.Date(paste(Vanilla_export_price_data$Year,
                                                Vanilla_export_price_data$Month,
                                        "01", sep = "-"))

# The histogram of Unit Price Dynamics
ggplot(Vanilla_export_price_data, aes(x = Date, y = Unit_price_per_Kg_USD)) +
  geom_line(color = "blue", linewidth = 0.6, na.rm = TRUE) +
  geom_point(color = "red", size = 0.9, alpha = 0.7, na.rm = TRUE) +
  scale_x_date(
    date_breaks = "10 years",
    date_labels = "%Y",
    limits = c(as.Date("1995-01-01"), as.Date("2025-12-31"))
  ) +
  labs(
    title = "",
    x = "Year",
    y = "Unit Price Dynamics (USD/kg)"
  ) +
  theme_bw() +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text = element_text(color = "black", size = 10),
    axis.title = element_text(color = "black", size = 10)
  )



# ====== Plot 3: Histogram of Annual Loss Maxima (EVT)
Annual_Loss_Maxima <- Vanilla_export_price_data%>%
  group_by(Year) %>%
  summarise(
    Max_Negative_Log_Return = max(Monthly_Negative_Log_Return, na.rm = TRUE),
    .groups = "drop"
  )

# Total number of valid annual blocks for EVT
n_blocks <- nrow(Annual_Loss_Maxima)
print(paste("Total number of valid annual blocks for EVT :", n_blocks))

# The histogram of annual maxima
ggplot(Annual_Loss_Maxima, aes(x = Max_Negative_Log_Return)) +
  geom_histogram(aes(y = after_stat(density)), bins = 8, fill = "steelblue", color = "white", alpha = 0.8) +
  geom_density(color = "firebrick", linewidth = 0.5) +
  labs(
    title = "Histogram of Annual Loss Maxima (EVT)", 
    subtitle = "Distribution of extreme loss peaks per year",
    x = "Annual Maximum of Negative Log Return",
    y = "Density"
  ) +
  theme_minimal()


# ====== Plot 4: Histogram of Monthly Values
ggplot(Vanilla_export_price_data, aes(x = Monthly_Negative_Log_Return)) +
  geom_histogram(aes(y = after_stat(density)), bins = 15, fill = "forestgreen", color = "white", alpha = 0.8) +
  geom_density(color = "darkred", linewidth = 0.5) +
  labs(
    title = "Histogram of Monthly Values",
    subtitle = "Distribution of monthly negative log returns",
    x = "Monthly negative log return",
    y = "Density"
  ) +
  theme_minimal()


# ==============================================================================
#               Time series stationarity tests:
# ==============================================================================

# Augmented Dickey-Fuller (ADF) test
options(scipen = 999)
adf_test <- adf.test(Vanilla_export_price_data$Monthly_Negative_Log_Return)
print(adf_test$p.value)
p_val_exacte_ADF <- adf_test$p.value
stat_adf <- adf_test$statistic
cat("Statistique ADF :", stat_adf, "\n")
cat("P-valeur exacte :", format(p_val_exacte_ADF, scientific = TRUE), "\n")
# Remark: p-value smaller than printed p-value


# Phillips-Perron (PP) test
options(scipen = 999)
pp_test <- pp.test(Vanilla_export_price_data$Monthly_Negative_Log_Return)
p_val_exacte_PP <- pp_test$p.value
stat_PP <- pp_test$statistic
cat("Statistique PP :", stat_PP, "\n")
cat("P-valeur exacte :", format(p_val_exacte_PP, scientific = TRUE), "\n")

# Remark: p-value smaller than printed p-value

# ==============================================================================
#                             SUMMARY STATISTICS
# ==============================================================================
# Extract clean series (removing any NAs)
x <- na.omit(Vanilla_export_price_data$Monthly_Negative_Log_Return)
# Compute summary statistics
Statistical_parameter <- data.frame(
  Statistic = c("Mean", "Median", "Standard Deviation", "Skewness", "Kurtosis", "Minimum", "Maximum"),
  Value = c(
    mean(x),
    median(x),
    sd(x),
    skewness(x, type = 2), 
    kurtosis(x, type = 2),
    min(x),
    max(x)
  )
)
# Format values for readability
Statistical_parameter$Value <- format(Statistical_parameter$Value, scientific = FALSE, trim = TRUE)
print(Statistical_parameter)
# ==============================================================================
#                             GEV Approach
# ==============================================================================
# Ensure there are no missing values
x_max <- na.omit(Annual_Loss_Maxima$Max_Negative_Log_Return)

# ====== METHOD 1: Maximum Likelihood Estimation (MLE)
fit_mle <- fgev(x_max, method = "BFGS")
# Extract MLE parameters and variance-covariance matrix (for 95% CIs)
param_mle <- fit_mle$estimate # c(location, scale, shape) -> mu, sigma, xi
se_mle <- sqrt(diag(fit_mle$var))

# Compute 95% confidence intervals for MLE (estimate +/- 1.96 * SE)
ci_mle_low  <- param_mle - 1.96 * se_mle
ci_mle_high <- param_mle + 1.96 * se_mle
width_mle   <- ci_mle_high - ci_mle_low



# ====== METHOD 2: L-Moments (LMOM)
# Compute sample L-moments
lmr <- lmoms(x_max)
# Fit GEV via L-moments
fit_lmom <- pargev(lmr)
# Convert shape parameter from lmom convention (k = -xi) to standard GEV convention (xi > 0 for heavy tail)
param_lmom <- fit_lmom$para # c(location, scale, k_lmom) -> mu, sigma, xi
param_lmom[3] <- -param_lmom[3]

# Use parametric bootstrap to estimate confidence intervals for LMOM
set.seed(123)
n_boot <- 500
boot_params <- matrix(NA, nrow = n_boot, ncol = 3)

for (i in 1:n_boot) {
  # Pass shape = -param_lmom[3] because lmom::rgev uses k = -xi
  boot_sample <- rgev(length(x_max), loc = param_lmom[1], scale = param_lmom[2], shape = -param_lmom[3])
  b_lmr <- try(lmoms(boot_sample), silent = TRUE)
  if (!inherits(b_lmr, "try-error")) {
    b_fit <- try(pargev(b_lmr), silent = TRUE)
    if (!inherits(b_fit, "try-error")) {
      b_para <- b_fit$para
      b_para[3] <- -b_para[3]
      boot_params[i, ] <- b_para
    }
  }
}
boot_params <- na.omit(boot_params)
ci_lmom_low  <- apply(boot_params, 2, quantile, probs = 0.025)
ci_lmom_high <- apply(boot_params, 2, quantile, probs = 0.975)
width_lmom   <- ci_lmom_high - ci_lmom_low




# ====== BUILD FINAL COMPARISON TABLE
format_est_ci <- function(est, low, high) {
  sprintf("%.6f (%.6f, %.6f)", est, low, high)
}
Comparison_GEV_parameters <- data.frame(
  Method = c("MLE", "", "", "LMOM", "", ""),
  Parameter = rep(c("μ", "σ", "ξ"), 2),
  Estimated_Values_CI = c(
    format_est_ci(param_mle[1], ci_mle_low[1], ci_mle_high[1]),
    format_est_ci(param_mle[2], ci_mle_low[2], ci_mle_high[2]),
    format_est_ci(param_mle[3], ci_mle_low[3], ci_mle_high[3]),
    format_est_ci(param_lmom[1], ci_lmom_low[1], ci_lmom_high[1]),
    format_est_ci(param_lmom[2], ci_lmom_low[2], ci_lmom_high[2]),
    format_est_ci(param_lmom[3], ci_lmom_low[3], ci_lmom_high[3])
  ),
  Width_of_CI = c(
    sprintf("%.6f", width_mle[1]),
    sprintf("%.6f", width_mle[2]),
    sprintf("%.6f", width_mle[3]),
    sprintf("%.6f", width_lmom[1]),
    sprintf("%.6f", width_lmom[2]),
    sprintf("%.6f", width_lmom[3])
  )
)
print(Comparison_GEV_parameters)
# ==============================================================================
#                             VaR estimates for the GEV approach
# ==============================================================================
# Set GEV parameters estimated above
mu    <- param_mle[1]
sigma <- param_mle[2]
xi    <- param_mle[3]

# Define target quantile levels
p_levels <- c(0.90, 0.95, 0.99)
# Compute VaR using the GEV quantile function (qgev)
var_values <- qgev(p_levels, loc = mu, scale = sigma, shape = xi)
# Create final results table
table_var_GEV_approch <- data.frame(
  Quantiles_Level = c("90%", "95%", "99%"),
  VaR = sprintf("%.6f", var_values)
)
# Print table in the R console
print(table_var_GEV_approch, row.names = FALSE)


# ==============================================================================
#              POT Approach or Generalized Pareto Distribution
# ==============================================================================
# Ensure there are no missing values
x <- na.omit(Vanilla_export_price_data$Monthly_Negative_Log_Return)
# Plot Mean Residual Life (MRL) chart
mrlplot(x)
# Set threshold (e.g., 90th or 95th percentile of the series)
seuil <- quantile(x, probs = 0.90) 
print(paste("Seuil choisi (u) :", seuil))

# Fit GPD model via Maximum Likelihood Estimation (MLE)
fit_pot <- fpot(x, threshold = seuil)

# Print results (scale and shape parameters, along with standard errors)
print(fit_pot)

# Extract estimated parameters
param_scale <- fit_pot$estimate["scale"]
param_shape <- fit_pot$estimate["shape"]

cat("Paramètre d'échelle (sigma) :", param_scale, "\n")
cat("Paramètre de forme (xi) :", param_shape, "\n")


# Total number of observations and number of threshold exceedances
N <- length(x)
N_u <- length(x[x > seuil])
fractions_exceedance <- N_u / N

# Define target quantile levels
p_levels <- c(0.90, 0.95, 0.99)

# Compute POT VaR
calcul_var_pot <- function(p, u, sigma, xi, phi_u) {
  if (xi == 0) {
    return(u + sigma * log(phi_u / (1 - p)))
  } else {
    return(u + (sigma / xi) * (((1 - p) / phi_u)^(-xi) - 1))
  }
}

var_pot_values <- sapply(p_levels, function(p) {
  calcul_var_pot(p, seuil, param_scale, param_shape, fractions_exceedance)
})

# Create final POT VaR table
table_var_pot <- data.frame (
  Quantiles_Level = c("90%", "95%", "99%"),
  VaR_POT = sprintf("%.6f", var_pot_values)
)

print(table_var_pot, row.names = FALSE)




# ==============================================================================
#                        Hybrid GARCH-EVT Model
# ==============================================================================
# Prepare time series and align dates
r <- as.numeric(Vanilla_export_price_data$Monthly_Negative_Log_Return)
dates_r <- Vanilla_export_price_data$Date


# ======= STEP 1: Specification and estimation of the GARCH(1,1) model
spec_garch <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(0, 0), include.mean = TRUE),
  distribution.model = "std" 
)
fit_garch <- ugarchfit(spec = spec_garch, data = r) # Fit GARCH model to the series
print(fit_garch)



# ======= STEP 2: Extract standardized residuals (z_t)
# Convert explicitly to a numeric vector to avoid issues with evd::fpot
residus_std <- as.numeric(residuals(fit_garch, standardize = TRUE)) 


# ======= STEP 3: Apply POT (GPD) to standardized residuals
seuil_res <- as.numeric(quantile(residus_std, probs = 0.90))
cat("Seuil choisi sur les résidus standardisés (u) :", seuil_res, "\n")

# Fit GPD via Maximum Likelihood Estimation (MLE)
fit_gpd <- fpot(residus_std, threshold = seuil_res) 
print(fit_gpd)

# Extract estimated GPD parameters
sigma_gpd <- as.numeric(fit_gpd$estimate["scale"]) 
xi_gpd <- as.numeric(fit_gpd$estimate["shape"])

# Explicitly compute phi_u (exceedance probability/proportion)
N_res <- length(residus_std)
N_u_res <- sum(residus_std > seuil_res)
phi_u <- N_u_res / N_res
cat("Nombre de dépassements (N_u) :", N_u_res, "| Proportion (phi_u) :", phi_u, "\n")

# ======= STEP 4: Compute hybrid dynamic Value at Risk (VaR)
p_levels <- c(0.90, 0.95, 0.99)
calcul_var_gpd_vector <- function(p_vec, u, sigma, xi, phi_u) {
  sapply(p_vec, function(p) {
    if (abs(xi) < 1e-8) {
      return(u + sigma * log(phi_u / (1 - p)))
    } else {
      return(u + (sigma / xi) * (((1 - p) / phi_u)^(-xi) - 1))
    }
  })
}

# Compute static GPD VaR on standardized residuals (90%, 95%, 99%)
var_res_values <- calcul_var_gpd_vector(p_levels, seuil_res, sigma_gpd, xi_gpd, phi_u)

table_var_residus <- data.frame(
  Niveau_Confiance = c("90%", "95%", "99%"),
  VaR_GPD_Residus = round(var_res_values, 6)
)
print("--- VaR sur les résidus standardisés (GPD) ---")
print(table_var_residus, row.names = FALSE)

# Compute overall hybrid dynamic VaR (GARCH-EVT): VaR_t(p) = mu_t + sigma_t * z_p
mu_t <- as.numeric(fitted(fit_garch))
sigma_t <- as.numeric(sigma(fit_garch))

matrice_var_dynamique <- sapply(var_res_values, function(v_res) {
  mu_t + sigma_t * v_res
})

colnames(matrice_var_dynamique) <- c("VaR_Hybride_90pct", "VaR_Hybride_95pct", "VaR_Hybride_99pct")

resultats_dyn_var_globale <- data.frame(
  Date = dates_r,
  Rendement_log_negatif = r,
  Volatilite_GARCH = sigma_t,
  matrice_var_dynamique
)

print("--- Extrait de la VaR dynamique hybride temporelle ---")
print(head(resultats_dyn_var_globale))

# Summary statistics of dynamic VaR across the full sample
resume_VaR_dynamiques_globale <- data.frame(
  Niveau = c("90%", "95%", "99%"),
  VaR_Moyenne = colMeans(matrice_var_dynamique),
  VaR_Maximale_Crise = apply(matrice_var_dynamique, 2, max)
)
print("--- Résumé statistique des VaR dynamiques sur la période ---")
print(resume_VaR_dynamiques_globale, row.names = FALSE)





# ==============================================================================
#                     VaR BACKTESTING (POT vs GARCH-EVT)
# ==============================================================================

# 1. Dynamic GARCH-EVT VaR series (from matrice_var_dynamique)
VaR_garch_90 <- matrice_var_dynamique[, "VaR_Hybride_90pct"]
VaR_garch_95 <- matrice_var_dynamique[, "VaR_Hybride_95pct"]
VaR_garch_99 <- matrice_var_dynamique[, "VaR_Hybride_99pct"]

# 2. Static POT/GPD VaR series (from var_pot_values)
VaR_pot_90 <- rep(var_pot_values[1], length(r))
VaR_pot_95 <- rep(var_pot_values[2], length(r))
VaR_pot_99 <- rep(var_pot_values[3], length(r))

# 3. Backtesting helper function (Kupiec uc and Christoffersen cc tests)
run_backtest <- function(losses, var_series, alpha) {
  bt <- VaRTest(alpha = alpha, actual = -losses, VaR = -var_series, conf.level = 0.95)
  data.frame(
    Expected_Exceed = round(bt$expected.exceed, 2),
    Actual_Exceed   = bt$actual.exceed,
    Empirical_Rate  = round(bt$actual.exceed / length(losses) * 100, 2),
    LR_uc           = round(bt$uc.LRstat, 4),
    p_uc            = round(bt$uc.LRp, 4),
    LR_cc           = round(bt$cc.LRstat, 4),
    p_cc            = round(bt$cc.LRp, 4)
  )
}

# 4. Run tests and display summary table
tableau_backtest <- rbind(
  POT_90       = run_backtest(r, VaR_pot_90, 0.10),
  GARCH_EVT_90 = run_backtest(r, VaR_garch_90, 0.10),
  POT_95       = run_backtest(r, VaR_pot_95, 0.05),
  GARCH_EVT_95 = run_backtest(r, VaR_garch_95, 0.05),
  POT_99       = run_backtest(r, VaR_pot_99, 0.01),
  GARCH_EVT_99 = run_backtest(r, VaR_garch_99, 0.01)
)

print(tableau_backtest)
