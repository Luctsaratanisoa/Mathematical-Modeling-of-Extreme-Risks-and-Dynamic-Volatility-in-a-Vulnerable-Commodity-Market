Mathematical Modeling of Extreme Risks and Dynamic Volatility in a Vulnerable Commodity Market: A Comparative GEV–POT and GARCH–EVT Approach Applied to Madagascar’s ”Green Gold”

By Luc RABEFIHAVANANA
============================================================


This repository contains the R script supporting applied mathematics and econometrics research on extreme risk modeling and volatility dynamics of Madagascar's vanilla export prices from 1995 to 2025.

I- Overview of the Methodology

The script implements a complete econometric and Extreme Value Theory (EVT) workflow on monthly negative log returns derived from the unit export price series (Unit_price_per_Kg_USD):

============================================================

Section 1. Data Preparation & Return Calculation:
	Imports the CSV dataset (sep = ";", header = TRUE), 
	Constructs monthly dates (`YYYY-MM-01`), and computes monthly negative log returns:
   			r_t = - ( ln(P_t) - ln(P_{t-1}) )

============================================================

Section 2. Exploratory Plots & Histograms (`ggplot2`):
   	- Plot 1: Monthly Negative Log Return time series.
   	- Plot 2: Unit Price Dynamics (`USD/kg`) from 1995 to 2025.
   	- Plot 3: Histogram of Annual Loss Maxima (EVT), Distribution of extreme loss peaks per year.
   	- Plot 4: Histogram of Monthly Values, Distribution of monthly negative log returns.

============================================================

Section 3. Stationarity & Summary Statistics: Runs Augmented Dickey-Fuller (ADF.test) and Phillips-Perron (PP.test) stationarity tests, and computes descriptive statistics (Mean, Median, Standard Deviation, Skewness, Kurtosis, Minimum, Maximum).

============================================================

Section 4. Block Maxima / GEV Approach: Fits Generalized Extreme Value (GEV) models to annual loss maxima using
   		- Maximum Likelihood Estimation (MLE) 
   		- L-Moments (LMOM)
Computes static GEV Value at Risk (VaR) at the 90%, 95%, and 99% confidence levels .

============================================================

Section 5. Peaks Over Threshold (POT / GPD) Approach:
		- Plots the Mean Residual Life, sets the threshold at the 90th percentile, 
		- Estimates Generalized Pareto Distribution (GP`) parameters 
		- Omputes static POT- VaR (90%, 95%, 99%).

============================================================

Section 6. Hybrid GARCH-EVT Model:
   	- Fits a sGARCH(1,1) model with a Student-t innovation distribution.
   	- Extracts standardized residuals (z_t) and fits a GPD above the 90th percentile threshold.
   	- Computes dynamic hybrid Value at Risk across time

============================================================

Section7. VaR Backtesting: Compares static  POT/GPD  and dynamic  GARCH-EVT,  VaR forecasts at 90%, 95%, and 99% confidence levels using Kupiec's unconditional coverage (LR_uc, p_uc) and Christoffersen's conditional coverage (LR_cc, p_cc) tests via rugarch::VaRTest.


============================================================

Repository Structure

		- "README.md": Documentation of the methodology, dependencies, and data handling.
		- "Mathematical_Modeling_Vanilla_export_price.R": Main R script containing the full econometric and EVT pipeline.
		- "Madagascar_vanilla_export_price_data.csv": data intended for the execution of the main programs.
				Note: For this file, always keep the field separator as « ; » and the decimal mark as « . ».

============================================================

R Dependencies

The script automatically checks for and installs missing packages from CRAN:

		- Data handling & plotting: readxl, openxlsx, dplyr, ggplot2
		- Time series & distribution moments: tseries, e1071
		- Extreme Value Theory: evd, lmomco
		- GARCH modeling & backtesting: rugarch



============================================================
HOW TO RUN

1. Download the file: Madagascar_vanilla_export_price_data.csv and Mathematical_Modeling_Vanilla_export_price.R
2. Place this file (Madagascar_vanilla_export_price_data.csv) in your local working folder and update the « dossier » variable in the R script to your local directory.
3. Run Mathematical_Modeling_Vanilla_export_price.R

============================================================
