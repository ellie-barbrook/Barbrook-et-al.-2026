# Barbrook-et-al.-2026-Soil-texture-organic-nitrogen-accessibility-and-in-situ-nitrogen...-
This repository contains the data, R scripts, and JASP project files required to reproduce the analyses and figures presented in 'Soil texture, organic nitrogen accessibility and in-situ nitrogen supply best explain spinach nitrogen uptake'. 

#R code
Simple linear regression was used to assess the relationship between each measure of soil nitrogen (N) availability and plant N uptake. 
Simple linear regression analysis and creation of Figure 2, S1 and S2 was carried out in R version 4.5.0 (2025-04-11 ucrt), using RStudio 2026.10.0 Build 233. 

Using Libraries:
library(readxl) version 1.4.5
library(ggplot2) version 4.0.0
library(ggpubr) version 0.6.2
library(scales) version 1.4.0
library(grid) version 4.5.0

All variables were log₁₀-transformed. 
Confidence intervals and fitted lines were back-trasnformed for Figure 2, S1 and S2.
key results from log10- transformed analysis were plotted on fitted line plots on original scale axis. 

#JASP files
Bayesian multiple linear regression analysis on N availability measures and soil physiochemical properties. 
Bayesian model estimation was conducted in JASP version 0.19.0 using Bayesian Adaptive Sampling (BAS) with:

Default Jeffreys-Zellner-Siow (JZS) priors
r-scale = 0.354
10,000,000 iterations
10,000 posterior samples for estimation of credible intervals
