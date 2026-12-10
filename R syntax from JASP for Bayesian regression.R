# This script contains R syntax exported from JASP 0.19.0
# for Bayesian multiple linear regression analysis.

#Bayesian multiple linear regression analysis
jaspRegression::RegressionLinearBayesian(
  data = NULL,
  version = "0.19.0",
  formula = plantN ~ texture + PRS + KCl + pH + FLF_N + WHC + FLF_mg + 
    Dehydro + CNratio + CEC + SoilN + EC + Anamin + OM,
  inclusionProbabilitiesPlot = TRUE,
  modelPrior = "uniform",
  modelProbabilitiesPlot = TRUE,
  numberOfModels = 10000000,
  numericalAccuracy = 10000,
  posteriorSummaryTable = TRUE,
  qqPlot = TRUE,
  residualsVsFittedPlot = TRUE)