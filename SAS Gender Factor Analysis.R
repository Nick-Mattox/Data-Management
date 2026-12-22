library(lavaan)
library(psych)
SAS_dat <- read.csv("/path/to/Activities Survey Data.csv", header = T)

# Correlations and Descriptive Statistics ------------------------------------------------------------
cor(covMat)

covMat<- cov(SAS_dat[,c("Stacking_Blocks", "Floor_Puzzles", "Drawing","Music",
                        "Cards", "Puppets","Reading", "TV_Movies")], use = "complete.obs")

fimlCors <- lavCor(SAS_dat[,c("Stacking_Blocks", "Floor_Puzzles", "Drawing",
                          "Music", "Cards", "Puppets", "Reading", "TV_Movies")], missing = "fiml", fixed.x = FALSE, output = "cor")
fimlCors <- round(fimlCors, 2)

fimlMeans <- lavCor(dat[,c("Stacking_Blocks", "Floor_Puzzles", "Drawing",
                          "Music", "Cards", "Puppets", "Reading", "TV_Movies")], missing = "fiml", fixed.x = FALSE, output = "sampstat", meanstructure = TRUE)$mean
fimlMeans <- round(fimlMeans, 2)

fimlCovs <- lavCor(dat[,c("Stacking_Blocks", "Floor_Puzzles", "Drawing",
                          "Music", "Cards", "Puppets", "Reading", "TV_Movies")], missing = "fiml", fixed.x = FALSE, output = "sampstat", meanstructure = TRUE)$cov
fimlCovs <- round(fimlCovs, 2)

fimlVariances <- diag(fimlCovs)
fimlSDs <- sqrt(fimlVariances)
fimlSDs <- round(fimlSDs, 2)

DescriptiveTable <- data.frame(M = fimlMeans, SD = fimlSDs, fimlCors)

write.csv(DescriptiveTable, file = "/path/to/SAS Descriptive Table.csv", na = "")

# Testing for Non-Normality -----------------------------------------------
mardia(SAS_dat[,-1], plot = F)
# n.obs = 562   num.vars =  32
# b1p =  148.04   skew =  13866.27  with probability  <=  0
# small sample skew =  13944.79  with probability <=  0
# b2p =  1225.79   kurtosis =  35.01  with probability <=  0

SASMeans <- apply(SAS_dat[,-1], 2, mean, na.rm = T)
SASCov <- cov(SAS_dat[,-1],  use = "complete.obs")

mahalanobis(SAS_dat[,-1],SASMeans, SASCov)

mahDist <- mahalanobis(SAS_dat[,-1],SASMeans, SASCov)

pchisq(q = 1, df =1, lower.tail = F) #.32% of chi-square values above 1 in null chisq dist with df = 1

mahChiSq <- round(pchisq(mahDist, df =8, lower.tail = F), 3)

#ifelse(condition, if true, if false)
ifelse(mahChiSq < .05, "Multivariate Outlier", "Not an Outlier")
ifelse(mahChiSq < .05, T, F)

# One-Factor Model --------------------------------------------------------
Syn_minimalist1 <- "Activities =~ 1*Reading + Cards + Puppets + TV_Movies + Drawing + 
  Floor_Puzzles + Stacking_Blocks + Music"

OneFacFit <- sem(Syn_minimalist1, data = SAS_dat, missing = "fiml", fixed.x = FALSE, estimator = "mlr")
summary(OneFacFit, fit.measures = T)
# lavaan 0.6.17 ended normally after 35 iterations
# Estimator                                         ML
# Optimization method                           NLMINB
# Number of model parameters                        24

#                                                 Used       Total
# Number of observations                           577         597
# Number of missing patterns                         9            

# Model Test User Model:
#                                            Standard      Scaled
# Test Statistic                               105.981      95.300
# Degrees of freedom                                20          20
# P-value (Chi-square)                           0.000       0.000
# Scaling correction factor                                  1.112
# Yuan-Bentler correction (Mplus variant)                       

# Model Test Baseline Model:
# Test statistic                               997.941     878.244
# Degrees of freedom                                28          28
# P-value                                        0.000       0.000
# Scaling correction factor                                  1.136

# User Model versus Baseline Model:
# Comparative Fit Index (CFI)                    0.911       0.911
# Tucker-Lewis Index (TLI)                       0.876       0.876

# Robust Comparative Fit Index (CFI)                         0.912
# Robust Tucker-Lewis Index (TLI)                            0.877

# Loglikelihood and Information Criteria:
# Loglikelihood user model (H0)              -8205.782   -8205.782
# Scaling correction factor                                  1.012
# for the MLR correction                                      
# Loglikelihood unrestricted model (H1)      -8152.791   -8152.791
# Scaling correction factor                                  1.057
# for the MLR correction                                      

# Akaike (AIC)                               16459.564   16459.564
# Bayesian (BIC)                             16564.152   16564.152
# Sample-size adjusted Bayesian (SABIC)      16487.962   16487.962

# Root Mean Square Error of Approximation:
# RMSEA                                          0.086       0.081
# 90 Percent confidence interval - lower         0.071       0.066
# 90 Percent confidence interval - upper         0.103       0.097
# P-value H_0: RMSEA <= 0.050                    0.000       0.001
# P-value H_0: RMSEA >= 0.080                    0.755       0.553

# Robust RMSEA                                               0.086
# 90 Percent confidence interval - lower                     0.069
# 90 Percent confidence interval - upper                     0.104
# P-value H_0: Robust RMSEA <= 0.050                         0.000
# P-value H_0: Robust RMSEA >= 0.080                         0.735

# Standardized Root Mean Square Residual:
# SRMR                                           0.055       0.055

# Parameter Estimates:
# Standard errors                             Sandwich
# Information bread                           Observed
# Observed information based on                Hessian

# Latent Variables:
#                   Estimate  Std.Err  z-value  P(>|z|)
# Activities =~                                       
# Reading           1.000                           
# Cards             0.353    0.039    9.133    0.000
# Puppets           0.145    0.028    5.137    0.000
# TV_Movies         0.886    0.038   23.454    0.000
# Drawing           0.831    0.045   18.642    0.000
# Floor_Puzzles     0.352    0.042    8.471    0.000
# Stacking_Blcks    0.296    0.044    6.655    0.000
# Music             0.415    0.046    9.012    0.000

# Intercepts:
#                 Estimate  Std.Err  z-value  P(>|z|)
# Reading           4.796    0.077   62.515    0.000
# Cards             2.590    0.062   41.646    0.000
# Puppets           1.564    0.044   35.963    0.000
# TV_Movies         4.710    0.078   60.313    0.000
# Drawing           4.206    0.075   56.420    0.000
# Floor_Puzzles     2.364    0.062   38.171    0.000
# Stacking_Blcks    2.594    0.067   38.760    0.000
# Music             2.586    0.073   35.316    0.000

# Variances:
#                 Estimate  Std.Err  z-value  P(>|z|)
# Reading           0.921    0.149    6.184    0.000
# Cards             1.912    0.098   19.440    0.000
# Puppets           1.037    0.090   11.538    0.000
# TV_Movies         1.563    0.169    9.225    0.000
# Drawing           1.503    0.145   10.373    0.000
# Floor_Puzzles     1.905    0.105   18.145    0.000
# Stacking_Blcks    2.359    0.103   23.010    0.000
# Music             2.662    0.121   21.916    0.000
# Activities        2.469    0.229   10.805    0.000

# Tables for One Factor Model ---------------------------------------------
pe1 <- parameterEstimates(OneFacFit, standardized = FALSE, output = "data.frame")
loadingTable <- pe1[1:8, 1:7]
loadingTable[,"est"]
loadingTable[,c("est", "se", "z")] <- round(loadingTable[,c("est", "se", "z")], 2)
loadingTable$pvalue <- ifelse(loadingTable$pvalue < .001, "< .001", loadingTable$pvalue)

write.csv(loadingTable, file = "path/to/SAS One Factor Table.csv", sep = ",", col.names = FALSE, row.names = FALSE)

# Comparing Residuals for One-Factor Model -----------------------------------------------------
resid(OneFacFit, type = "standardized") #z score of how far off the covariances, 1.96 is the cutoff, 14 covariances are > 1.96
#                 Readng  Cards Puppts TV_Mvs Drawng Flr_Pz Stck_B  Music
# Reading         -0.042                                                 
# Cards           -0.405  0.002                                          
# Puppets         -1.484  0.560 -0.001                                   
# TV_Movies        3.401 -1.322 -3.529 -0.156                            
# Drawing         -2.552  0.184  0.161 -0.255  0.000                     
# Floor_Puzzles   -3.216  2.127  2.673 -2.756  1.783  0.007              
# Stacking_Blocks -1.087  1.578  2.648 -2.321 -0.125  3.022  0.012       
# Music           -1.069 -0.497  4.467 -4.574  2.894  1.769  2.356  0.029

# Two-Factor Model --------------------------------------------------------
Syn_minimalist2 <- "Non_Spatial =~ 1*Reading + Cards + Puppets + TV_Movies
	Spatial =~ 1*Drawing + Floor_Puzzles + Stacking_Blocks + Music"

TwoFacFit <- sem(Syn_minimalist2, data = SAS_dat, missing = "fiml", fixed.x = FALSE, estimator = "mlr")
summary(TwoFacFit, fit.measures = T)
# lavaan 0.6.17 ended normally after 40 iterations
# Estimator                                         ML
# Optimization method                           NLMINB
# Number of model parameters                        25

#                                                 Used       Total
# Number of observations                           577         597
# Number of missing patterns                         9            

# Model Test User Model:
# Standard      Scaled
# Test Statistic                                84.730      76.845
# Degrees of freedom                                19          19
# P-value (Chi-square)                           0.000       0.000
# Scaling correction factor                                  1.103
# Yuan-Bentler correction (Mplus variant)                       

# Model Test Baseline Model:
# Test statistic                               997.941     878.244
# Degrees of freedom                                28          28
# P-value                                        0.000       0.000
# Scaling correction factor                                  1.136

# User Model versus Baseline Model:
# Comparative Fit Index (CFI)                    0.932       0.932
# Tucker-Lewis Index (TLI)                       0.900       0.900

# Robust Comparative Fit Index (CFI)                         0.933
# Robust Tucker-Lewis Index (TLI)                            0.902

# Loglikelihood and Information Criteria:
# Loglikelihood user model (H0)              -8195.157   -8195.157
# Scaling correction factor                                  1.023
# for the MLR correction                                      
# Loglikelihood unrestricted model (H1)      -8152.791   -8152.791
# Scaling correction factor                                  1.057
# for the MLR correction                                      

# Akaike (AIC)                               16440.313   16440.313
# Bayesian (BIC)                             16549.259   16549.259
# Sample-size adjusted Bayesian (SABIC)      16469.894   16469.894

# Root Mean Square Error of Approximation:
# RMSEA                                          0.077       0.073
# 90 Percent confidence interval - lower         0.061       0.057
# 90 Percent confidence interval - upper         0.095       0.089
# P-value H_0: RMSEA <= 0.050                    0.004       0.010
# P-value H_0: RMSEA >= 0.080                    0.422       0.242

# Robust RMSEA                                               0.077
# 90 Percent confidence interval - lower                     0.060
# 90 Percent confidence interval - upper                     0.095
# P-value H_0: Robust RMSEA <= 0.050                         0.006
# P-value H_0: Robust RMSEA >= 0.080                         0.408

# Standardized Root Mean Square Residual:
# SRMR                                           0.053       0.053

# Parameter Estimates:
# Standard errors                             Sandwich
# Information bread                           Observed
# Observed information based on                Hessian

# Latent Variables:
#                 Estimate  Std.Err  z-value  P(>|z|)
# Non_Spatial =~                                      
# Reading           1.000                           
# Cards             0.335    0.038    8.854    0.000
# Puppets           0.130    0.026    4.962    0.000
# TV_Movies         0.867    0.042   20.569    0.000
# Spatial =~                                          
# Drawing           1.000                           
# Floor_Puzzles     0.415    0.043    9.600    0.000
# Stacking_Blcks    0.337    0.051    6.649    0.000
# Music             0.502    0.051    9.899    0.000

# Covariances:
#                   Estimate  Std.Err  z-value  P(>|z|)
# Non_Spatial ~~                                      
# Spatial           2.005    0.171   11.699    0.000

# Intercepts:
#                 Estimate  Std.Err  z-value  P(>|z|)
# Reading           4.796    0.077   62.522    0.000
# Cards             2.590    0.062   41.644    0.000
# Puppets           1.564    0.044   35.963    0.000
# TV_Movies         4.710    0.078   60.342    0.000
# Drawing           4.206    0.075   56.420    0.000
# Floor_Puzzles     2.364    0.062   38.169    0.000
# Stacking_Blcks    2.595    0.067   38.759    0.000
# Music             2.586    0.073   35.318    0.000

# Variances:
#                   Estimate  Std.Err  z-value  P(>|z|)
# Reading           0.762    0.149    5.107    0.000
# Cards             1.926    0.098   19.568    0.000
# Puppets           1.045    0.091   11.527    0.000
# TV_Movies         1.522    0.166    9.177    0.000
# Drawing           1.102    0.167    6.590    0.000
# Floor_Puzzles     1.848    0.104   17.846    0.000
# Stacking_Blcks    2.336    0.103   22.570    0.000
# Music             2.557    0.126   20.222    0.000
# Non_Spatial       2.628    0.227   11.586    0.000
# Spatial           2.105    0.206   10.202    0.000

# Tables for Two Factor Model ---------------------------------------------
pe2 <- parameterEstimates(TwoFacFit, standardized = FALSE, output = "data.frame")
loadingTable2 <- pe2[1:8, 1:7]
loadingTable2[,"est"]
loadingTable2[,c("est", "se", "z")] <- round(loadingTable2[,c("est", "se", "z")], 2)
loadingTable2$pvalue <- ifelse(loadingTable2$pvalue < .001, "< .001", loadingTable2$pvalue)

write.csv(loadingTable2, file = "/path/to/SAS Two Factor Table.csv", sep = ",", col.names = FALSE, row.names = FALSE)

# Comparing Residuals for Two-Factor Model -----------------------------------------------------
resid(TwoFacFit, type = "standardized") #z score of how far off the covariances, 1.96 is the cutoff, 10 covariances are > 1.96 (14 for one-factor model)
#                 Readng  Cards Puppts TV_Mvs Drawng Flr_Pz Stck_B  Music
# Reading         -0.040                                                 
# Cards           -0.761 -0.002                                          
# Puppets         -0.946  0.749 -0.002                                   
# TV_Movies        2.663 -1.226 -3.064 -0.106                            
# Drawing         -0.196  0.934  0.896  1.521  0.000                     
# Floor_Puzzles   -1.496  2.389  2.890 -1.544 -0.747  0.002              
# Stacking_Blocks  0.155  1.913  2.885 -1.201 -2.762  2.738  0.008       
# Music           -0.480 -0.222  4.588 -3.414  0.269  1.072  1.969  0.033

# Model Comparison --------------------------------------------------------
lavTestLRT(OneFacFit, TwoFacFit)
#           Df   AIC   BIC  Chisq    Chisq diff   RMSEA Df diff Pr(>Chisq)    
# TwoFacFit 19 16440 16549  84.73                                  
# OneFacFit 20 16460 16564 105.98      16.45       1  4.996e-05 ***
