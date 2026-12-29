"This is a script for scoring the 12 trial version of the spatial reorientation task
using the environment established by Learmonth and colleagues (2008). The target object
was placed in a pre-determined sequence (ABBACDDCBAAB) in either corner adjacent 
to the landmark cue. This script calculates correct, digonal, near, and far 
corner responses. It also calculates the scores for geometric (Correct + Diagonal) 
and Landmark (Correct + Near) strategies."


library(tidyverse)
library(readxl)
library(dplyr)
library(mosaic)
library(ggplot2)
SEA12 <- read_excel("/Path/To/Reorientation 12 Trials.xlsx")

# Data Prep ---------------------------------------------------------------
CorrectT1 <- as.numeric(SEA12$Correct_Corner_T1)
CorrectT2 <- as.numeric(SEA12$Correct_Corner_T2)
CorrectT3 <- as.numeric(SEA12$Correct_Corner_T3)
CorrectT4 <- as.numeric(SEA12$Correct_Corner_T4)
CorrectT5 <- as.numeric(SEA12$Correct_Corner_T5)
CorrectT6 <- as.numeric(SEA12$Correct_Corner_T6)
CorrectT7 <- as.numeric(SEA12$Correct_Corner_T7)
CorrectT8 <- as.numeric(SEA12$Correct_Corner_T8)
CorrectT9 <- as.numeric(SEA12$Correct_Corner_T9)
CorrectT10 <- as.numeric(SEA12$Correct_Corner_T10)
CorrectT11 <- as.numeric(SEA12$Correct_Corner_T11)
CorrectT12 <- as.numeric(SEA12$Correct_Corner_T12)

DiagonalT1 <- as.numeric(SEA12$Diagonal_Corner_T1)
DiagonalT2 <- as.numeric(SEA12$Diagonal_Corner_T2)
DiagonalT3 <- as.numeric(SEA12$Diagonal_Corner_T3)
DiagonalT4 <- as.numeric(SEA12$Diagonal_Corner_T4)
DiagonalT5 <- as.numeric(SEA12$Diagonal_Corner_T5)
DiagonalT6 <- as.numeric(SEA12$Diagonal_Corner_T6)
DiagonalT7 <- as.numeric(SEA12$Diagonal_Corner_T7)
DiagonalT8 <- as.numeric(SEA12$Diagonal_Corner_T8)
DiagonalT9 <- as.numeric(SEA12$Diagonal_Corner_T9)
DiagonalT10 <- as.numeric(SEA12$Diagonal_Corner_T10)
DiagonalT11 <- as.numeric(SEA12$Diagonal_Corner_T11)
DiagonalT12 <- as.numeric(SEA12$Diagonal_Corner_T12)

NearT1 <- as.numeric(SEA12$Near_Corner_T1)
NearT2 <- as.numeric(SEA12$Near_Corner_T2)
NearT3 <- as.numeric(SEA12$Near_Corner_T4)
NearT4 <- as.numeric(SEA12$Near_Corner_T4)
NearT5 <- as.numeric(SEA12$Near_Corner_T5)
NearT6 <- as.numeric(SEA12$Near_Corner_T6)
NearT7 <- as.numeric(SEA12$Near_Corner_T7)
NearT8 <- as.numeric(SEA12$Near_Corner_T8)
NearT9 <- as.numeric(SEA12$Near_Corner_T9)
NearT10 <- as.numeric(SEA12$Near_Corner_T10)
NearT11 <- as.numeric(SEA12$Near_Corner_T11)
NearT12 <- as.numeric(SEA12$Near_Corner_T12)

FarT1 <- as.numeric(SEA12$Far_Corner_T1)
FarT2 <- as.numeric(SEA12$Far_Corner_T2)
FarT3 <- as.numeric(SEA12$Far_Corner_T3)
FarT4 <- as.numeric(SEA12$Far_Corner_T4)
FarT5 <- as.numeric(SEA12$Far_Corner_T5)
FarT6 <- as.numeric(SEA12$Far_Corner_T6)
FarT7 <- as.numeric(SEA12$Far_Corner_T7)
FarT8 <- as.numeric(SEA12$Far_Corner_T8)
FarT9 <- as.numeric(SEA12$Far_Corner_T9)
FarT10 <- as.numeric(SEA12$Far_Corner_T10)
FarT11 <- as.numeric(SEA12$Far_Corner_T11)
FarT12 <- as.numeric(SEA12$Far_Corner_T12)

# Reorientation Correct ---------------------------------------------------
SEA12$Reorientation_Correct <- rowSums(cbind(CorrectT1, CorrectT2, CorrectT3, CorrectT4, 
                                             CorrectT5, CorrectT6, CorrectT7, CorrectT8, CorrectT9, 
                                             CorrectT10, CorrectT11, CorrectT12), na.rm = TRUE)


# Diagonal Errors ---------------------------------------------------------
SEA12$Reorientation_DI <- rowSums(cbind(DiagonalT1, DiagonalT2, DiagonalT3,
                                        DiagonalT4, DiagonalT5, DiagonalT6,
                                        DiagonalT7, DiagonalT8, DiagonalT9,
                                        DiagonalT10, DiagonalT11, DiagonalT12), 
                                  na.rm = TRUE)


# Near Errors -------------------------------------------------------------
SEA12$Reorientation_IN <- rowSums(cbind(NearT1, NearT2, NearT3, NearT4, NearT5,
                                        NearT6, NearT7, NearT8, NearT9, NearT10,
                                        NearT11, NearT12), na.rm = TRUE)


# Far Errors --------------------------------------------------------------
SEA12$Reorientation_IF <- rowSums(cbind(FarT1, FarT2, FarT3, FarT4, FarT5, FarT6,
                                        FarT7, FarT8, FarT9, FarT10, FarT11, 
                                        FarT12), na.rm = TRUE)
                                  

# Export as CSV -----------------------------------------------------------
write.csv(SEA12, file = "/Path/To/Reorientation 12 Trials Scored.csv")


