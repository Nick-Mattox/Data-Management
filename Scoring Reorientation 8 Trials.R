"This is a script for scoring the 8 trial version of the spatial reorientation task
using the environment established by Learmonth and colleagues (2008). The target
object was placed in a pre-determined sequence (ABBABAAB) in either corner adjacent 
to the landmark cue. This script calculates correct, digonal, near, and far corner 
responses. It also calculates the scores for geometric (Correct + Diagonal) 
and Landmark (Correct + Near) strategies."


library(tidyverse)
library(readxl)
library(dplyr)
library(mosaic)
library(ggplot2)
SEA8 <- read_excel("/Path/To/Reorientation 8 Trials.xlsx")

# Data Prep ---------------------------------------------------------------
CorrectT1 <- as.numeric(SEA8$Correct_Corner_T1)
CorrectT2 <- as.numeric(SEA8$Correct_Corner_T2)
CorrectT3 <- as.numeric(SEA8$Correct_Corner_T3)
CorrectT4 <- as.numeric(SEA8$Correct_Corner_T4)
CorrectT5 <- as.numeric(SEA8$Correct_Corner_T5)
CorrectT6 <- as.numeric(SEA8$Correct_Corner_T6)
CorrectT7 <- as.numeric(SEA8$Correct_Corner_T7)
CorrectT8 <- as.numeric(SEA8$Correct_Corner_T8)

DiagonalT1 <- as.numeric(SEA8$Diagonal_Corner_T1)
DiagonalT2 <- as.numeric(SEA8$Diagonal_Corner_T2)
DiagonalT3 <- as.numeric(SEA8$Diagonal_Corner_T3)
DiagonalT4 <- as.numeric(SEA8$Diagonal_Corner_T4)
DiagonalT5 <- as.numeric(SEA8$Diagonal_Corner_T5)
DiagonalT6 <- as.numeric(SEA8$Diagonal_Corner_T6)
DiagonalT7 <- as.numeric(SEA8$Diagonal_Corner_T7)
DiagonalT8 <- as.numeric(SEA8$Diagonal_Corner_T8)

NearT1 <- as.numeric(SEA8$Near_Corner_T1)
NearT2 <- as.numeric(SEA8$Near_Corner_T2)
NearT3 <- as.numeric(SEA8$Near_Corner_T4)
NearT4 <- as.numeric(SEA8$Near_Corner_T4)
NearT5 <- as.numeric(SEA8$Near_Corner_T5)
NearT6 <- as.numeric(SEA8$Near_Corner_T6)
NearT7 <- as.numeric(SEA8$Near_Corner_T7)
NearT8 <- as.numeric(SEA8$Near_Corner_T8)

FarT1 <- as.numeric(SEA8$Far_Corner_T1)
FarT2 <- as.numeric(SEA8$Far_Corner_T2)
FarT3 <- as.numeric(SEA8$Far_Corner_T3)
FarT4 <- as.numeric(SEA8$Far_Corner_T4)
FarT5 <- as.numeric(SEA8$Far_Corner_T5)
FarT6 <- as.numeric(SEA8$Far_Corner_T6)
FarT7 <- as.numeric(SEA8$Far_Corner_T7)
FarT8 <- as.numeric(SEA8$Far_Corner_T8)

# Reorientation Correct ---------------------------------------------------
SEA8$Reorientation_Correct <- rowSums(cbind(CorrectT1, CorrectT2, CorrectT3, CorrectT4, 
                                             CorrectT5, CorrectT6, CorrectT7, CorrectT8), na.rm = TRUE)

SEA8$First_4_Correct <- rowSums(cbind(CorrectT1, CorrectT2, CorrectT3, CorrectT4),
                                na.rm = TRUE)

SEA8$Last_4_Correct <- rowSums(cbind(CorrectT5, CorrectT6, CorrectT7, CorrectT8),
                            na.rm = TRUE)

# Diagonal Errors ---------------------------------------------------------
SEA8$Reorientation_DI <- rowSums(cbind(DiagonalT1, DiagonalT2, DiagonalT3,
                                        DiagonalT4, DiagonalT5, DiagonalT6,
                                        DiagonalT7, DiagonalT8), na.rm = TRUE)


# Near Errors -------------------------------------------------------------
SEA8$Reorientation_IN <- rowSums(cbind(NearT1, NearT2, NearT3, NearT4, NearT5,
                                        NearT6, NearT7, NearT8), na.rm = TRUE)


# Far Errors --------------------------------------------------------------
SEA8$Reorientation_IF <- rowSums(cbind(FarT1, FarT2, FarT3, FarT4, FarT5, FarT6,
                                        FarT7, FarT8), na.rm = TRUE)


# Export as CSV -----------------------------------------------------------
write.csv(SEA8, file = "/Path/to/Reorientation 8 Trials Scored.csv")
