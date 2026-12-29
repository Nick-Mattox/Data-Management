"This script is used for scoring the 32 trial version of the Children's Mental 
Transformation Task (CMTT). It includes calculations for the total score as well
as scores for the four types of transformations (direct translation, direct rotation,
diagonal translation and diagonal rotation) and calculations for accuracy across
all translation and rotation items. Please note that the order of items may differ
across versions of the CMTT. "


library(tidyverse)
library(readxl)
CMTT <- read_excel("/Path/to/CMTT Scores.xlsx")

# Data Prep ---------------------------------------------------------------
Item1 <-  as.numeric(CMTT$One)
Item2 <-  as.numeric(CMTT$Two)
Item3 <-  as.numeric(CMTT$Three)
Item4 <-  as.numeric(CMTT$Four)
Item5 <-  as.numeric(CMTT$Five)
Item6 <-  as.numeric(CMTT$Six)
Item7 <-  as.numeric(CMTT$Seven)
Item8 <-  as.numeric(CMTT$Eight)
Item9 <-  as.numeric(CMTT$Nine)
Item10 <-  as.numeric(CMTT$Ten)
Item11 <-  as.numeric(CMTT$Eleven)
Item12 <-  as.numeric(CMTT$Twelve)
Item13 <-  as.numeric(CMTT$Thirteen)
Item14 <-  as.numeric(CMTT$Fourteen)
Item15 <-  as.numeric(CMTT$Fifteen)
Item16 <-  as.numeric(CMTT$Sixteen)
Item17 <-  as.numeric(CMTT$Seventeen)
Item18 <-  as.numeric(CMTT$Eightteen)
Item19 <-  as.numeric(CMTT$Nineteen)
Item20 <-  as.numeric(CMTT$Twenty)
Item21 <-  as.numeric(CMTT$Twenty_One)
Item22 <-  as.numeric(CMTT$Twenty_Two)
Item23 <-  as.numeric(CMTT$Twenty_Three)
Item24 <-  as.numeric(CMTT$Twenty_Four)
Item25 <-  as.numeric(CMTT$Twenty_Five)
Item26 <-  as.numeric(CMTT$Twenty_Six)
Item27 <-  as.numeric(CMTT$Twenty_Seven)
Item28 <-  as.numeric(CMTT$Twenty_Eight)
Item29 <-  as.numeric(CMTT$Twenty_Nine)
Item30 <-  as.numeric(CMTT$Thirty)
Item31 <-  as.numeric(CMTT$Thirty_One)
Item32 <-  as.numeric(CMTT$Thirty_Two)

# Scoring -----------------------------------------------------------------
#Make new variable for total score
CMTT$Total_Correct <- rowSums(cbind(Item1, Item2, Item3, Item4, Item5, Item6,
                                    Item7, Item8, Item9, Item10, Item11, Item12,
                                    Item13, Item14, Item15, Item16, Item17, Item18,
                                    Item19, Item20, Item21, Item22, Item23, Item24,
                                    Item25, Item26, Item27, Item28, Item29, Item30,
                                    Item31, Item32), na.rm = TRUE)

#Make new variable for total percent correct
Total_Trials <- 32
CMTT$Total_Percent <- (CMTT$Total_Correct / Total_Trials) * 100 

#Make new variable for direct translation score
CMTT$Direct_Translation_Correct <- rowSums(cbind(Item1, Item6, Item10, Item13, 
                                                 Item17, Item21, Item24,Item29), 
                                           na.rm = TRUE)

#Make new variable for direct translation percentage
Sub_Trials <- 8
CMTT$Direct_Translation_Percent <- (CMTT$Direct_Translation_Correct / Sub_Trials) * 100


#Make new variable for diagonal translation score
CMTT$Diagonal_Translation_Correct <- rowSums(cbind(Item3, Item5, Item8, Item16,
                                                   Item19,Item22, Item26, Item30), 
                                             na.rm = TRUE)

#Make new variable for diagonal translation percentage
CMTT$Diagonal_Translation_Percent <- (CMTT$Diagonal_Translation_Correct / Sub_Trials) * 100


#Make new variable for direct rotation score
CMTT$Direct_Rotation_Correct <- rowSums(cbind(Item4, Item9, Item12, Item15, 
                                              Item20, Item25, Item27, Item31), na.rm = TRUE)

#Make new variable for direct rotation percentage 
CMTT$Direct_Rotation_Percent <- (CMTT$Direct_Rotation_Correct / Sub_Trials) * 100

#Make new variable for diagonal rotation score 
CMTT$Diagonal_Rotation_Correct <- rowSums(cbind(Item2, Item7, Item11, Item14, 
                                                Item18,Item23, Item28, Item32), na.rm = TRUE)

#Make new variable for diagonal rotation percentage
CMTT$Diagonal_Rotation_Percent <- (CMTT$Diagonal_Rotation_Correct / Sub_Trials) * 100


#Make new variable for translation score
CMTT$Translation_Total_Correct <- rowSums(cbind(Item1, Item3, Item5, Item6, Item8,
                                                Item10, Item13, Item16, Item17, 
                                                Item19, Item21, Item22, Item24,
                                                Item26, Item29, Item30), na.rm = TRUE)


#Make new variable for rotation score
CMTT$Rotation_Total_Correct <- rowSums(cbind(Item2, Item4, Item7, Item9, Item11,
                                             Item12, Item14, Item15, Item18,
                                             Item20, Item23, Item25, Item27,
                                             Item28, Item31, Item32), na.rm = TRUE)

Translation_Trials <- 16
Rotation_Trials <- 16

CMTT$Translation_Total_Percent <- (CMTT$Translation_Total_Correct / Translation_Trials) * 100
CMTT$Rotation_Total_Percent <- (CMTT$Rotation_Total_Correct / Rotation_Trials) * 100


write.csv(CMTT, "/Path/to/CMTT Scores.csv")
