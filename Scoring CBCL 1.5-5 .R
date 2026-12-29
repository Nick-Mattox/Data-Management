"This script is for scoring the child behavior checklist (CBCL) 1.5-5. The categories
and scores are specifically for children aged 1.5 years (18 months) to 5 years 
(60 months)."


library(readxl)
library(dplyr)
CBCL_1.5 <- read_excel("/Path/to/CBCL 1.5-5.xlsx")

# Emotionally Reactive Raw Score ------------------------------------------
# Convert selected variables into numeric for Emotionally Reactive Raw Score
CBCL_1.5[c("B_p1_cbcly_21", "B_p1_cbcly_46", "B_p1_cbcly_51", "B_p1_cbcly_79", "B_p1_cbcly_82", 
     "B_p1_cbcly_83", "B_p1_cbcly_92", "B_p1_cbcly_97", "B_p1_cbcly_99")] <- 
  lapply(CBCL_1.5[c("B_p1_cbcly_21", "B_p1_cbcly_46", "B_p1_cbcly_51", "B_p1_cbcly_79", "B_p1_cbcly_82", 
              "B_p1_cbcly_83", "B_p1_cbcly_92", "B_p1_cbcly_97", "B_p1_cbcly_99")], as.numeric)

# Create new variable and calculate sum for Emotionally Reactive Raw Score
CBCL_1.5$B_p1_cbcly_ER_Raw <- rowSums(CBCL_1.5[c("B_p1_cbcly_21", "B_p1_cbcly_46", "B_p1_cbcly_51", 
                                         "B_p1_cbcly_79", "B_p1_cbcly_82", "B_p1_cbcly_83", 
                                         "B_p1_cbcly_92", "B_p1_cbcly_97", "B_p1_cbcly_99")])

# Anxious/Depressed Raw Score ---------------------------------------------
# Convert selected variables into numeric for Anxious/Depressed Raw Score
CBCL_1.5[c("B_p1_cbcly_10", "B_p1_cbcly_33", "B_p1_cbcly_37", "B_p1_cbcly_43",
"B_p1_cbcly_47", "B_p1_cbcly_68", "B_p1_cbcly_87", "B_p1_cbcly_90")] <-
  lapply(CBCL_1.5[c("B_p1_cbcly_10", "B_p1_cbcly_33", "B_p1_cbcly_37", "B_p1_cbcly_43",
                       "B_p1_cbcly_47", "B_p1_cbcly_68", "B_p1_cbcly_87", "B_p1_cbcly_90")], as.numeric)

# Create new variable and calculate sum for Anxious/Depressed Raw Score
CBCL_1.5$B_p1_cbcly_AD_Raw  <- rowSums(CBCL_1.5[c(
  "B_p1_cbcly_10", "B_p1_cbcly_33", "B_p1_cbcly_37", "B_p1_cbcly_43",
  "B_p1_cbcly_47", "B_p1_cbcly_68", "B_p1_cbcly_87", "B_p1_cbcly_90")], na.rm = TRUE)

# Somatic Complaints Raw Score --------------------------------------------
# Convert selected variables into numeric for Somatic Complaints Raw Score
CBCL_1.5[c("B_p1_cbcly_1", "B_p1_cbcly_7", "B_p1_cbcly_12", "B_p1_cbcly_19",
           "B_p1_cbcly_24", "B_p1_cbcly_39", "B_p1_cbcly_45", "B_p1_cbcly_52",
           "B_p1_cbcly_78", "B_p1_cbcly_86", "B_p1_cbcly_93")] <-
  lapply(CBCL_1.5[c("B_p1_cbcly_1", "B_p1_cbcly_7", "B_p1_cbcly_12", "B_p1_cbcly_19",
                    "B_p1_cbcly_24", "B_p1_cbcly_39", "B_p1_cbcly_45", "B_p1_cbcly_52",
                    "B_p1_cbcly_78", "B_p1_cbcly_86", "B_p1_cbcly_93")], as.numeric)

# Create new variable and calculate sum for Somatic Complaints Raw Score
CBCL_1.5$B_p1_cbcly_SC_Raw <- rowSums(CBCL_1.5[c(
  "B_p1_cbcly_1", "B_p1_cbcly_7", "B_p1_cbcly_12", "B_p1_cbcly_19","B_p1_cbcly_24", 
  "B_p1_cbcly_39", "B_p1_cbcly_45", "B_p1_cbcly_52","B_p1_cbcly_78", "B_p1_cbcly_86", 
  "B_p1_cbcly_93")], na.rm = TRUE)

# Withdrawn Raw Score -----------------------------------------------------
# Convert selected variables into numeric for Withdrawn raw score
CBCL_1.5[c("B_p1_cbcly_2", "B_p1_cbcly_4", "B_p1_cbcly_23","B_p1_cbcly_62","B_p1_cbcly_67",
           "B_p1_cbcly_70","B_p1_cbcly_71","B_p1_cbcly_98")] <-
  lapply(CBCL_1.5[c("B_p1_cbcly_2", "B_p1_cbcly_4", "B_p1_cbcly_23","B_p1_cbcly_62","B_p1_cbcly_67",
                    "B_p1_cbcly_70","B_p1_cbcly_71","B_p1_cbcly_98")], as.numeric)

# Create new variable and calculate sum for Withdrawn Raw score
CBCL_1.5$B_p1_cbcly_W_Raw  <- rowSums(CBCL_1.5[c(
"B_p1_cbcly_2", "B_p1_cbcly_4", "B_p1_cbcly_23","B_p1_cbcly_62","B_p1_cbcly_67",
"B_p1_cbcly_70","B_p1_cbcly_71","B_p1_cbcly_98")], na.rm = TRUE)

# Sleep Problems Raw Score ------------------------------------------------
# Convert selected variables into numeric for Sleep Problems raw score
CBCL_1.5[c("B_p1_cbcly_22","B_p1_cbcly_38","B_p1_cbcly_48","B_p1_cbcly_64",
"B_p1_cbcly_74","B_p1_cbcly_84","B_p1_cbcly_94")] <-
  lapply(CBCL_1.5[c("B_p1_cbcly_22","B_p1_cbcly_38","B_p1_cbcly_48","B_p1_cbcly_64",
                    "B_p1_cbcly_74","B_p1_cbcly_84","B_p1_cbcly_94")], as.numeric)

# Create new variable for Sleep Problems raw score
CBCL_1.5$B_p1_cbcly_SP_Raw  <- rowSums(CBCL_1.5[c(
  "B_p1_cbcly_22","B_p1_cbcly_38","B_p1_cbcly_48","B_p1_cbcly_64",
  "B_p1_cbcly_74","B_p1_cbcly_84","B_p1_cbcly_94")], na.rm = TRUE)

# Attention Problems Raw Score --------------------------------------------
# Convert selected variables into numeric for Attention Problems raw score
CBCL_1.5[c("B_p1_cbcly_5","B_p1_cbcly_6","B_p1_cbcly_56","B_p1_cbcly_59","B_p1_cbcly_95")] <-
  lapply(CBCL_1.5[c("B_p1_cbcly_5","B_p1_cbcly_6","B_p1_cbcly_56","B_p1_cbcly_59","B_p1_cbcly_95")], as.numeric)

# Create new variable for Attention Problems raw score
CBCL_1.5$B_p1_cbcly_AP_Raw  <- rowSums(CBCL_1.5[c(
  "B_p1_cbcly_5","B_p1_cbcly_6","B_p1_cbcly_56","B_p1_cbcly_59","B_p1_cbcly_95")], na.rm = TRUE)

# Aggressive Behavior Raw Score -------------------------------------------
# Convert selected variables into numeric for Aggressive Behavior raw score
CBCL_1.5[c("B_p1_cbcly_8","B_p1_cbcly_15","B_p1_cbcly_16","B_p1_cbcly_18",
"B_p1_cbcly_20","B_p1_cbcly_27","B_p1_cbcly_29","B_p1_cbcly_35","B_p1_cbcly_40",
"B_p1_cbcly_42","B_p1_cbcly_44","B_p1_cbcly_53","B_p1_cbcly_58","B_p1_cbcly_66",
"B_p1_cbcly_69","B_p1_cbcly_81","B_p1_cbcly_85","B_p1_cbcly_88","B_p1_cbcly_96")] <-
lapply(CBCL_1.5[c("B_p1_cbcly_8","B_p1_cbcly_15","B_p1_cbcly_16","B_p1_cbcly_18",
                  "B_p1_cbcly_20","B_p1_cbcly_27","B_p1_cbcly_29","B_p1_cbcly_35","B_p1_cbcly_40",
                  "B_p1_cbcly_42","B_p1_cbcly_44","B_p1_cbcly_53","B_p1_cbcly_58","B_p1_cbcly_66",
                  "B_p1_cbcly_69","B_p1_cbcly_81","B_p1_cbcly_85","B_p1_cbcly_88","B_p1_cbcly_96")], as.numeric)

# Create new variable for Aggressive Behavior raw score
CBCL_1.5$B_p1_cbcly_AB_Raw  <- rowSums(CBCL_1.5[c(
  "B_p1_cbcly_8","B_p1_cbcly_15","B_p1_cbcly_16","B_p1_cbcly_18","B_p1_cbcly_20",
  "B_p1_cbcly_27","B_p1_cbcly_29","B_p1_cbcly_35","B_p1_cbcly_40","B_p1_cbcly_42",
  "B_p1_cbcly_44","B_p1_cbcly_53","B_p1_cbcly_58","B_p1_cbcly_66","B_p1_cbcly_69",
  "B_p1_cbcly_81","B_p1_cbcly_85","B_p1_cbcly_88","B_p1_cbcly_96")], na.rm = TRUE)

# Other Problems Raw Score ------------------------------------------------
# Convert selected variables into numeric for Other Problems raw score
CBCL_1.5[c("B_p1_cbcly_3","B_p1_cbcly_9","B_p1_cbcly_11","B_p1_cbcly_13",
           "B_p1_cbcly_14","B_p1_cbcly_17","B_p1_cbcly_25","B_p1_cbcly_26","B_p1_cbcly_28",
           "B_p1_cbcly_30","B_p1_cbcly_31","B_p1_cbcly_32","B_p1_cbcly_34","B_p1_cbcly_36",
           "B_p1_cbcly_41","B_p1_cbcly_49","B_p1_cbcly_50","B_p1_cbcly_54","B_p1_cbcly_55",
           "B_p1_cbcly_57","B_p1_cbcly_60","B_p1_cbcly_61","B_p1_cbcly_63","B_p1_cbcly_65",
           "B_p1_cbcly_72","B_p1_cbcly_73","B_p1_cbcly_75","B_p1_cbcly_76","B_p1_cbcly_77",
           "B_p1_cbcly_80","B_p1_cbcly_89","B_p1_cbcly_91")] <- 
  lapply(CBCL_1.5[c(
    "B_p1_cbcly_3","B_p1_cbcly_9","B_p1_cbcly_11","B_p1_cbcly_13","B_p1_cbcly_14",
    "B_p1_cbcly_17","B_p1_cbcly_25","B_p1_cbcly_26","B_p1_cbcly_28","B_p1_cbcly_30",
    "B_p1_cbcly_31","B_p1_cbcly_32","B_p1_cbcly_34","B_p1_cbcly_36","B_p1_cbcly_41",
    "B_p1_cbcly_49","B_p1_cbcly_50","B_p1_cbcly_54","B_p1_cbcly_55","B_p1_cbcly_57",
    "B_p1_cbcly_60","B_p1_cbcly_61","B_p1_cbcly_63","B_p1_cbcly_65","B_p1_cbcly_72",
    "B_p1_cbcly_73","B_p1_cbcly_75","B_p1_cbcly_76","B_p1_cbcly_77","B_p1_cbcly_80",
    "B_p1_cbcly_89","B_p1_cbcly_91")], as.numeric)

# Create new variable for Other Problems raw score
CBCL_1.5$B_p1_cbcly_OT_Raw  <- rowSums(CBCL_1.5[c(
  "B_p1_cbcly_3","B_p1_cbcly_9","B_p1_cbcly_11","B_p1_cbcly_13","B_p1_cbcly_14",
  "B_p1_cbcly_17","B_p1_cbcly_25","B_p1_cbcly_26","B_p1_cbcly_28","B_p1_cbcly_30",
  "B_p1_cbcly_31","B_p1_cbcly_32","B_p1_cbcly_34","B_p1_cbcly_36","B_p1_cbcly_41",
  "B_p1_cbcly_49","B_p1_cbcly_50","B_p1_cbcly_54","B_p1_cbcly_55","B_p1_cbcly_57",
  "B_p1_cbcly_60","B_p1_cbcly_61","B_p1_cbcly_63","B_p1_cbcly_65","B_p1_cbcly_72",
  "B_p1_cbcly_73","B_p1_cbcly_75","B_p1_cbcly_76","B_p1_cbcly_77","B_p1_cbcly_80",
  "B_p1_cbcly_89","B_p1_cbcly_91")], na.rm = TRUE)

# Affective Problems Raw Scores -------------------------------------------
# Convert selected variables into numeric for Attention Problems raw score
CBCL_1.5[c("B_p1_cbcly_13","B_p1_cbcly_24","B_p1_cbcly_38","B_p1_cbcly_43",
           "B_p1_cbcly_49","B_p1_cbcly_50","B_p1_cbcly_71","B_p1_cbcly_74",
           "B_p1_cbcly_89","B_p1_cbcly_90")] <-
  lapply(CBCL_1.5[c("B_p1_cbcly_13","B_p1_cbcly_24","B_p1_cbcly_38","B_p1_cbcly_43",
                    "B_p1_cbcly_49","B_p1_cbcly_50","B_p1_cbcly_71","B_p1_cbcly_74",
                    "B_p1_cbcly_89","B_p1_cbcly_90")], as.numeric)

# Create new variable for Affective Problems raw score
CBCL_1.5$B_p1_cbcly_AF_Raw  <- rowSums(CBCL_1.5[c(
  "B_p1_cbcly_13","B_p1_cbcly_24","B_p1_cbcly_38","B_p1_cbcly_43",
  "B_p1_cbcly_49","B_p1_cbcly_50","B_p1_cbcly_71","B_p1_cbcly_74",
  "B_p1_cbcly_89","B_p1_cbcly_90")], na.rm = TRUE)

# Anxiety Problems Raw Score ----------------------------------------------
# Convert selected variables into numeric for Anxiety Problems raw score
CBCL_1.5[c("B_p1_cbcly_10","B_p1_cbcly_22","B_p1_cbcly_28","B_p1_cbcly_32",
           "B_p1_cbcly_37","B_p1_cbcly_47","B_p1_cbcly_48","B_p1_cbcly_51",
           "B_p1_cbcly_87","B_p1_cbcly_99")] <-
  lapply(CBCL_1.5[c("B_p1_cbcly_10","B_p1_cbcly_22","B_p1_cbcly_28","B_p1_cbcly_32",
                    "B_p1_cbcly_37","B_p1_cbcly_47","B_p1_cbcly_48","B_p1_cbcly_51",
                    "B_p1_cbcly_87","B_p1_cbcly_99")], as.numeric)

# Create new variable for Anxiety Problems raw score
CBCL_1.5$B_p1_cbcly_AX_Raw  <- rowSums(CBCL_1.5[c(
  "B_p1_cbcly_10","B_p1_cbcly_22","B_p1_cbcly_28","B_p1_cbcly_32","B_p1_cbcly_37",
  "B_p1_cbcly_47","B_p1_cbcly_48","B_p1_cbcly_51","B_p1_cbcly_87","B_p1_cbcly_99")], na.rm = TRUE)

# Pervasive Developmental Problems Raw Score ------------------------------
# Convert selected variables into numeric for Pervasive Developmental Problems Raw Score
CBCL_1.5[c("B_p1_cbcly_3","B_p1_cbcly_4","B_p1_cbcly_7","B_p1_cbcly_21","B_p1_cbcly_23",
"B_p1_cbcly_25","B_p1_cbcly_63","B_p1_cbcly_67","B_p1_cbcly_70","B_p1_cbcly_76",
"B_p1_cbcly_80","B_p1_cbcly_92","B_p1_cbcly_98")] <-
lapply(CBCL_1.5[c("B_p1_cbcly_3","B_p1_cbcly_4","B_p1_cbcly_7","B_p1_cbcly_21","B_p1_cbcly_23",
                  "B_p1_cbcly_25","B_p1_cbcly_63","B_p1_cbcly_67","B_p1_cbcly_70","B_p1_cbcly_76",
                  "B_p1_cbcly_80","B_p1_cbcly_92","B_p1_cbcly_98")], as.numeric)

# Create new variable for Pervasive Developmental Problems raw score
CBCL_1.5$B_p1_cbcly_PD_Raw  <- rowSums(CBCL_1.5[c(
  "B_p1_cbcly_3","B_p1_cbcly_4","B_p1_cbcly_7","B_p1_cbcly_21","B_p1_cbcly_23",
  "B_p1_cbcly_25","B_p1_cbcly_63","B_p1_cbcly_67","B_p1_cbcly_70","B_p1_cbcly_76",
  "B_p1_cbcly_80","B_p1_cbcly_92","B_p1_cbcly_98")], na.rm = TRUE)

# ADHD Problems Raw Score -------------------------------------------------
# Convert selected variables into numeric for ADHD Problems Raw Score
CBCL_1.5[c("B_p1_cbcly_5","B_p1_cbcly_6","B_p1_cbcly_8","B_p1_cbcly_16",
           "B_p1_cbcly_36","B_p1_cbcly_59")] <-
  lapply(CBCL_1.5[c("B_p1_cbcly_5","B_p1_cbcly_6","B_p1_cbcly_8","B_p1_cbcly_16",
                    "B_p1_cbcly_36","B_p1_cbcly_59")], as.numeric)

# Create new variable for ADHD Problems raw score
CBCL_1.5$B_p1_cbcly_ADHD_Raw  <- rowSums(CBCL_1.5[c(
  "B_p1_cbcly_5","B_p1_cbcly_6","B_p1_cbcly_8","B_p1_cbcly_16","B_p1_cbcly_36",
  "B_p1_cbcly_59")], na.rm = TRUE)

# Oppositional Defiant Problems Raw Score ---------------------------------
# Convert selected variables into numeric for Oppositional Defiant Problems Raw Score
CBCL_1.5[c("B_p1_cbcly_15","B_p1_cbcly_20","B_p1_cbcly_44","B_p1_cbcly_81",
           "B_p1_cbcly_85","B_p1_cbcly_88")] <-
  lapply(CBCL_1.5[c("B_p1_cbcly_15","B_p1_cbcly_20","B_p1_cbcly_44","B_p1_cbcly_81",
                    "B_p1_cbcly_85","B_p1_cbcly_88")], as.numeric)

# Create new variable for for Oppositional Defiant Problems Raw Score
CBCL_1.5$B_p1_cbcly_OD_Raw  <- rowSums(CBCL_1.5[c(
  "B_p1_cbcly_15","B_p1_cbcly_20","B_p1_cbcly_44","B_p1_cbcly_81",
  "B_p1_cbcly_85","B_p1_cbcly_88")], na.rm = TRUE)

# Internalizing Problems Raw Score ----------------------------------------
# Create new variable for Internalizing Problems Raw Score
CBCL_1.5$B_p1_cbcly_IP_Raw <- rowSums(CBCL_1.5[c(
  "B_p1_cbcly_ER_Raw","B_p1_cbcly_AD_Raw","B_p1_cbcly_SC_Raw","B_p1_cbcly_W_Raw")], na.rm = TRUE)

# Externalizing Problems Raw Score ----------------------------------------
# Create new variable for Externalizing Problems Raw Score
CBCL_1.5$B_p1_cbcly_EP_Raw <- rowSums(CBCL_1.5[c(
  "B_p1_cbcly_AP_Raw","B_p1_cbcly_AB_Raw")], na.rm = TRUE)

# Total Problems Raw Score ------------------------------------------------
# Create new variable for Total Problems Raw Score
CBCL_1.5$B_p1_cbcly_T_Raw <- rowSums(CBCL_1.5[c(
  "B_p1_cbcly_IP_Raw","B_p1_cbcly_EP_Raw","B_p1_cbcly_OT_Raw", "B_p1_cbcly_SP_Raw")], na.rm = TRUE)

# T-Scores ----------------------------------------------------------------
# Oppositional Emotionally Reactive Problems T-Scores
CBCL_1.5$B_p1_cbclLy_ER_t <- recode(CBCL_1.5$B_p1_cbcly_ER_Raw, 
                             `0` = 50, `1` = 50, `2` = 51, `3` = 55, `4` = 59,
                             `5` = 61, `6` = 65,`7` = 67, `8` = 69, `9` = 70, 
                             `10` = 73, `11` = 77, `12` = 80,`13` = 83, `14` = 87,
                             `15` = 90, `16` = 93, `17` = 97, `18` = 100)

#Anxious/Depressed T-Scores
CBCL_1.5$B_p1_cbcly_AD_t <- recode(CBCL_1.5$B_p1_cbcly_AD_Raw, 
                                   `0` = 50, `1` = 50, `2` = 51, `3` = 52, `4` = 56, 
                                   `5` = 59, `6` = 63,`7` = 66, `8` = 69, `9` = 70,
                                   `10` = 73, `11` = 79, `12` = 83,`13` = 87, 
                                   `14` = 91, `15` = 96, `16` = 100)

# Somatic Complaints T-Scores
CBCL_1.5$B_p1_cbcly_SC_t <- recode(CBCL_1.5$B_p1_cbcly_SC_Raw, 
                                   `0` = 50, `1` = 50, `2` = 53, `3` = 57, `4` = 62,
                                   `5` = 65, `6` = 68,`7` = 70, `8` = 72, `9` = 74,
                                   `10` = 76, `11` = 78, `12` = 80,`13` = 82, `14` = 84,
                                   `15` = 86, `16` = 88,`17` = 90, `18` = 92, 
                                   `19` = 94, `20` = 96)

# Withdrawn T-Scores
CBCL_1.5$B_p1_cbcly_W_t <- recode(CBCL_1.5$B_p1_cbcly_W_Raw, 
                                   `0` = 50, `1` = 51, `2` = 56, `3` = 60, `4` = 63, 
                                  `5` = 67, `6` = 70, `7` = 73, `8` = 76, `9` = 79,
                                  `10` = 82, `11` = 84, `12` = 88, `13` = 91, `14` = 94, 
                                  `15` = 97, `16` = 100)

# Attention Problems T-Scores
CBCL_1.5$B_p1_cbcly_AP_t <- recode(CBCL_1.5$B_p1_cbcly_AP_Raw, 
                                  `0` = 50, `1` = 50, `2` = 51, `3` = 53, `4` = 58, 
                                  `5` = 62, `6` = 67, `7` = 70, `8` = 73, `9` = 77,
                                  `10` = 80)

# Aggressive Behavior Problems T-Scores
CBCL_1.5$B_p1_cbcly_AB_t <- recode(CBCL_1.5$B_p1_cbcly_AB_Raw, 
                                   `0` = 50, `1` = 50, `2` = 50, `3` = 50, `4` = 50,
                                   `5` = 50, `6` = 50,`7` = 50, `8` = 50, `9` = 51,
                                   `10` = 51, `11` = 52, `12` = 53,`13` = 55, `14` = 56,
                                   `15` = 58, `16` = 59,`17` = 60, `18` = 62, `19` = 63,
                                   `20` = 64, `21` = 65, `22` = 66,`23` = 68, `24` = 69, 
                                   `25` = 70, `26` = 72, `27` = 75, `28` = 77,`29` = 79, 
                                   `30` = 82, `31` = 84, `32` = 86, `33` = 88, `34` = 91,
                                   `35` = 93, `36` = 95, `37` = 98,`38` = 100)

# Affective Problems T-Scores
CBCL_1.5$B_p1_cbcly_AF_t <- recode(CBCL_1.5$B_p1_cbcly_AF_Raw, 
                                   `0` = 50, `1` = 51, `2` = 52, `3` = 56, `4` = 60,
                                   `5` = 63, `6` = 67,`7` = 70, `8` = 72, `9` = 75,
                                   `10` = 77, `11` = 79, `12` = 82,`13` = 84, `14` = 86,
                                   `15` = 88, `16` = 91,`17` = 93, `18` = 95, 
                                   `19` = 98, `20` = 100)

# Anxiety Problems T-Scores
CBCL_1.5$B_p1_cbcly_AX_t <- recode(CBCL_1.5$B_p1_cbcly_AX_Raw, 
                                   `0` = 50, `1` = 50, `2` = 50, `3` = 51, `4` = 54,
                                   `5` = 57, `6` = 60,`7` = 63, `8` = 67, `9` = 70,
                                   `10` = 73, `11` = 75, `12` = 78,`13` = 82, `14` = 84,
                                   `15` = 86, `16` = 90,`17` = 93, `18` = 96, 
                                   `19` = 98, `20` = 100)

# Pervasive Developmental Problems T-Scores
CBCL_1.5$B_p1_cbcly_PD_t <- recode(CBCL_1.5$B_p1_cbcly_PD_Raw, 
                                   `0` = 50, `1` = 50, `2` = 51, `3` = 52, `4` = 56,
                                   `5` = 59, `6` = 63,`7` = 66, `8` = 66, `9` = 70,
                                   `10` = 72, `11` = 74, `12` = 75,`13` = 77, `14` = 79,
                                   `15` = 81, `16` = 82,`17` = 84, `18` = 86, `19` = 88,
                                   `20` = 89, `21` = 91, `22` = 93,`23` = 95, `24` = 96, 
                                   `25` = 98, `26` = 100)

# ADHD T-Scores
CBCL_1.5$B_p1_cbcly_ADHD_t <- recode(CBCL_1.5$B_p1_cbcly_ADHD_Raw, 
                               `0` = 50, `1` = 50, `2` = 50, `3` = 50, `4` = 51, 
                               `5` = 52, `6` = 54, `7` = 57, `8` = 60, `9` = 64, 
                               `10` = 67, `11` = 71, `12` = 76)

# Oppositional Defiant Problems T-Scores
CBCL_1.5$B_p1_cbcly_OD_t <- recode(CBCL_1.5$B_p1_cbcly_OD_Raw, 
                             `0` = 50, `1` = 50, `2` = 50, `3` = 51, `4` = 52, 
                             `5` = 55, `6` = 59, `7` = 64, `8` = 67, `9` = 70, 
                             `10` = 73, `11` = 77, `12` = 80)

# Internalizing Scale T-Scores
CBCL_1.5$B_p1_cbcly_IP_t <- recode(CBCL_1.5$B_p1_cbcly_IP_Raw, 
                             `0` = 29, `1` = 33, `2` = 37, `3` = 41, `4` = 43,
                             `5` = 45, `6` = 47, `7` = 49, `8` = 51, `9` = 53, 
                             `10` = 55, `11` = 56, `12` = 58, `13` = 59, `14` = 60, 
                             `15` = 61, `16` = 62, `17` = 63, `18` = 64, `19` = 65, 
                             `20` = 65, `21` = 66, `22` = 67, `23` = 68, `24` = 69, 
                             `25` = 70, `26` = 71, `27` = 71, `28` = 72, `29` = 73, 
                             `30` = 73, `31` = 74, `32` = 74, `33` = 75, `34` = 76, 
                             `35` = 76, `36` = 77, `37` = 78, `38` = 78, `39` = 79, 
                             `40` = 80, `41` = 80, `42` = 81, `43` = 81, `44` = 82, 
                             `45` = 83, `46` = 83, `47` = 84, `48` = 85, `49` = 85, 
                             `50` = 86, `51` = 86, `52` = 87, `53` = 88, `54` = 88, 
                             `55` = 89, `56` = 90, `57` = 90, `58` = 91, `59` = 92, 
                             `60` = 92, `61` = 93, `62` = 94, `63` = 94, `64` = 95, 
                             `65` = 95, `66` = 96, `67` = 97, `68` = 97, `69` = 98, 
                             `70` = 99, `71` = 99, `72` = 100)

#Total Problems T-Scores
CBCL_1.5$B_p1_cbcly_T_t <- recode(CBCL_1.5$B_p1_cbcly_T_Raw, 
                            `0` = 28, `1` = 28, `2` = 29, `3` = 30, `4` = 31, `5` = 32, 
                            `6` = 33, `7` = 34, `8` = 35, `9` = 36, `10` = 37, 
                            `11` = 37, `12` = 38, `13` = 39, `14` = 40, `15` = 40,
                            `16` = 41, `17` = 41, `18` = 42, `19` = 43, `20` = 43, 
                            `21` = 44, `22` = 45, `23` = 45, `24` = 46, `25` = 46, 
                            `26` = 47, `27` = 48, `28` = 48, `29` = 49, `30` = 50, 
                            `31` = 50, `32` = 51, `33` = 51, `34` = 52, `35` = 52, 
                            `36` = 53, `37` = 53, `38` = 54, `39` = 54, `40` = 55, 
                            `41` = 56, `42` = 56, `43` = 57, `44` = 57, `45` = 58, 
                            `46` = 58, `47` = 58, `48` = 59, `49` = 59, `50` = 59, 
                            `51` = 59, `52` = 60, `53` = 60, `54` = 61, `55` = 61, 
                            `56` = 62, `57` = 62, `58` = 63, `59` = 63, `60` = 63, 
                            `61` = 64, `62` = 64, `63` = 65, `64` = 65, `65` = 65, 
                            `66` = 66, `67` = 66, `68` = 67, `69` = 67, `70` = 68, 
                            `71` = 68, `72` = 68, `73` = 68, `74` = 68, `75` = 69, 
                            `76` = 69, `77` = 69, `78` = 70, `79` = 70, `80` = 70, 
                            `81` = 70, `82` = 71, `83` = 71, `84` = 71, `85` = 72, 
                            `86` = 72, `87` = 73, `88` = 73, `89` = 73, `90` = 74, 
                            `91` = 74, `92` = 74, `93` = 75, `94` = 75, `95` = 76, 
                            `96` = 76, `97` = 76, `98` = 77, `99` = 77, `100` = 77, 
                            `101` = 78, `102` = 78, `103` = 79, `104` = 79, `105` = 79, 
                            `106` = 80, `107` = 80, `108` = 80, `109` = 81, `110` = 81,
                            `111` = 82, `112` = 82, `113` = 82, `114` = 83, `115` = 83, 
                            `116` = 83, `117` = 84, `118` = 84, `119` = 85, `120` = 85, 
                            `121` = 85, `122` = 86, `123` = 86, `124` = 86, `125` = 87, 
                            `126` = 87, `127` = 88, `128` = 88, `129` = 88, `130` = 89, 
                            `131` = 89, `132` = 89, `133` = 89, `134` = 89, `135` = 90, 
                            `136` = 90, `137` = 90, `138` = 90, `139` = 90, `140` = 90, 
                            `141` = 91, `142` = 91, `143` = 91, `144` = 91, `145` = 91, 
                            `146` = 91, `147` = 92, `148` = 92, `149` = 92, `150` = 92, 
                            `151` = 92, `152` = 92, `153` = 93, `154` = 93, `155` = 93, 
                            `156` = 93, `157` = 93, `158` = 93, `159` = 93, `160` = 94, 
                            `161` = 94, `162` = 94, `163` = 94, `164` = 94, `165` = 94, 
                            `166` = 95, `167` = 95, `168` = 95, `169` = 95, `170` = 95, 
                            `171` = 95, `172` = 96, `173` = 96, `174` = 96, `175` = 96, 
                            `176` = 96, `177` = 96, `178` = 96, `179` = 97, `180` = 97, 
                            `181` = 97, `182` = 97, `183` = 97, `184` = 97, `185` = 98, 
                            `186` = 98, `187` = 98, `188` = 98, `189` = 98, `190` = 98, 
                            `191` = 99, `192` = 99, `193` = 99, `194` = 99, `195` = 99, 
                            `196` = 99, `197` = 100, `198` = 100, `199` = 100,`200` = 100)

# Export  -----------------------------------------------------------------
write.csv(CBCL_1.5, file = "/Path/to/CBCL 1.5-5 Scores.csv", row.names=FALSE)
