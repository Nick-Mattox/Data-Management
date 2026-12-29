# Data-Management
This repository includes selected scripts for data management.

**AP Subsetting.R** is a walkthrough for how to subset participant data based on which researcher processed their information. This script was used for subsetting volumetric data based on which researcher completed the manual segmentation. However, it can be easily adapted to apply to any dataset with multiple raters. See the file Chapter 1 Dice_AP.py in my Dissertation repository to see how to calculate the Dice Similarity Coefficient (DSC) for each pair of researchers.

**Converting Parent Ed.R** is a script used to convert parent education data from a categorical variable to continuous based on the NIH scale. 

The files starting with **Scoring** are examples of calculating total and subscores for survey (CBCL, Spatial Activities Survey, and Wayfinding), cognitive (CMTT) and behavioral (Reorientation) data. 

**SAS Gender Factor Analysis.R** is a script used to conduct a factor analysis for the gender assignments for toys/activities provided by a panel of experts. It is based on data collected across multiple studies from the Project on Language and Spatial Development at Florida International University. The original survey was created by Dr. Carla Abad. 
