# This folder contains 4 .csv files and this R script. 
# Tracer_IDs.csv, AP_Volumes_Data.csv, and seahorse_and_pilot_data.csv were copied
# from the hpc to my OneDrive. The paths will be different for you or anyone
# else who looks at this script. # The file AP_Dataset.csv is the final output from this script.

# File 1: Which_Trace.csv
# This file was manually created by looking at the notes in the file Tracer_IDs. 
# The value in the column Trace in the file Which_Trace indicates which tracing is
# likely better (e.g., if Trace = 1, then the first trace is better).If there's 
# not a traceable scan, Which_Trace = 0 (this is to make subsetting in 
# R easier), if there's no note or second tracing for that scan, Which_Trace = 1, 
# and if there's a note then Which_Trace = 2. The scans with second tracings, but no
# note that means they were done for inter-rater reliability estimates. 

# Load in the file Which_Trace.csv as a data.frame in R
Which_trace <- read.csv("/path/to/Which_Trace.csv")

# If you want to look at the values for this data.frame: 
print(Which_trace)

# File 2: AP_Volumes_Data.csv
# This was the file created with the python scripts found here on the hpc:
# /home/data/madlab/Pruden_SEA/code/manual_seg_AP_vols (AP_Volumes.py extracts the values
# from the manual segmentation data and makes seperate files for the pilot and Seahorse
# kids; Combine_AP_Vols.py puts those files together and specifies variable names to
# differentiate the values). In the variable names, LA = Left Anterior, RA = Right
# Anterior, LP = Left Posterior, and RP = Right Posterior. Total_Vol is the sum 
# of LA, RA, LP, and RP volumes. Left_Vol is the sum of LA and LP volumes. Right_Vol
# is the sum of RA and RP volumes. Ant_Vol is the sum of LA and RA volumes. Post_Vol
# is the sum of LP and RP volumes. The prefix Sec_ means that volume is taken from the 
# second tracing. NAs represent missing values

# Load in the file AP_Volumes_Data.csv as a data.frame in R
AP_dat <- read.csv("/path/to/AP_Volumes_Data.csv")

# If you want to look at a specific variable in this data.frame: 
print(AP_dat$LA_Vol) # using LA_Vol as an example

# Now that these data frames are loaded into R, I'm going to bind them together.
# Normally, I'd load this at the top of the R script but I want this to be as clear as
# possible for whoever sees this. I'll need the dplyr package to easily join the data frames
library(dplyr) # if you don't have the package installed, you'll need to run this line first: install.packages("dplyr")

# This merges the data frames Which_trace and AP_dat then specifies the column 
# order. I did it this way so I could put the column Trace right after Subject.

AP_tracing_dat <- Which_trace %>%
  full_join(AP_dat, by = "Subject") %>% # joing them by the column Subject, which both data frames have
  select(Subject, Trace, LA_Mean,	LA_Vol, RA_Mean,	RA_Vol,	LP_Mean,	LP_Vol,
         RP_Mean,	RP_Vol,	Total_Vol,	Left_Vol,	Right_Vol,	Ant_Vol,	Post_Vol,	Sec_LA_Mean,
         Sec_LA_Vol,	Sec_RA_Mean,	Sec_RA_Vol,	Sec_LP_Mean,	Sec_LP_Vol,	Sec_RP_Mean,
         Sec_RP_Vol,	Sec_Total_Vol,	Sec_Left_Vol,	Sec_Right_Vol,	Sec_Ant_Vol,	Sec_Post_Vol) # column order

colnames(AP_tracing_dat) # double check that the column names are correct and in 
# the right order

# Now I'm going to subset them based on the value in Trace
No_trace <- AP_tracing_dat[AP_tracing_dat$Trace == 0, ]  # Contains rows where Trace = 0 (no scan)
First_trace <- AP_tracing_dat[AP_tracing_dat$Trace == 1, ]  # Contains rows where Trace = (first tracing)
Second_trace <- AP_tracing_dat[AP_tracing_dat$Trace == 2, ]  # Contains rows where Trace = 2 (second tracing)

# to double check that it's getting the right values
print(No_trace$Trace)
print(First_trace$Trace)
print(Second_trace$Trace)

# Next, I'm going to grab the important columns from each data frame 
No_trace_dat <- No_trace %>% select(Subject, Trace,	LA_Vol,	RA_Vol,	LP_Vol, RP_Vol,	
                                    Total_Vol, Left_Vol,	Right_Vol,	Ant_Vol,	Post_Vol)
First_trace_dat <- First_trace %>% select(Subject, Trace,	LA_Vol,	RA_Vol,	LP_Vol, RP_Vol,	
                                          Total_Vol, Left_Vol,	Right_Vol,	Ant_Vol,	Post_Vol)
Second_trace_dat <- Second_trace %>% select(Subject, Trace,	Sec_LA_Vol,	Sec_RA_Vol,	Sec_LP_Vol, 
                                            Sec_RP_Vol,	Sec_Total_Vol, Sec_Left_Vol, Sec_Right_Vol,	
                                            Sec_Ant_Vol,	Sec_Post_Vol) %>% 
  rename(LA_Vol = Sec_LA_Vol, RA_Vol = Sec_RA_Vol, LP_Vol = Sec_LP_Vol, RP_Vol = Sec_RP_Vol, 
         Total_Vol = Sec_Total_Vol, Left_Vol = Sec_Left_Vol, Right_Vol = Sec_Right_Vol,
         Ant_Vol = Sec_Ant_Vol, Post_Vol = Sec_Post_Vol)

# Now it's time to put them all back together 
All_AP_dat <- bind_rows(No_trace_dat, First_trace_dat, Second_trace_dat) %>%
  arrange(Subject) # binds the 3 data frames together based on the subject ID

# Need to add this to make sure pilot and Seahorse particpants are ordered correctly
All_AP_dat <- All_AP_dat %>%
  mutate(Subject_Num = as.numeric(gsub("sub-", "", Subject))) %>%  # Extract numeric part of subject ID
  arrange(nchar(Subject_Num), Subject_Num) %>%  # Sorts by number length, then numeric value
  select(-Subject_Num)  # Removes temporary column

# Print result
print(All_AP_dat$Subject) # double check that subjects are ordered correctly

# If you want to set the scans without a trace back to NAs
All_AP_dat <- All_AP_dat %>%
  mutate(Trace = ifelse(Trace == 0, NA, Trace))

# Now to write this as a .csv file and save it to my onedrive
write.csv(All_AP_dat, "/path/to/AP_Datset.csv", row.names = FALSE)



