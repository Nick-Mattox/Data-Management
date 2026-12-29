"This script converts parent education values from categorical to continuous. The
values post-conversion are based on the number of years of formal education (e.g., 
a high school dipolma or GED requires 12 years of formal education in the US). 
A value of 11 years was used for parents who did not graduate high school due to
limitations of the original survey."


library(dplyr)
library(ggplot2)
Ed_dat <- read.csv("/path/to/Parent_Ed.csv")

# Mutate Parent_Ed to Parent_Ed_Cont
Ed_dat <- Ed_dat %>%
  mutate(Parent_Ed_Cont = case_when(
    Parent_Ed == 1 ~ 11,                                 # High school or less
    Parent_Ed == 2 ~ 12,                                 # High school
    Parent_Ed == 3 ~ 12,                                 # GED 
    Parent_Ed == 4 ~ 12.5,                               # Some college, less than 1 year,
    Parent_Ed == 5 ~ 13.5,                               # 1+ years of college but no degree
    Parent_Ed == 6 ~ 14,                                 # Associate's degree
    Parent_Ed == 7 ~ 16,                                 # Bachelor's degree
    Parent_Ed == 8 ~ 18,                                 # Master's degree
    Parent_Ed == 9 ~ 18 + 2,                             # Professional degree (18 + 2 years)
    Parent_Ed == 10 ~ 16 + 6,                            # Doctorate (16 + 6 years)
    TRUE ~ NA_real_                                      # Handle unexpected cases
  ))

breaks <- seq(floor(min(Ed_dat$Parent_Ed_Cont)) - 0.5, 
              ceiling(max(Ed_dat$Parent_Ed_Cont)) + 0.5, by = 1)

# Create the histogram
hist_data <- hist(Ed_dat$Parent_Ed_Cont, 
                  breaks = breaks,
                  main="Parent Education as a Continuous Measure",
                  xlab = "Years of Education",
                  col = "blue", 
                  border = "black",
                  ylim = c(0, max(hist_data$counts) * 1.2), # Adjust height for labels
                  xlim = c(min(Ed_dat$Parent_Ed_Cont) - 1, 
                           max(Ed_dat$Parent_Ed_Cont) + 1))

write.csv(Ed_dat, "/path/to/ParentEducation.csv")

# These other histograms were just to compare the distributions

Ed_dat <- Ed_dat %>%
  mutate(Ed_High_Low = ifelse(Parent_Ed <= 6, 1, 2))

ggplot(Ed_dat, aes(x = factor(Ed_High_Low), fill = factor(Ed_High_Low))) + 
  geom_bar(color = "black") + 
  scale_x_discrete(labels = c("1" = "Associate's or Lower", "2" = "Bachelor's or Higher")) + 
  labs(
    title = "Parent Education as 2 Groups",
    x = "Education Level",
    y = "Count",
    fill = "Education Level"
  ) + 
  theme_minimal() + 
  theme(
    text = element_text(size = 18),                  # Increase the overall text size
    axis.title = element_text(size = 10),           # Increase axis title size
    axis.text = element_text(size = 16),            # Increase axis text size
    plot.title = element_text(size = 20, hjust = 0.5), # Increase title size and center it
    legend.title = element_text(size = 16),         # Increase legend title size
    legend.text = element_text(size = 14)           # Increase legend text size
  )

Ed_dat <- Ed_dat %>%
  mutate(Parent_Ed_3_Groups = case_when(
    Parent_Ed == 1 ~ 1,                                 
    Parent_Ed == 2 ~ 1,                               
    Parent_Ed == 3 ~ 1,                                 
    Parent_Ed == 4 ~ 1,                              
    Parent_Ed == 5 ~ 1,                              
    Parent_Ed == 6 ~ 2,                                
    Parent_Ed == 7 ~ 2,                              
    Parent_Ed == 8 ~ 3,                             
    Parent_Ed == 9 ~ 3,                             
    Parent_Ed == 10 ~ 3,                            
    TRUE ~ NA_real_                                    
  ))


ggplot(Ed_dat, aes(x = factor(Parent_Ed_3_Groups), fill = factor(Parent_Ed_3_Groups))) + 
  geom_bar(color = "black") + 
  scale_x_discrete(labels = c("1" = "Group 1", "2" = "Group 2", "3" = "Group 3")) + 
  scale_fill_discrete(labels = c(
    "1" = "No College Degree",
    "2" = "Associate's or Bachelor's Degree",
    "3" = "Graduate or Professional Degree"
  )) + 
  labs(
    title = "Parent Education as 3 Groups",
    x = "Education Groups",
    y = "Count",
    fill = "Education Level Groups"
  ) + 
  theme_minimal() + 
  theme(
    text = element_text(size = 18),                  # Increase the overall text size
    axis.title = element_text(size = 18),           # Increase axis title size
    axis.text = element_text(size = 16),            # Increase axis text size
    plot.title = element_text(size = 20, hjust = 0.5), # Increase title size and center it
    legend.title = element_text(size = 16),         # Increase legend title size
    legend.text = element_text(size = 14)           # Increase legend text size
  )