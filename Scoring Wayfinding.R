"This script is used to calculate scores for a child wayfinding survey. It also
includes subscores for wayfinding activities in outdoor and indoor locations. 
For more information about this survey, see Wu et al. (2026) at this link:
10.1016/j.jenvp.2026.103237"


library(readxl)
Wayfinding <- read_excel("/Path/To/Wayfinding Survey Data.xlsx")

# Data Prep ---------------------------------------------------------------
neighborhood <- as.numeric(Wayfinding$neigborhood)
beach <- as.numeric(Wayfinding$beach)
park<- as.numeric(Wayfinding$park)
grocery_store <- as.numeric(Wayfinding$grocery_store)
mall <- as.numeric(Wayfinding$mall)
zoo <- as.numeric(Wayfinding$zoo)
amusement_park_e_g_univers <- as.numeric(Wayfinding$amusement_park_e_g_univers)
arcade_game_room_e_g_dave <- as.numeric(Wayfinding$arcade_game_room_e_g_dave)
museum_e_g_art_museum_scie <- as.numeric(Wayfinding$museum_e_g_art_museum_scie)
front_yard_often <- as.numeric(Wayfinding$front_yard_often)
backyard_often <- as.numeric(Wayfinding$backyard_often)
beach_often <- as.numeric(Wayfinding$beach_often)
park_often <- as.numeric(Wayfinding$park_often)

# Make New Variables ------------------------------------------------------
# Score for total distance
Wayfinding$distance_total <- rowSums(cbind(neighborhood, beach, park, grocery_store,
                                            mall, zoo, amusement_park_e_g_univers,
                                            arcade_game_room_e_g_dave, 
                                            museum_e_g_art_museum_scie), na.rm = TRUE)

# Score for average distance
Distance_Items <- 9
Wayfinding$distance_average <- (Wayfinding$distance_total / Distance_Items)

#Score for total outside frequency 
Wayfinding$outside_freq_total <- rowSums(cbind(front_yard_often, backyard_often,
                                               beach_often, park_often), na.rm = TRUE)

#Score for average outside frequency 
Outside_Freq_Items <- 4
Wayfinding$outside_freq_average <- (Wayfinding$outside_freq_total / Outside_Freq_Items)

# Score for all items
Wayfinding$wayfinding_total <- rowSums(cbind(neighborhood, beach, park, grocery_store,
                                             mall, zoo, amusement_park_e_g_univers,
                                             arcade_game_room_e_g_dave, 
                                             museum_e_g_art_museum_scie, 
                                             front_yard_often, backyard_often,
                                             beach_often, park_often), na.rm = TRUE)

#Score for average on all items
Total_Items <- 13
Wayfinding$wayfinding_average <- (Wayfinding$wayfinding_total / Total_Items)

# Export ------------------------------------------------------------------
write.csv(Wayfinding, file = "/Path/To/Wayfinding Survey Scores.csv", row.names=FALSE)










