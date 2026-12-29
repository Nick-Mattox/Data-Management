"This script is for scoring the spatial activities survey created by Dr. Carla Abad.
The manuscript describing this survey's creation can be found here: 
https://digitalscholarship.fiu.edu/record/12172?ln=en&v=pdf"

library(readxl)
#Set working directory to source file location
SAS <- read_excel("Spatial Activities Survey Data.xlsx")


# Data Prep ---------------------------------------------------------------
jumbo_stacking_blocks <- as.numeric(SAS$frequency_jumbo_stacking_blocks)
frequency_stacking_blocks <- as.numeric(SAS$frequency_stacking_blocks)
frequency_jumbo_connecting_blocks <- as.numeric(SAS$frequency_jumbo_connecting_blocks)
frequency_connecting_blocks <- as.numeric(SAS$frequency_connecting_blocks)
frequency_gear_sets <- as.numeric(SAS$frequency_gear_sets)
frequency_marble_runs <- as.numeric(SAS$frequency_marble_runs)
frequency_magnetic_construction_toys <- as.numeric(SAS$frequency_magnetic_construction_toys)
frequency_lincoln_logs <- as.numeric(SAS$frequency_lincoln_logs)
frequency_interlocking_stick_toys <- as.numeric(SAS$frequency_interlocking_stick_toys)
frequency_train_car_building <- as.numeric(SAS$frequency_train_car_building)
frequency_electronic_building_toys <- as.numeric(SAS$frequency_electronic_building_toys)
frequency_nonelectronic_model_kits <- as.numeric(SAS$frequency_nonelectronic_model_kits)
frequency_floor_puzzles <- as.numeric(SAS$frequency_floor_puzzles)
frequency_jigsaw_puzzles <- as.numeric(SAS$frequency_jigsaw_puzzles)
frequency_peg_puzzles <- as.numeric(SAS$frequency_peg_puzzles)
frequency_cube_puzzles <- as.numeric(SAS$frequency_cube_puzzles)
frequency_tangram_puzzles <- as.numeric(SAS$frequency_tangram_puzzles)
frequency_3d_puzzles <- as.numeric(SAS$frequency_3d_puzzles)
frequency_brain_teasers <- as.numeric(SAS$frequency_brain_teasers)
frequency_mazes <- as.numeric(SAS$frequency_mazes)
frequency_card_games <- as.numeric(SAS$frequency_card_games)
frequency_dice_games <- as.numeric(SAS$frequency_dice_games)
frequency_tile_games <- as.numeric(SAS$frequency_tile_games)
frequency_floor_games <- as.numeric(SAS$frequency_floor_games)
frequency_stacking_games <- as.numeric(SAS$frequency_stacking_games)
frequency_board_games <- as.numeric(SAS$frequency_board_games)
frequency_action_figures_figurines <- as.numeric(SAS$frequency_action_figures_figurines)
frequency_robots_transformers <- as.numeric(SAS$frequency_robots_transformers)
frequency_baby_dolls <- as.numeric(SAS$frequency_baby_dolls)
frequency_barbie_dolls <- as.numeric(SAS$frequency_barbie_dolls)
frequency_dolls <- as.numeric(SAS$frequency_dolls)
frequency_doll_houses <- as.numeric(SAS$frequency_doll_houses)
frequency_kitchens_playfood_housekeeping_toys <- as.numeric(SAS$frequency_kitchens_playfood_housekeeping_toys)
frequency_playhouses_tents_tunnels <- as.numeric(SAS$frequency_playhouses_tents_tunnels)
frequency_costumes_accessories <- as.numeric(SAS$frequency_costumes_accessories)
frequency_puppets <- as.numeric(SAS$frequency_puppets)
frequency_stuffed_animals <- as.numeric(SAS$frequency_stuffed_animals)
frquency_cars_trucks_vehicles <- as.numeric(SAS$frquency_cars_trucks_vehicles)
frequency_child_read_being_read <- as.numeric(SAS$frequency_child_read_being_read)
frequency_coloring_pages <- as.numeric(SAS$frequency_coloring_pages)
frequency_child_drawing <- as.numeric(SAS$frequency_child_drawing)
frequency_child_painting<- as.numeric(SAS$frequency_child_painting)
frequency_child_printing_stamping <- as.numeric(SAS$frequency_child_printing_stamping)
frequency_child_scrapbooking <- as.numeric(SAS$frequency_child_scrapbooking)
frequency_child_origami <- as.numeric(SAS$frequency_child_origami)
frequency_child_making_crafts <- as.numeric(SAS$frequency_child_making_crafts)
frequency_child_crocheting <- as.numeric(SAS$frequency_child_crocheting)
frequency_child_embroidering <- as.numeric(SAS$frequency_child_embroidering)
frequency_child_knitting <- as.numeric(SAS$frequency_child_knitting)
frequency_child_weaving <- as.numeric(SAS$frequency_child_weaving)
frequency_child_sewing <- as.numeric(SAS$frequency_child_sewing)
frequency_child_making_jewelry_threads <- as.numeric(SAS$frequency_child_making_jewelry_threads)
frequency_child_fuse_beads <- as.numeric(SAS$frequency_child_fuse_beads)
frequency_child_making_jewelry_beads <- as.numeric(SAS$frequency_child_making_jewelry_beads)
frequency_playdoh_modelingclay_pottery_sculpting <- as.numeric(SAS$frequency_playdoh_modelingclay_pottery_sculpting)
frequency_cooking_baking <- as.numeric(SAS$frequency_cooking_baking)
frequency_science_experiments <- as.numeric(SAS$frequency_science_experiments)
frequency_child_playing_musical_instruments <- as.numeric(SAS$frequency_child_playing_musical_instruments)
frequency_child_karaoke<- as.numeric(SAS$frequency_child_karaoke)
frequency_child_djing <- as.numeric(SAS$frequency_child_djing)
frequency_map_reading <- as.numeric(SAS$frequency_map_reading)
frequency_watching_television_movies <- as.numeric(SAS$frequency_watching_television_movies)
frequency_toys_controlled <- as.numeric(SAS$frequency_toys_controlled)
frequency_electronic_controlled_toys <- as.numeric(SAS$frequency_electronic_controlled_toys)
frequency_video_computer_games <- as.numeric(SAS$frequency_video_computer_games)
frequency_phone_tablet_games <- as.numeric(SAS$frequency_phone_tablet_games)

# Make New Variables ----------------------------------------
#Classifaction based on Carla's data
#Extremely Spatial Activities
SAS$Frequency_Extremely_Spatial <- rowSums(cbind(frequency_jumbo_stacking_blocks, 
                                             frequency_stacking_blocks, 
                                             frequency_jumbo_connecting_blocks,
                                             frequency_connecting_blocks,
                                             frequency_gear_sets,
                                             frequency_marble_runs,
                                             frequency_magnetic_construction_toys,
                                             frequency_interlocking_stick_toys,
                                             frequency_nonelectronic_model_kits,
                                             frequency_3d_puzzles,
                                             frequency_map_reading), na.rm = TRUE)
                
# Very Spatial Activities
SAS$Frequency_Very_Spatial <- rowSums(cbind(frequency_lincoln_logs,
                                        frequency_train_car_building,
                                        frequency_electronic_building_toys,
                                        frequency_floor_puzzles,
                                        frequency_jigsaw_puzzles,
                                        frequency_peg_puzzles,
                                        frequency_cube_puzzles,
                                        frequency_tangram_puzzles,
                                        frequency_brain_teasers,
                                        frequency_mazes,
                                        frequency_stacking_games,
                                        frequency_playdoh_modelingclay_pottery_sculpting,
                                        frequency_child_drawing,
                                        frequency_child_painting,
                                        frequency_child_making_crafts),
                                        na.rm = TRUE)

# Moderately Spatial Activities
SAS$Frequency_Moderately_Spatial <- rowSums(cbind(frequency_child_origami, 
                                              frequency_child_fuse_beads,
                                              frequency_phone_tablet_games,
                                              frequency_electronic_controlled_toys,
                                              frequency_video_computer_games,
                                              frequency_toys_controlled,
                                              frequency_doll_houses,
                                              frequency_child_crocheting,
                                              frequency_child_printing_stamping,
                                              frequency_child_scrapbooking,
                                              frequency_child_embroidering,
                                              frequency_child_knitting,
                                              frequency_child_weaving,
                                              frequency_child_sewing,
                                              frequency_child_making_jewelry_threads,
                                              frequency_science_experiments,
                                              frequency_child_playing_musical_instruments),
                                              na.rm = TRUE)

# Somewhat Spatial Activities
SAS$Frequency_Somewhat_Spatial <- rowSums(cbind(frequency_dice_games,
                                            frequency_tile_games,
                                            frequency_coloring_pages,
                                            frequency_board_games,
                                            frequency_kitchens_playfood_housekeeping_toys,
                                            frequency_robots_transformers,
                                            frequency_floor_games,
                                            frequency_playhouses_tents_tunnels,
                                            frequency_cars_trucks_vehicles,
                                            frequency_child_making_jewelry_beads,
                                            frequency_cooking_baking,
                                            frequency_child_djing),
                                            na.rm = TRUE)

# Not at all Spatial Activities
SAS$Frequency_Not_Spatial <- rowSums(cbind(frequency_card_games,
                                       frequency_baby_dolls,
                                       frequency_barbie_dolls,
                                       frequency_dolls,
                                       frequency_costumes_accessories,
                                       frequency_stuffed_animals,
                                       frequency_puppets,
                                       frequency_action_figures_figurines,
                                       frequency_child_read_being_read,
                                       frequency_child_home,
                                       frequency_watching_television_movies),
                                       na.rm = TRUE)


# Masculine Activities/Toys 
SAS$Frequency_Masculine <- rowSums(cbind(frequency_robots_transformers, 
                                     frequency_connecting_blocks,
                                     frequency_gear_sets,
                                     frequency_train_car_building,
                                     frequency_electronic_building_toys,
                                     frequency_nonelectronic_model_kits,
                                     frequency_action_figures_figurines,
                                     frequency_cars_trucks_vehicles,
                                     frequency_video_computer_games),
                                     na.rm = TRUE)

# Neutral Activities/Toys 
SAS$Frequency_Neutral <- rowSums(cbind(frequency_jumbo_stacking_blocks,
                                   frequency_jumbo_connecting_blocks,
                                   frequency_marble_runs,
                                   frequency_magnetic_construction_toys,
                                   frequency_lincoln_logs,
                                   frequency_interlocking_stick_toys,
                                   frequency_floor_puzzles,
                                   frequency_stacking_games,
                                   frequency_jigsaw_puzzles,
                                   frequency_peg_puzzles,
                                   frequency_cube_puzzles,
                                   frequency_tangram_puzzles,
                                   frequency_3d_puzzles,
                                   frequency_brain_teasers,
                                   frequency_mazes,
                                   frequency_card_games,
                                   frequency_dice_games,
                                   frequency_tile_games,
                                   frequency_floor_games,
                                   frequency_board_games,
                                   frequency_playhouses_tents_tunnels,
                                   frequency_child_read_being_read,
                                   frequency_puppets,
                                   frequency_child_origami, 
                                   frequency_child_drawing,
                                   frequency_child_painting,
                                   frequency_child_making_crafts,
                                   frequency_coloring_pages,
                                   frequency_watching_television_movies,
                                   frequency_phone_tablet_games,
                                   frequency_electronic_controlled_toys,
                                   frequency_toys_controlled,
                                   frequency_map_reading,
                                   frequency_child_djing,
                                   frequency_child_karaoke, 
                                   frequency_child_playing_musical_instruments,
                                   frequency_science_experiments,
                                   frequency_playdoh_modelingclay_pottery_sculpting),
                                   na.rm = TRUE)

# Feminine Activities/Toys 
SAS$Frequency_Feminine <- rowSums(cbind(frequency_stacking_blocks,
                                    frequency_kitchens_playfood_housekeeping_toys,
                                    frequency_costumes_accessories,
                                    frequency_stuffed_animals,
                                    frequency_child_printing_stamping,
                                    frequency_child_scrapbooking,
                                    frequency_child_fuse_beads,
                                    frequency_cooking_baking,
                                    frequency_doll_houses,
                                    frequency_child_crocheting,
                                    frequency_barbie_dolls,
                                    frequency_baby_dolls,
                                    frequency_dolls,
                                    frequency_child_embroidering,
                                    frequency_child_knitting,
                                    frequency_child_weaving,
                                    frequency_child_sewing,
                                    frequency_child_making_jewelry_threads,
                                    frequency_child_making_jewelry_beads),
                                    na.rm = TRUE)

# Somewhat Masculine + Extremely Spatial
SAS$Frequency_Somewhat_Masculine_Extremely_Spatial <- rowSums(cbind(frequency_connecting_blocks,
                                                       frequency_gear_sets,
                                                       frequency_nonelectronic_model_kits),
                                                       na.rm = TRUE)

# Somewhat Masculine + Very Spatial
SAS$Frequency_Somewhat_Masculine_Very_Spatial <- rowSums(cbind(frequency_train_car_building,
                                                            frequency_electronic_building_toys),
                                                     na.rm = TRUE)

# Somewhat Masculine + Moderately Spatial 
SAS$Frequency_Somewhat_Masculine_Moderately_Spatial <- rowSums(cbind(frequency_video_computer_games),
                                                           na.rm = TRUE)


# Masculine +  Somewhat Spatial 
SAS$Frequency_Masculine_Somewhat_Spatial <- rowSums(cbind(frquency_cars_trucks_vehicles),
                                                           na.rm = TRUE)

# Somewhat Masculine + Not Spatial 
SAS$Frequency_Somewhat_Masculine_Not_Spatial <- rowSums(cbind(frequency_action_figures_figurines),
                                                    na.rm = TRUE)

# Neutral + Extremely Spatial
SAS$Frequency_Neutral_Extremely_Spatial <- rowSums(cbind(frequency_jumbo_stacking_blocks,
                                                     frequency_jumbo_connecting_blocks,
                                                     frequency_marble_runs,
                                                     frequency_magnetic_construction_toys,
                                                     frequency_interlocking_stick_toys,
                                                     frequency_3d_puzzles,
                                                     frequency_map_reading),
                                               na.rm = TRUE)

# Neutral + Very Spatial
SAS$Frequency_Neutral_Very_Spatial <- rowSums(cbind(frequency_lincoln_logs, frequency_floor_puzzles,
                                                frequency_jigsaw_puzzles, frequency_peg_puzzles,
                                                frequency_cube_puzzles, frequency_tangram_puzzles,
                                                frequency_brain_teasers, frequency_mazes,
                                                frequency_stacking_games, frequency_drawing,
                                                frequency_painting, frequency_child_making_crafts,
                                                frequency_playdoh_modelingclay_pottery_sculpting),
                                          na.rm = TRUE)

# Neutral + Moderately Spatial
SAS$Frequency_Neutral_Moderately_Spatial <- rowSums(cbind(frequency_origami,
                                                      frequency_science_experiments,
                                                      frequency_child_playing_musical_instruments,
                                                      frequency_toys_controlled, 
                                                      frequency_electronic_controlled_toys,
                                                      frequency_phone_tablet_games),
                                                na.rm = TRUE)

# Neutral + Somewhat Spatial
SAS$Frequency_Neutral_Somewhat_Spatial <- rowSums(cbind(frequency_dice_games, frequency_tile_games,
                                                    frequency_floor_games, frequency_board_games,
                                                    frequency_playhouses_tents_tunnels,
                                                    frequency_coloring_pages, frequency_child_djing),
                                              na.rm = TRUE)

# Neutral + Not Spatial
SAS$Frequency_Neutral_Somewhat_Spatial <- rowSums(cbind(frequency_card_games, frequency_puppets,
                                                    frequency_child_read_being_read),
                                              na.rm = TRUE)

# Somewhat Feminine + Extremely Spatial
SAS$Frequency_Somewhat_Feminine_Extremely_Spatial <- rowSums(cbind(frequency_stacking_blocks),
                                                         na.rm = TRUE)

# Somewhat Feminine + Moderately Spatial
SAS$Frequency_Somewhat_Feminine_Moderately_Spatial <- rowSums(cbind(frequency_child_printing_stamping,
                                                                frequency_child_scrapbooking,
                                                                frequency_child_fuse_beads),
                                                          na.rm = TRUE)

# Feminine + Moderately Spatial
SAS$Frequency_Feminine_Moderately_Spatial <- rowSums(cbind(frequency_doll_houses,
                                                       frequency_child_crocheting,
                                                       frequency_child_knitting,
                                                       frequency_child_weaving,
                                                       frequency_child_sewing,
                                                       frequency_child_making_jewelry_threads),
                                                 na.rm = TRUE)

# Somewhat Feminine + Somewhat Spatial
SAS$Frequency_Somewhat_Feminine_Somewhat_Spatial <- rowSums(cbind(frequency_kitchens_playfood_housekeeping_toys,
                                                              frequency_cooking_baking),
                                                        na.rm = TRUE)

# Feminine + Somewhat Spatial
SAS$Frequency_Feminine_Somewhat_Spatial <- rowSums(cbind(frequency_child_making_jewelry_beads),
                                               na.rm = TRUE)

# Somewhat Feminine + Not Spatial
SAS$Frequency_Somewhat_Feminine_Not_Spatial <- rowSums(cbind(frequency_costumes_accessories,
                                                         frequency_stuffed_animals),
                                                   na.rm = TRUE)

# Feminine + Not Spatial
SAS$Frequency_Feminine_Somewhat_Spatial <- rowSums(cbind(frequency_baby_dolls, 
                                                     frequency_barbie_dolls,
                                                     frequency_dolls),
                                               na.rm = TRUE)


write.csv(SAS, "SAS Scores.csv")




                                                              
                                                       









