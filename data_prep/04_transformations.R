library(dplyr)

# Severe casualties per collision

severe_casualties <- casualty_level_joined %>%
  mutate(
    severe_casualty =
      casualty_severity_label %in%
      c("Fatal", "Serious")
  ) %>%
  group_by(collision_index) %>%
  summarise(
    n_severe_casualties =
      sum(severe_casualty, na.rm = TRUE),
    
    fatal_casualties =
      sum(casualty_severity_label == "Fatal",
          na.rm = TRUE),
    
    serious_casualties =
      sum(casualty_severity_label == "Serious",
          na.rm = TRUE),
    
    .groups = "drop"
  )

# Join to collision dataset


collision_data_joined <- collision_data_joined %>%
  left_join(
    severe_casualties,
    by = "collision_index"
  ) %>%
  mutate(
    
    n_severe_casualties =
      replace_na(n_severe_casualties, 0),
    
    fatal_casualties =
      replace_na(fatal_casualties, 0),
    
    serious_casualties =
      replace_na(serious_casualties, 0),
    
   
    # Casualties per vehicle
    
    
    casualties_per_vehicle =
      number_of_casualties /
      pmax(number_of_vehicles, 1),
    
    
    # Collision severity flag
  
    
    severe_collision =
      collision_severity_label %in%
      c("Fatal", "Serious"),
    
    
    # Single vs multi vehicle
    
    
    multi_vehicle_collision =
      number_of_vehicles > 1,
    
    
    # Transform skewed variables
   
    
    log_casualties =
      log1p(number_of_casualties),
    
    log_vehicles =
      log1p(number_of_vehicles),
    
    log_severe_casualties =
      log1p(n_severe_casualties)
  )


# Checks


stopifnot(
  nrow(collision_data_joined) ==
    n_distinct(collision_data_joined$collision_index)
)

message("Done transformation")