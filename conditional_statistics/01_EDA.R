# What percent of collisions are severe (Serious or Fatal)
collision_data_decoded |> 
  mutate(severe = collision_severity_label %in% c("Serious", "Fatal")) |>
  group_by(severe) |> 
  count()
  

severe_category_counts <- collision_data_decoded %>%
  filter(collision_severity_label %in% c("Serious", "Fatal")) %>%
  mutate(across(everything(), as.character)) %>%
  select(
    road_type_label,
    speed_limit,
    light_conditions_label,
    weather_conditions_label,
    road_surface_conditions_label
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "category"
  ) %>%
  count(variable, category, name = "n") %>%
  group_by(variable) %>%
  mutate(
    percentage = round(100 * n / sum(n), 2)
  ) %>%
  arrange(variable, desc(n)) %>%
  ungroup()

View(severe_category_counts)
