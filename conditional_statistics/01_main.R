# Conditional statistics for the road safety presentation (DfT collision data)
#   X = speed limit (discrete random variable)
#   Y = collision severity (Slight < Serious < Fatal)
#
# Notation:
#   p_xy         joint PMF            p_{X,Y}(x, y)
#   p_x, p_y     marginal PMFs        p_X(x), p_Y(y)
#   p_y_given_x  conditional PMF      p_{Y|X}(y | x) = p_{X,Y}(x, y) / p_X(x)
#   p_x_given_y  conditional PMF      p_{X|Y}(x | y) = p_{X,Y}(x, y) / p_Y(y)
#
# Notes:
# A severe collision is determined by the collision being serious or fatal.

library(tidyverse)

# Create diretory to save figures in - These will be used within the powerpoint presentation 
dir.create("figs", showWarnings = FALSE)

# ----- Prepare the data -----
# Rename into x and y 
conditioning_data <- collision_data_decoded |>
  filter(!is.na(speed_limit), !is.na(collision_severity_label)) |>
  mutate(
    x = factor(speed_limit),                                                 # X: speed limit
    y = factor(if_else(collision_severity_label %in% c("Serious", "Fatal"),  # severe = Fatal or Serious
                       "Severe", "Not Severe"),                              # Y: binary severity
               levels = c("Not Severe", "Severe")),
    severe = y == "Severe"                 
  )

# ----- Joint, marginal and conditional PMF -----
pmf <- conditioning_data |>
  count(x, y) |>                                  # number of collisions for each (x, y)
  complete(x, y, fill = list(n = 0)) |>           # keep empty combinations as 0
  mutate(p_xy = n / sum(n)) |>                    # joint PMF: share of ALL collisions
  group_by(x) |> mutate(p_x = sum(p_xy)) |> ungroup() |>   # marginal of X: sum over y
  group_by(y) |> mutate(p_y = sum(p_xy)) |> ungroup() |>   # marginal of Y: sum over x
  mutate(
    p_y_given_x = p_xy / p_x,                     # p(y | x): divide by the row total
    p_x_given_y = p_xy / p_y                      # p(x | y): divide by the column total
  )

# Checks from the course notes (all should be 1)
sum(pmf$p_xy)                                               # joint PMF sums to 1
pmf |> group_by(x) |> summarise(total = sum(p_y_given_x))   # each p(y | x) sums to 1
pmf |> group_by(y) |> summarise(total = sum(p_x_given_y))   # each p(x | y) sums to 1

# Compare P(X | Y) and P(Y | X)
slide1 <- pmf |>
  filter(y == "Severe") |>
  select(x,
         p_x,                               # how common each speed limit is
         p_x_given_severe = p_x_given_y,    # where fatal collisions happen
         p_severe_given_x = p_y_given_x)    # how risky a collision is

# Bayes' theorem: p(y | x) = p(x | y) * p(y) / p(x) - does it match 
pmf |>
  mutate(p_bayes = p_x_given_y * p_y / p_x) |>
  summarise(bayes_matches = all(near(p_bayes, p_y_given_x)))

# p(Severe) = sum over x of p(Severe | x) * p(x)
slide1 |>
  summarise(from_total_probability = sum(p_severe_given_x * p_x),
            p_fatal = mean(pmf$p_y[pmf$y == "Severe"]))

risk_severe <- conditioning_data |>
  group_by(x) |>                           # x = speed limit 
  summarise(n = n(),                       # all collisions at each speed limit
            severe_n = sum(y == "Severe"), # how many were severe 
            .groups = "drop") |>
  mutate(p  = severe_n / n,                # the conditional probability from Def 3.1.1
         
         # Each collision is a yes/no outcome (severe or not), so severe_n out of n is binomial
         # binom.test() gives a 95% interval for that proportion
         # map2() runs it once per row, taking severe_n and n from that row
         # $conf.int is the pair lower and upper, kept in a list column
         ci = map2(severe_n, n, ~ binom.test(.x, .y)$conf.int),
         
         # Pull the two ends out of the list column: 1st value = lower, 2nd = upper
         lo = map_dbl(ci, 1),
         hi = map_dbl(ci, 2)) |>
  
  # Drop the helper list
  select(-ci)

risk_severe

# ----- Charts -----
# Left: where fatal collisions happen, p(x | Fatal)
g_left <- ggplot(slide1, aes(x, p_x_given_severe)) +
  geom_col(fill = "#0072B2") +
  geom_text(aes(label = scales::percent(p_x_given_severe, accuracy = 1)), vjust = -0.4, size = 3.5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "p(x | Severe)", subtitle = "Where severe collisions happen",
       x = "x = speed limit (mph)", y = NULL) +
  theme_minimal()

# Right: how risky a collision is, p(Fatal | x)
g_right <- ggplot(risk_severe, aes(x, p)) +
  geom_col(fill = "#D55E00") +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.2) +
  geom_text(aes(y = hi, label = scales::percent(p, accuracy = 0.1)), vjust = -0.4, size = 3.5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "p(Severe | x)", subtitle = "How risky a collision is (95% CI)",
       x = "x = speed limit (mph)", y = NULL) +
  theme_minimal()

ggsave("figs/slide1_left.png",  g_left,  width = 5, height = 3.6, dpi = 200)
ggsave("figs/slide1_right.png", g_right, width = 5, height = 3.6, dpi = 200)

# Optional single chart: share of ALL collisions vs share of FATAL collisions
g_pair <- slide1 |>
  select(x, `All collisions: p(x)` = p_x, `Severe collisions: p(x | Severe)` = p_x_given_severe) |>
  pivot_longer(-x, names_to = "which", values_to = "p") |>
  ggplot(aes(x, p, fill = which)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("grey50", "grey0")) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(title = "Where collisions happen vs where severe collisions happen",
       x = "x = speed limit (mph)", y = NULL, fill = NULL)

ggsave("figs/slide1_paired.png", g_pair, width = 8, height = 4, dpi = 200)

# ----- The same idea for any other variable -----
# Outcome here is "severe" (Fatal or Serious), which is about 24% of collisions,
# so the estimates are much more stable than for Fatal alone.
p_severe_overall <- mean(conditioning_data$severe)
p_severe_overall

risk_by <- function(data, var, min_n = 1000) {
  data |>
    filter(!is.na(.data[[var]])) |>
    group_by(level = as.character(.data[[var]])) |>
    summarise(n = n(), 
              severe_n = sum(severe), 
              .groups = "drop") |>
    filter(n >= min_n) |>                                            # drop tiny categories
    mutate(variable         = var,
           p_x              = n / sum(n),                            # p(x): how common
           p_severe_given_x = severe_n / n,                          # p(Severe | x): risk
           rel_risk         = p_severe_given_x / p_severe_overall,   # 1 = average
           ci = map2(severe_n, n, ~ binom.test(.x, .y)$conf.int),
           lo = map_dbl(ci, 1) / p_severe_overall,
           hi = map_dbl(ci, 2) / p_severe_overall) |>
    
    select(-ci)
}


vars <- c("speed_limit", "night", "road_type_label", "weather_conditions_label", "day_of_week_label")

all_risk <- map_dfr(vars, ~ risk_by(conditioning_data |> mutate(speed_limit = as.character(speed_limit)), .x))
all_risk |> arrange(variable, desc(rel_risk)) |> print(n = Inf)

day_order <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")

all_risk_plot <- all_risk |>
  mutate(
    # readable labels
    level = case_when(
      variable == "night" & level == "TRUE"  ~ "Night",
      variable == "night" & level == "FALSE" ~ "Daylight",
      variable == "day_of_week"              ~ coalesce(unname(day_names[level]), level),
      TRUE                                   ~ level),
    variable = factor(variable, levels = vars)               # facet order = order of `vars`
  ) |>
  group_by(variable) |>
  mutate(position = case_when(                               # position of each level within its facet
    variable == "speed_limit" ~ suppressWarnings(as.numeric(level)),        # 20, 30, ... 70
    variable == "day_of_week" ~ as.numeric(match(level, day_order)),        # Monday ... Sunday
    variable == "night"       ~ as.numeric(match(level, c("Daylight", "Night"))),
    TRUE                      ~ rank(-rel_risk))) |>                        # others: highest risk first
  ungroup() |>
  arrange(variable, position) |>
  # one unique key per variable + level, in plotting order (fct_rev puts the first one at the top)
  mutate(key = fct_rev(fct_inorder(paste(variable, level, sep = "|"))))

forest <- ggplot(all_risk_plot, aes(rel_risk, key)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey40") +
  geom_pointrange(aes(xmin = lo, xmax = hi), colour = "#0B3C49", size = 0.35) +
  facet_grid(variable ~ ., scales = "free_y", space = "free_y") +
  scale_y_discrete(labels = function(k) str_remove(k, "^.*\\|")) +   # show the level, hide the key prefix
  labs(title = "Risk of a severe collision, relative to average",
       subtitle = paste0("p(Severe | x) / p(Severe), 95% CI. 1 = average (",
                         scales::percent(p_severe_overall, accuracy = 0.1), ")"),
       x = "Relative risk", y = NULL,
       caption = str_wrap(paste("Relative risk = p(Severe | x) / p(Severe).",
                                "Dot = estimate, line = 95% CI.",
                                "Right of the dashed line = more likely to be severe than the average collision;",
                                "left = less likely. A line touching 1 means no clear difference from average."), 110)) +
  theme_minimal(base_size = 11) +
  theme(strip.text.y = element_text(angle = 0, hjust = 0, face = "bold"),
        plot.caption = element_text(hjust = 0, size = 9, colour = "grey30"))
ggsave("figs/relative_risk_all_variables.png", forest, width = 9, height = 8, dpi = 200)

# ----- conditional expectation and variance -----
cond_stats <- conditioning_data |>
  group_by(x) |>
  summarise(n = n(),
            e_y_given_x  = mean(severe),                # E[Y | X = x]
            e_y2_given_x = mean(severe^2),              # E[Y^2 | X = x]
            .groups = "drop") |>
  mutate(p_x = n / sum(n),                              # marginal p(x)
         var_y_given_x = e_y2_given_x - e_y_given_x^2)

# Law of Total Variance: Var(Y) = E[Var(Y | X)] + Var(E[Y | X])
overall <- mean(conditioning_data$severe)                 # E[Y]
var_y   <- mean(conditioning_data$severe^2) - overall^2   # Var(Y)
total_var <- cond_stats |>
  summarise(within  = sum(p_x * var_y_given_x),                  # E[Var(Y | X)]: average variance within speed limits
            between = sum(p_x * (e_y_given_x - overall)^2)) |>   # Var(E[Y | X]): variance of the speed limit averages
  mutate(total = within + between,
         share_within  = within / total,
         share_between = between / total)

