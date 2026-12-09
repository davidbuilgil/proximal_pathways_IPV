
library(dplyr)
library(ggplot2)
library(patchwork)
library(ggalluvial, lib.loc = "X:/R_LIBS/4.1.3")

# Mundlak decomposition
addhealth_long2 <- addhealth_long2 %>%
  group_by(AID) %>%
  mutate(
    ipv_frequency_mean = mean(ipv_frequency, na.rm = TRUE),
    ipv_frequency_wp = ipv_frequency - ipv_frequency_mean,

    deprivation_rank_interp_mean = mean(deprivation_rank_interp, na.rm = TRUE),
    deprivation_rank_interp_wp = deprivation_rank_interp - deprivation_rank_interp_mean,

    substance_prop_mean = mean(substance_prop, na.rm = TRUE),
    substance_prop_wp = substance_prop - substance_prop_mean,

    ust_24_mean = mean(ust_24, na.rm = TRUE),
    ust_24_wp = ust_24 - ust_24_mean,

    ct_24_mean = mean(ct_24, na.rm = TRUE),
    ct_24_wp = ct_24 - ct_24_mean,

    sst_sport_24_mean = mean(sst_sport_24, na.rm = TRUE),
    sst_sport_24_wp = sst_sport_24 - sst_sport_24_mean,

    religion_mean = mean(religion, na.rm = TRUE),
    religion_wp = religion - religion_mean,

    marriage_mean = mean(marriage, na.rm = TRUE),
    marriage_wp = marriage - marriage_mean,

    relationship_mean = mean(relationship, na.rm = TRUE),
    relationship_wp = relationship - relationship_mean,

    children_mean = mean(children, na.rm = TRUE),
    children_wp = children - children_mean
  ) %>%
  ungroup()

#Descriptive stats
addhealth_long2 %>%
  summarise(
    ipv_frequency_mean = mean(ipv_frequency, na.rm = TRUE),
    ipv_frequency_med = median(ipv_frequency, na.rm = TRUE),
    ipv_frequency_sd = sd(ipv_frequency, na.rm = TRUE),
    ipv_frequency_within_sd = sd(ipv_frequency_wp, na.rm = TRUE)
  )

addhealth_long2 %>%
  distinct(AID, ipv_frequency_mean) %>%
  summarise(
    between_sd = sd(ipv_frequency_mean, na.rm = TRUE)
  )

addhealth_long2 %>%
  summarise(
    deprivation_mean = mean(deprivation_rank_interp, na.rm = TRUE),
    deprivation_med = median(deprivation_rank_interp, na.rm = TRUE),
    deprivation_sd = sd(deprivation_rank_interp, na.rm = TRUE),
    deprivation_within_sd = sd(deprivation_rank_interp_wp, na.rm = TRUE)
  )

addhealth_long2 %>%
  distinct(AID, deprivation_rank_interp_mean) %>%
  summarise(
    between_sd = sd(deprivation_rank_interp_mean, na.rm = TRUE)
  )

addhealth_long2 %>%
  summarise(
    ct_24_mean = mean(ct_24, na.rm = TRUE),
    ct_24_med = median(ct_24, na.rm = TRUE),
    ct_24_sd = sd(ct_24, na.rm = TRUE),
    ct_24_within_sd = sd(ct_24_wp, na.rm = TRUE)
  )

addhealth_long2 %>%
  distinct(AID, ct_24_mean) %>%
  summarise(
    between_sd = sd(ct_24_mean, na.rm = TRUE)
  )

addhealth_long2 %>%
  summarise(
    ust_24_mean = mean(ust_24, na.rm = TRUE),
    ust_24_med = median(ust_24, na.rm = TRUE),
    ust_24_sd = sd(ust_24, na.rm = TRUE),
    ust_24_within_sd = sd(ust_24_wp, na.rm = TRUE)
  )

addhealth_long2 %>%
  distinct(AID, ust_24_mean) %>%
  summarise(
    between_sd = sd(ust_24_mean, na.rm = TRUE)
  )

addhealth_long2 %>%
  summarise(
    sst_sport_24_mean = mean(sst_sport_24, na.rm = TRUE),
    sst_sport_24_med = median(sst_sport_24, na.rm = TRUE),
    sst_sport_24_sd = sd(sst_sport_24, na.rm = TRUE),
    sst_sport_24_within_sd = sd(sst_sport_24_wp, na.rm = TRUE)
  )

addhealth_long2 %>%
  distinct(AID, sst_sport_24_mean) %>%
  summarise(
    between_sd = sd(sst_sport_24_mean, na.rm = TRUE)
  )

addhealth_long2 %>%
  summarise(
    substance_prop_mean = mean(substance_prop, na.rm = TRUE),
    substance_prop_med = median(substance_prop, na.rm = TRUE),
    substance_prop_sd = sd(substance_prop, na.rm = TRUE),
    substance_prop_within_sd = sd(substance_prop_wp, na.rm = TRUE)
  )

addhealth_long2 %>%
  distinct(AID, substance_prop_mean) %>%
  summarise(
    between_sd = sd(substance_prop_mean, na.rm = TRUE)
  )

addhealth_long2 %>%
  summarise(
    religion_mean = mean(religion, na.rm = TRUE),
    religion_med = median(religion, na.rm = TRUE),
    religion_sd = sd(religion, na.rm = TRUE),
    religion_within_sd = sd(religion_wp, na.rm = TRUE)
  )

addhealth_long2 %>%
  distinct(AID, religion_mean) %>%
  summarise(
    between_sd = sd(religion_mean, na.rm = TRUE)
  )

table(addhealth_long2$relationship)

addhealth_long2 %>%
  summarise(
    relationship_mean = mean(relationship, na.rm = TRUE),
    relationship_med = median(relationship, na.rm = TRUE),
    relationship_sd = sd(relationship, na.rm = TRUE),
    relationship_within_sd = sd(relationship_wp, na.rm = TRUE)
  )

addhealth_long2 %>%
  distinct(AID, relationship_mean) %>%
  summarise(
    between_sd = sd(relationship_mean, na.rm = TRUE)
  )

addhealth_long2 %>%
  summarise(
    marriage_mean = mean(marriage, na.rm = TRUE),
    marriage_med = median(marriage, na.rm = TRUE),
    marriage_sd = sd(marriage, na.rm = TRUE),
    marriage_within_sd = sd(marriage_wp, na.rm = TRUE)
  )

addhealth_long2 %>%
  distinct(AID, marriage_mean) %>%
  summarise(
    between_sd = sd(marriage_mean, na.rm = TRUE)
  )

addhealth_long2 %>%
  summarise(
    children_mean = mean(children, na.rm = TRUE),
    children_med = median(children, na.rm = TRUE),
    children_sd = sd(children, na.rm = TRUE),
    children_within_sd = sd(children_wp, na.rm = TRUE)
  )

addhealth_long2 %>%
  distinct(AID, children_mean) %>%
  summarise(
    between_sd = sd(children_mean, na.rm = TRUE)
  )

table(addhealth_long2$social_learning_max_ti)

addhealth_long2 %>%
  summarise(
    social_learning_max_ti_mean = mean(social_learning_max_ti, na.rm = TRUE),
    social_learning_max_ti_med = median(social_learning_max_ti, na.rm = TRUE),
    social_learning_max_ti_sd = sd(social_learning_max_ti, na.rm = TRUE)
  )

addhealth_long2 %>%
  summarise(
    age_mean = mean(age, na.rm = TRUE),
    age_med = median(age, na.rm = TRUE),
    age_sd = sd(age, na.rm = TRUE)
  )

table(addhealth_long2$education_harmonized)

addhealth_long2 %>%
  summarise(
    education_harmonized_mean = mean(education_harmonized, na.rm = TRUE),
    education_harmonized_med = median(education_harmonized, na.rm = TRUE),
    education_harmonized_sd = sd(education_harmonized, na.rm = TRUE)
  )

table(addhealth_long2$imprisonment_harmonized)
table(addhealth_long2$mother_imprisonment_harmonized)

addhealth_long2 %>%
  summarise(
    imprisonment_harmonized_mean = mean(imprisonment_harmonized, na.rm = TRUE),
    imprisonment_harmonized_med = median(imprisonment_harmonized, na.rm = TRUE),
    imprisonment_harmonized_sd = sd(imprisonment_harmonized, na.rm = TRUE)
  )

addhealth_long2 %>%
  summarise(
    mother_imprisonment_harmonized_mean = mean(mother_imprisonment_harmonized, na.rm = TRUE),
    mother_imprisonment_harmonized_med = median(mother_imprisonment_harmonized, na.rm = TRUE),
    mother_imprisonment_harmonized_sd = sd(mother_imprisonment_harmonized, na.rm = TRUE)
  )

addhealth_long2 %>%
  summarise(
    father_imprisonment_harmonized_mean = mean(father_imprisonment_harmonized, na.rm = TRUE),
    father_imprisonment_harmonized_med = median(father_imprisonment_harmonized, na.rm = TRUE),
    father_imprisonment_harmonized_sd = sd(father_imprisonment_harmonized, na.rm = TRUE)
  )

addhealth_long2 %>%
  distinct(AID, race_imputed) %>%
  count(race_imputed) %>%
  mutate(percent = 100 * n / sum(n))

addhealth_long2 %>%
  distinct(AID, sex_imputed) %>%
  count(sex_imputed) %>%
  mutate(percent = 100 * n / sum(n))

#Age-IPV curve (incidence)
plot_ipv_age <- ggplot(
  addhealth_long2 %>%
    filter(!is.na(age_imputed),
           !is.na(ipv_frequency)),
  aes(x = age_imputed, y = ipv_frequency)
) +
  geom_smooth(
    method = "loess",
    se = FALSE,
    linewidth = 1
  ) +
  scale_x_continuous(
    limits = c(13, 49)
  ) +
  labs(
    x = "Age",
    y = "Mean IPV frequency",
    title = "Age curves for IPV"
  ) +
  theme_minimal()

#plot_ipv_age

addhealth_long2 %>%
  group_by(age_imputed) %>%
  summarise(
    num = n(),
    num_nonmissing = sum(!is.na(ipv_frequency)),
    mean = mean(ipv_frequency, na.rm = TRUE),
    sd = sd(ipv_frequency, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print(n = 38)

#Age-substance use curve (proportion)
plot_substance_age <- ggplot(
  addhealth_long2 %>%
    filter(!is.na(age_imputed),
           !is.na(substance_prop)),
  aes(x = age_imputed, y = substance_prop)
) +
  geom_smooth(
    method = "loess",
    se = FALSE,
    linewidth = 1
  ) +
  scale_x_continuous(
    limits = c(13, 49)
  ) +
  labs(
    x = "Age",
    y = "Breadth of substance use",
    title = "Age curves for substance use"
  ) +
  theme_minimal()

#plot_substance_age

addhealth_long2 %>%
  group_by(wave) %>%
  summarise(mean_substance = mean(substance_bin, na.rm = TRUE),
            sd_substance = sd(substance_bin, na.rm = TRUE)
  )

addhealth_long2 %>%
  group_by(age_imputed) %>%
  summarise(num_nonmissing = sum(!is.na(substance_bin)),
            mean_substance = mean(substance_bin, na.rm = TRUE),
            sd_substance = sd(substance_bin, na.rm = TRUE)
  ) %>%
  print(n = 38)

#Time use age curves
plot_timeuse_age <- addhealth_long2 %>%
  select(age_imputed, ust_24, sst_sport_24, ct_24) %>%
  pivot_longer(
    cols = c(ust_24, sst_sport_24, ct_24),
    names_to = "activity",
    values_to = "hours"
  ) %>%
  mutate(
    activity = recode(
      activity,
      "ust_24" = "Unstructured spare time",
      "sst_sport_24" = "Structured spare time\nand sports",
      "ct_24" = "Committed time"
    )
  ) %>%
  filter(
    !is.na(age_imputed),
    !is.na(hours)
  ) %>%
  ggplot(aes(x = age_imputed, y = hours, colour = activity)) +
  geom_smooth(
    method = "loess",
    se = FALSE,
    linewidth = 1
  ) +
  scale_x_continuous(
    limits = c(13, 49)
  ) +
  labs(
    x = "Age",
    y = "Average hours per day",
    colour = "Activity",
    title = "Age curves for daily activities"
  ) +
  theme_minimal()

addhealth_long2 %>%
  group_by(age_imputed) %>%
  summarise(num_nonmissing = sum(!is.na(ust_24)),
            mean_ust = mean(ust_24, na.rm = TRUE),
            sd_ust = sd(ust_24, na.rm = TRUE)
  ) %>%
  print(n = Inf)

addhealth_long2 %>%
  group_by(age_imputed) %>%
  summarise(num_nonmissing = sum(!is.na(ct_24)),
            mean_ct = mean(ct_24, na.rm = TRUE),
            sd_ct = sd(ct_24, na.rm = TRUE)
  ) %>%
  print(n = Inf)

addhealth_long2 %>%
  group_by(age_imputed) %>%
  summarise(num_nonmissing = sum(!is.na(sst_sport_24)),
            mean_sst_sport = mean(sst_sport_24, na.rm = TRUE),
            sd_sst_sport = sd(sst_sport_24, na.rm = TRUE)
  ) %>%
  print(n = Inf)

#plot_timeuse_age

#
addhealth_long2 %>%
  select(wave, ust_24, sst_sport_24, ct_24) %>%
  pivot_longer(
    cols = c(ust_24, sst_sport_24, ct_24),
    names_to = "activity",
    values_to = "hours"
  ) %>%
  mutate(
    activity = recode(
      activity,
      "ust_24" = "Unstructured spare time",
      "sst_sport_24" = "Structured spare time and sports",
      "ct_24" = "Committed time"
    )
  ) %>%
  filter(!is.na(wave), !is.na(hours)) %>%
  group_by(wave, activity) %>%
  summarise(
    mean_hours = mean(hours, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  ggplot(aes(x = wave, y = mean_hours, colour = activity)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  labs(
    x = "Wave",
    y = "Average hours per day",
    colour = "Activity",
    title = "Time-use trends by wave"
  ) +
  theme_minimal()

# IPV alluvial plot
plot_alluvial_ipv <- addhealth_long2 %>%
  filter(wave %in% 3:6) %>%
  mutate(
    ipv_status = case_when(
      ipv_bin == 1 ~ "IPV",
      ipv_bin == 0 ~ "No\nIPV",
      TRUE ~ NA_character_
    )
  ) %>%
  select(AID, wave, ipv_status) %>%
  pivot_wider(
    names_from = wave,
    values_from = ipv_status,
    names_prefix = "W"
  ) %>%
  drop_na(W3, W4, W5, W6) %>%
  count(W3, W4, W5, W6) %>%
  ggplot(aes(
    axis1 = W3,
    axis2 = W4,
    axis3 = W5,
    axis4 = W6,
    y = n
  )) +
  geom_alluvium(aes(fill = W3), alpha = 0.7) +
  geom_stratum(width = 0.2) +
  geom_text(
    stat = "stratum",
    aes(label = after_stat(stratum)),
    size = 3
  ) +
  scale_x_discrete(
    limits = c("W3", "W4", "W5", "W6")
  ) +
  labs(
    x = "Wave",
    y = "Number of respondents",
    fill = "IPV status",
    title = "IPV transitions across waves"
  ) +
  theme_minimal()

addhealth_long2 %>%
  filter(wave %in% c(3, 6)) %>%
  select(AID, wave, ipv_bin) %>%
  pivot_wider(
    names_from = wave,
    values_from = ipv_bin,
    names_prefix = "W"
  ) %>%
  filter(W3 == 1, !is.na(W6)) %>%
  summarise(
    n_ipv_w3 = n(),
    n_ipv_w3_w6 = sum(W6 == 1),
    percent = 100 * mean(W6 == 1)
  )

(plot_ipv_age + plot_alluvial_ipv + plot_substance_age + plot_timeuse_age) +
  plot_layout(ncol = 2)

ggsave(
  filename = here("plots", "combined_ipv_figure.png"),
  width = 11,
  height = 8,
  dpi = 300
)

# Create deprivation quintiles
addhealth_long2_plot <- addhealth_long2 %>%
  mutate(
    deprivation_quintile = ntile(deprivation_rank_interp, 5),
    deprivation_quintile = factor(
      deprivation_quintile,
      levels = 1:5,
      labels = paste0("Quintile ", 1:5)
    )
  )

# Titles displayed above the five plots in each row
quintile_titles <- c(
  "Least disadvantaged",
  "",
  "",
  "",
  "Most disadvantaged"
)

quintile_titles_blank <- rep("", 5)

# Common x-axis settings
age_limits <- c(13, 49)
age_breaks <- c(15, 25, 35, 45)

# Function to add a small margin to y-axis limits
add_axis_margin <- function(x, proportion = 0.05) {
  margin <- diff(x) * proportion
  c(x[1] - margin, x[2] + margin)
}

# Calculate age-by-quintile means for y-axis limits

ipv_age_means <- addhealth_long2_plot %>%
  filter(
    !is.na(age_imputed),
    !is.na(ipv_frequency),
    !is.na(deprivation_quintile)
  ) %>%
  group_by(
    deprivation_quintile,
    age_imputed
  ) %>%
  summarise(
    mean_ipv = mean(
      ipv_frequency,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

substance_age_means <- addhealth_long2_plot %>%
  filter(
    !is.na(age_imputed),
    !is.na(substance_prop),
    !is.na(deprivation_quintile)
  ) %>%
  group_by(
    deprivation_quintile,
    age_imputed
  ) %>%
  summarise(
    mean_substance = mean(
      substance_prop,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

timeuse_age_means <- addhealth_long2_plot %>%
  select(
    deprivation_quintile,
    age_imputed,
    ust_24,
    sst_sport_24,
    ct_24
  ) %>%
  pivot_longer(
    cols = c(
      ust_24,
      sst_sport_24,
      ct_24
    ),
    names_to = "activity",
    values_to = "hours"
  ) %>%
  filter(
    !is.na(age_imputed),
    !is.na(hours),
    !is.na(deprivation_quintile)
  ) %>%
  group_by(
    deprivation_quintile,
    age_imputed,
    activity
  ) %>%
  summarise(
    mean_hours = mean(
      hours,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

# Set common y-axis limits within each row based on age-specific means

ipv_y_limits <- range(
  ipv_age_means$mean_ipv,
  na.rm = TRUE
) %>%
  add_axis_margin()

substance_y_limits <- range(
  substance_age_means$mean_substance,
  na.rm = TRUE
) %>%
  add_axis_margin()

timeuse_y_limits <- range(
  timeuse_age_means$mean_hours,
  na.rm = TRUE
) %>%
  add_axis_margin()

# Prevent lower y-axis limits from falling below zero
ipv_y_limits[1] <- max(
  0,
  ipv_y_limits[1]
)

substance_y_limits[1] <- max(
  0,
  substance_y_limits[1]
)

timeuse_y_limits[1] <- max(
  0,
  timeuse_y_limits[1]
)

# Common theme
theme_age_quintile <- theme_minimal() +
  theme(
    plot.title = element_text(
      size = 10,
      face = "bold",
      hjust = 0.5
    ),
    axis.title = element_text(
      size = 9
    ),
    axis.text = element_text(
      size = 8
    )
  )

# 1. IPV frequency by age and deprivation quintile

make_ipv_plot <- function(
    quintile,
    plot_title
) {

  ggplot(
    addhealth_long2_plot %>%
      filter(
        deprivation_quintile == quintile,
        !is.na(age_imputed),
        !is.na(ipv_frequency)
      ),
    aes(
      x = age_imputed,
      y = ipv_frequency
    )
  ) +
    geom_smooth(
      method = "loess",
      se = FALSE,
      linewidth = 1
    ) +
    scale_x_continuous(
      breaks = age_breaks
    ) +
    scale_y_continuous() +
    coord_cartesian(
      xlim = age_limits,
      ylim = ipv_y_limits
    ) +
    labs(
      x = element_blank(),
      y = if (
        quintile ==
        levels(
          addhealth_long2_plot$
          deprivation_quintile
        )[1]
      ) {
        "Mean IPV frequency"
      } else {
        NULL
      },
      title = plot_title
    ) +
    theme_age_quintile
}

ipv_plots <- Map(
  make_ipv_plot,
  levels(
    addhealth_long2_plot$
      deprivation_quintile
  ),
  quintile_titles
)

ipv_row <- wrap_plots(
  ipv_plots,
  nrow = 1
) +
  plot_annotation(
    title = paste0(
      "Age curves for IPV by ",
      "deprivation quintile"
    )
  )

# 2. Substance use by age and deprivation quintile

make_substance_plot <- function(
    quintile,
    plot_title
) {

  ggplot(
    addhealth_long2_plot %>%
      filter(
        deprivation_quintile == quintile,
        !is.na(age_imputed),
        !is.na(substance_prop)
      ),
    aes(
      x = age_imputed,
      y = substance_prop
    )
  ) +
    geom_smooth(
      method = "loess",
      se = FALSE,
      linewidth = 1
    ) +
    scale_x_continuous(
      breaks = age_breaks
    ) +
    scale_y_continuous() +
    coord_cartesian(
      xlim = age_limits,
      ylim = substance_y_limits
    ) +
    labs(
      x = element_blank(),
      y = if (
        quintile ==
        levels(
          addhealth_long2_plot$
          deprivation_quintile
        )[1]
      ) {
        "Breadth of substance use"
      } else {
        NULL
      },
      title = plot_title
    ) +
    theme_age_quintile
}

substance_plots <- Map(
  make_substance_plot,
  levels(
    addhealth_long2_plot$
      deprivation_quintile
  ),
  quintile_titles_blank
)

substance_row <- wrap_plots(
  substance_plots,
  nrow = 1
) +
  plot_annotation(
    title = paste0(
      "Age curves for substance use by ",
      "deprivation quintile"
    )
  )

# 3. Time use by age and deprivation quintile

timeuse_long <- addhealth_long2_plot %>%
  select(
    deprivation_quintile,
    age_imputed,
    ust_24,
    sst_sport_24,
    ct_24
  ) %>%
  pivot_longer(
    cols = c(
      ust_24,
      sst_sport_24,
      ct_24
    ),
    names_to = "activity",
    values_to = "hours"
  ) %>%
  mutate(
    activity = recode(
      activity,
      ust_24 =
        "Unstructured spare time",
      sst_sport_24 =
        "Structured spare time and sports",
      ct_24 =
        "Committed time"
    ),
    activity = factor(
      activity,
      levels = c(
        "Unstructured spare time",
        "Structured spare time and sports",
        "Committed time"
      )
    )
  )

make_timeuse_plot <- function(
    quintile,
    plot_title
) {

  ggplot(
    timeuse_long %>%
      filter(
        deprivation_quintile == quintile,
        !is.na(age_imputed),
        !is.na(hours)
      ),
    aes(
      x = age_imputed,
      y = hours,
      colour = activity
    )
  ) +
    geom_smooth(
      method = "loess",
      se = FALSE,
      linewidth = 1
    ) +
    scale_x_continuous(
      breaks = age_breaks
    ) +
    scale_y_continuous() +
    coord_cartesian(
      xlim = age_limits,
      ylim = timeuse_y_limits
    ) +
    labs(
      x = element_blank(),
      y = if (
        quintile ==
        levels(
          addhealth_long2_plot$
          deprivation_quintile
        )[1]
      ) {
        "Average hours per day"
      } else {
        NULL
      },
      colour = "Activity",
      title = plot_title
    ) +
    theme_age_quintile +
    theme(
      legend.position = "bottom"
    )
}

timeuse_plots <- Map(
  make_timeuse_plot,
  levels(
    addhealth_long2_plot$
      deprivation_quintile
  ),
  quintile_titles_blank
)

# Collect the identical time-use legends
timeuse_row <- wrap_plots(
  timeuse_plots,
  nrow = 1
) +
  plot_layout(
    guides = "collect"
  ) +
  plot_annotation(
    title = paste0(
      "Age curves for daily activities by ",
      "deprivation quintile"
    )
  ) &
  theme(
    legend.position = "bottom",
    legend.box = "horizontal"
  )

# Combine the three rows

combined_deprivation_figure <-
  ipv_row /
  substance_row /
  timeuse_row +
  plot_layout(
    heights = c(
      1,
      1,
      1.2
    )
  ) &
  theme(
    plot.title = element_text(
      face = "bold"
    )
  )

combined_deprivation_figure

# Save figure

ggsave(
  filename = here(
    "plots",
    "age_curves_by_deprivation_quintile.png"
  ),
  plot = combined_deprivation_figure,
  width = 10,
  height = 6,
  dpi = 300
)


