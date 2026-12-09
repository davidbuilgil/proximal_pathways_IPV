library(purrr)
library(dplyr)
library(ggplot2)
library(glmmTMB)
library(modelsummary)
library(forcats)
library(tibble)
library(tidyr)

#objects to remove
objects_remove <- c(
  paste0("w", 1:6, "_main"),
  paste0("w", 1:6, "_selected"),
  paste0("w", 1:6, "_data"),
  paste0("w", 1:6, "_coded"),
  "w3_partner",
  "w3_partnerdetail",
  "w3_birth",
  "w4_partner",
  "w4_birth",
  "w3_IPV",
  "w3_IPV_resp",
  "addhealth_long",
  "education_lookup",
  "sex_lookup",
  "social_learning_lookup",
  "ipv_age_means",
  "timeuse_age_means",
  "w6_main_2",
  "w6_selected_2",
  "plot_timeuse_age",
  "w3_children",
  "w4_children",
  "w3_marriage",
  "w4_marriage",
  "w3_relationship",
  "w4_relationship",
  "addhealth_long2_plot",
  "theme_age_quintile",
  "substance_age_means"
)
rm(list = intersect(objects_remove, ls()))
gc()

#centre age
addhealth_long2 <- addhealth_long2 %>%
  mutate(age_c = age_imputed - mean(age_imputed, na.rm = TRUE))

#reference category White
addhealth_long2 <- addhealth_long2 %>%
  mutate(
    race_imputed = fct_relevel(race_imputed, "White")
  )

# Mundlak decomposition
addhealth_long2 <- addhealth_long2 %>%
  group_by(AID) %>%
  mutate(
    deprivation_rank_interp_mean = mean(deprivation_rank_interp, na.rm = TRUE),
    deprivation_rank_interp_wp = deprivation_rank_interp - deprivation_rank_interp_mean,

    substance_prop_mean = mean(substance_prop, na.rm = TRUE),
    substance_prop_wp = substance_prop - substance_prop_mean,

    ust_24_mean = mean(ust_24, na.rm = TRUE),
    ust_24_wp = ust_24 - ust_24_mean,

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

#wave as factor
addhealth_long2 <- addhealth_long2 %>%
  mutate(
    wave = factor(
      wave,
      levels = c(3, 4, 5, 6),
      labels = c("III", "IV", "V", "VI")
    )
  )

model1 <- glmmTMB(
  ipv_frequency ~ age_c + I(age_c^2) +
    deprivation_rank_interp_mean +
    deprivation_rank_interp_wp +
    social_learning_max_ti +
    race_imputed +
    education_harmonized +
    imprisonment_harmonized +
    mother_imprisonment_harmonized +
    father_imprisonment_harmonized +
    religion_mean +
    religion_wp +
    marriage_mean +
    marriage_wp +
    relationship_mean +
    relationship_wp +
    children_mean +
    children_wp +
    sex_imputed +
    wave +
    (1 | AID),
  family = nbinom2,
  data = addhealth_long2
)

summary(model1)

coef_labels <- c(
  "age_c" = "Age (centered)",
  "I(age_c^2)" = "Age²",
  "deprivation_rank_interp_mean" = "Household deprivation (between)",
  "deprivation_rank_interp_wp" = "Household deprivation (within)",
  "social_learning_max_ti" = "Social learning",
  "race_imputedAmerican Indian or Native American" = "American Indian/Native American",
  "race_imputedAsian or Pacific Islander" = "Asian/Pacific Islander",
  "race_imputedBlack" = "Black",
  "race_imputedMixed" = "Mixed race",
  "race_imputedOthers" = "Other race",
  "race_imputedMissing_race" = "Missing race",
  "education_harmonized" = "Education",
  "imprisonment_harmonized" = "Imprisonment",
  "mother_imprisonment_harmonized" = "Mother imprisoned",
  "father_imprisonment_harmonized" = "Father imprisoned",
  "religion_mean" = "Religion (between)",
  "religion_wp" = "Religion (within)",
  "marriage_mean" = "Marriage (between)",
  "marriage_wp" = "Marriage (within)",
  "relationship_mean" = "Relationship (between)",
  "relationship_wp" = "Relationship (within)",
  "children_mean" = "Having children (between)",
  "children_wp" = "Having children (within)",
  "sex_imputed" = "Male",
  "waveIV" = "Wave IV",
  "waveV" = "Wave V",
  "waveVI" = "Wave VI"
)

modelsummary(
  list("IPV frequency" = model1),
  exponentiate = TRUE,
  coef_map = coef_labels,
  statistic = "conf.int",
  stars = c("†" = .10, "*" = .05, "**" = .01, "***" = .001),
  add_rows = tibble::tribble(
    ~term, ~`IPV frequency`,
    "Respondents", "13,442",
    "Person-wave observations", "38,713",
    "Waves", "III–VI",
    "Random intercept", "Yes"
  ),
  output = here("plots", "model1.xlsx")
)

model2 <- glmmTMB(
  ipv_frequency ~ age_c + I(age_c^2) +
    deprivation_rank_interp_mean +
    deprivation_rank_interp_wp +
    substance_prop_mean +
    substance_prop_wp +
    ust_24_mean +
    ust_24_wp +
    sst_sport_24_mean +
    sst_sport_24_wp +
    social_learning_max_ti +
    race_imputed +
    education_harmonized +
    imprisonment_harmonized +
    mother_imprisonment_harmonized +
    father_imprisonment_harmonized +
    religion_mean +
    religion_wp +
    marriage_mean +
    marriage_wp +
    relationship_mean +
    relationship_wp +
    children_mean +
    children_wp +
    sex_imputed +
    wave +
    (1 | AID),
  family = nbinom2,
  data = addhealth_long2
)

summary(model2)

coef_labels <- c(
  "age_c" = "Age (centered)",
  "I(age_c^2)" = "Age²",
  "deprivation_rank_interp_mean" = "Household deprivation (between)",
  "deprivation_rank_interp_wp" = "Household deprivation (within)",
  "substance_prop_mean" = "Substance use breadth (between)",
  "substance_prop_wp" = "Substance use breadth (within)",
  "ust_24_mean" = "Unstructured spare time (between)",
  "ust_24_wp" = "Unstructured spare time (within)",
  "sst_sport_24_mean" = "Structured spare time and sports (between)",
  "sst_sport_24_wp" = "Structured spare time and sports (within)",
  "social_learning_max_ti" = "Social learning",
  "race_imputedAmerican Indian or Native American" = "American Indian/Native American",
  "race_imputedAsian or Pacific Islander" = "Asian/Pacific Islander",
  "race_imputedBlack" = "Black",
  "race_imputedMixed" = "Mixed race",
  "race_imputedOthers" = "Other race",
  "race_imputedMissing_race" = "Missing race",
  "education_harmonized" = "Education",
  "imprisonment_harmonized" = "Imprisonment",
  "mother_imprisonment_harmonized" = "Mother imprisoned",
  "father_imprisonment_harmonized" = "Father imprisoned",
  "religion_mean" = "Religion (between)",
  "religion_wp" = "Religion (within)",
  "marriage_mean" = "Marriage (between)",
  "marriage_wp" = "Marriage (within)",
  "relationship_mean" = "Relationship (between)",
  "relationship_wp" = "Relationship (within)",
  "children_mean" = "Having children (between)",
  "children_wp" = "Having children (within)",
  "sex_imputed" = "Male",
  "waveIV" = "Wave IV",
  "waveV" = "Wave V",
  "waveVI" = "Wave VI"
)

modelsummary(
  list("IPV frequency" = model2),
  exponentiate = TRUE,
  coef_map = coef_labels,
  statistic = "conf.int",
  stars = c("†" = .10, "*" = .05, "**" = .01, "***" = .001),
  add_rows = tibble::tribble(
    ~term, ~`IPV frequency`,
    "Respondents", "13,437",
    "Person-wave observations", "38,656",
    "Waves", "III–VI",
    "Random intercept", "Yes"
  ),
  output = here("plots", "model2.xlsx")
)

#mediation effects

analysis_variables <- c(
  "AID",
  "ipv_frequency",
  "age_c",
  "deprivation_rank_interp_mean",
  "deprivation_rank_interp_wp",
  "ust_24",
  "ust_24_mean",
  "ust_24_wp",
  "sst_sport_24",
  "sst_sport_24_mean",
  "sst_sport_24_wp",
  "substance_prop",
  "substance_prop_mean",
  "substance_prop_wp",
  "social_learning_max_ti",
  "race_imputed",
  "education_harmonized",
  "imprisonment_harmonized",
  "mother_imprisonment_harmonized",
  "father_imprisonment_harmonized",
  "religion_mean",
  "religion_wp",
  "marriage_mean",
  "marriage_wp",
  "relationship_mean",
  "relationship_wp",
  "children_mean",
  "children_wp",
  "sex_imputed",
  "wave"
)

addhealth_med_complete <- addhealth_long2 %>%
  select(all_of(analysis_variables)) %>%
  drop_na()

f_ust <- ust_24 ~
  age_c + I(age_c^2) +
  deprivation_rank_interp_mean +
  deprivation_rank_interp_wp +
  race_imputed +
  social_learning_max_ti +
  education_harmonized +
  imprisonment_harmonized +
  mother_imprisonment_harmonized +
  father_imprisonment_harmonized +
  religion_mean +
  religion_wp +
  marriage_mean +
  marriage_wp +
  relationship_mean +
  relationship_wp +
  children_mean +
  children_wp +
  sex_imputed +
  wave +
  (1 | AID)

f_sst <- sst_sport_24 ~
  age_c + I(age_c^2) +
  deprivation_rank_interp_mean +
  deprivation_rank_interp_wp +
  race_imputed +
  social_learning_max_ti +
  education_harmonized +
  imprisonment_harmonized +
  mother_imprisonment_harmonized +
  father_imprisonment_harmonized +
  religion_mean +
  religion_wp +
  marriage_mean +
  marriage_wp +
  relationship_mean +
  relationship_wp +
  children_mean +
  children_wp +
  sex_imputed +
  wave +
  (1 | AID)

f_substance <- substance_prop ~
  age_c + I(age_c^2) +
  deprivation_rank_interp_mean +
  deprivation_rank_interp_wp +
  race_imputed +
  social_learning_max_ti +
  education_harmonized +
  imprisonment_harmonized +
  mother_imprisonment_harmonized +
  father_imprisonment_harmonized +
  religion_mean +
  religion_wp +
  marriage_mean +
  marriage_wp +
  relationship_mean +
  relationship_wp +
  children_mean +
  children_wp +
  sex_imputed +
  wave +
  (1 | AID)

f_ipv <- ipv_frequency ~
  age_c + I(age_c^2) +
  deprivation_rank_interp_mean +
  deprivation_rank_interp_wp +
  ust_24_mean +
  ust_24_wp +
  sst_sport_24_mean +
  sst_sport_24_wp +
  substance_prop_mean +
  substance_prop_wp +
  social_learning_max_ti +
  race_imputed +
  education_harmonized +
  imprisonment_harmonized +
  mother_imprisonment_harmonized +
  father_imprisonment_harmonized +
  religion_mean +
  religion_wp +
  marriage_mean +
  marriage_wp +
  relationship_mean +
  relationship_wp +
  children_mean +
  children_wp +
  sex_imputed +
  wave +
  (1 | AID)

m_ust <- glmmTMB(
  f_ust,
  family = gaussian,
  data = addhealth_med_complete
)

m_sst <- glmmTMB(
  f_sst,
  family = gaussian,
  data = addhealth_med_complete
)

m_substance <- glmmTMB(
  f_substance,
  family = gaussian,
  data = addhealth_med_complete
)

m_ipv <- glmmTMB(
  f_ipv,
  family = nbinom2,
  data = addhealth_med_complete
)

summary(m_ust)
summary(m_sst)
summary(m_substance)
summary(m_ipv)

m_ust$sdr$pdHess
m_sst$sdr$pdHess
m_substance$sdr$pdHess
m_ipv$sdr$pdHess

get_coef <- function(model, term) {
  unname(fixef(model)$cond[term])
}

path_estimates <- tibble(
  mediator = c(
    "Unstructured spare time",
    "Structured spare time and sports",
    "Substance use"
  ),

  a_between = c(
    get_coef(m_ust, "deprivation_rank_interp_mean"),
    get_coef(m_sst, "deprivation_rank_interp_mean"),
    get_coef(m_substance, "deprivation_rank_interp_mean")
  ),

  b_between = c(
    get_coef(m_ipv, "ust_24_mean"),
    get_coef(m_ipv, "sst_sport_24_mean"),
    get_coef(m_ipv, "substance_prop_mean")
  ),

  a_within = c(
    get_coef(m_ust, "deprivation_rank_interp_wp"),
    get_coef(m_sst, "deprivation_rank_interp_wp"),
    get_coef(m_substance, "deprivation_rank_interp_wp")
  ),

  b_within = c(
    get_coef(m_ipv, "ust_24_wp"),
    get_coef(m_ipv, "sst_sport_24_wp"),
    get_coef(m_ipv, "substance_prop_wp")
  )
)

path_estimates

indirect_estimates <- path_estimates %>%
  mutate(
    indirect_between = a_between * b_between,
    indirect_within = a_within * b_within,

    interpretation = c(
      "Product indirect effect",
      "Product indirect effect",
      "Product indirect effect"
    ),

    ratio_between = exp(indirect_between),

    ratio_within = exp(indirect_within),

    percent_between = 100 * (ratio_between - 1),

    percent_within = 100 * (ratio_within - 1)

  )

indirect_estimates

# bootstrapping to calculate 95% CI

# Names of all indirect effects returned by each bootstrap sample
indirect_effect_names <- c(
  "ust_between",
  "ust_within",
  "sst_between",
  "sst_within",
  "substance_between",
  "substance_within"
)

# Resample respondents

cluster_boot_sample <- function(
    data,
    cluster = "AID"
) {

  cluster_ids <- unique(data[[cluster]])

  sampled_ids <- sample(
    cluster_ids,
    size = length(cluster_ids),
    replace = TRUE
  )

  map2_dfr(
    sampled_ids,
    seq_along(sampled_ids),
    function(original_id, bootstrap_id) {

      data %>%
        filter(
          .data[[cluster]] == original_id
        ) %>%
        mutate(
          AID_original = .data[[cluster]],
          AID = bootstrap_id
        )
    }
  )
}

# Extract indirect effects from one dataset

extract_indirect_effects <- function(data) {

  mod_ust <- glmmTMB(
    f_ust,
    family = gaussian,
    data = data
  )

  mod_sst <- glmmTMB(
    f_sst,
    family = gaussian,
    data = data
  )

  mod_substance <- glmmTMB(
    f_substance,
    family = gaussian,
    data = data
  )

  mod_ipv <- glmmTMB(
    f_ipv,
    family = nbinom2,
    data = data
  )

  # Reject bootstrap samples with a non-positive-definite Hessian
  models_converged <- all(
    isTRUE(mod_ust$sdr$pdHess),
    isTRUE(mod_sst$sdr$pdHess),
    isTRUE(mod_substance$sdr$pdHess),
    isTRUE(mod_ipv$sdr$pdHess)
  )

  if (!models_converged) {
    stop("At least one bootstrap model did not converge")
  }

  c(
    ust_between =
      get_coef(
        mod_ust,
        "deprivation_rank_interp_mean"
      ) *
      get_coef(
        mod_ipv,
        "ust_24_mean"
      ),

    ust_within =
      get_coef(
        mod_ust,
        "deprivation_rank_interp_wp"
      ) *
      get_coef(
        mod_ipv,
        "ust_24_wp"
      ),

    sst_between =
      get_coef(
        mod_sst,
        "deprivation_rank_interp_mean"
      ) *
      get_coef(
        mod_ipv,
        "sst_sport_24_mean"
      ),

    sst_within =
      get_coef(
        mod_sst,
        "deprivation_rank_interp_wp"
      ) *
      get_coef(
        mod_ipv,
        "sst_sport_24_wp"
      ),

    substance_between =
      get_coef(
        mod_substance,
        "deprivation_rank_interp_mean"
      ) *
      get_coef(
        mod_ipv,
        "substance_prop_mean"
      ),

    substance_within =
      get_coef(
        mod_substance,
        "deprivation_rank_interp_wp"
      ) *
      get_coef(
        mod_ipv,
        "substance_prop_wp"
      )
  )
}

# Original sample estimates

original_indirect_estimates <- extract_indirect_effects(
  addhealth_med_complete
)

original_indirect_estimates

# Run cluster bootstrap

set.seed(2026)

B <- 500 #consider doing 1000

checkpoint_every <- 10
checkpoint_file <- here::here("bootstrap_checkpoint.rds")

if (file.exists(checkpoint_file)) {
  
  checkpoint <- read.RDS(checkpoint_file)
  
  bootstrap_results_list <- checkpoint$results
  next_iteration <- checkpoint$completed + 1
  
  #restore random number generator state
  .Random.seed <- checkpoint$rng_state
  
  cat(
    "Resuming bootstrap from iteration",
    next_iteration, "of", B, "\n"
  )
  
} else {
  
  bootstrap_results_list <- vector("list", B)
  next_iteration <- 1

}

#bootstrap loop

if (next_iteration <= B) {
  
  for (b in seq.int(next_iteration, B)) {
    
    cat("Bootstrap iteration:", b, "of", B, "\n")
    flush.console()
    
    boot_data <- cluster_boot_sample(
      data = addhealth_med_complete,
      cluster = "AID"
    )
    
    estimates <- tryCatch(
      extract_indirect_effects(
        data = boot_data
      ),
      error = function(e) {
        setNames(
          rep(
            NA_real_,
            length(indirect_effect_names)
            ),
          indirect_effect_names
          )
      }
    )
    
    bootstrap_results_list[[b]] <- tibble(
      iteration = b,
      effect = names(estimates),
      estimates = as.numeric(estimates)
    )
    
    #save checkpoint every few iterations and at final iteration
    
    if (b %% checkpoint_every == 0 || b == B) {
      
      checkpoint <- list(
        completed = b,
        results = bootstrap_results_list,
        rng_state = .Random.seed
      )
      
      #write temp file first and then replace previous checkpoint
      
      temp_file <- paste0(
        checkpoint_file, ".tmp"
      )
      
      saveRDS(checkpoint, temp_file)
      
      if (!file.rename(temp_file, checkpoint_file)) {
        if (!file.copy(
          temp_file,
          checkpoint_file,
          overwrite = TRUE
        )) {
          stop("Checkpoint could not be saved")
        }
        unlink(temp_file)
      }
      
      cat("Checkpoint saved at iteration", b, "\n"
          )
      
    }
    
  }
  
}

#combine bootstrap results
bootstrap_results <- dplyr::bind_rows(
  bootstrap_results_list
)

cat("Bootstrap complete:",
    dplyr::n_distinct(bootstrap_results$iteration),
    "iterations available\n"
    )

# Check failures

bootstrap_success <- bootstrap_results %>%
  group_by(effect) %>%
  summarise(
    successful = sum(
      !is.na(estimates)
    ),

    failed = sum(
      is.na(estimates)
    ),

    success_rate = successful / B,

    .groups = "drop"
  )

bootstrap_success

# Calculate 95% CI

bootstrap_ci <- bootstrap_results %>%
  filter(
    !is.na(estimates)
  ) %>%
  group_by(effect) %>%
  summarise(
    bootstrap_n = n(),

    bootstrap_mean = mean(
      estimates
    ),

    bootstrap_se = sd(
      estimates
    ),

    lower_95 = quantile(
      estimates,
      probs = 0.025,
      names = FALSE
    ),

    upper_95 = quantile(
      estimates,
      probs = 0.975,
      names = FALSE
    ),

    #empirical bootstrap p-value with a small finite-sample correction
    p_bootstrap = min(
      1,
      2 * min(
        (sum(estimates <= 0) + 1) /
          (n() + 1),

        (sum(estimates >= 0) + 1) /
          (n() + 1)
      )
    ),

    .groups = "drop"
  )

bootstrap_ci

# Combine with estimates

mediation_results <- tibble(
  effect = names(
    original_indirect_estimates
  ),

  indirect_effect = as.numeric(
    original_indirect_estimates
  )
) %>%
  left_join(
    bootstrap_ci,
    by = "effect"
  ) %>%
  mutate(
    mediator = case_when(
      grepl(
        "^ust_",
        effect
      ) ~ "Unstructured spare time",

      grepl(
        "^sst_",
        effect
      ) ~ "Structured spare time and sports",

      grepl(
        "^substance_",
        effect
      ) ~ "Substance use breadth"
    ),

    level = case_when(
      grepl(
        "_between$",
        effect
      ) ~ "Between-person",

      grepl(
        "_within$",
        effect
      ) ~ "Within-person"
    ),

    #transform indirect effect from the log expected-count scale to IRRs
    ratio = exp(
      indirect_effect
    ),

    ratio_lower_95 = exp(
      lower_95
    ),

    ratio_upper_95 = exp(
      upper_95
    ),

    percent_change = 100 * (
      ratio - 1
    ),

    percent_lower_95 = 100 * (
      ratio_lower_95 - 1
    ),

    percent_upper_95 = 100 * (
      ratio_upper_95 - 1
    ),

    evidence = case_when(
      lower_95 > 0 ~
        "Positive indirect pathway",

      upper_95 < 0 ~
        "Negative indirect pathway",

      TRUE ~
        "Confidence interval includes zero"
    )
  ) %>%
  select(
    mediator,
    level,
    indirect_effect,
    bootstrap_se,
    lower_95,
    upper_95,
    ratio,
    ratio_lower_95,
    ratio_upper_95,
    percent_change,
    percent_lower_95,
    percent_upper_95,
    p_bootstrap,
    evidence,
    bootstrap_n
  ) %>%
  arrange(
    factor(
      mediator,
      levels = c(
        "Unstructured spare time",
        "Structured spare time and sports",
        "Substance use breadth"
      )
    ),
    factor(
      level,
      levels = c(
        "Between-person",
        "Within-person"
      )
    )
  )

mediation_results

write.csv(
  mediation_results,
  here("plots", "mediation_results.csv"),
  row.names = FALSE
)

# Prepare for plotting

indirect_plot_data <- mediation_results %>%
  mutate(
    level = factor(
      level,
      levels = c(
        "Between-person",
        "Within-person"
      )
    ),

    mediator = factor(
      mediator,
      levels = c(
        "Unstructured spare time",
        "Structured spare time and sports",
        "Substance use breadth"
      )
    ),

    ratio_label = ratio + 0.003,

    percent_label = sprintf(
      "%+.1f%%",
      percent_change
    )
  )

level_shapes <- c(
  "Between-person" = 16,
  "Within-person" = 17
)

position_indirect <- position_dodge(
  width = 0.50
)

# Plot

indirect_effects_figure <- ggplot(
  indirect_plot_data,
  aes(
    x = ratio,
    y = mediator,
    shape = level,
    group = level
  )
) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed"
  ) +
  geom_errorbarh(
    aes(
      xmin = ratio_lower_95,
      xmax = ratio_upper_95
    ),
    height = 0.12,
    position = position_indirect
  ) +
  geom_point(
    size = 3,
    position = position_indirect
  ) +
  geom_text(
    aes(
      label = percent_label
    ),
    position = position_indirect,
    vjust = -1,
    size = 3.2,
    show.legend = FALSE
  ) +
  scale_shape_manual(
    values = level_shapes,
    name = NULL
  ) +
  scale_y_discrete(
    limits = rev(
      levels(
        indirect_plot_data$mediator
      )
    )
  ) +
  labs(
    x = "Indirect incidence-rate ratio (95% bootstrap CI)",
    y = NULL
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    panel.grid.major.y = element_blank(),
    plot.title = element_text(
      face = "bold"
    )
  )

indirect_effects_figure

ggsave(
  filename = here("plots", "indirect_effects_bootstrap_figure.png"),
  plot = indirect_effects_figure,
  width = 8,
  height = 5,
  units = "in",
  dpi = 600
)

# ----------------------------
# scaled weighted sensitivity check using weight variable GSW13456
# rescale mean=1
# ----------------------------
addhealth_long2_weighted_scaled <- addhealth_long2 %>%
  left_join(
    w6_weight %>%
      select(AID, GSW13456),
    by = "AID"
  )

summary(addhealth_long2_weighted_scaled$GSW13456)

n_distinct(addhealth_long2_weighted_scaled$AID)
n_distinct(addhealth_long2_weighted_scaled$AID[!is.na(addhealth_long2_weighted_scaled$GSW13456)])

addhealth_long2_weighted_scaled <- addhealth_long2_weighted_scaled %>%
  mutate(
    GSW13456_scaled = GSW13456 / mean(GSW13456, na.rm = TRUE)
  )

summary(addhealth_long2_weighted_scaled$GSW13456_scaled)

model1_weighted_scaled <- glmmTMB(
  ipv_frequency ~
    age_c + I(age_c^2) +
    deprivation_rank_interp_mean +
    deprivation_rank_interp_wp +
    social_learning_max_ti +
    race_imputed +
    education_harmonized +
    imprisonment_harmonized +
    mother_imprisonment_harmonized +
    father_imprisonment_harmonized +
    religion_mean +
    religion_wp +
    marriage_mean +
    marriage_wp +
    relationship_mean +
    relationship_wp +
    children_mean +
    children_wp +
    sex_imputed +
    wave +
    (1 | AID),
  family = nbinom2,
  data = addhealth_long2_weighted_scaled,
  weights = GSW13456_scaled
)

summary(model1_weighted_scaled)

modelsummary(
  list("IPV frequency" = model1_weighted_scaled),
  exponentiate = TRUE,
  coef_map = coef_labels,
  statistic = "conf.int",
  stars = c("†" = .10, "*" = .05, "**" = .01, "***" = .001),
  add_rows = tibble::tribble(
    ~term, ~`IPV frequency`,
    "Respondents", "7,544",
    "Person-wave observations", "25,407",
    "Waves", "III–VI",
    "Random intercept", "Yes",
    "Weight", "GSW13456",
    "Weight scaling", "Mean = 1"
  ),
  output = here("plots",  "model1_rescaled_weights.xlsx")
)

model2_weighted_scaled <- glmmTMB(
  ipv_frequency ~
    age_c + I(age_c^2) +
    deprivation_rank_interp_mean +
    deprivation_rank_interp_wp +
    substance_prop_mean +
    substance_prop_wp +
    ust_24_mean +
    ust_24_wp +
    sst_sport_24_mean +
    sst_sport_24_wp +
    social_learning_max_ti +
    race_imputed +
    education_harmonized +
    imprisonment_harmonized +
    mother_imprisonment_harmonized +
    father_imprisonment_harmonized +
    religion_mean +
    religion_wp +
    marriage_mean +
    marriage_wp +
    relationship_mean +
    relationship_wp +
    children_mean +
    children_wp +
    sex_imputed +
    wave +
    (1 | AID),
  family = nbinom2,
  data = addhealth_long2_weighted_scaled,
  weights = GSW13456_scaled
)

summary(model2_weighted_scaled)

modelsummary(
  list("IPV frequency" = model2_weighted_scaled),
  exponentiate = TRUE,
  coef_map = coef_labels,
  statistic = "conf.int",
  stars = c("†" = .10, "*" = .05, "**" = .01, "***" = .001),
  add_rows = tibble::tribble(
    ~term, ~`IPV frequency`,
    "Respondents", "7,543",
    "Person-wave observations", "25,383",
    "Waves", "III–VI",
    "Random intercept", "Yes",
    "Weight", "GSW13456",
    "Weight scaling", "Mean = 1"
  ),
  output = here("plots",  "model2_rescaled_weights.xlsx")
)
