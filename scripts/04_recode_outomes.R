# ----------------------------
# IPV VIOLENCE
# ----------------------------
# w1, w2: no IPV variables
w1_data <- w1_data %>%
  mutate(
    ipv_bin = NA_real_,
    ipv_frequency = NA_real_
  )

w2_data <- w2_data %>%
  mutate(
    ipv_bin = NA_real_,
    ipv_frequency = NA_real_
  )

# w3
# IPV items are recorded at the relationship level
# One respondent can have several relationship rows, identified by AID + RRELNO.
# To make W3 comparable with W4-W6 respondent-level measures,
# first code IPV within each relationship, then collapse to one row per AID

val_labels(w3_IPV$H3RD109)  # threatened/pushed/shoved/thrown something
table(w3_IPV$H3RD109, useNA = "always")

val_labels(w3_IPV$H3RD111)  # slapped/hit/kicked partner
table(w3_IPV$H3RD111, useNA = "always")

val_labels(w3_IPV$H3RD113)  # insisted on/made partner have unwanted sex
table(w3_IPV$H3RD113, useNA = "always")

val_labels(w3_IPV$H3RD116)  # partner injured because of fight with respondent
table(w3_IPV$H3RD116, useNA = "always")

# take category midpoints/lower bounds
recode_ipv_w3 <- function(x) {
  case_when(
    x == 0 ~ 0,
    x == 1 ~ 1,
    x == 2 ~ 2,
    x == 3 ~ 4,
    x == 4 ~ 8,
    x == 5 ~ 15.5,
    x == 6 ~ 21,
    x == 7 ~ 0,
    x %in% c(95, 96, 98, 99) ~ NA_real_,
    is.na(x) ~ NA_real_,
    TRUE ~ NA_real_
  )
}

# take the maximum reported frequency across relationships
max_value <- function(x) {
  if (all(is.na(x))) NA_real_ else base::max(x, na.rm = TRUE)
}

w3_IPV <- w3_IPV %>%
  mutate(

    # Relationship-level IPV frequency scores
    push_rel   = recode_ipv_w3(H3RD109),
    slap_rel   = recode_ipv_w3(H3RD111),
    sex_rel    = recode_ipv_w3(H3RD113),
    injury_rel = recode_ipv_w3(H3RD116)
  )

# collapse relationship-level records to respondent level
# for each IPV, use the maximum value across relationships
# avoid inflating frequency because a respondent has multiple relationships recorded
w3_IPV_resp <- w3_IPV %>%
  group_by(AID) %>%
  summarise(

    push_freq   = max_value(push_rel),
    slap_freq   = max_value(slap_rel),
    sex_freq    = max_value(sex_rel),
    injury_freq = max_value(injury_rel),

    .groups = "drop"
  ) %>%
  mutate(

    # sum the four IPV maximum scores
    ipv_frequency = case_when(
      if_all(c(push_freq, slap_freq, sex_freq, injury_freq), is.na) ~ NA_real_,
      TRUE ~ rowSums(
        across(c(push_freq, slap_freq, sex_freq, injury_freq)),
        na.rm = TRUE
      )
    ),

    # respondent-level IPV binary
    ipv_bin = case_when(
      ipv_frequency > 0 ~ 1,
      ipv_frequency == 0 ~ 0,
      TRUE ~ NA_real_
    )
  )

# merge respondent-level IPV variables back into W3 main data
w3_data <- w3_data %>%
  left_join(
    w3_IPV_resp %>%
      select(AID, ipv_frequency, ipv_bin),
    by = "AID"
  )

table(w3_data$ipv_bin, useNA = "always")
table(w3_data$ipv_frequency, useNA = "always")
summary(w3_data$ipv_frequency)

# w4
# w4 IPV items are respondent-level
val_labels(w4_data$H4RD22)  # Threatened/pushed/shoved/thrown something at partner
table(w4_data$H4RD22, useNA = "always")

val_labels(w4_data$H4RD23)  # Slapped/hit/kicked partner
table(w4_data$H4RD23, useNA = "always")

val_labels(w4_data$H4RD25)  # Insisted on/made partner have unwanted sexual relations
table(w4_data$H4RD25, useNA = "always")

val_labels(w4_data$H4RD24)  # Partner injured because of fight with respondent
table(w4_data$H4RD24, useNA = "always") # If Q.23=0, skip Q.24

recode_ipv_w4 <- function(x) {
  case_when(
    x %in% c(0, 1) ~ 0,
    x == 2 ~ 1,
    x == 3 ~ 2,
    x == 4 ~ 4,
    x == 5 ~ 8,
    x == 6 ~ 15.5,
    x == 7 ~ 21,
    x %in% c(96, 98) ~ NA_real_,
    TRUE ~ NA_real_
  )
}

w4_data <- w4_data %>%
  mutate(
    push_freq = recode_ipv_w4(H4RD22),
    slap_freq = recode_ipv_w4(H4RD23),
    sex_freq  = recode_ipv_w4(H4RD25),

    injury_freq = case_when(
      H4RD24 == 97 ~ 0,
      TRUE ~ recode_ipv_w4(H4RD24)
    ),

    ipv_frequency = case_when(
      if_all(c(push_freq, slap_freq, sex_freq, injury_freq), is.na) ~ NA_real_,
      TRUE ~ rowSums(
        across(c(push_freq, slap_freq, sex_freq, injury_freq)),
        na.rm = TRUE
      )
    ),

    ipv_bin = case_when(
      ipv_frequency > 0 ~ 1,
      ipv_frequency == 0 ~ 0,
      is.na(ipv_frequency) ~ NA_real_
    )
  )

table(w4_data$ipv_bin, useNA = "always")
table(w4_data$ipv_frequency, useNA = "always")
summary(w4_data$ipv_frequency)

# w5
table(w5_data$H5TR25, useNA = "always") # Pushed/shoved/threw something at partner
table(w5_data$H5TR26, useNA = "always") # Slapped/hit/kicked partner
table(w5_data$H5TR28, useNA = "always") # Insisted on/made partner have unwanted sexual relations
table(w5_data$H5TR27, useNA = "always") # Partner injured because of fight with respondent

recode_ipv_w5 <- function(x) {
  case_when(
    x %in% c(1, 2) ~ 0,      # never / happened before but not in last year
    x == 3 ~ 1,              # once
    x == 4 ~ 2,              # twice
    x == 5 ~ 4,              # 3-5 times
    x == 6 ~ 7,    # 6+
    x == 97 | is.na(x) ~ NA_real_,
    TRUE ~ NA_real_
  )
}

w5_data <- w5_data %>%
  mutate(
    push_freq   = recode_ipv_w5(H5TR25),
    slap_freq   = recode_ipv_w5(H5TR26),
    sex_freq    = recode_ipv_w5(H5TR28),
    injury_freq = recode_ipv_w5(H5TR27),

    ipv_frequency = case_when(
      if_all(c(push_freq, slap_freq, sex_freq, injury_freq), is.na) ~ NA_real_,
      TRUE ~ rowSums(across(c(push_freq, slap_freq, sex_freq, injury_freq)), na.rm = TRUE)
    ),

    ipv_bin = case_when(
      ipv_frequency > 0 ~ 1,
      ipv_frequency == 0 ~ 0,
      is.na(ipv_frequency) ~ NA_real_
    )
  )

table(w5_data$ipv_bin, useNA = "always")
table(w5_data$ipv_frequency, useNA = "always")


# w6
table(w6_data$H6TR22, useNA = "always") # Pushed/shoved/threw something at partner
table(w6_data$H6TR23, useNA = "always") # Slapped/hit/kicked partner
table(w6_data$H6TR25, useNA = "always")  # Insisted on/made partner have unwanted sexual relations
table(w6_data$H6TR24, useNA = "always") # Partner injured because of fight with respondent

w6_data <- w6_data %>%
  mutate(

    push_freq = case_when(
      H6TR22 %in% c(1, 2) ~ 0,
      H6TR22 == 3 ~ 1,      # once
      H6TR22 == 4 ~ 2,      # twice
      H6TR22 == 5 ~ 4,      # 3–5
      H6TR22 == 6 ~ 7,      # 6+
      H6TR22 == -9997 ~ NA_real_,
      TRUE ~ NA_real_
    ),

    slap_freq = case_when(
      H6TR23 %in% c(1, 2) ~ 0,
      H6TR23 == 3 ~ 1,      # once
      H6TR23 == 4 ~ 2,      # twice
      H6TR23 == 5 ~ 4,      # 3+
      H6TR23 == -9997 ~ NA_real_,
      TRUE ~ NA_real_
    ),

    injury_freq = case_when(
      H6TR24 %in% c(1, 2) ~ 0,
      H6TR24 == 3 ~ 1,      # once
      H6TR24 == 4 ~ 3,      # 2+ times
      H6TR24 == -9997 ~ NA_real_,
      TRUE ~ NA_real_
    ),

    sex_freq = case_when(
      H6TR25 %in% c(1, 2) ~ 0,
      H6TR25 == 3 ~ 1.5,    # 1–2 times
      H6TR25 == 4 ~ 6.5,    # 3–10 times
      H6TR25 == 5 ~ 12,     # 11+
      H6TR25 == -9997 ~ NA_real_,
      TRUE ~ NA_real_
    ),

    ipv_frequency = case_when(
      if_all(c(push_freq, slap_freq, injury_freq, sex_freq), is.na) ~ NA_real_,
      TRUE ~ rowSums(
        across(c(push_freq, slap_freq, injury_freq, sex_freq)),
        na.rm = TRUE
      )
    ),

    ipv_bin = case_when(
      ipv_frequency > 0 ~ 1,
      ipv_frequency == 0 ~ 0,
      TRUE ~ NA_real_
    )
  )

table(w6_data$ipv_bin, useNA = "always")
table(w6_data$ipv_frequency, useNA = "always")
