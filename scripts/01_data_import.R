#install.packages("haven")
#install.packages("tidyverse")
#install.packages("here")
#install.packages("labelled")
library(haven)
library(tidyverse)
library(here)
library(labelled)
library(foreign)

# ---------------- Import Wave 1 ----------------
#w1_main <- read_sav(
#  here("data", "wave1", "w1inhome_dvn.sav")
#)
w1_main <- read.xport(
  here("data", "wave1", "allwave1.xpt")
)

# Filter selected variables
w1_selected <- w1_main %>%
  select(
    # ID
    AID,

    # Parents and SCH variables
    PA55,S59G,S47,matches("^S44A([1-9]|[1-2][0-9]|3[0-3])$"), # S44A1:S44A33

    # Wave 1 variables
    IYEAR,H1DA7,H1DA4,H1ED1,H1GH53,H1ED2,H1ED9,H1ED7,H1DS7,H1DA11,H1DA10,
    H1DA8,H1DA9,H1RE3,H1RE7,H1DA5,H1GH31B,H1GH31C,H1GH30B,H1DA1,
    H1GH51,H1EE4,H1EE6,H1TO42,H1TO36,H1TO39,H1TO46,
    H1GI1Y,BIO_SEX,matches("^H1GI6[A-E]$"),H1RE1,H1RR1,H1GI15,
    matches("^H1HR2[A-T]$"),H1FP24A1,H1FP24A2,H1TO29,H1TO9,H1TO33,H1TO32,H1TO44
  )

w1_data <- w1_selected %>%
  mutate(wave = 1, .after = AID)


# ---------------- Import Wave 2 ----------------
#w2_main <- read_sav(
#  here("data", "wave2", "w2inhome_dvn.sav")
#)
w2_main <- read.xport(
  here("data", "wave2", "wave2.xpt")
)

w2_selected <- w2_main %>%
  select(
    AID,

    IYEAR2,H2DA7,H2DA4,H2ED1,H2GH46,H2DS5,H2ED2,H2ED5,H2ED3,H2DA11,H2DA10,H2DA8,
    H2DA9,H2RE3,H2RE7,H2DA5,H2GH33B,H2GH33C,H2GH32B,
    H2DA1,H2GH44,H2EE4,H2EE6,H2TO46,H2TO56,H2TO60,H2TO62,H2TO52,H2TO64,
    H2GI1Y,BIO_SEX2,H2RE1,H2RR2A,H2GI5,matches("^H2HR2[A-Q]$"),H2HR1,H2FP28A1,H2FP28A2,H2FP28A3,
    H2TO41,H2TO10,H2TO48
  ) %>%
  rename(AID = AID)

names(w2_selected) <- toupper(names(w2_selected))

w2_data <- w2_selected %>%
  mutate(wave = 2, .after = AID)

# ---------------- Import Wave 3 ----------------
#w3_main <- read_sav(
#  here("data", "wave3", "w3inhome_dvn.sav")
#)
w3_main <- read.xport(
  here("data", "wave3", "wave3.xpt")
)

# include marriage/relationship records
#w3_partner <- read_sav(
#  here("data", "wave3", "w3partner_dvn.sav")
#)
w3_partner <- read.xport(
  here("data", "wave3", "sect17.xpt")
)

#w3_partnerdetail <- read_sav(
#  here("data", "wave3", "w3prtnrDtail_dvn.sav")
#)
w3_partnerdetail <- read.xport(
  here("data", "wave3", "sect19.xpt")
)

#w3_birth  <- read_sav(
#  here("data", "wave3", "w3birth_dvn.sav")
#)
w3_birth  <- read.xport(
here("data", "wave3", "sect24.xpt")
)

# main respondent-level variables
w3_selected <- w3_main %>%
  select(
    AID,

    IYEAR3,H3DA15,H3ED33,H3HR23,H3DA5,H3DA7,H3DA4,H3CC3,
    H3RE24,H3RE25,H3GH9B,H3GH9C,H3GH4B,
    H3GH5,H3DA12,H3DA11,H3DA10,H3DA13,H3DA1,H3RE31,H3DA20,H3DA37,H3GH16,
    H3DA31,H3TO119,H3TO113,H3TO116,H3TO111,H3TO114,H3TO121,H3TO122,H3TO120,
    H3TO118,H3TO117,H3EC2,H3EC3,H3EC7,H3EC6,H3EC8,H3EC9,
    H3OD1Y,BIO_SEX3,matches("^H3OD4[A-D]$"),H3CJ160,H3RE1,H3MR1,
    H3HR6,H3HR5,H3HR2,H3TO104,H3TO103,H3TO108,H3TO109,H3TO110,H3TO112,H3TO115
  ) %>%
  rename(AID = AID)


names(w3_selected) <- toupper(names(w3_selected))

# four IPV-related DV
#w3_IPV <- w3_partnerdetail %>%
#  select( AID,RRELNO,H3RD116,H3RD113,H3RD111,H3RD109)
w3_IPV <- w3_partnerdetail %>%
  select( AID,RRELNO,H3RD116,H3RD113,H3RD111,H3RD109)

w3_data <- w3_selected %>%
  mutate(wave = 3, .after = AID)

# ---------------- Import Wave 4 ----------------
#w4_main <- read_sav(
#  here("data", "wave4", "w4inhome_dvn.sav")
#)
w4_main <- read.xport(
  here("data", "wave4", "wave4.xpt")
)

# include marriage/relationship records
#w4_partner <- read_sav(
#  here("data", "wave4", "w4partner_dvn.sav")
#)
w4_partner <- read.xport(
  here("data", "wave4", "sect16b.xpt")
)

#w4_birth  <- read_sav(
#  here("data", "wave4", "w4birth_dvn.sav")
#)
w4_birth <- read.xport(
  here("data", "wave4", "sect19.xpt")
)

# main respondent-level variables
w4_selected <- w4_main %>%
  select(
    AID,

    IYEAR4,H4DA23,H4DA22,H4DA2,H4DA3,H4DA1,H4DA26,H4RE7,H4RE8,H4DA6,H4DA5,
    H4DA4,H4DA7,H4DA13,H4LM19,H4TO67,H4TO71,H4TO99,H4RD24,H4RD25,
    H4RD23,H4RD22,H4EC1,H4OD1Y,BIO_SEX4,H4WP3,
    H4WP30,H4WP16,H4WP9,H4CJ17,PRISON4,H4RE1,H4TR4,H4HR4,H4HR3,H4HR1,H4TR1
  )

w4_data <- w4_selected %>%
  mutate(wave = 4, .after = AID)

# ---------------- Import Wave 5 ----------------
#w5_main <- read_xpt(here("data", "wave5", "pwave5.xpt"))
w5_main <- read.xport(
  here("data", "wave5", "wave5.xpt")
)

w5_selected <- w5_main %>%
  select(
    AID,

    IYEAR5,H5SS1,H5SS2,H5ID23,H5SS7,H5RE2,H5ID24,H5ID25,H5ID26,H5ID27,H5ID28,H5ID15,H5LM7,H5TO27A,
    H5TO27B,H5TO27C,H5TO27D,H5TO21,H5TR27,H5TR28,H5TR26,H5TR25,
    H5EC1,H5EC2,H5OD1Y,H5OD2A,matches("^H5OD4[A-G]$"),H5WP1,
    H5WP22,H5WP8,H5WP15,H5CJ5,H5RE1,H5OD11,
    H5TR4,H5TR3,H5HR3,H5HR2,matches("^H5PG26[1-6]$")
  )

w5_data <- w5_selected %>%
  mutate(wave = 5, .after = AID)

# ---------------- Import Wave 6 ----------------
#w6_main <- read_sas(here("data", "wave6", "pwave6.sas7bdat"))
w6_main <- read_sas(
  here("data", "wave6", "wave6.sas7bdat")
)
w6_main_2 <- read_sas(
  here("data", "wave6", "w6s2.sas7bdat")
)

w6_weight <- read_sas(here("data", "wave6", "weights6.sas7bdat"))

w6_selected <- w6_main %>%
  select(
    AID,

    IYEAR6,H6CC1,H6CC2,H6SS1,H6RE2,H6DA10,H6DA12,H6SP1,#H6LM4AE,
    H6TO44A,H6TO44B,H6TO44C,H6TO44D,H6TO44E,H6TO29,H6TR24,H6TR25,
    H6TR23,H6TR22,H6EC1,H6EC3,H6OD1Y,H6OD2,matches("^H6OD3[A-H]$"),H6CJ30,H6RE1,H6OD9,
    H6TR3,H6HR1,H6HR2,H6HR3,matches("^H6PG22[A-F]$")
  )
w6_selected_2 <- w6_main_2 %>%
  select(
    AID,
    H6LM4A,H6LM4B,H6LM4C,H6LM4D,H6LM4E
  ) %>%
  mutate(across(
    all_of(c("H6LM4A","H6LM4B","H6LM4C","H6LM4D","H6LM4E")),
                       ~ replace(., . %in% c(-9998, -9997), NA)
                )) %>%
  mutate(H6LM4AE = if_else(
    if_all(H6LM4A:H6LM4E, is.na),
    NA_real_,
    rowSums(pick(H6LM4A:H6LM4E), na.rm = TRUE)
  )) %>%
  select(AID,H6LM4AE)

w6_selected <- w6_selected %>%
  left_join(w6_selected_2, by = "AID")

w6_data <- w6_selected %>%
  mutate(wave = 6, .after = AID)
