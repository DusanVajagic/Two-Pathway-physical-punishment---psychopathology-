
#Setting up the Data
#Load the data
setwd("C:/Users/Dusan/Desktop/data")
list.files()
podaci <- read.csv("DATA FOR CLEANING.csv", header = TRUE)
View (podaci)
colnames(podaci)

#Remove false responses
podaci <- podaci[grepl("^orange$", trimws(podaci$AC1), ignore.case = TRUE), ]
podaci <- podaci[as.numeric(podaci$AC2) == 5, ]
podaci <- podaci[as.numeric(podaci$Progress) == 100, ]
nrow(podaci)

podacina <- podaci[!is.na(podaci$ResponseId), ]
nrow(podacina)
# Check if there are any duplicate ResponseIds
any(duplicated(podacina$ResponseId))

#Create measures from the table
#Age of most severe - DQ13

#age onset
library(dplyr)

podacina <- podacina %>%
  mutate(
    # make sure DQ7 and DQ9 are treated as numbers
    DQ7_num = as.numeric(DQ7),
    DQ9_num = as.numeric(DQ9),
    
    # create age of onset variable
    age_of_onset = case_when(
      DQ7_num == 6 & DQ9_num == 6 ~ 3,          # never
      DQ7_num %in% 1:5 ~ 1,                     # onset 5-12
      TRUE ~ 2                                  # onset 13-17
    ),
    
    # optional labelled factor version
    age_of_onset_factor = factor(
      age_of_onset,
      levels = c(1, 2, 3),
      labels = c("5-12", "13-17", "Never")
    )
  )

table(podacina$DQ7_num, podacina$DQ9_num, useNA = "ifany")
table(podacina$age_of_onset, useNA = "ifany")
table(podacina$age_of_onset_factor, useNA = "ifany")

podacina$age_of_onset
podacina$age_of_onset_factor


#parent gender punisher
table(podacina$D7, useNA = "ifany")
table(podacina$DQ4, useNA = "ifany")
table(podacina$DQ5, useNA = "ifany")

library(dplyr)
library(tidyr)

D7_tally <- podacina %>%
  select(D7) %>%
  separate_rows(D7, sep = ",") %>%
  mutate(D7 = trimws(D7)) %>%
  count(D7, name = "count") %>%
  arrange(as.numeric(D7))

D7_tally

podacina %>%
  filter(DQ4 == "1,7")


library(dplyr)

podacina <- podacina %>%
  mutate(
    DQ5_chr = trimws(as.character(DQ5)),
    D7_chr  = trimws(as.character(D7)),
    
    punished_by_primary = case_when(
      # 3 = never punished
      grepl("(^|,)7(,|$)", DQ5_chr) ~ 3,
      
      # 2 = mother present in D7, but primary punisher was someone else from DQ5 2-6
      grepl("(^|,)[2-6](,|$)", DQ5_chr) & grepl("(^|,)22(,|$)", D7_chr) ~ 2,
      
      # 1 = punished by primary caretaker
      TRUE ~ 1
    ),
    
    punished_by_primary = factor(
      punished_by_primary,
      levels = c(1, 2, 3),
      labels = c("Punished by primary caretaker",
                 "Mother present but not primary punisher",
                 "Never punished")
    )
  )

table(podacina$punished_by_primary, useNA = "ifany")

#current age

#D1

# trauma with significant impact
library(dplyr)

lec2_cols <- paste0("LEC2_", 1:17)

podacina <- podacina %>%
  rowwise() %>%
  mutate(
    # collect all LEC2_1 to LEC2_17 values as character
    lec2_values = paste(c_across(all_of(lec2_cols)), collapse = ","),
    
    # detect whether any LEC2 cell contains 0 or 1
    has_childhood = grepl("(^|,)0(,|$)", lec2_values),
    has_adulthood = grepl("(^|,)1(,|$)", lec2_values),
    
    childhood_trauma_exp = case_when(
      # 4 = no experience they deemed traumatic
      LEC3 == 2 ~ 4,
      
      # 1 = childhood only
      LEC3 == 1 & has_childhood & !has_adulthood ~ 1,
      
      # 2 = adulthood only
      LEC3 == 1 & !has_childhood & has_adulthood ~ 2,
      
      # 3 = childhood and adulthood
      LEC3 == 1 & has_childhood & has_adulthood ~ 3,
      
      # anything unclear/missing
      TRUE ~ NA_real_
    ),
    
    childhood_trauma_exp = factor(
      childhood_trauma_exp,
      levels = c(1, 2, 3, 4),
      labels = c(
        "Childhood only",
        "Adulthood only",
        "Childhood and adulthood",
        "No traumatic experience"
      )
    )
  ) %>%
  ungroup() %>%
  select(-lec2_values, -has_childhood, -has_adulthood)

table(podacina$childhood_trauma_exp, useNA = "ifany")

podacina[is.na(podacina$childhood_trauma_exp), ]

#current age

#D1

# trauma with significant impact
library(dplyr)

lec2_cols <- paste0("LEC2_", 1:17)

podacina <- podacina %>%
  rowwise() %>%
  mutate(
    # collect all LEC2_1 to LEC2_17 values as character
    lec2_values = paste(c_across(all_of(lec2_cols)), collapse = ","),
    
    # detect whether any LEC2 cell contains 0 or 1
    has_childhood = grepl("(^|,)0(,|$)", lec2_values),
    has_adulthood = grepl("(^|,)1(,|$)", lec2_values),
    
    childhood_trauma_exp = case_when(
      # 4 = no experience they deemed traumatic
      LEC3 == 2 ~ 4,
      
      # 1 = childhood only
      LEC3 == 1 & has_childhood & !has_adulthood ~ 1,
      
      # 2 = adulthood only
      LEC3 == 1 & !has_childhood & has_adulthood ~ 2,
      
      # 3 = childhood and adulthood
      LEC3 == 1 & has_childhood & has_adulthood ~ 3,
      
      # anything unclear/missing
      TRUE ~ NA_real_
    ),
    
    childhood_trauma_exp = factor(
      childhood_trauma_exp,
      levels = c(1, 2, 3, 4),
      labels = c(
        "Childhood only",
        "Adulthood only",
        "Childhood and adulthood",
        "No traumatic experience"
      )
    )
  ) %>%
  ungroup() %>%
  select(-lec2_values, -has_childhood, -has_adulthood)

table(podacina$childhood_trauma_exp, useNA = "ifany")

podacina[is.na(podacina$childhood_trauma_exp), ]

##latent constructs 

#frequency of punishment
podacina %>%
  filter(
    DQ1 == 6 | is.na(DQ1) | DQ1 == "" |
      DQ6 == 6 | is.na(DQ6) | DQ6 == "" |
      DQ8 == 6 | is.na(DQ8) | DQ8 == ""
  ) %>%
  select(ResponseId, DQ1, DQ6, DQ8)


library(dplyr)

podacina <- podacina %>%
  mutate(
    DQ1_chr = trimws(as.character(DQ1)),
    DQ6_chr = trimws(as.character(DQ6)),
    DQ8_chr = trimws(as.character(DQ8))
  ) %>%
  filter(
    !(
      DQ1_chr %in% c("", "6", NA) &
        DQ6_chr %in% c("", "6", NA) &
        DQ8_chr %in% c("", "6", NA)
    )
  ) %>%
  select(-DQ1_chr, -DQ6_chr, -DQ8_chr)

nrow(podacina)

###Removed incoomplete responses - total number 267

library(dplyr)

podacina <- podacina %>%
  mutate(
    DQ1_num = as.numeric(as.character(DQ1)),
    DQ6_num = as.numeric(as.character(DQ6)),
    DQ8_num = as.numeric(as.character(DQ8)),
    
    frequencyscore = rowMeans(
      cbind(
        ifelse(DQ1_num %in% 1:5, DQ1_num, NA),
        ifelse(DQ6_num %in% 1:5, DQ6_num, NA),
        ifelse(DQ8_num %in% 1:5, DQ8_num, NA)
      ),
      na.rm = TRUE
    )
  )

table(podacina$frequencyscore, useNA = "ifany")
summary(podacina$frequencyscore)
library(dplyr)

podacina <- podacina %>%
  mutate(
    DQ1_num = as.numeric(as.character(DQ1)),
    DQ6_num = as.numeric(as.character(DQ6)),
    DQ8_num = as.numeric(as.character(DQ8)),
    
    # reverse score valid 1-5 responses: 1 becomes 5, 2 becomes 4, etc.
    DQ1_rev = ifelse(DQ1_num %in% 1:5, 6 - DQ1_num, NA),
    DQ6_rev = ifelse(DQ6_num %in% 1:5, 6 - DQ6_num, NA),
    DQ8_rev = ifelse(DQ8_num %in% 1:5, 6 - DQ8_num, NA),
    
    # average reverse-scored frequency score
    frequencyscore = rowMeans(
      cbind(DQ1_rev, DQ6_rev, DQ8_rev),
      na.rm = TRUE
    )
  )

summary(podacina$frequencyscore)
table(podacina$frequencyscore, useNA = "ifany")

#Severity of punishment

podacina <- podacina %>%
  mutate(
    DQ7_num  = as.numeric(as.character(DQ7)),
    DQ9_num  = as.numeric(as.character(DQ9)),
    DQ12_num = as.numeric(as.character(DQ12)),
    
    # average raw severity score
    severityscore_raw = rowMeans(
      cbind(DQ7_num, DQ9_num, DQ12_num),
      na.rm = TRUE
    ),
    
    # reverse score on 1-6 scale: 1 -> 6, 2 -> 5, ..., 6 -> 1
    severityscore = 7 - severityscore_raw
  )

summary(podacina$severityscore)
table(podacina$severityscore, useNA = "ifany")



sum(podacina$DQ1 == 5, na.rm = TRUE)

sum(podacina$DQ1 == 5, na.rm = TRUE) / 267 * 100


library(dplyr)

dq5_distribution <- podacina %>%
  count(DQ5, name = "n") %>%
  mutate(
    percentage = round(n / 267 * 100, 1)
  )

print(dq5_distribution)

library(dplyr)

# 1. Participants with BOTH DQ5 = 7 and DQ1 = 5
both_responses <- podacina %>%
  filter(DQ5 == 7 & DQ1 == 5) %>%
  select(ResponseId, DQ5, DQ1)

# 2. Participants with DQ5 = 7 but NOT DQ1 = 5
dq5_only <- podacina %>%
  filter(DQ5 == 7 & (is.na(DQ1) | DQ1 != 5)) %>%
  select(ResponseId, DQ5, DQ1)

# 3. Participants with DQ1 = 5 but NOT DQ5 = 7
dq1_only <- podacina %>%
  filter(DQ1 == 5 & (is.na(DQ5) | DQ5 != 7)) %>%
  select(ResponseId, DQ5, DQ1)

# Print participant lists
print(both_responses, n = Inf)
print(dq5_only, n = Inf)
print(dq1_only, n = Inf)

# Count participants in each group
cat("Both DQ5 = 7 and DQ1 = 5:", nrow(both_responses), "\n")
cat("DQ5 = 7 only:", nrow(dq5_only), "\n")
cat("DQ1 = 5 only:", nrow(dq1_only), "\n")



# Check total participants and missing scores
cat("Total participants:", nrow(podacina), "\n")
cat("Missing frequency scores:", sum(!is.finite(podacina$frequencyscore)), "\n")
cat("Missing severity scores:", sum(!is.finite(podacina$severityscore)), "\n")


###Norms - gen growing up

podacina <- podacina %>%
  mutate(
    across(
      N1_1:N1_9,
      ~ as.numeric(as.character(.x)),
      .names = "{.col}_num"
    ),
    
    # reverse score items 5, 7, and 9 on a 1-5 scale
    N1_5_rev = 6 - N1_5_num,
    N1_7_rev = 6 - N1_7_num,
    N1_9_rev = 6 - N1_9_num,
    
    # sum all norm items, using reversed versions for 5, 7, and 9
    childhood_norms = rowSums(
      cbind(
        N1_1_num,
        N1_2_num,
        N1_3_num,
        N1_4_num,
        N1_5_rev,
        N1_6_num,
        N1_7_rev,
        N1_8_num,
        N1_9_rev
      ),
      na.rm = FALSE
    )
  )

#Child judgement
#Approp -child judgement

library(dplyr)

podacina <- podacina %>%
  mutate(
    DQ17_num = as.numeric(as.character(DQ17)),
    DQ18_num = as.numeric(as.character(DQ18)),
    DQ19_num = as.numeric(as.character(DQ19)),
    DQ20_num = as.numeric(as.character(DQ20)),
    DQ21_num = as.numeric(as.character(DQ21)),
    
    # raw total score
    personal_attitudes_raw = rowSums(
      cbind(DQ17_num, DQ18_num, DQ19_num, DQ20_num, DQ21_num),
      na.rm = FALSE
    ),
    
    # reverse total score for 5 items on a 1-6 scale
    # equivalent to reverse-scoring each item first and then summing
    personal_attitudes_received = 35 - personal_attitudes_raw
  )

summary(podacina$personal_attitudes_received)
table(podacina$personal_attitudes_received, useNA = "ifany")

#SE: Self comp

colnames(podacina)

library(dplyr)

se_max <- 4

podacina <- podacina %>%
  mutate(
    # original already-recoded items: leave as they are
    SE1  = as.numeric(as.character(`Q57_1...RECODE`)),
    SE3  = as.numeric(as.character(`Q57_3...RECODE`)),
    SE4  = as.numeric(as.character(`Q57_4...RECODE`)),
    SE7  = as.numeric(as.character(`Q57_7...RECODE`)),
    SE10 = as.numeric(as.character(`Q57_10...RECODE`)),
    
    # items without RECODE in the name: reverse-score them
    SE2 = (se_max + 1) - as.numeric(as.character(Q57_2)),
    SE5 = (se_max + 1) - as.numeric(as.character(Q57_5)),
    SE6 = (se_max + 1) - as.numeric(as.character(Q57_6)),
    SE8 = (se_max + 1) - as.numeric(as.character(Q57_8)),
    SE9 = (se_max + 1) - as.numeric(as.character(Q57_9)),
    
    # total general self-esteem
    SEgeneral = rowSums(
      cbind(SE1, SE2, SE3, SE4, SE5, SE6, SE7, SE8, SE9, SE10),
      na.rm = FALSE
    ),
    
    # competence: items 1, 2, 4, 6, 7
    SEcompetence = rowSums(
      cbind(SE1, SE2, SE4, SE6, SE7),
      na.rm = FALSE
    ),
    
    # liking: items 3, 5, 8, 9, 10
    SEliking = rowSums(
      cbind(SE3, SE5, SE8, SE9, SE10),
      na.rm = FALSE
    )
  )

summary(podacina$SEgeneral)
summary(podacina$SEcompetence)
summary(podacina$SEliking)

table(podacina$SEgeneral, useNA = "ifany")
table(podacina$SEcompetence, useNA = "ifany")
table(podacina$SEliking, useNA = "ifany")


#Psychopathology
#depression anxiety and post trauma
library(dplyr)

podacina <- podacina %>%
  mutate(
    across(PHQ_1:PHQ_8, ~ as.numeric(as.character(.x)), .names = "{.col}_num"),
    across(GAD_1:GAD_7, ~ as.numeric(as.character(.x)), .names = "{.col}_num"),
    across(PCL5_1:PCL5_20, ~ as.numeric(as.character(.x)), .names = "{.col}_num"),
    
    depression = rowSums(
      across(PHQ_1_num:PHQ_8_num),
      na.rm = FALSE
    ),
    
    anxiety = rowSums(
      across(GAD_1_num:GAD_7_num),
      na.rm = FALSE
    ),
    
    post_trauma = rowSums(
      across(PCL5_1_num:PCL5_20_num),
      na.rm = FALSE
    )
  )

summary(podacina$depression)
summary(podacina$anxiety)
summary(podacina$post_trauma)

table(podacina$depression, useNA = "ifany")
table(podacina$anxiety, useNA = "ifany")
table(podacina$post_trauma, useNA = "ifany")

#BIG TABLE
library(dplyr)
library(psych)

descriptive_vars <- podacina %>%
  select(
    ppfrequency = frequencyscore,
    ppseverity = severityscore,
    norms_general = childhood_norms,
    child_judgement = personal_attitudes_received,
    self_competence = SEcompetence,
    self_loving = SEliking,
    self_esteem_general = SEgeneral,
    depression = depression,
    anxiety = anxiety,
    PCL = post_trauma,
  )

descriptive_table <- psych::describe(descriptive_vars) %>%
  as.data.frame() %>%
  select(
    N = n,
    mean,
    SD = sd,
    minimum = min,
    maximum = max,
    skewness = skew
  ) %>%
  mutate(
    across(where(is.numeric), ~ round(.x, 2))
  )

descriptive_table


#Demographics

# demographic counts and percentages for podacina

# AGE GROUPS
age_table <- podacina %>%
  mutate(
    D1_num = as.numeric(as.character(D1)),
    age_group = case_when(
      D1_num >= 18 & D1_num <= 24 ~ "18–24",
      D1_num >= 25 & D1_num <= 34 ~ "25–34",
      D1_num >= 35 & D1_num <= 44 ~ "35–44",
      D1_num >= 45 & D1_num <= 54 ~ "45–54",
      D1_num >= 55 & D1_num <= 64 ~ "55–64",
      D1_num >= 65 ~ "65+",
      TRUE ~ NA_character_
    ),
    age_group = factor(
      age_group,
      levels = c("18–24", "25–34", "35–44", "45–54", "55–64", "65+")
    )
  ) %>%
  count(age_group, name = "n") %>%
  mutate(
    percent = round(n / sum(n, na.rm = TRUE) * 100, 1)
  )

# GENDER
gender_table <- podacina %>%
  mutate(
    gender = case_when(
      D2 == 1 ~ "Female",
      D2 == 2 ~ "Male",
      D2 == 3 ~ "Non-binary",
      D2 == 4 ~ "Other",
      D2 == 5 ~ "Prefer not to say",
      TRUE ~ NA_character_
    ),
    gender = factor(
      gender,
      levels = c("Female", "Male", "Non-binary", "Other", "Prefer not to say")
    )
  ) %>%
  count(gender, name = "n") %>%
  mutate(
    percent = round(n / sum(n, na.rm = TRUE) * 100, 1)
  )

# RACE / ETHNICITY
race_table <- podacina %>%
  mutate(
    race = case_when(
      D3 == 1 ~ "Asian or Asian British",
      D3 == 2 ~ "Black, Black British, Caribbean or African",
      D3 == 3 ~ "Mixed or multiple ethnic groups",
      D3 == 4 ~ "White",
      D3 == 5 ~ "Other",
      TRUE ~ NA_character_
    ),
    race = factor(
      race,
      levels = c(
        "Asian or Asian British",
        "Black, Black British, Caribbean or African",
        "Mixed or multiple ethnic groups",
        "White",
        "Other"
      )
    )
  ) %>%
  count(race, name = "n") %>%
  mutate(
    percent = round(n / sum(n, na.rm = TRUE) * 100, 1)
  )

# EDUCATION
education_table <- podacina %>%
  mutate(
    D4_num = as.numeric(as.character(D4)),
    education = case_when(
      D4_num %in% c(1, 2) ~ "GCSE or below",
      D4_num == 3 ~ "A level",
      D4_num == 4 ~ "Bachelor's degree",
      D4_num == 5 ~ "Master's degree",
      D4_num == 6 ~ "Doctorate",
      TRUE ~ NA_character_
    ),
    education = factor(
      education,
      levels = c(
        "GCSE or below",
        "A level",
        "Bachelor's degree",
        "Master's degree",
        "Doctorate"
      )
    )
  ) %>%
  count(education, name = "n") %>%
  mutate(
    percent = round(n / sum(n, na.rm = TRUE) * 100, 1)
  )

# print all tables
age_table

gender_table
race_table
education_table
  

#POWER
library(semPower)


sem_needed_final <- semPower.aPriori(
  effect = .08,
  effect.measure = "RMSEA",
  alpha = .05,
  power = .80,
  df = 12
)

summary(sem_needed_final)
library(semPower)

power_267 <- semPower.aPriori(
  effect = .08,
  effect.measure = "RMSEA",
  alpha = .05,
  power = NULL,
  N = 267,
  df = 12
)

summary(power_267)

##Descriptives
descriptive_vars <- podacina %>%
  select(
    ppfrequency = frequencyscore,
    ppseverity = severityscore,
    norms_general = childhood_norms,
    child_judgement = personal_attitudes_received,
    self_competence = SEcompetence,
    self_loving = SEliking,
    self_esteem_general = SEgeneral,
    depression = depression,
    anxiety = anxiety,
    PCL = post_trauma,
  )

descriptive_table <- psych::describe(descriptive_vars) %>%
  as.data.frame() %>%
  select(
    N = n,
    mean,
    SD = sd,
    minimum = min,
    maximum = max,
    skewness = skew
  ) %>%
  mutate(
    across(where(is.numeric), ~ round(.x, 2))
  )

descriptive_table


####CREATING A PP SCORE
podacina <- podacina %>%
  mutate(
    # standardise each component so they contribute equally
    frequencyscore_z = as.numeric(scale(frequencyscore)),
    severityscore_z  = as.numeric(scale(severityscore)),
    
    # equal-weighted physical punishment composite
    physical_punishment_z = rowMeans(
      cbind(frequencyscore_z, severityscore_z),
      na.rm = FALSE
    ),
    
    # rescale composite to 1–5
    physical_punishment_1_5 = scales::rescale(
      physical_punishment_z,
      to = c(1, 5)
    )
  )
summary(podacina$physical_punishment_1_5)
psych::describe(podacina$physical_punishment_1_5)



###NOW TABLE WITH ALL


library(dplyr)
library(tidyr)

# Create added composite scores
library(dplyr)
library(tidyr)

podacina <- podacina %>%
  mutate(
    current_age = as.numeric(as.character(D1)),
    
    pp_score = rowMeans(
      cbind(frequencyscore, severityscore),
      na.rm = FALSE
    ),
    
    se_score = SEgeneral,
    )


##Descriptives p 2
library(dplyr)
library(tidyr)

# Create composite / derived scores
podacina <- podacina %>%
  mutate(
    current_age = as.numeric(as.character(D1)),
    
    pp_score = rowMeans(
      cbind(frequencyscore, severityscore),
      na.rm = FALSE
    ),
    
    se_score = SEgeneral
  )

# Descriptive statistics
descriptive_stats_podacina_long <- podacina %>%
  summarise(
    across(
      c(
        physical_punishment_1_5,
        pp_score,
        frequencyscore,
        severityscore,
        personal_attitudes_received,
        se_score,
        SEliking,
        SEcompetence,
        childhood_norms,
        depression,
        anxiety,
        post_trauma,
        current_age
      ),
      list(
        n = ~sum(!is.na(.)),
        min = ~min(., na.rm = TRUE),
        max = ~max(., na.rm = TRUE),
        mean = ~mean(., na.rm = TRUE),
        sd = ~sd(., na.rm = TRUE)
      ),
      .names = "{.col}_{.fn}"
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = c("variable", ".value"),
    names_pattern = "(.+)_(n|min|max|mean|sd)"
  ) %>%
  mutate(
    across(
      c(min, max, mean, sd),
      ~round(.x, 2)
    ),
    
    variable = dplyr::recode(
      variable,
      physical_punishment_1_5 = "Physical punishment composite (1–5)",
      pp_score = "Overall physical punishment score",
      frequencyscore = "PP frequency",
      severityscore = "PP severity",
      personal_attitudes_received = "Childhood judgement",
      se_score = "Overall self-esteem",
      SEliking = "Self-liking",
      SEcompetence = "Self-competence",
      childhood_norms = "Normativeness: general punishment",
      depression = "PHQ-8 depression",
      anxiety = "GAD-7 anxiety",
      post_trauma = "PCL-5 post-trauma symptoms",
      current_age = "Current age"
    )
  )

descriptive_stats_podacina_long
print(descriptive_stats_podacina_long, width = Inf)


##ALPHAS
library(dplyr)
library(tibble)
library(psych)

# Function to calculate Cronbach's alpha safely
get_alpha <- function(data, items) {
  
  existing_items <- items[items %in% names(data)]
  
  if (length(existing_items) < 2) {
    return(NA_real_)
  }
  
  alpha_value <- suppressWarnings(
    psych::alpha(
      data[, existing_items],
      warnings = FALSE,
      check.keys = TRUE
    )$total$raw_alpha
  )
  
  round(alpha_value, 2)
}

# Internal consistency table
alpha_table <- tibble(
  Scale = c(
    "Physical punishment composite",
    "Child attribution / perception composite",
    "Parent affect perception",
    "Child attributions / judgement",
    "General self-esteem",
    "Self-liking",
    "Self-competence",
    "Childhood norms",
    "PHQ depression",
    "GAD anxiety",
    "PCL post-trauma"
  ),
  
  Items = c(
    "frequencyscore, severityscore",
    "parent_affect, personal_attitudes_received",
    "DQ16A_recoded, DQ16B_recoded, DQ16C_recoded",
    "DQ17, DQ18, DQ19, DQ20, DQ21",
    "SE1-SE10",
    "SE3, SE5, SE8, SE9, SE10",
    "SE1, SE2, SE4, SE5, SE7",
    "DQ23_1_num-DQ23_9_rev",
    "PHQ_1-PHQ_8",
    "GAD_1-GAD_7",
    "PCL5_1-PCL5_20"
  ),
  
  Alpha = c(
    get_alpha(podacina, c("frequencyscore", "severityscore")),
    
    get_alpha(podacina, c("parent_affect", "personal_attitudes_received")),
    
    get_alpha(podacina, c("DQ16A_recoded", "DQ16B_recoded", "DQ16C_recoded")),
    
    get_alpha(podacina, c("DQ17", "DQ18", "DQ19", "DQ20", "DQ21")),
    
    get_alpha(podacina, c(
      "SE1", "SE2", "SE3", "SE4", "SE5",
      "SE6", "SE7", "SE8", "SE9", "SE10"
    )),
    
    get_alpha(podacina, c("SE3", "SE5", "SE8", "SE9", "SE10")),
    
    get_alpha(podacina, c("SE1", "SE2", "SE4", "SE5", "SE7")),
    
    get_alpha(podacina, c(
      "DQ23_1_num", "DQ23_2_num", "DQ23_3_num", "DQ23_4_num",
      "DQ23_5_rev", "DQ23_6_num", "DQ23_7_rev", "DQ23_8_num",
      "DQ23_9_rev"
    )),
    
    get_alpha(podacina, paste0("PHQ_", 1:8)),
    
    get_alpha(podacina, paste0("GAD_", 1:7)),
    
    get_alpha(podacina, paste0("PCL5_", 1:20))
  )
)

alpha_table


###Lets try trauma groupings
library(stringr)
library(dplyr)
library(stringr)


# TRAUMA CLASSIFICATION CODE


# Function to classify trauma timing from LEC2 value
classify_trauma_timing <- function(x) {
  
  x <- as.character(x)
  
  case_when(
    is.na(x) | x == "" ~ NA_character_,
    
    # before age 18 only
    x == "0" ~ "Before 18 only",
    
    # after age 18 only
    x == "1" ~ "After 18 only",
    
    # both before and after age 18
    str_detect(x, "0") & str_detect(x, "1") ~ "Both before and after 18",
    
    TRUE ~ NA_character_
  )
}


# 1. Create initial trauma classification variables


data_trauma <- podacina %>%
  rowwise() %>%
  mutate(
    
    trauma_yes_no = case_when(
      as.numeric(as.character(LEC3)) == 1 ~ "Trauma",
      as.numeric(as.character(LEC3)) == 2 ~ "No trauma",
      TRUE ~ NA_character_
    ),
    
    trauma_duration = case_when(
      trauma_yes_no == "Trauma" & as.numeric(as.character(LEC11)) == 1 ~ "One-off trauma",
      trauma_yes_no == "Trauma" & as.numeric(as.character(LEC11)) == 2 ~ "Ongoing trauma",
      trauma_yes_no == "Trauma" & as.numeric(as.character(LEC11)) == 3 ~ "Not sure",
      trauma_yes_no == "No trauma" ~ "No trauma",
      TRUE ~ NA_character_
    ),
    
    trauma_sexual = case_when(
      trauma_yes_no == "Trauma" & as.numeric(as.character(LEC16)) == 1 ~ "Sexual trauma",
      trauma_yes_no == "Trauma" & as.numeric(as.character(LEC16)) == 2 ~ "Non-sexual trauma",
      trauma_yes_no == "Trauma" & as.numeric(as.character(LEC16)) == 3 ~ "Prefer not to say",
      trauma_yes_no == "No trauma" ~ "No trauma",
      TRUE ~ NA_character_
    ),
    
    LEC6_num = suppressWarnings(
      as.integer(str_extract(as.character(LEC6), "\\d+"))
    ),
    
    LEC2_specific_value = {
      col_name <- paste0("LEC2_", LEC6_num)
      row_data <- pick(everything())
      
      if (!is.na(LEC6_num) && col_name %in% names(row_data)) {
        as.character(row_data[[col_name]])
      } else {
        NA_character_
      }
    },
    
    trauma_timing = case_when(
      trauma_yes_no == "Trauma" ~ classify_trauma_timing(LEC2_specific_value),
      trauma_yes_no == "No trauma" ~ "No trauma",
      TRUE ~ NA_character_
    )
  ) %>%
  ungroup()


# 2. Manual reclassification of "Not sure" duration cases


one_off_ids <- c(
  "R_8hrvXKztNwHDOjd",
  "R_8wTesWuxuBiDiy4",
  "R_8pQE803cF5uhcsi",
  "R_8DUpFx3TcpAA8wC"
)

ongoing_ids <- c(
  "R_2kMQi7GnruuqN54",
  "R_2paOz2GcSQVmbv3",
  "R_8ur1R8vNmOsTsDL",
  "R_8CBlACq6nSsDOWR",
  "R_8NrVrLd2hRIgwg4",
  "R_8fd7OfepKbM0QsZ",
  "R_8NwMEYgFXgAgOMF",
  "R_8HYBuZSBRcm494I"
)

data_trauma <- data_trauma %>%
  mutate(
    trauma_duration_reclassified = case_when(
      ResponseId %in% one_off_ids ~ "One-off trauma",
      ResponseId %in% ongoing_ids ~ "Ongoing trauma",
      TRUE ~ trauma_duration
    )
  )


# 3. Manual reclassification of "Prefer not to say" sexual cases


sexual_yes_ids <- c(
  "R_2dgAHC2b9xrTJAL",
  "R_88E4W29lbcfaL1T",
  "R_8QLIHD54uOqvs4d",
  "R_816qvPBgG3QUV8D"
)

sexual_no_ids <- c(
  "R_2y1mYB9WWS2gWhH"
)

data_trauma <- data_trauma %>%
  mutate(
    trauma_sexual_reclassified = case_when(
      ResponseId %in% sexual_yes_ids ~ "Sexual trauma",
      ResponseId %in% sexual_no_ids ~ "Non-sexual trauma",
      TRUE ~ trauma_sexual
    )
  )


# 4. Create final trauma group variable


data_trauma <- data_trauma %>%
  mutate(
    trauma_group = case_when(
      trauma_yes_no == "No trauma" ~ "No trauma",
      
      trauma_duration_reclassified == "One-off trauma" &
        trauma_sexual_reclassified == "Non-sexual trauma" ~ "One-off non-sexual trauma",
      
      trauma_duration_reclassified == "One-off trauma" &
        trauma_sexual_reclassified == "Sexual trauma" ~ "One-off sexual trauma",
      
      trauma_duration_reclassified == "Ongoing trauma" &
        trauma_sexual_reclassified == "Non-sexual trauma" ~ "Ongoing non-sexual trauma",
      
      trauma_duration_reclassified == "Ongoing trauma" &
        trauma_sexual_reclassified == "Sexual trauma" ~ "Ongoing sexual trauma",
      
      TRUE ~ NA_character_
    ),
    
    trauma_group = factor(
      trauma_group,
      levels = c(
        "No trauma",
        "One-off non-sexual trauma",
        "One-off sexual trauma",
        "Ongoing non-sexual trauma",
        "Ongoing sexual trauma"
      )
    ),
    
    trauma_duration_reclassified = factor(
      trauma_duration_reclassified,
      levels = c(
        "No trauma",
        "One-off trauma",
        "Ongoing trauma",
        "Not sure"
      )
    ),
    
    trauma_sexual_reclassified = factor(
      trauma_sexual_reclassified,
      levels = c(
        "No trauma",
        "Non-sexual trauma",
        "Sexual trauma",
        "Prefer not to say"
      )
    ),
    
    trauma_timing = factor(
      trauma_timing,
      levels = c(
        "No trauma",
        "Before 18 only",
        "After 18 only",
        "Both before and after 18"
      )
    )
  )


# 5. Check final classifications


table(data_trauma$trauma_yes_no, useNA = "ifany")
table(data_trauma$trauma_duration_reclassified, useNA = "ifany")
table(data_trauma$trauma_sexual_reclassified, useNA = "ifany")
table(data_trauma$trauma_timing, useNA = "ifany")
table(data_trauma$trauma_group, useNA = "ifany")


# 6. Show unclassified trauma cases, if any


unclassified_trauma_cases <- data_trauma %>%
  filter(is.na(trauma_group)) %>%
  select(
    ResponseId,
    LEC3,
    LEC11,
    LEC16,
    LEC6,
    LEC6_num,
    LEC2_specific_value,
    trauma_yes_no,
    trauma_duration,
    trauma_duration_reclassified,
    trauma_sexual,
    trauma_sexual_reclassified,
    trauma_timing,
    trauma_group
  )

unclassified_trauma_cases


# 7. Final trauma group table


trauma_group_table <- data_trauma %>%
  count(trauma_group, name = "n") %>%
  mutate(
    percent = round(n / sum(n) * 100, 1),
    percent = paste0(percent, "%")
  )

trauma_group_table


###caregiver groupings
#1. AGE OF ONSET TABLE
# =========================

podacina <- podacina %>%
  mutate(
    DQ7_num = as.numeric(as.character(DQ7)),
    DQ9_num = as.numeric(as.character(DQ9)),
    
    age_of_onset = case_when(
      DQ7_num == 6 & DQ9_num == 6 ~ "Never punished",
      DQ7_num %in% 1:5 ~ "5–12",
      TRUE ~ "13–17"
    ),
    
    age_of_onset = factor(
      age_of_onset,
      levels = c("5–12", "13–17", "Never punished")
    )
  )

age_of_onset_table <- podacina %>%
  count(age_of_onset, name = "n") %>%
  mutate(
    percent = round(n / sum(n) * 100, 1),
    percent = paste0(percent, "%")
  )

age_of_onset_table

# =========================
# 2. CAREGIVER ROLE TABLE
# =========================

podacina <- podacina %>%
  mutate(
    DQ5_chr = trimws(as.character(DQ5)),
    D7_chr  = trimws(as.character(D7)),
    
    caregiver_role = case_when(
      grepl("(^|,)7(,|$)", DQ5_chr) ~ "Never punished",
      
      grepl("(^|,)(2|3|4|5|6)(,|$)", DQ5_chr) &
        grepl("(^|,)22(,|$)", D7_chr) ~ "Mother primary caregiver but not primary punisher",
      
      TRUE ~ "Punished by primary caregiver"
    ),
    
    caregiver_role = factor(
      caregiver_role,
      levels = c(
        "Punished by primary caregiver",
        "Mother primary caregiver but not primary punisher",
        "Never punished"
      )
    )
  )

caregiver_role_table <- podacina %>%
  count(caregiver_role, name = "n") %>%
  mutate(
    percent = round(n / sum(n) * 100, 1),
    percent = paste0(percent, "%")
  )

caregiver_role_table


#Diagnosis
library(dplyr)
library(ggplot2)

# Create clinical cutoff variables and combination category
podacina <- podacina %>%
  mutate(
    phq_clinical = depression >= 10,
    gad_clinical = anxiety >= 10,
    pcl_clinical = post_trauma > 33,
    
    clinical_combination = case_when(
      !phq_clinical & !gad_clinical & !pcl_clinical ~ "Nothing",
      phq_clinical & !gad_clinical & !pcl_clinical ~ "PHQ only",
      !phq_clinical & gad_clinical & !pcl_clinical ~ "GAD only",
      !phq_clinical & !gad_clinical & pcl_clinical ~ "PCL only",
      phq_clinical & !gad_clinical & pcl_clinical ~ "PHQ + PCL",
      phq_clinical & gad_clinical & !pcl_clinical ~ "PHQ + GAD",
      !phq_clinical & gad_clinical & pcl_clinical ~ "GAD + PCL",
      phq_clinical & gad_clinical & pcl_clinical ~ "PHQ + GAD + PCL",
      TRUE ~ NA_character_
    ),
    
    clinical_combination = factor(
      clinical_combination,
      levels = c(
        "Nothing",
        "PHQ only",
        "PCL only",
        "GAD only",
        "PHQ + PCL",
        "PHQ + GAD",
        "GAD + PCL",
        "PHQ + GAD + PCL"
      )
    )
  )


clinical_table <- podacina %>%
  count(clinical_combination) %>%
  mutate(
    percentage = round(n / sum(n) * 100, 1)
  )

clinical_table


# ALPHA for diagnoses

# Cronbach's alpha
alpha_phq <- psych::alpha(podacina %>% select(PHQ_1:PHQ_8))
alpha_gad <- psych::alpha(podacina %>% select(GAD_1:GAD_7))
alpha_pcl <- psych::alpha(podacina %>% select(PCL5_1:PCL5_20))

# Alpha values
alpha_phq$total$raw_alpha
alpha_gad$total$raw_alpha
alpha_pcl$total$raw_alpha


#####CUTOFF
# Clinical cutoff table
clinical_combination_table <- podacina %>%
  count(clinical_combination, name = "n") %>%
  mutate(
    percent_numeric = round(n / sum(n) * 100, 1),
    percent_label = paste0(percent_numeric, "%")
  )

# View table
clinical_combination_table

# Bar chart
ggplot(
  clinical_combination_table,
  aes(x = clinical_combination, y = n)
) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = n),
    vjust = -0.4,
    size = 4
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.12))
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 11),
    axis.title.x = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5)
  ) +
  labs(
    title = "Clinical Cutoff Group Frequencies",
    y = "Number of participants"
  )

# One-row heatmap
ggplot(
  clinical_combination_table,
  aes(x = clinical_combination, y = "", fill = n)
) +
  geom_tile(color = "grey60", linewidth = 0.8) +
  geom_text(
    aes(label = paste0("n = ", n, "\n", percent_label)),
    size = 4,
    lineheight = 1.05,
    family = "Georgia"
  ) +
  scale_fill_gradient(
    low = "grey95",
    high = "firebrick4",
    name = "n"
  ) +
  labs(
    title = "Clinical Cutoff Combinations",
    subtitle = "PHQ ≥ 10, GAD ≥ 10, PCL ≥ 33",
    x = "Clinical profile",
    y = ""
  ) +
  theme_minimal(base_size = 13, base_family = "Georgia") +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(angle = 25, hjust = 1, family = "Georgia"),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    plot.title = element_text(face = "bold", family = "Georgia"),
    plot.subtitle = element_text(family = "Georgia"),
    legend.title = element_text(family = "Georgia"),
    legend.text = element_text(family = "Georgia"),
    legend.position = "right"
  )



## NORMALITY AND SKEW

library(psych)
library(dplyr)

normality_vars <- podacina %>%
  mutate(
    current_age = as.numeric(as.character(D1))
  ) %>%
  select(
    physical_punishment_1_5,
    personal_attitudes_received,
    SEgeneral,
    childhood_norms,
    depression,
    anxiety,
    post_trauma,
    current_age
  )

normality_table <- psych::describe(normality_vars)

normality_table

## SHAPIRO-WILK

library(dplyr)
library(tidyr)

shapiro_table <- normality_vars %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "value"
  ) %>%
  group_by(variable) %>%
  summarise(
    n = sum(!is.na(value)),
    shapiro_W = shapiro.test(value)$statistic,
    p_value = shapiro.test(value)$p.value,
    .groups = "drop"
  ) %>%
  mutate(
    shapiro_W = round(shapiro_W, 3),
    p_value = round(p_value, 4),
    normality_result = ifelse(
      p_value < .05,
      "Significant deviation from normality",
      "No significant deviation from normality"
    )
  )

print(shapiro_table, n = Inf)

## QQ PLOTS TOGETHER

library(ggplot2)
library(dplyr)
library(tidyr)

variable_labels <- c(
  physical_punishment_1_5 = "Physical punishment",
  personal_attitudes_received = "Childhood judgement",
  SEgeneral = "General self-esteem",
  childhood_norms = "Normativeness of punishment",
  depression = "PHQ-8 depression",
  anxiety = "GAD-7 anxiety",
  post_trauma = "PCL-5 post-trauma symptoms",
  current_age = "Current age"
)

qq_data <- normality_vars %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "value"
  ) %>%
  filter(!is.na(value)) %>%
  mutate(
    variable = recode(variable, !!!variable_labels),
    variable = factor(
      variable,
      levels = unname(variable_labels)
    )
  )

ggplot(qq_data, aes(sample = value)) +
  stat_qq(size = 0.9, alpha = 0.7) +
  stat_qq_line(linewidth = 0.7) +
  facet_wrap(~ variable, scales = "free", ncol = 3) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(face = "bold", size = 9),
    axis.text = element_text(size = 7),
    axis.title = element_text(size = 10),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5)
  ) +
  labs(
    title = "QQ Plots for Main Study Variables",
    x = "Theoretical quantiles",
    y = "Sample quantiles"
  )



# MULTICOLLINEARITY


library(dplyr)
library(car)

podacina <- podacina %>%
  mutate(
    current_age = as.numeric(as.character(D1)),
    
    # Overall physical punishment composite
    pp_score = rowMeans(
      cbind(frequencyscore, severityscore),
      na.rm = FALSE
    ),
    
    # Standardised predictors
    pp_z = as.numeric(scale(pp_score)),
    childhood_judgement_z = as.numeric(
      scale(personal_attitudes_received)
    ),
    norms_general_z = as.numeric(
      scale(childhood_norms)
    ),
    current_age_z = as.numeric(
      scale(current_age)
    ),
    
    # Interaction terms
    pp_x_childhood_judgement = pp_z * childhood_judgement_z,
    pp_x_norms = pp_z * norms_general_z
  )

# VIF
vif_model <- lm(
  SEgeneral ~
    pp_z +
    childhood_judgement_z +
    norms_general_z +
    current_age_z +
    pp_x_childhood_judgement +
    pp_x_norms,
  data = podacina
)

car::vif(vif_model)

# Correlation matrix of predictors and interactions
cor_check <- podacina %>%
  select(
    pp_z,
    childhood_judgement_z,
    norms_general_z,
    current_age_z,
    pp_x_childhood_judgement,
    pp_x_norms
  )

round(
  cor(cor_check, use = "pairwise.complete.obs"),
  2
)



# LINEARITY: VISUAL CHECKS


library(ggplot2)

# Physical punishment → Self-esteem
ggplot(podacina, aes(x = pp_score, y = SEgeneral)) +
  geom_point(alpha = .5) +
  geom_smooth(method = "lm", se = TRUE) +
  geom_smooth(method = "loess", se = FALSE, linetype = "dashed") +
  labs(
    title = "Linearity check: Physical punishment and self-esteem",
    x = "Physical punishment",
    y = "Self-esteem"
  ) +
  theme_minimal(base_size = 13)

# Childhood judgement → Self-esteem
ggplot(podacina, aes(
  x = personal_attitudes_received,
  y = SEgeneral
)) +
  geom_point(alpha = .5) +
  geom_smooth(method = "lm", se = TRUE) +
  geom_smooth(method = "loess", se = FALSE, linetype = "dashed") +
  labs(
    title = "Linearity check: Childhood judgement and self-esteem",
    x = "Childhood judgement",
    y = "Self-esteem"
  ) +
  theme_minimal(base_size = 13)

# Norms → Self-esteem
ggplot(podacina, aes(
  x = childhood_norms,
  y = SEgeneral
)) +
  geom_point(alpha = .5) +
  geom_smooth(method = "lm", se = TRUE) +
  geom_smooth(method = "loess", se = FALSE, linetype = "dashed") +
  labs(
    title = "Linearity check: Normativeness and self-esteem",
    x = "Normativeness of punishment",
    y = "Self-esteem"
  ) +
  theme_minimal(base_size = 13)

# Self-esteem → Depression
ggplot(podacina, aes(
  x = SEgeneral,
  y = depression
)) +
  geom_point(alpha = .5) +
  geom_smooth(method = "lm", se = TRUE) +
  geom_smooth(method = "loess", se = FALSE, linetype = "dashed") +
  labs(
    title = "Linearity check: Self-esteem and depression",
    x = "Self-esteem",
    y = "Depression"
  ) +
  theme_minimal(base_size = 13)

# Self-esteem → Anxiety
ggplot(podacina, aes(
  x = SEgeneral,
  y = anxiety
)) +
  geom_point(alpha = .5) +
  geom_smooth(method = "lm", se = TRUE) +
  geom_smooth(method = "loess", se = FALSE, linetype = "dashed") +
  labs(
    title = "Linearity check: Self-esteem and anxiety",
    x = "Self-esteem",
    y = "Anxiety"
  ) +
  theme_minimal(base_size = 13)

# Self-esteem → Post-trauma symptoms
ggplot(podacina, aes(
  x = SEgeneral,
  y = post_trauma
)) +
  geom_point(alpha = .5) +
  geom_smooth(method = "lm", se = TRUE) +
  geom_smooth(method = "loess", se = FALSE, linetype = "dashed") +
  labs(
    title = "Linearity check: Self-esteem and post-trauma symptoms",
    x = "Self-esteem",
    y = "Post-trauma symptoms"
  ) +
  theme_minimal(base_size = 13)



# LINEARITY: STATISTICAL TESTS


library(tibble)

# Create squared terms
podacina <- podacina %>%
  mutate(
    pp_z2 = pp_z^2,
    childhood_judgement_z2 = childhood_judgement_z^2,
    norms_general_z2 = norms_general_z^2,
    SEgeneral_z = as.numeric(scale(SEgeneral)),
    SEgeneral_z2 = SEgeneral_z^2
  )

# Function to compare linear and quadratic models
test_linearity <- function(
    data,
    outcome,
    predictor,
    predictor_squared,
    path_name
) {
  
  linear_formula <- as.formula(
    paste(outcome, "~", predictor)
  )
  
  quadratic_formula <- as.formula(
    paste(
      outcome,
      "~",
      predictor,
      "+",
      predictor_squared
    )
  )
  
  linear_model <- lm(
    linear_formula,
    data = data
  )
  
  quadratic_model <- lm(
    quadratic_formula,
    data = data
  )
  
  comparison <- anova(
    linear_model,
    quadratic_model
  )
  
  quad_summary <- summary(quadratic_model)
  
  tibble(
    path = path_name,
    linear_r2 = summary(linear_model)$r.squared,
    quadratic_r2 = summary(quadratic_model)$r.squared,
    r2_change =
      summary(quadratic_model)$r.squared -
      summary(linear_model)$r.squared,
    quadratic_term_beta =
      coef(quad_summary)[predictor_squared, "Estimate"],
    quadratic_term_p =
      coef(quad_summary)[predictor_squared, "Pr(>|t|)"],
    anova_p =
      comparison$`Pr(>F)`[2],
    interpretation = case_when(
      comparison$`Pr(>F)`[2] < .05 ~
        "Evidence of non-linearity",
      comparison$`Pr(>F)`[2] >= .05 ~
        "Linearity acceptable",
      TRUE ~ NA_character_
    )
  )
}

# Test key SEM paths
linearity_results <- bind_rows(
  
  test_linearity(
    data = podacina,
    outcome = "SEgeneral",
    predictor = "pp_z",
    predictor_squared = "pp_z2",
    path_name = "Physical punishment → Self-esteem"
  ),
  
  test_linearity(
    data = podacina,
    outcome = "SEgeneral",
    predictor = "childhood_judgement_z",
    predictor_squared = "childhood_judgement_z2",
    path_name = "Childhood judgement → Self-esteem"
  ),
  
  test_linearity(
    data = podacina,
    outcome = "SEgeneral",
    predictor = "norms_general_z",
    predictor_squared = "norms_general_z2",
    path_name = "General norms → Self-esteem"
  ),
  
  test_linearity(
    data = podacina,
    outcome = "depression",
    predictor = "SEgeneral_z",
    predictor_squared = "SEgeneral_z2",
    path_name = "Self-esteem → Depression"
  ),
  
  test_linearity(
    data = podacina,
    outcome = "anxiety",
    predictor = "SEgeneral_z",
    predictor_squared = "SEgeneral_z2",
    path_name = "Self-esteem → Anxiety"
  ),
  
  test_linearity(
    data = podacina,
    outcome = "post_trauma",
    predictor = "SEgeneral_z",
    predictor_squared = "SEgeneral_z2",
    path_name = "Self-esteem → Post-trauma symptoms"
  )
) %>%
  mutate(
    across(
      c(
        linear_r2,
        quadratic_r2,
        r2_change,
        quadratic_term_beta,
        quadratic_term_p,
        anova_p
      ),
      ~ round(.x, 4)
    )
  )

print(
  linearity_results,
  width = Inf
)


##Correlation matrix

# SPEARMAN RANK CORRELATION MATRIX
# Lower triangle + diagonal
# Red = negative | Blue = positive


library(dplyr)
library(tidyr)
library(tibble)
library(ggplot2)
library(psych)


# 1. CREATE PP SCORE

# PP score is the mean of PP frequency and PP severity.
# Recreate it explicitly to avoid using an incorrectly
# coded/overwritten previous version.

podacina <- podacina %>%
  mutate(
    ppscore = (
      frequencyscore + severityscore
    ) / 2
  )


# 2. CHECK THAT PPSCORE IS CORRECT


# These should both be POSITIVE and fairly strong
cor(
  podacina$ppscore,
  podacina$frequencyscore,
  method = "spearman",
  use = "pairwise.complete.obs"
)

cor(
  podacina$ppscore,
  podacina$severityscore,
  method = "spearman",
  use = "pairwise.complete.obs"
)


# 3. SELECT VARIABLES


construct_matrix <- podacina %>%
  transmute(
    `Physical punishment` = ppscore,
    `Self-esteem` = SEgeneral,
    `Norms` = childhood_norms,
    `Childhood judgement` = personal_attitudes_received,
    `Depression` = depression,
    `Anxiety` = anxiety,
    `PTSD` = post_trauma
  )


# 4. SPEARMAN CORRELATIONS + P-VALUES


cor_results <- psych::corr.test(
  construct_matrix,
  use = "pairwise",
  method = "spearman",
  adjust = "none"
)

cor_matrix <- cor_results$r
p_matrix <- cor_results$p


# 5. CONVERT TO LONG FORMAT


cor_long <- cor_matrix %>%
  as.data.frame() %>%
  rownames_to_column("var1") %>%
  pivot_longer(
    cols = -var1,
    names_to = "var2",
    values_to = "correlation"
  )

p_long <- p_matrix %>%
  as.data.frame() %>%
  rownames_to_column("var1") %>%
  pivot_longer(
    cols = -var1,
    names_to = "var2",
    values_to = "p_value"
  )


# 6. ADD SIGNIFICANCE STARS


cor_long <- cor_long %>%
  left_join(
    p_long,
    by = c("var1", "var2")
  ) %>%
  mutate(
    row = match(var1, colnames(cor_matrix)),
    col = match(var2, colnames(cor_matrix)),
    
    stars = case_when(
      p_value < .001 ~ "***",
      p_value < .01  ~ "**",
      p_value < .05  ~ "*",
      TRUE ~ ""
    ),
    
    label = paste0(
      sprintf("%.2f", correlation),
      stars
    )
  ) %>%
  
  # Keep only diagonal + lower triangle
  filter(row >= col)


# 7. PLOT


ggplot(
  cor_long,
  aes(
    x = var2,
    y = var1,
    fill = correlation
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.7
  ) +
  geom_text(
    aes(label = label),
    size = 3.2
  ) +
  
  # RED = NEGATIVE
  # BLUE = POSITIVE
  scale_fill_gradient2(
    low = "red",
    mid = "white",
    high = "blue",
    midpoint = 0,
    limits = c(-1, 1),
    name = "Spearman ρ"
  ) +
  
  coord_fixed() +
  
  scale_x_discrete(
    limits = colnames(cor_matrix)
  ) +
  
  scale_y_discrete(
    limits = rev(colnames(cor_matrix))
  ) +
  
  theme_minimal(
    base_size = 12
  ) +
  
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      size = 9
    ),
    axis.text.y = element_text(
      size = 9
    ),
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    panel.grid = element_blank(),
    plot.title = element_text(
      face = "bold",
      hjust = 0.5
    ),
    legend.title = element_text(
      size = 10
    ),
    legend.text = element_text(
      size = 9
    ),
    plot.caption = element_text(
      hjust = 0,
      size = 9
    )
  ) +
  
  labs(
    title = "Spearman Rank Correlation Matrix",
    caption = "Note. Spearman's ρ reported. * p < .05, ** p < .01, *** p < .001."
  )

###MODELS start

physical_punishment_latent =~ frequencyscore + severityscore


print(c(
  depression_score = "depression_score" %in% names(podacina_level1),
  anxiety_score = "anxiety_score" %in% names(podacina_level1),
  post_trauma_score = "post_trauma_score" %in% names(podacina_level1)
))


print(summary(podacina_level1$depression_score))


c(
  "depression_score" %in% names(podacina_level1),
  "anxiety_score" %in% names(podacina_level1),
  "post_trauma_score" %in% names(podacina_level1)
)

print(lavaan::lavNames(level1_dep_model))

fit_level1_dep <- lavaan::sem(
  level1_dep_model,
  data = podacina_level1,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)

summary(
  fit_level1_dep,
  standardized = TRUE,
  fit.measures = TRUE
)
table(podacina_level1$post_trauma, useNA = "ifany")

# LEVEL 1 MODELS:
# Physical punishment latent variable predicting each outcome
# Depression, anxiety, post-trauma tested separately

library(lavaan)
library(dplyr)
library(purrr)


# 1. Prepare data

podacina_level1 <- podacina %>%
  mutate(
    current_age = as.numeric(as.character(D1)),
    depression_score = depression,
    anxiety_score = anxiety,
    post_trauma_score = post_trauma
  )


# 2. Define three separate models


# Depression model
level1_dep_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # structural path
  depression_score ~ c_dep*physical_punishment_latent
'

# Anxiety model
level1_anx_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # structural path
  anxiety_score ~ c_anx*physical_punishment_latent
'

# Post-trauma / PCL model
level1_pcl_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # structural path
  post_trauma_score ~ c_pcl*physical_punishment_latent
'

names(podacina_level1)

# 3. Fit all three models separately


fit_level1_dep <- sem(
  level1_dep_model,
  data = podacina_level1,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)

fit_level1_anx <- sem(
  level1_anx_model,
  data = podacina_level1,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)


fit_level1_pcl <- sem(
  level1_pcl_model,
  data = podacina_level1,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)

# 4. Full summaries

summary(
  fit_level1_dep,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

summary(
  fit_level1_anx,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

summary(
  fit_level1_pcl,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

# 5. Fit measures for each model


fitMeasures(
  fit_level1_dep,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_level1_anx,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_level1_pcl,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)


# 6. Extract key regression paths

parameterEstimates(
  fit_level1_dep,
  standardized = TRUE
) %>%
  filter(op == "~")

parameterEstimates(
  fit_level1_anx,
  standardized = TRUE
) %>%
  filter(op == "~")

parameterEstimates(
  fit_level1_pcl,
  standardized = TRUE
) %>%
  filter(op == "~")

# 7. Extract R-squared values

inspect(fit_level1_dep, "r2")
inspect(fit_level1_anx, "r2")
inspect(fit_level1_pcl, "r2")

###MODEL 2

# LEVEL 2 MODELS:
# Physical punishment latent variable predicting psychopathology
# mediated by SEgeneral
# Depression, anxiety, and post-trauma tested separately

library(lavaan)
library(dplyr)
library(purrr)

# 1. Prepare data


podacina_level2 <- podacina %>%
  mutate(
    current_age = as.numeric(as.character(D1)),
    depression_score = depression,
    anxiety_score = anxiety,
    post_trauma_score = post_trauma
  )
# Optional check that SEgeneral exists
names(podacina_level2)


# Depression mediation model

level2_dep_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # mediator path
  SEgeneral ~ a*physical_punishment_latent

  # outcome paths
  depression_score ~ b*SEgeneral + c_prime*physical_punishment_latent

  # indirect effect
  indirect_dep := a*b

  # total effect
  total_dep := c_prime + indirect_dep
'

# Anxiety mediation model

level2_anx_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # mediator path
  SEgeneral ~ a*physical_punishment_latent

  # outcome paths
  anxiety_score ~ b*SEgeneral + c_prime*physical_punishment_latent

  # indirect effect
  indirect_anx := a*b

  # total effect
  total_anx := c_prime + indirect_anx
'

# Post-trauma / PCL mediation model

level2_pcl_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # mediator path
  SEgeneral ~ a*physical_punishment_latent

  # outcome paths
  post_trauma_score ~ b*SEgeneral + c_prime*physical_punishment_latent

  # indirect effect
  indirect_pcl := a*b

  # total effect
  total_pcl := c_prime + indirect_pcl
'

# 3. Fit the three models separately


fit_level2_dep <- sem(
  level2_dep_model,
  data = podacina_level2,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)

fit_level2_anx <- sem(
  level2_anx_model,
  data = podacina_level2,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)

fit_level2_pcl <- sem(
  level2_pcl_model,
  data = podacina_level2,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)

# 4. Full summaries

summary(
  fit_level2_dep,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

summary(
  fit_level2_anx,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

summary(
  fit_level2_pcl,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

# 5. Fit measures

fitMeasures(
  fit_level2_dep,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_level2_anx,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_level2_pcl,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

# 6. Extract key paths


# Depression
parameterEstimates(
  fit_level2_dep,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))

# Anxiety
parameterEstimates(
  fit_level2_anx,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))

# Post-trauma
parameterEstimates(
  fit_level2_pcl,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))


# 7. R-squared values


inspect(fit_level2_dep, "r2")
inspect(fit_level2_anx, "r2")
inspect(fit_level2_pcl, "r2")


###MODEL WITH AGE

# MODEL 3:
# Basic mediation model with SEgeneral
# adding current age as predictor of SEgeneral
# Depression, anxiety, and post-trauma tested separately


library(lavaan)
library(dplyr)
library(purrr)


# 1. Prepare data


podacina_model3 <- podacina %>%
  mutate(
    current_age = as.numeric(as.character(D1)),
    current_age_z = as.numeric(scale(current_age)),
    depression_score = depression,
    anxiety_score = anxiety,
    post_trauma_score = post_trauma
  )


# 2. Define three separate mediation models

# Depression model

model3_dep_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # mediator model
  SEgeneral ~ a*physical_punishment_latent +
               age_se*current_age_z

  # outcome model
  depression_score ~ b*SEgeneral +
                     c_prime*physical_punishment_latent

  # indirect effect
  indirect_dep := a*b

  # total effect
  total_dep := c_prime + indirect_dep
'



# Anxiety model


model3_anx_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # mediator model
  SEgeneral ~ a*physical_punishment_latent +
               age_se*current_age_z

  # outcome model
  anxiety_score ~ b*SEgeneral +
                  c_prime*physical_punishment_latent

  # indirect effect
  indirect_anx := a*b

  # total effect
  total_anx := c_prime + indirect_anx
'



# Post-trauma / PCL model


model3_pcl_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # mediator model
  SEgeneral ~ a*physical_punishment_latent +
               age_se*current_age_z

  # outcome model
  post_trauma_score ~ b*SEgeneral +
                      c_prime*physical_punishment_latent

  # indirect effect
  indirect_pcl := a*b

  # total effect
  total_pcl := c_prime + indirect_pcl
'


# 3. Fit the three models separately


fit_model3_dep <- sem(
  model3_dep_model,
  data = podacina_model3,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)

fit_model3_anx <- sem(
  model3_anx_model,
  data = podacina_model3,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)

fit_model3_pcl <- sem(
  model3_pcl_model,
  data = podacina_model3,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)


# 4. Full summaries


summary(
  fit_model3_dep,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

summary(
  fit_model3_anx,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

summary(
  fit_model3_pcl,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)


# 5. Fit measures only


fitMeasures(
  fit_model3_dep,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_model3_anx,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_model3_pcl,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)


# 6. Extract key paths and indirect effects


# Depression
parameterEstimates(
  fit_model3_dep,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))

# Anxiety
parameterEstimates(
  fit_model3_anx,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))

# Post-trauma
parameterEstimates(
  fit_model3_pcl,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))


# 7. R-squared values

inspect(fit_model3_dep, "r2")
inspect(fit_model3_anx, "r2")
inspect(fit_model3_pcl, "r2")


###4 but last running

library(dplyr)
library(lavaan)


# MODEL 4 DATASET: age, outcome scores, trauma dummies


data_model4 <- data_trauma %>%
  mutate(
   # ---------------------------
    # Outcome item scoring, in case these do not already exist
   # ---------------------------
    across(PHQ_1:PHQ_8, ~ as.numeric(as.character(.x)), .names = "{.col}_num"),
    across(GAD_1:GAD_7, ~ as.numeric(as.character(.x)), .names = "{.col}_num"),
    across(PCL5_1:PCL5_20, ~ as.numeric(as.character(.x)), .names = "{.col}_num"),
    
    depression = rowSums(
      across(PHQ_1_num:PHQ_8_num),
      na.rm = FALSE
    ),
    
    anxiety = rowSums(
      across(GAD_1_num:GAD_7_num),
      na.rm = FALSE
    ),
    
    post_trauma = rowSums(
      across(PCL5_1_num:PCL5_20_num),
      na.rm = FALSE
    ),
    
    #---------------------------
    # Aliases used in lavaan model syntax
    #---------------------------
    depression_score = depression,
    anxiety_score = anxiety,
    post_trauma_score = post_trauma,
    
  #  ---------------------------
    # Age
   # ---------------------------
    current_age = as.numeric(as.character(D1)),
    current_age_z = as.numeric(scale(current_age)),
    
   # ---------------------------
    # Trauma group factor
   # ---------------------------
    trauma_group = factor(
      trauma_group,
      levels = c(
        "No trauma",
        "One-off non-sexual trauma",
        "One-off sexual trauma",
        "Ongoing non-sexual trauma",
        "Ongoing sexual trauma"
      )
    ),
    
   # ---------------------------
    # Dummy variables: No trauma is reference group
  #  ---------------------------
    trauma_oneoff_nonsexual = ifelse(
      trauma_group == "One-off non-sexual trauma", 1, 0
    ),
    
    trauma_oneoff_sexual = ifelse(
      trauma_group == "One-off sexual trauma", 1, 0
    ),
    
    trauma_ongoing_nonsexual = ifelse(
      trauma_group == "Ongoing non-sexual trauma", 1, 0
    ),
    
    trauma_ongoing_sexual = ifelse(
      trauma_group == "Ongoing sexual trauma", 1, 0
    )
  )


# Checks


table(data_model4$trauma_group, useNA = "ifany")

data_model4 %>%
  count(
    trauma_group,
    trauma_oneoff_nonsexual,
    trauma_oneoff_sexual,
    trauma_ongoing_nonsexual,
    trauma_ongoing_sexual
  )

names(data_model4)[names(data_model4) %in% c(
  "depression_score",
  "anxiety_score",
  "post_trauma_score",
  "SEgeneral",
  "frequencyscore",
  "severityscore",
  "current_age_z",
  "trauma_oneoff_nonsexual",
  "trauma_oneoff_sexual",
  "trauma_ongoing_nonsexual",
  "trauma_ongoing_sexual"
)]


# MODEL 4: DEPRESSION


model4_dep_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # mediator model: predictors of self-esteem
  SEgeneral ~ a*physical_punishment_latent +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual

  # outcome model: predictors of depression
  depression_score ~ b*SEgeneral +
                     c_prime*physical_punishment_latent +
                     age_dep*current_age_z +
                     t1_dep*trauma_oneoff_nonsexual +
                     t2_dep*trauma_oneoff_sexual +
                     t3_dep*trauma_ongoing_nonsexual +
                     t4_dep*trauma_ongoing_sexual

  # indirect effect
  indirect_dep := a*b

  # total effect
  total_dep := c_prime + indirect_dep
'

fit_model4_dep <- sem(
  model4_dep_model,
  data = data_model4,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)

summary(
  fit_model4_dep,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)


# MODEL 4: ANXIETY


model4_anx_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # mediator model: predictors of self-esteem
  SEgeneral ~ a*physical_punishment_latent +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual

  # outcome model: predictors of anxiety
  anxiety_score ~ b*SEgeneral +
                  c_prime*physical_punishment_latent +
                  age_anx*current_age_z +
                  t1_anx*trauma_oneoff_nonsexual +
                  t2_anx*trauma_oneoff_sexual +
                  t3_anx*trauma_ongoing_nonsexual +
                  t4_anx*trauma_ongoing_sexual

  # indirect effect
  indirect_anx := a*b

  # total effect
  total_anx := c_prime + indirect_anx
'

fit_model4_anx <- sem(
  model4_anx_model,
  data = data_model4,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)

summary(
  fit_model4_anx,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)


# MODEL 4: POST-TRAUMA SYMPTOMS


model4_pcl_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # mediator model: predictors of self-esteem
  SEgeneral ~ a*physical_punishment_latent +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual

  # outcome model: predictors of post-trauma symptoms
  post_trauma_score ~ b*SEgeneral +
                      c_prime*physical_punishment_latent +
                      age_pcl*current_age_z +
                      t1_pcl*trauma_oneoff_nonsexual +
                      t2_pcl*trauma_oneoff_sexual +
                      t3_pcl*trauma_ongoing_nonsexual +
                      t4_pcl*trauma_ongoing_sexual

  # indirect effect
  indirect_pcl := a*b

  # total effect
  total_pcl := c_prime + indirect_pcl
'

fit_model4_pcl <- sem(
  model4_pcl_model,
  data = data_model4,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)

summary(
  fit_model4_pcl,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)


# Extract fit indices


fitMeasures(
  fit_model4_dep,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_model4_anx,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_model4_pcl,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)


# Extract parameter estimates with confidence intervals

parameterEstimates(
  fit_model4_dep,
  standardized = TRUE,
  ci = TRUE,
  level = 0.95
)

parameterEstimates(
  fit_model4_anx,
  standardized = TRUE,
  ci = TRUE,
  level = 0.95
)

parameterEstimates(
  fit_model4_pcl,
  standardized = TRUE,
  ci = TRUE,
  level = 0.95
)


# Extract only trauma group comparisons with confidence intervals


parameterEstimates(
  fit_model4_dep,
  standardized = TRUE,
  ci = TRUE
) %>%
  filter(op == "~", grepl("trauma", rhs))

parameterEstimates(
  fit_model4_anx,
  standardized = TRUE,
  ci = TRUE
) %>%
  filter(op == "~", grepl("trauma", rhs))

parameterEstimates(
  fit_model4_pcl,
  standardized = TRUE,
  ci = TRUE
) %>%
  filter(op == "~", grepl("trauma", rhs))


# Extract R-squared / explained variance


inspect(fit_model4_dep, "r2")
inspect(fit_model4_anx, "r2")
inspect(fit_model4_pcl, "r2")



# R² AND APPROXIMATE ADJUSTED R² FOR MODEL 4


get_adjusted_r2 <- function(fit, model_name) {
  
  r2_values <- inspect(fit, "r2")
  n <- lavInspect(fit, "nobs")
  
  tibble(
    model = model_name,
    variable = names(r2_values),
    R2 = as.numeric(r2_values)
  ) %>%
    filter(
      variable %in% c(
        "SEgeneral",
        "depression_score",
        "anxiety_score",
        "post_trauma_score"
      )
    ) %>%
    mutate(
      predictors = case_when(
        variable == "SEgeneral" ~ 6,
        variable %in% c(
          "depression_score",
          "anxiety_score",
          "post_trauma_score"
        ) ~ 7,
        TRUE ~ NA_real_
      ),
      adjusted_R2 = 1 - ((1 - R2) * (n - 1) / (n - predictors - 1))
    )
}

model4_r2_adjusted <- bind_rows(
  get_adjusted_r2(fit_model4_dep, "Depression model"),
  get_adjusted_r2(fit_model4_anx, "Anxiety model"),
  get_adjusted_r2(fit_model4_pcl, "Post-trauma model")
)

model4_r2_adjusted




###ONTO MODEL 4 - TRAUMA

# MODEL 4:
# Mediation model with SEgeneral
# adding current age and trauma group effects on:
#   1. SEgeneral
#   2. psychopathology outcomes
#
# Three separate models:
#   depression, anxiety, post-trauma


library(lavaan)
library(dplyr)
library(purrr)
library(tibble)


##ADDING TRAUMA


# MODEL 4:
# Mediation model with SEgeneral
# adding trauma group effects on:
#   1. SEgeneral
#   2. psychopathology outcomes
#
# Trauma grouping:
#   Reference group = No trauma
#   Dummy variables:
#     One-off non-sexual trauma
#     One-off sexual trauma
#     Ongoing non-sexual trauma
#     Ongoing sexual trauma
#
# Three separate models:
#   depression, anxiety, post-trauma


library(lavaan)
library(dplyr)
library(purrr)
library(tibble)


# 1. Prepare Model 4 data

data_model4 <- data_trauma %>%
  mutate(
    # Age
    current_age = as.numeric(as.character(D1)),
    current_age_z = as.numeric(scale(current_age)),
    
    # Outcome scores
    depression_score = depression,
    anxiety_score = anxiety,
    post_trauma_score = post_trauma,
    
    # Trauma group: No trauma as reference
    trauma_group = factor(
      trauma_group,
      levels = c(
        "No trauma",
        "One-off non-sexual trauma",
        "One-off sexual trauma",
        "Ongoing non-sexual trauma",
        "Ongoing sexual trauma"
      )
    ),
    
    # Dummy variables: No trauma is reference group
    trauma_oneoff_nonsexual = ifelse(
      trauma_group == "One-off non-sexual trauma", 1, 0
    ),
    
    trauma_oneoff_sexual = ifelse(
      trauma_group == "One-off sexual trauma", 1, 0
    ),
    
    trauma_ongoing_nonsexual = ifelse(
      trauma_group == "Ongoing non-sexual trauma", 1, 0
    ),
    
    trauma_ongoing_sexual = ifelse(
      trauma_group == "Ongoing sexual trauma", 1, 0
    )
  )

# Check trauma group sizes
table(data_model4$trauma_group, useNA = "ifany")

# Optional check that dummy variables are correct
data_model4 %>%
  count(
    trauma_group,
    trauma_oneoff_nonsexual,
    trauma_oneoff_sexual,
    trauma_ongoing_nonsexual,
    trauma_ongoing_sexual
  )



# 2. Model 4: Depression


model4_dep_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # mediator model: predictors of self-esteem
  SEgeneral ~ a*physical_punishment_latent +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual

  # outcome model: predictors of depression
  depression_score ~ b*SEgeneral +
                     c_prime*physical_punishment_latent +
                     age_dep*current_age_z +
                     t1_dep*trauma_oneoff_nonsexual +
                     t2_dep*trauma_oneoff_sexual +
                     t3_dep*trauma_ongoing_nonsexual +
                     t4_dep*trauma_ongoing_sexual

  # indirect effect
  indirect_dep := a*b

  # total effect
  total_dep := c_prime + indirect_dep
'



# 3. Model 4: Anxiety


model4_anx_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # mediator model: predictors of self-esteem
  SEgeneral ~ a*physical_punishment_latent +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual

  # outcome model: predictors of anxiety
  anxiety_score ~ b*SEgeneral +
                  c_prime*physical_punishment_latent +
                  age_anx*current_age_z +
                  t1_anx*trauma_oneoff_nonsexual +
                  t2_anx*trauma_oneoff_sexual +
                  t3_anx*trauma_ongoing_nonsexual +
                  t4_anx*trauma_ongoing_sexual

  # indirect effect
  indirect_anx := a*b

  # total effect
  total_anx := c_prime + indirect_anx
'



# 4. Model 4: Post-trauma symptoms / PCL


model4_pcl_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # mediator model: predictors of self-esteem
  SEgeneral ~ a*physical_punishment_latent +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual

  # outcome model: predictors of post-trauma symptoms
  post_trauma_score ~ b*SEgeneral +
                      c_prime*physical_punishment_latent +
                      age_pcl*current_age_z +
                      t1_pcl*trauma_oneoff_nonsexual +
                      t2_pcl*trauma_oneoff_sexual +
                      t3_pcl*trauma_ongoing_nonsexual +
                      t4_pcl*trauma_ongoing_sexual

  # indirect effect
  indirect_pcl := a*b

  # total effect
  total_pcl := c_prime + indirect_pcl
'



# 5. Fit the three Model 4 models


fit_model4_dep <- sem(
  model4_dep_model,
  data = data_model4,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)

fit_model4_anx <- sem(
  model4_anx_model,
  data = data_model4,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)

fit_model4_pcl <- sem(
  model4_pcl_model,
  data = data_model4,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)



# 6. Full summaries


summary(
  fit_model4_dep,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

summary(
  fit_model4_anx,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

summary(
  fit_model4_pcl,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)



# 7. Fit measures only


fitMeasures(
  fit_model4_dep,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_model4_anx,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_model4_pcl,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)



# 8. Extract all paths and defined effects


# Depression
parameterEstimates(
  fit_model4_dep,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))

# Anxiety
parameterEstimates(
  fit_model4_anx,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))

# Post-trauma
parameterEstimates(
  fit_model4_pcl,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))



# 9. R-squared values


inspect(fit_model4_dep, "r2")
inspect(fit_model4_anx, "r2")
inspect(fit_model4_pcl, "r2")



# 10. Combined output tables


model4_fits <- list(
  depression = fit_model4_dep,
  anxiety = fit_model4_anx,
  post_trauma = fit_model4_pcl
)

# Fit indices table
model4_fit_measures <- map_dfr(
  model4_fits,
  ~ fitMeasures(
    .x,
    c("chisq.scaled", "df.scaled", "pvalue.scaled",
      "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
  ) %>%
    as.data.frame() %>%
    t() %>%
    as.data.frame(),
  .id = "outcome"
)

model4_fit_measures

# Main paths, trauma effects, indirect effects, total effects
model4_paths <- map_dfr(
  model4_fits,
  ~ parameterEstimates(.x, standardized = TRUE) %>%
    filter(op %in% c("~", ":=")),
  .id = "outcome"
)

model4_paths

# R-squared table
model4_r2 <- map_dfr(
  model4_fits,
  ~ inspect(.x, "r2") %>%
    as.data.frame() %>%
    rownames_to_column("variable"),
  .id = "outcome"
)

model4_r2

####Correction for model 4
library(lavaan)
library(dplyr)
library(purrr)
library(stringr)

# ------------------------------------------------------------
# 1. Collect the three Model 4 fits
# ------------------------------------------------------------
model4_fits <- list(
  depression  = fit_model4_dep,
  anxiety     = fit_model4_anx,
  post_trauma = fit_model4_pcl
)

# ------------------------------------------------------------
# 2. Extract unstandardised + standardised estimates
# ------------------------------------------------------------
extract_model4 <- function(fit, outcome_name) {
  pe <- parameterEstimates(
    fit, standardized = TRUE, ci = TRUE, level = 0.95
  ) %>%
    filter(op %in% c("~", ":=")) %>%
    mutate(outcome = outcome_name)
  
  std <- standardizedSolution(
    fit, type = "std.all", ci = TRUE, level = 0.95
  ) %>%
    select(lhs, op, rhs, label,
           beta = est.std,
           beta_ci_low = ci.lower,
           beta_ci_high = ci.upper)
  
  left_join(pe, std, by = c("lhs", "op", "rhs", "label"))
}

model4_raw <- imap_dfr(model4_fits, ~ extract_model4(.x, .y))

# ------------------------------------------------------------
# 3. Keep shared self-esteem paths once (identical across models)
# ------------------------------------------------------------
model4_raw <- model4_raw %>%
  filter(!(lhs == "SEgeneral" & outcome != "depression"))

# ------------------------------------------------------------
# 4. Labels, covariate flag, and families
# ------------------------------------------------------------
model4_table <- model4_raw %>%
  mutate(
    out_txt = case_when(
      outcome == "depression"  ~ "depression",
      outcome == "anxiety"     ~ "anxiety",
      outcome == "post_trauma" ~ "post-trauma symptoms"
    ),
    
    # Covariates = age and trauma-group dummies (adjustment terms)
    is_covariate = op == "~" &
      (rhs == "current_age_z" | str_detect(rhs, "^trauma_")),
    
    # Covariates = age and trauma-group dummies (adjustment terms)
    is_covariate = op == "~" &
      (rhs == "current_age_z" | str_detect(rhs, "^trauma_")),
    
    effect = case_when(
      label == "a" ~ "Physical punishment -> self-esteem",
      label == "b" ~ paste0("Self-esteem -> ", out_txt),
      label == "c_prime" ~
        paste0("Physical punishment -> ", out_txt, " (direct)"),
      
      lhs == "SEgeneral" & rhs == "current_age_z" ~ "Age -> self-esteem",
      lhs == "SEgeneral" & str_detect(rhs, "^trauma_") ~
        paste(str_replace_all(rhs, "_", " "), "-> self-esteem"),
      
      rhs == "current_age_z" ~ paste0("Age -> ", out_txt),
      str_detect(rhs, "^trauma_") ~
        paste(str_replace_all(rhs, "_", " "), "->", out_txt),
      
      op == ":=" & str_detect(label, "^indirect_") ~
        paste0("Indirect effect via self-esteem -> ", out_txt),
      op == ":=" & str_detect(label, "^total_") ~
        paste0("Total effect on ", out_txt),
      
      TRUE ~ paste(lhs, op, rhs)
    ),
    
    # PRIMARY families: focal hypotheses only
    effect_family = case_when(
      op == ":=" & str_detect(label, "^indirect_") ~ "Indirect effects",
      op == ":=" & str_detect(label, "^total_")    ~ "Total effects",
      is_covariate                                 ~ "Covariates (not adjusted)",
      TRUE                                         ~ "Focal paths"
    ),
    
    # SENSITIVITY families: covariates included (as in Model 7 original)
    effect_family_all = case_when(
      op == ":=" & str_detect(label, "^indirect_") ~ "Indirect effects",
      op == ":=" & str_detect(label, "^total_")    ~ "Total effects",
      lhs == "SEgeneral"                           ~ "Predictors of self-esteem",
      TRUE                                         ~ "Direct outcome paths"
    ),
    
    p = pvalue
  )

# ------------------------------------------------------------
# 5. BH-FDR within families
# ------------------------------------------------------------
model4_table <- model4_table %>%
  group_by(effect_family) %>%
  mutate(p_fdr = if_else(is_covariate, NA_real_,
                         p.adjust(p, method = "BH"))) %>%
  ungroup() %>%
  group_by(effect_family_all) %>%
  mutate(p_fdr_all = p.adjust(p, method = "BH")) %>%
  ungroup()

# Check family sizes (expect: Focal 7, Indirect 3, Total 3)
model4_table %>% count(effect_family)
model4_table %>% count(effect_family_all)

# ------------------------------------------------------------
# 6. Final table
# ------------------------------------------------------------
model4_final <- model4_table %>%
  transmute(
    Outcome = if_else(lhs == "SEgeneral", "Mediator model (shared)", outcome),
    Effect = effect,
    `b` = est,
    `b CI lower` = ci.lower,
    `b CI upper` = ci.upper,
    `Beta` = beta,
    `Beta CI lower` = beta_ci_low,
    `Beta CI upper` = beta_ci_high,
    `p` = p,
    `Adjusted p (FDR, focal families)` = p_fdr,
    `Adjusted p (FDR, all paths)` = p_fdr_all,
    `Effect family` = effect_family,
    `Parameter label` = label
  ) %>%
  arrange(
    factor(`Effect family`,
           levels = c("Focal paths", "Indirect effects",
                      "Total effects", "Covariates (not adjusted)")),
    Outcome
  )

print(model4_final, n = Inf, width = Inf)
View(model4_final)

write.csv(model4_final, "model4_all_pathways.csv",
          row.names = FALSE, na = "")




#######MODEL FIVE 

# MODEL 5:
# Model 4 + caregiver group effect on SEgeneral
#
# Model includes:
#   PP latent -> SEgeneral
#   current age -> SEgeneral
#   trauma group -> SEgeneral
#   caregiver group -> SEgeneral
#
#   SEgeneral -> outcome
#   PP latent -> outcome
#   current age -> outcome
#   trauma group -> outcome
#
# Three separate outcomes:
#   depression, anxiety, post-trauma


library(lavaan)
library(dplyr)
library(purrr)
library(tibble)


# 1. Prepare Model 5 data


data_model5 <- data_model4 %>%
  mutate(
    # Create caregiver role groups
    caregiver_role = case_when(
      
      # Never physically punished
      grepl("7", as.character(DQ5)) ~ "Never punished",
      
      # Mother was primary caregiver, but mother was not primary punisher
      grepl("22", as.character(D7)) &
        grepl("2|3|4|5|6", as.character(DQ5)) ~ 
        "Mother primary caregiver but not primary punisher",
      
      # Default group
      TRUE ~ "Punished by primary caregiver"
    ),
    
    caregiver_role = factor(
      caregiver_role,
      levels = c(
        "Punished by primary caregiver",
        "Never punished",
        "Mother primary caregiver but not primary punisher"
      )
    ),
    
    # Dummy variables
    # Reference group = Punished by primary caregiver
    caregiver_never_punished = ifelse(
      caregiver_role == "Never punished", 1, 0
    ),
    
    caregiver_mother_not_punisher = ifelse(
      caregiver_role == "Mother primary caregiver but not primary punisher", 1, 0
    )
  )

# Check caregiver group sizes
table(data_model5$caregiver_role, useNA = "ifany")

# Optional check of dummy coding
data_model5 %>%
  count(
    caregiver_role,
    caregiver_never_punished,
    caregiver_mother_not_punisher
  )



# 2. Model 5: Depression


model5_dep_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # mediator model: predictors of self-esteem
  SEgeneral ~ a*physical_punishment_latent +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual +
               cg1_se*caregiver_never_punished +
               cg2_se*caregiver_mother_not_punisher

  # outcome model: predictors of depression
  depression_score ~ b*SEgeneral +
                     c_prime*physical_punishment_latent +
                     age_dep*current_age_z +
                     t1_dep*trauma_oneoff_nonsexual +
                     t2_dep*trauma_oneoff_sexual +
                     t3_dep*trauma_ongoing_nonsexual +
                     t4_dep*trauma_ongoing_sexual

  # indirect effect
  indirect_dep := a*b

  # total effect
  total_dep := c_prime + indirect_dep
'



# 3. Model 5: Anxiety


model5_anx_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # mediator model: predictors of self-esteem
  SEgeneral ~ a*physical_punishment_latent +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual +
               cg1_se*caregiver_never_punished +
               cg2_se*caregiver_mother_not_punisher

  # outcome model: predictors of anxiety
  anxiety_score ~ b*SEgeneral +
                  c_prime*physical_punishment_latent +
                  age_anx*current_age_z +
                  t1_anx*trauma_oneoff_nonsexual +
                  t2_anx*trauma_oneoff_sexual +
                  t3_anx*trauma_ongoing_nonsexual +
                  t4_anx*trauma_ongoing_sexual

  # indirect effect
  indirect_anx := a*b

  # total effect
  total_anx := c_prime + indirect_anx
'



# 4. Model 5: Post-trauma / PCL


model5_pcl_model <- '

  # measurement model
  physical_punishment_latent =~ frequencyscore + severityscore

  # mediator model: predictors of self-esteem
  SEgeneral ~ a*physical_punishment_latent +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual +
               cg1_se*caregiver_never_punished +
               cg2_se*caregiver_mother_not_punisher

  # outcome model: predictors of post-trauma symptoms
  post_trauma_score ~ b*SEgeneral +
                      c_prime*physical_punishment_latent +
                      age_pcl*current_age_z +
                      t1_pcl*trauma_oneoff_nonsexual +
                      t2_pcl*trauma_oneoff_sexual +
                      t3_pcl*trauma_ongoing_nonsexual +
                      t4_pcl*trauma_ongoing_sexual

  # indirect effect
  indirect_pcl := a*b

  # total effect
  total_pcl := c_prime + indirect_pcl
'



# 5. Fit the three Model 5 models


fit_model5_dep <- sem(
  model5_dep_model,
  data = data_model5,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)

fit_model5_anx <- sem(
  model5_anx_model,
  data = data_model5,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)

fit_model5_pcl <- sem(
  model5_pcl_model,
  data = data_model5,
  missing = "fiml",
  std.lv = TRUE,
  estimator = "MLR"
)



# 6. Full summaries


summary(
  fit_model5_dep,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

summary(
  fit_model5_anx,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

summary(
  fit_model5_pcl,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)



# 7. Fit measures only


fitMeasures(
  fit_model5_dep,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_model5_anx,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_model5_pcl,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)



# 8. Extract all paths and defined effects


# Depression
parameterEstimates(
  fit_model5_dep,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))

# Anxiety
parameterEstimates(
  fit_model5_anx,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))

# Post-trauma
parameterEstimates(
  fit_model5_pcl,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))



# 9. R-squared values


inspect(fit_model5_dep, "r2")
inspect(fit_model5_anx, "r2")
inspect(fit_model5_pcl, "r2")



# 10. Combined output tables


model5_fits <- list(
  depression = fit_model5_dep,
  anxiety = fit_model5_anx,
  post_trauma = fit_model5_pcl
)

# Fit indices table
model5_fit_measures <- map_dfr(
  model5_fits,
  ~ fitMeasures(
    .x,
    c("chisq.scaled", "df.scaled", "pvalue.scaled",
      "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
  ) %>%
    as.data.frame() %>%
    t() %>%
    as.data.frame(),
  .id = "outcome"
)

model5_fit_measures

# Main paths, trauma effects, caregiver effects, indirect effects, total effects
model5_paths <- map_dfr(
  model5_fits,
  ~ parameterEstimates(.x, standardized = TRUE) %>%
    filter(op %in% c("~", ":=")),
  .id = "outcome"
)

model5_paths

# R-squared table
model5_r2 <- map_dfr(
  model5_fits,
  ~ inspect(.x, "r2") %>%
    as.data.frame() %>%
    rownames_to_column("variable"),
  .id = "outcome"
)

model5_r2




##MODEL six

# MODEL 6:
# Model 4 + child perception as moderator of PP -> SE path
#
# Uses observed z-scored PP composite because interaction terms
# are easier and cleaner with observed variables:
#
#   pp_score = mean(frequencyscore, severityscore)
#   pp_z = z-scored pp_score
#   child_perception_z = z-scored personal_attitudes_received
#   pp_x_child = pp_z * child_perception_z
#
# Model includes:
#   pp_z -> SEgeneral
#   child_perception_z -> SEgeneral
#   pp_z x child_perception_z -> SEgeneral
#   current_age_z -> SEgeneral
#   trauma group -> SEgeneral
#
#   SEgeneral -> outcome
#   pp_z -> outcome
#   current_age_z -> outcome
#   trauma group -> outcome
#
# Three separate outcomes:
#   depression, anxiety, post-trauma


library(lavaan)
library(dplyr)
library(purrr)
library(tibble)


# 1. Prepare Model 6 data


data_model6 <- data_model4 %>%
  mutate(
    # Physical punishment observed composite
    pp_score = rowMeans(
      cbind(frequencyscore, severityscore),
      na.rm = FALSE
    ),
    
    # Z-score physical punishment composite
    pp_z = as.numeric(scale(pp_score)),
    
    # Z-score child perception variable
    child_perception_z = as.numeric(scale(personal_attitudes_received)),
    
    # Interaction term: moderation of PP -> SE
    pp_x_child = pp_z * child_perception_z
  )

# Check missingness in key model variables
colSums(is.na(data_model6[, c(
  "pp_z",
  "child_perception_z",
  "pp_x_child",
  "SEgeneral",
  "current_age_z",
  "depression_score",
  "anxiety_score",
  "post_trauma_score",
  "trauma_oneoff_nonsexual",
  "trauma_oneoff_sexual",
  "trauma_ongoing_nonsexual",
  "trauma_ongoing_sexual"
)]))

# Check correlations among PP, child perception, and interaction
cor(
  data_model6[, c(
    "pp_z",
    "child_perception_z",
    "pp_x_child"
  )],
  use = "pairwise.complete.obs"
)



# 2. Model 6: Depression


model6_dep_model <- '

  # mediator model: PP -> SE moderated by child perception
  SEgeneral ~ a1*pp_z +
               a2*child_perception_z +
               a3*pp_x_child +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual

  # outcome model
  depression_score ~ b*SEgeneral +
                     c_prime*pp_z +
                     age_dep*current_age_z +
                     t1_dep*trauma_oneoff_nonsexual +
                     t2_dep*trauma_oneoff_sexual +
                     t3_dep*trauma_ongoing_nonsexual +
                     t4_dep*trauma_ongoing_sexual

  # conditional indirect effects at child perception = -1, 0, +1 SD
  indirect_dep_low := (a1 + a3*(-1))*b
  indirect_dep_mean := a1*b
  indirect_dep_high := (a1 + a3*(1))*b

  # index of moderated mediation
  index_dep := a3*b

  # direct and total effect at mean child perception
  total_dep_mean := c_prime + indirect_dep_mean
'



# 3. Model 6: Anxiety


model6_anx_model <- '

  # mediator model: PP -> SE moderated by child perception
  SEgeneral ~ a1*pp_z +
               a2*child_perception_z +
               a3*pp_x_child +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual

  # outcome model
  anxiety_score ~ b*SEgeneral +
                  c_prime*pp_z +
                  age_anx*current_age_z +
                  t1_anx*trauma_oneoff_nonsexual +
                  t2_anx*trauma_oneoff_sexual +
                  t3_anx*trauma_ongoing_nonsexual +
                  t4_anx*trauma_ongoing_sexual

  # conditional indirect effects at child perception = -1, 0, +1 SD
  indirect_anx_low := (a1 + a3*(-1))*b
  indirect_anx_mean := a1*b
  indirect_anx_high := (a1 + a3*(1))*b

  # index of moderated mediation
  index_anx := a3*b

  # direct and total effect at mean child perception
  total_anx_mean := c_prime + indirect_anx_mean
'



# 4. Model 6: Post-trauma / PCL


model6_pcl_model <- '

  # mediator model: PP -> SE moderated by child perception
  SEgeneral ~ a1*pp_z +
               a2*child_perception_z +
               a3*pp_x_child +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual

  # outcome model
  post_trauma_score ~ b*SEgeneral +
                      c_prime*pp_z +
                      age_pcl*current_age_z +
                      t1_pcl*trauma_oneoff_nonsexual +
                      t2_pcl*trauma_oneoff_sexual +
                      t3_pcl*trauma_ongoing_nonsexual +
                      t4_pcl*trauma_ongoing_sexual

  # conditional indirect effects at child perception = -1, 0, +1 SD
  indirect_pcl_low := (a1 + a3*(-1))*b
  indirect_pcl_mean := a1*b
  indirect_pcl_high := (a1 + a3*(1))*b

  # index of moderated mediation
  index_pcl := a3*b

  # direct and total effect at mean child perception
  total_pcl_mean := c_prime + indirect_pcl_mean
'



# 5. Fit the three Model 6 models


fit_model6_dep <- sem(
  model6_dep_model,
  data = data_model6,
  missing = "fiml",
  estimator = "MLR"
)

fit_model6_anx <- sem(
  model6_anx_model,
  data = data_model6,
  missing = "fiml",
  estimator = "MLR"
)

fit_model6_pcl <- sem(
  model6_pcl_model,
  data = data_model6,
  missing = "fiml",
  estimator = "MLR"
)



# 6. Full summaries


summary(
  fit_model6_dep,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

summary(
  fit_model6_anx,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

summary(
  fit_model6_pcl,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)



# 7. Fit measures only


fitMeasures(
  fit_model6_dep,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_model6_anx,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_model6_pcl,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)



# 8. Extract all paths and defined effects


# Depression
parameterEstimates(
  fit_model6_dep,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))

# Anxiety
parameterEstimates(
  fit_model6_anx,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))

# Post-trauma
parameterEstimates(
  fit_model6_pcl,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))



# 9. R-squared values


inspect(fit_model6_dep, "r2")
inspect(fit_model6_anx, "r2")
inspect(fit_model6_pcl, "r2")



# 10. Combined output tables


model6_fits <- list(
  depression = fit_model6_dep,
  anxiety = fit_model6_anx,
  post_trauma = fit_model6_pcl
)

# Fit indices table
model6_fit_measures <- map_dfr(
  model6_fits,
  ~ fitMeasures(
    .x,
    c("chisq.scaled", "df.scaled", "pvalue.scaled",
      "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
  ) %>%
    as.data.frame() %>%
    t() %>%
    as.data.frame(),
  .id = "outcome"
)

model6_fit_measures

# Main paths, moderation, conditional indirect effects, and total effects
model6_paths <- map_dfr(
  model6_fits,
  ~ parameterEstimates(.x, standardized = TRUE) %>%
    filter(op %in% c("~", ":=")),
  .id = "outcome"
)

model6_paths

# R-squared table
model6_r2 <- map_dfr(
  model6_fits,
  ~ inspect(.x, "r2") %>%
    as.data.frame() %>%
    rownames_to_column("variable"),
  .id = "outcome"
)

model6_r2


#Model 6 adjustment
library(lavaan)
library(dplyr)
library(purrr)
library(stringr)

# ------------------------------------------------------------
# 1. Collect the three Model 6 fits
# ------------------------------------------------------------
model6_fits <- list(
  depression  = fit_model6_dep,
  anxiety     = fit_model6_anx,
  post_trauma = fit_model6_pcl
)

# ------------------------------------------------------------
# 2. Extract unstandardised + standardised estimates
# ------------------------------------------------------------
extract_model6 <- function(fit, outcome_name) {
  pe <- parameterEstimates(
    fit, standardized = TRUE, ci = TRUE, level = 0.95
  ) %>%
    filter(op %in% c("~", ":=")) %>%
    mutate(outcome = outcome_name)
  
  std <- standardizedSolution(
    fit, type = "std.all", ci = TRUE, level = 0.95
  ) %>%
    dplyr::select(lhs, op, rhs, label,
                  beta = est.std,
                  beta_ci_low = ci.lower,
                  beta_ci_high = ci.upper)
  
  left_join(pe, std, by = c("lhs", "op", "rhs", "label"))
}

model6_raw <- imap_dfr(model6_fits, ~ extract_model6(.x, .y))

# ------------------------------------------------------------
# 3. Keep shared self-esteem paths once
# ------------------------------------------------------------
model6_raw <- model6_raw %>%
  filter(!(lhs == "SEgeneral" & outcome != "depression"))

# ------------------------------------------------------------
# 4. Labels, covariate flag, families
# ------------------------------------------------------------
model6_table <- model6_raw %>%
  mutate(
    out_txt = case_when(
      outcome == "depression"  ~ "depression",
      outcome == "anxiety"     ~ "anxiety",
      outcome == "post_trauma" ~ "post-trauma symptoms"
    ),
    
    # Covariates = age and trauma-group dummies (adjustment terms)
    is_covariate = op == "~" &
      (rhs == "current_age_z" | str_detect(rhs, "^trauma_")),
    
    level_txt = case_when(
      str_detect(label, "_low$")  ~ "low (-1 SD)",
      str_detect(label, "_mean$") ~ "mean",
      str_detect(label, "_high$") ~ "high (+1 SD)",
      TRUE ~ NA_character_
    ),
    
    effect = case_when(
      label == "a1" ~ "Physical punishment -> self-esteem",
      label == "a2" ~ "Child judgement -> self-esteem",
      label == "a3" ~ "Physical punishment x child judgement -> self-esteem",
      
      label == "b" ~ paste0("Self-esteem -> ", out_txt),
      label == "c_prime" ~
        paste0("Physical punishment -> ", out_txt, " (direct)"),
      
      lhs == "SEgeneral" & rhs == "current_age_z" ~ "Age -> self-esteem",
      lhs == "SEgeneral" & str_detect(rhs, "^trauma_") ~
        paste(str_replace_all(rhs, "_", " "), "-> self-esteem"),
      
      rhs == "current_age_z" ~ paste0("Age -> ", out_txt),
      str_detect(rhs, "^trauma_") ~
        paste(str_replace_all(rhs, "_", " "), "->", out_txt),
      
      op == ":=" & str_detect(label, "^indirect_") ~
        paste0("Indirect effect, ", level_txt,
               " child judgement -> ", out_txt),
      op == ":=" & str_detect(label, "^index_") ~
        paste0("Index of moderated mediation -> ", out_txt),
      op == ":=" & str_detect(label, "^total_") ~
        paste0("Total effect (mean child judgement) -> ", out_txt),
      
      TRUE ~ paste(lhs, op, rhs)
    ),
    
    # PRIMARY families: focal hypotheses only (covariates excluded)
    effect_family = case_when(
      op == ":=" & str_detect(label, "^indirect_") ~ "Conditional indirect effects",
      op == ":=" & str_detect(label, "^index_")    ~ "Moderated mediation indices",
      op == ":=" & str_detect(label, "^total_")    ~ "Total effects",
      is_covariate                                 ~ "Covariates (not adjusted)",
      lhs == "SEgeneral"                           ~ "Predictors of self-esteem",
      TRUE                                         ~ "Direct outcome paths"
    ),
    
    # SENSITIVITY families: covariates included
    effect_family_all = case_when(
      op == ":=" & str_detect(label, "^indirect_") ~ "Conditional indirect effects",
      op == ":=" & str_detect(label, "^index_")    ~ "Moderated mediation indices",
      op == ":=" & str_detect(label, "^total_")    ~ "Total effects",
      lhs == "SEgeneral"                           ~ "Predictors of self-esteem",
      TRUE                                         ~ "Direct outcome paths"
    ),
    
    p = pvalue
  )

# ------------------------------------------------------------
# 5. BH-FDR within families
# ------------------------------------------------------------
model6_table <- model6_table %>%
  group_by(effect_family) %>%
  mutate(p_fdr = if_else(is_covariate, NA_real_,
                         p.adjust(p, method = "BH"))) %>%
  ungroup() %>%
  group_by(effect_family_all) %>%
  mutate(p_fdr_all = p.adjust(p, method = "BH")) %>%
  ungroup()

# Check family sizes
# Expected (focal): Predictors of SE 3, Direct outcome paths 6,
#   Conditional indirect 9, Indices 3, Total 3, Covariates 20
# Expected (all):   Predictors of SE 8, Direct outcome paths 21,
#   Conditional indirect 9, Indices 3, Total 3
model6_table %>% count(effect_family)
model6_table %>% count(effect_family_all)

# ------------------------------------------------------------
# 6. Final table
# ------------------------------------------------------------
model6_final <- model6_table %>%
  transmute(
    Outcome = if_else(lhs == "SEgeneral", "Mediator model (shared)", outcome),
    Effect = effect,
    `b` = est,
    `b CI lower` = ci.lower,
    `b CI upper` = ci.upper,
    `Beta` = beta,
    `Beta CI lower` = beta_ci_low,
    `Beta CI upper` = beta_ci_high,
    `p` = p,
    `Adjusted p (FDR, focal families)` = p_fdr,
    `Adjusted p (FDR, all paths)` = p_fdr_all,
    `Effect family` = effect_family,
    `Parameter label` = label
  ) %>%
  arrange(
    factor(`Effect family`,
           levels = c("Predictors of self-esteem",
                      "Direct outcome paths",
                      "Conditional indirect effects",
                      "Moderated mediation indices",
                      "Total effects",
                      "Covariates (not adjusted)")),
    Outcome
  )

print(model6_final, n = Inf, width = Inf)
View(model6_final)

write.csv(model6_final, "model6_all_pathways.csv",
          row.names = FALSE, na = "")

###MODEL 7

# MODEL 7:
# Model 6 + childhood perceived norms as final moderator
#
# Builds onto Model 6:
#   - observed z-scored PP composite
#   - child perception moderator
#   - current age
#   - trauma group
#
# Adds:
#   - childhood perceived norms as moderator of PP -> SE
#
# Variables:
#   pp_score = mean(frequencyscore, severityscore)
#   pp_z = z-scored physical punishment composite
#   child_perception_z = z-scored personal_attitudes_received
#   norms_childhood_z = z-scored norms_general
#
# Interactions:
#   pp_x_child = pp_z * child_perception_z
#   pp_x_norms = pp_z * norms_childhood_z
#
# Three separate outcomes:
#   depression, anxiety, post-trauma


library(lavaan)
library(dplyr)
library(purrr)
library(tibble)


# 1. Prepare Model 7 data

data_model7 <- data_model4 %>%
  mutate(
    # Physical punishment observed composite
    pp_score = rowMeans(
      cbind(frequencyscore, severityscore),
      na.rm = FALSE
    ),
    
    # Z-score physical punishment composite
    pp_z = as.numeric(scale(pp_score)),
    
    # Z-score child perception variable
    child_perception_z = as.numeric(scale(personal_attitudes_received)),
    
    # Z-score childhood perceived norms
    norms_childhood_z = as.numeric(scale(childhood_norms)),
    
    # Interaction 1: child perception moderation
    pp_x_child = pp_z * child_perception_z,
    
    # Interaction 2: childhood norms moderation
    pp_x_norms = pp_z * norms_childhood_z,
    
    # Trauma dummy variables
    trauma_oneoff_nonsexual = ifelse(
      trauma_group == "One-off non-sexual trauma", 1, 0
    ),
    
    trauma_oneoff_sexual = ifelse(
      trauma_group == "One-off sexual trauma", 1, 0
    ),
    
    trauma_ongoing_nonsexual = ifelse(
      trauma_group == "Ongoing non-sexual trauma", 1, 0
    ),
    
    trauma_ongoing_sexual = ifelse(
      trauma_group == "Ongoing sexual trauma", 1, 0
    )
  )
# Check missingness in key model variables
colSums(is.na(data_model7[, c(
  "pp_z",
  "child_perception_z",
  "norms_childhood_z",
  "pp_x_child",
  "pp_x_norms",
  "SEgeneral",
  "current_age_z",
  "depression_score",
  "anxiety_score",
  "post_trauma_score",
  "trauma_oneoff_nonsexual",
  "trauma_oneoff_sexual",
  "trauma_ongoing_nonsexual",
  "trauma_ongoing_sexual"
)]))

# Check correlations among predictors and interaction terms
cor(
  data_model7[, c(
    "pp_z",
    "child_perception_z",
    "norms_childhood_z",
    "pp_x_child",
    "pp_x_norms"
  )],
  use = "pairwise.complete.obs"
)



# 2. Model 7: Depression


model7_dep_model <- '

  # mediator model: PP -> SE moderated by child perception and childhood norms
  SEgeneral ~ a1*pp_z +
               a2*child_perception_z +
               a3*pp_x_child +
               a4*norms_childhood_z +
               a5*pp_x_norms +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual

  # outcome model
  depression_score ~ b*SEgeneral +
                     c_prime*pp_z +
                     age_dep*current_age_z +
                     t1_dep*trauma_oneoff_nonsexual +
                     t2_dep*trauma_oneoff_sexual +
                     t3_dep*trauma_ongoing_nonsexual +
                     t4_dep*trauma_ongoing_sexual

  # conditional indirect effects for child perception at -1, 0, +1 SD
  # holding childhood norms at the mean
  indirect_dep_child_low := (a1 + a3*(-1) + a5*0)*b
  indirect_dep_child_mean := (a1 + a3*0 + a5*0)*b
  indirect_dep_child_high := (a1 + a3*(1) + a5*0)*b

  # conditional indirect effects for childhood norms at -1, 0, +1 SD
  # holding child perception at the mean
  indirect_dep_norms_low := (a1 + a3*0 + a5*(-1))*b
  indirect_dep_norms_mean := (a1 + a3*0 + a5*0)*b
  indirect_dep_norms_high := (a1 + a3*0 + a5*(1))*b

  # indices of moderated mediation
  index_dep_child := a3*b
  index_dep_norms := a5*b

  # total effect at mean child perception and mean childhood norms
  total_dep_mean := c_prime + indirect_dep_child_mean
'



# 3. Model 7: Anxiety


model7_anx_model <- '

  # mediator model: PP -> SE moderated by child perception and childhood norms
  SEgeneral ~ a1*pp_z +
               a2*child_perception_z +
               a3*pp_x_child +
               a4*norms_childhood_z +
               a5*pp_x_norms +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual

  # outcome model
  anxiety_score ~ b*SEgeneral +
                  c_prime*pp_z +
                  age_anx*current_age_z +
                  t1_anx*trauma_oneoff_nonsexual +
                  t2_anx*trauma_oneoff_sexual +
                  t3_anx*trauma_ongoing_nonsexual +
                  t4_anx*trauma_ongoing_sexual

  # conditional indirect effects for child perception at -1, 0, +1 SD
  # holding childhood norms at the mean
  indirect_anx_child_low := (a1 + a3*(-1) + a5*0)*b
  indirect_anx_child_mean := (a1 + a3*0 + a5*0)*b
  indirect_anx_child_high := (a1 + a3*(1) + a5*0)*b

  # conditional indirect effects for childhood norms at -1, 0, +1 SD
  # holding child perception at the mean
  indirect_anx_norms_low := (a1 + a3*0 + a5*(-1))*b
  indirect_anx_norms_mean := (a1 + a3*0 + a5*0)*b
  indirect_anx_norms_high := (a1 + a3*0 + a5*(1))*b

  # indices of moderated mediation
  index_anx_child := a3*b
  index_anx_norms := a5*b

  # total effect at mean child perception and mean childhood norms
  total_anx_mean := c_prime + indirect_anx_child_mean
'



# 4. Model 7: Post-trauma / PCL


model7_pcl_model <- '

  # mediator model: PP -> SE moderated by child perception and childhood norms
  SEgeneral ~ a1*pp_z +
               a2*child_perception_z +
               a3*pp_x_child +
               a4*norms_childhood_z +
               a5*pp_x_norms +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual

  # outcome model
  post_trauma_score ~ b*SEgeneral +
                      c_prime*pp_z +
                      age_pcl*current_age_z +
                      t1_pcl*trauma_oneoff_nonsexual +
                      t2_pcl*trauma_oneoff_sexual +
                      t3_pcl*trauma_ongoing_nonsexual +
                      t4_pcl*trauma_ongoing_sexual

  # conditional indirect effects for child perception at -1, 0, +1 SD
  # holding childhood norms at the mean
  indirect_pcl_child_low := (a1 + a3*(-1) + a5*0)*b
  indirect_pcl_child_mean := (a1 + a3*0 + a5*0)*b
  indirect_pcl_child_high := (a1 + a3*(1) + a5*0)*b

  # conditional indirect effects for childhood norms at -1, 0, +1 SD
  # holding child perception at the mean
  indirect_pcl_norms_low := (a1 + a3*0 + a5*(-1))*b
  indirect_pcl_norms_mean := (a1 + a3*0 + a5*0)*b
  indirect_pcl_norms_high := (a1 + a3*0 + a5*(1))*b

  # indices of moderated mediation
  index_pcl_child := a3*b
  index_pcl_norms := a5*b

  # total effect at mean child perception and mean childhood norms
  total_pcl_mean := c_prime + indirect_pcl_child_mean
'



# 5. Fit the three Model 7 models


fit_model7_dep <- sem(
  model7_dep_model,
  data = data_model7,
  missing = "fiml",
  estimator = "MLR"
)

fit_model7_anx <- sem(
  model7_anx_model,
  data = data_model7,
  missing = "fiml",
  estimator = "MLR"
)

fit_model7_pcl <- sem(
  model7_pcl_model,
  data = data_model7,
  missing = "fiml",
  estimator = "MLR"
)



# 6. Full summaries


summary(
  fit_model7_dep,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

summary(
  fit_model7_anx,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

summary(
  fit_model7_pcl,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)



# 7. Fit measures only


fitMeasures(
  fit_model7_dep,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_model7_anx,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_model7_pcl,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)



# 8. Extract all paths and defined effects


# Depression
parameterEstimates(
  fit_model7_dep,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))

# Anxiety
parameterEstimates(
  fit_model7_anx,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))

# Post-trauma
parameterEstimates(
  fit_model7_pcl,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))



# 9. R-squared values


inspect(fit_model7_dep, "r2")
inspect(fit_model7_anx, "r2")
inspect(fit_model7_pcl, "r2")



# 10. Combined output tables


model7_fits <- list(
  depression = fit_model7_dep,
  anxiety = fit_model7_anx,
  post_trauma = fit_model7_pcl
)

# Fit indices table
model7_fit_measures <- map_dfr(
  model7_fits,
  ~ fitMeasures(
    .x,
    c("chisq.scaled", "df.scaled", "pvalue.scaled",
      "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
  ) %>%
    as.data.frame() %>%
    t() %>%
    as.data.frame(),
  .id = "outcome"
)

model7_fit_measures

# Main paths, moderation effects, conditional indirect effects, and total effects
model7_paths <- map_dfr(
  model7_fits,
  ~ parameterEstimates(.x, standardized = TRUE) %>%
    filter(op %in% c("~", ":=")),
  .id = "outcome"
)

model7_paths

# R-squared table
model7_r2 <- map_dfr(
  model7_fits,
  ~ inspect(.x, "r2") %>%
    as.data.frame() %>%
    rownames_to_column("variable"),
  .id = "outcome"
)

model7_r2




library(lavaan)
library(dplyr)
library(purrr)
library(stringr)

# ------------------------------------------------------------
# 1. Collect the three fitted Model 7 models
# ------------------------------------------------------------

model7_fits <- list(
  depression = fit_model7_dep,
  anxiety = fit_model7_anx,
  post_trauma = fit_model7_pcl
)

# ------------------------------------------------------------
# 2. Extract unstandardised estimates and standardised estimates
# ------------------------------------------------------------

extract_model7 <- function(fit, outcome_name) {
  
  # Unstandardised estimates, SEs, p-values and 95% CIs
  pe <- parameterEstimates(
    fit,
    standardized = TRUE,
    ci = TRUE,
    level = 0.95
  ) %>%
    filter(op %in% c("~", ":=")) %>%
    mutate(outcome = outcome_name)
  
  # Standardised estimates and their 95% CIs
  # These CIs are calculated on the standardised scale.
  std <- standardizedSolution(
    fit,
    type = "std.all",
    se = TRUE,
    zstat = TRUE,
    pvalue = TRUE,
    ci = TRUE,
    level = 0.95
  ) %>%
    select(
      lhs, op, rhs, label,
      beta = est.std,
      beta_ci_low = ci.lower,
      beta_ci_high = ci.upper
    )
  
  # Match the standardised estimates to the corresponding paths
  pe %>%
    left_join(
      std,
      by = c("lhs", "op", "rhs", "label")
    )
}

model7_raw <- imap_dfr(
  model7_fits,
  ~ extract_model7(.x, .y)
)

# ------------------------------------------------------------
# 3. Keep shared self-esteem paths only once
# ------------------------------------------------------------

model7_raw <- model7_raw %>%
  filter(
    !(lhs == "SEgeneral" & outcome != "depression")
  )

# ------------------------------------------------------------
# 4. Label each effect in readable language
# ------------------------------------------------------------

model7_table <- model7_raw %>%
  mutate(
    effect = case_when(
      
      # Shared predictors of self-esteem
      lhs == "SEgeneral" & rhs == "pp_z" ~
        "Physical punishment -> self-esteem",
      
      lhs == "SEgeneral" & rhs == "child_perception_z" ~
        "Child judgement -> self-esteem",
      
      lhs == "SEgeneral" & rhs == "pp_x_child" ~
        "Physical punishment x child judgement -> self-esteem",
      
      lhs == "SEgeneral" & rhs == "norms_childhood_z" ~
        "Childhood norms -> self-esteem",
      
      lhs == "SEgeneral" & rhs == "pp_x_norms" ~
        "Physical punishment x childhood norms -> self-esteem",
      
      lhs == "SEgeneral" & rhs == "current_age_z" ~
        "Age -> self-esteem",
      
      lhs == "SEgeneral" & rhs == "trauma_oneoff_nonsexual" ~
        "One-off non-sexual trauma -> self-esteem",
      
      lhs == "SEgeneral" & rhs == "trauma_oneoff_sexual" ~
        "One-off sexual trauma -> self-esteem",
      
      lhs == "SEgeneral" & rhs == "trauma_ongoing_nonsexual" ~
        "Ongoing non-sexual trauma -> self-esteem",
      
      lhs == "SEgeneral" & rhs == "trauma_ongoing_sexual" ~
        "Ongoing sexual trauma -> self-esteem",
      
      # Direct effects on outcomes
      rhs == "SEgeneral" & lhs == "depression_score" ~
        "Self-esteem -> depression",
      
      rhs == "SEgeneral" & lhs == "anxiety_score" ~
        "Self-esteem -> anxiety",
      
      rhs == "SEgeneral" & lhs == "post_trauma_score" ~
        "Self-esteem -> post-trauma symptoms",
      
      rhs == "pp_z" & lhs == "depression_score" ~
        "Physical punishment -> depression (direct)",
      
      rhs == "pp_z" & lhs == "anxiety_score" ~
        "Physical punishment -> anxiety (direct)",
      
      rhs == "pp_z" & lhs == "post_trauma_score" ~
        "Physical punishment -> post-trauma symptoms (direct)",
      
      rhs == "current_age_z" & lhs == "depression_score" ~
        "Age -> depression",
      
      rhs == "current_age_z" & lhs == "anxiety_score" ~
        "Age -> anxiety",
      
      rhs == "current_age_z" & lhs == "post_trauma_score" ~
        "Age -> post-trauma symptoms",
      
      # Trauma-group effects on outcomes
      str_detect(rhs, "^trauma_") &
        lhs == "depression_score" ~
        paste(str_replace_all(rhs, "_", " "),
              "-> depression"),
      
      str_detect(rhs, "^trauma_") &
        lhs == "anxiety_score" ~
        paste(str_replace_all(rhs, "_", " "),
              "-> anxiety"),
      
      str_detect(rhs, "^trauma_") &
        lhs == "post_trauma_score" ~
        paste(str_replace_all(rhs, "_", " "),
              "-> post-trauma symptoms"),
      
      # Indirect effects, moderated mediation indices and totals
      op == ":=" ~ label,
      
      TRUE ~ paste(lhs, op, rhs)
    ),
    
    # Classify hypotheses for FDR correction
    effect_family = case_when(
      op == ":=" & str_detect(label, "^indirect_") ~
        "Conditional indirect effects",
      
      op == ":=" & str_detect(label, "^index_") ~
        "Moderated mediation indices",
      
      op == ":=" & str_detect(label, "^total_") ~
        "Total effects",
      
      lhs == "SEgeneral" ~
        "Predictors of self-esteem",
      
      TRUE ~ "Direct outcome paths"
    ),
    
    # p-value reported by lavaan
    p = pvalue
  )

# ------------------------------------------------------------
# 5. FDR-adjust p-values within each effect family
# ------------------------------------------------------------

model7_table <- model7_table %>%
  group_by(effect_family) %>%
  mutate(
    p_fdr = p.adjust(p, method = "BH")
  ) %>%
  ungroup()

# ------------------------------------------------------------
# 6. Create the requested final table
# ------------------------------------------------------------

model7_table <- model7_table %>%
  transmute(
    Outcome = outcome,
    Effect = effect,
    `b` = est,
    `b CI lower` = ci.lower,
    `b CI upper` = ci.upper,
    `Beta` = beta,
    `Beta CI lower` = beta_ci_low,
    `Beta CI upper` = beta_ci_high,
    `p` = p,
    `Adjusted p (FDR)` = p_fdr,
    `Effect family` = effect_family,
    `Parameter label` = label
  ) %>%
  arrange(
    factor(
      `Effect family`,
      levels = c(
        "Predictors of self-esteem",
        "Direct outcome paths",
        "Conditional indirect effects",
        "Moderated mediation indices",
        "Total effects"
      )
    ),
    Outcome
  )

# View the full table
print(model7_table, n = Inf, width = Inf)
View(model7_table)

# Save a CSV for Excel
write.csv(
  model7_table,
  "model7_all_pathways.csv",
  row.names = FALSE,
  na = ""
)




###DISPLAY CODE

library(lavaan)
library(dplyr)
library(purrr)
library(stringr)
library(tidyr)

# ============================================================
# 1. Collect all fitted models
# ============================================================

all_models <- list(
  
  Model_1 = list(
    depression  = fit_level1_dep,
    anxiety     = fit_level1_anx,
    post_trauma = fit_level1_pcl
  ),
  
  Model_2 = list(
    depression  = fit_level2_dep,
    anxiety     = fit_level2_anx,
    post_trauma = fit_level2_pcl
  ),
  
  Model_3 = list(
    depression  = fit_model3_dep,
    anxiety     = fit_model3_anx,
    post_trauma = fit_model3_pcl
  ),
  
  Model_4 = list(
    depression  = fit_model4_dep,
    anxiety     = fit_model4_anx,
    post_trauma = fit_model4_pcl
  ),
  
  Model_6 = list(
    depression  = fit_model6_dep,
    anxiety     = fit_model6_anx,
    post_trauma = fit_model6_pcl
  ),
  
  Model_7 = list(
    depression  = fit_model7_dep,
    anxiety     = fit_model7_anx,
    post_trauma = fit_model7_pcl
  )
)


# ============================================================
# 2. Make variable names readable
# ============================================================

variable_names <- c(
  
  "physical_punishment_latent" = "Physical punishment",
  "pp_z" = "Physical punishment",
  "SEgeneral" = "Self-esteem",
  
  "depression_score" = "Depression",
  "anxiety_score" = "Anxiety",
  "post_trauma_score" = "Post-trauma symptoms",
  
  "current_age_z" = "Age",
  
  "child_perception_z" = "Child judgement",
  "norms_childhood_z" = "Childhood norms",
  
  "pp_x_child" = "Physical punishment x child judgement",
  "pp_x_norms" = "Physical punishment x childhood norms",
  
  "trauma_oneoff_nonsexual" = "One-off non-sexual trauma",
  "trauma_oneoff_sexual" = "One-off sexual trauma",
  "trauma_ongoing_nonsexual" = "Ongoing non-sexual trauma",
  "trauma_ongoing_sexual" = "Ongoing sexual trauma"
)

readable_name <- function(x) {
  
  result <- unname(variable_names[x])
  
  ifelse(
    is.na(result),
    str_replace_all(x, "_", " "),
    result
  )
}


# ============================================================
# 3. Extract results from one fitted SEM
# ============================================================

extract_sem_results <- function(fit, outcome_name) {
  
  # Unstandardised estimates and confidence intervals
  unstandardised <- parameterEstimates(
    fit,
    ci = TRUE,
    level = 0.95
  ) %>%
    filter(op %in% c("~", ":="))
  
  # Standardised estimates and confidence intervals
  standardised <- standardizedSolution(
    fit,
    type = "std.all",
    ci = TRUE,
    level = 0.95
  ) %>%
    select(
      lhs, op, rhs, label,
      beta = est.std,
      beta_ci_low = ci.lower,
      beta_ci_high = ci.upper
    )
  
  # Match the standardised and unstandardised results
  results <- unstandardised %>%
    left_join(
      standardised,
      by = c("lhs", "op", "rhs", "label")
    ) %>%
    mutate(
      
      outcome = outcome_name,
      
      # Readable effect labels
      Effect = case_when(
        
        # Defined indirect, total and moderation effects
        op == ":=" ~ label,
        
        # Regression paths
        op == "~" ~ paste0(
          readable_name(rhs),
          " -> ",
          readable_name(lhs)
        ),
        
        TRUE ~ paste(lhs, op, rhs)
      ),
      
      # Group effects for FDR adjustment
      effect_family = case_when(
        
        op == ":=" ~ "Defined effects",
        
        lhs == "SEgeneral" ~ "Predictors of self-esteem",
        
        TRUE ~ "Outcome paths"
      )
    )
  
  results
}


# ============================================================
# 4. Extract all results from all three outcome models
# ============================================================

extract_one_model <- function(model_fits, model_name) {
  
  results <- imap_dfr(
    model_fits,
    ~ extract_sem_results(.x, .y)
  )
  
  results %>%
    mutate(Model = model_name)
}


all_raw_results <- imap_dfr(
  all_models,
  ~ extract_one_model(.x, .y)
)


# ============================================================
# 5. Apply FDR correction
# ============================================================

# Retain the previous approach:
# Models 1-3: no adjusted p-values
# Models 4, 6 and 7: Benjamini-Hochberg FDR correction
#
# Correction is performed within each effect family,
# separately for each model.

all_raw_results <- all_raw_results %>%
  
  group_by(Model, effect_family) %>%
  
  mutate(
    adjusted_p = if_else(
      Model %in% c("Model_4", "Model_6", "Model_7"),
      p.adjust(pvalue, method = "BH"),
      NA_real_
    )
  ) %>%
  
  ungroup()



# ============================================================
# 6. Format the results to two decimal places
# ============================================================

format_p <- function(x) {
  
  case_when(
    is.na(x) ~ "",
    x < .001 ~ "<.001",
    TRUE ~ sprintf("%.2f", round(x, 2))
  )
}

format_estimate_ci <- function(est, lower, upper) {
  
  ifelse(
    is.na(est),
    "",
    sprintf(
      "%.2f [%.2f, %.2f]",
      round(est, 2),
      round(lower, 2),
      round(upper, 2)
    )
  )
}

all_final <- all_raw_results %>%
  
  transmute(
    
    Model,
    
    Effect,
    
    `b [95% CI]` = format_estimate_ci(
      est, ci.lower, ci.upper
    ),
    
    `Beta [95% CI]` = format_estimate_ci(
      beta, beta_ci_low, beta_ci_high
    ),
    
    `p` = format_p(pvalue),
    
    `Adjusted p` = format_p(adjusted_p),
    
    Outcome = outcome,
    `Effect family` = effect_family,
    `Parameter label` = label
  )


# ============================================================
# 7. Create a separate table for each model
# ============================================================

model1_final <- all_final %>%
  filter(Model == "Model_1") %>%
  select(-Model)

model2_final <- all_final %>%
  filter(Model == "Model_2") %>%
  select(-Model)

model3_final <- all_final %>%
  filter(Model == "Model_3") %>%
  select(-Model)

model4_final <- all_final %>%
  filter(Model == "Model_4") %>%
  select(-Model)

model6_final <- all_final %>%
  filter(Model == "Model_6") %>%
  select(-Model)

model7_final <- all_final %>%
  filter(Model == "Model_7") %>%
  select(-Model)


# ============================================================
# 8. View the tables
# ============================================================

View(model1_final)
View(model2_final)
View(model3_final)
View(model4_final)
View(model6_final)
View(model7_final)


# ============================================================
# 9. Export all tables to one folder
# ============================================================

output_folder <- file.path(
  Sys.getenv("USERPROFILE"),
  "Desktop",
  "SEM Results"
)

dir.create(
  output_folder,
  showWarnings = FALSE,
  recursive = TRUE
)

write.csv(
  model1_final,
  file.path(output_folder, "Model_1_results.csv"),
  row.names = FALSE,
  na = ""
)

write.csv(
  model2_final,
  file.path(output_folder, "Model_2_results.csv"),
  row.names = FALSE,
  na = ""
)

write.csv(
  model3_final,
  file.path(output_folder, "Model_3_results.csv"),
  row.names = FALSE,
  na = ""
)

write.csv(
  model4_final,
  file.path(output_folder, "Model_4_results.csv"),
  row.names = FALSE,
  na = ""
)

write.csv(
  model6_final,
  file.path(output_folder, "Model_6_results.csv"),
  row.names = FALSE,
  na = ""
)

write.csv(
  model7_final,
  file.path(output_folder, "Model_7_results.csv"),
  row.names = FALSE,
  na = ""
)

# Also export all six tables together
write.csv(
  all_final,
  file.path(output_folder, "All_models_combined.csv"),
  row.names = FALSE,
  na = ""
)

browseURL(output_folder)


###MODEL 8

# MODEL 8:
# Same as Model 7, but excluding participants who were never punished
#
# Model includes:
#   - pp_z
#   - child_perception_z
#   - norms_childhood_z
#   - pp_x_child
#   - pp_x_norms
#   - age
#   - trauma group
#
# Exclusion:
#   remove participants in caregiver_role == "Never punished"
#
# Three outcomes:
#   depression, anxiety, post-trauma


library(lavaan)
library(dplyr)
library(purrr)
library(tibble)


# 1. Prepare Model 8 data

data_model8 <- data_model4 %>%
  mutate(
    # Recreate caregiver role only to identify never-punished participants
    caregiver_role = case_when(
      
      # Never physically punished
      grepl("7", as.character(DQ5)) ~ "Never punished",
      
      # Mother was primary caregiver, but mother was not primary punisher
      grepl("22", as.character(D7)) &
        grepl("2|3|4|5|6", as.character(DQ5)) ~ 
        "Mother primary caregiver but not primary punisher",
      
      # Default group
      TRUE ~ "Punished by primary caregiver"
    ),
    
    caregiver_role = factor(
      caregiver_role,
      levels = c(
        "Punished by primary caregiver",
        "Never punished",
        "Mother primary caregiver but not primary punisher"
      )
    )
  ) %>%
  
  # Exclude never punished participants
  filter(caregiver_role != "Never punished") %>%
  
  mutate(
    # Physical punishment observed composite
    pp_score = rowMeans(
      cbind(frequencyscore, severityscore),
      na.rm = FALSE
    ),
    
    # Z-score physical punishment composite within punished-only sample
    pp_z = as.numeric(scale(pp_score)),
    
    # Z-score child perception variable within punished-only sample
    child_perception_z = as.numeric(scale(personal_attitudes_received)),
    
    # Z-score childhood perceived norms within punished-only sample
    norms_childhood_z = as.numeric(scale(childhood_norms)),
    
    # Interaction 1: child perception moderation
    pp_x_child = pp_z * child_perception_z,
    
    # Interaction 2: childhood norms moderation
    pp_x_norms = pp_z * norms_childhood_z,
    
    # Trauma dummy variables
    trauma_oneoff_nonsexual = ifelse(
      trauma_group == "One-off non-sexual trauma", 1, 0
    ),
    
    trauma_oneoff_sexual = ifelse(
      trauma_group == "One-off sexual trauma", 1, 0
    ),
    
    trauma_ongoing_nonsexual = ifelse(
      trauma_group == "Ongoing non-sexual trauma", 1, 0
    ),
    
    trauma_ongoing_sexual = ifelse(
      trauma_group == "Ongoing sexual trauma", 1, 0
    )
  )

# Check sample size after exclusion
nrow(data_model8)

# Check caregiver groups retained
table(data_model8$caregiver_role, useNA = "ifany")

# Check trauma group sizes after exclusion
table(data_model8$trauma_group, useNA = "ifany")

# Check missingness in key model variables
colSums(is.na(data_model8[, c(
  "pp_z",
  "child_perception_z",
  "norms_childhood_z",
  "pp_x_child",
  "pp_x_norms",
  "SEgeneral",
  "current_age_z",
  "depression_score",
  "anxiety_score",
  "post_trauma_score",
  "trauma_oneoff_nonsexual",
  "trauma_oneoff_sexual",
  "trauma_ongoing_nonsexual",
  "trauma_ongoing_sexual"
)]))

# Check correlations among predictors and interaction terms
cor(
  data_model8[, c(
    "pp_z",
    "child_perception_z",
    "norms_childhood_z",
    "pp_x_child",
    "pp_x_norms"
  )],
  use = "pairwise.complete.obs"
)


# 2. Model 8: Depression


model8_dep_model <- '

  # mediator model: PP -> SE moderated by child perception and childhood norms
  SEgeneral ~ a1*pp_z +
               a2*child_perception_z +
               a3*pp_x_child +
               a4*norms_childhood_z +
               a5*pp_x_norms +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual

  # outcome model
  depression_score ~ b*SEgeneral +
                     c_prime*pp_z +
                     age_dep*current_age_z +
                     t1_dep*trauma_oneoff_nonsexual +
                     t2_dep*trauma_oneoff_sexual +
                     t3_dep*trauma_ongoing_nonsexual +
                     t4_dep*trauma_ongoing_sexual

  # conditional indirect effects for child perception at -1, 0, +1 SD
  # holding childhood norms at mean
  indirect_dep_child_low := (a1 + a3*(-1) + a5*0)*b
  indirect_dep_child_mean := (a1 + a3*0 + a5*0)*b
  indirect_dep_child_high := (a1 + a3*(1) + a5*0)*b

  # conditional indirect effects for childhood norms at -1, 0, +1 SD
  # holding child perception at mean
  indirect_dep_norms_low := (a1 + a3*0 + a5*(-1))*b
  indirect_dep_norms_mean := (a1 + a3*0 + a5*0)*b
  indirect_dep_norms_high := (a1 + a3*0 + a5*(1))*b

  # indices of moderated mediation
  index_dep_child := a3*b
  index_dep_norms := a5*b

  # total effect at mean moderators
  total_dep_mean := c_prime + indirect_dep_child_mean
'



# 3. Model 8: Anxiety


model8_anx_model <- '

  # mediator model: PP -> SE moderated by child perception and childhood norms
  SEgeneral ~ a1*pp_z +
               a2*child_perception_z +
               a3*pp_x_child +
               a4*norms_childhood_z +
               a5*pp_x_norms +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual

  # outcome model
  anxiety_score ~ b*SEgeneral +
                  c_prime*pp_z +
                  age_anx*current_age_z +
                  t1_anx*trauma_oneoff_nonsexual +
                  t2_anx*trauma_oneoff_sexual +
                  t3_anx*trauma_ongoing_nonsexual +
                  t4_anx*trauma_ongoing_sexual

  # conditional indirect effects for child perception at -1, 0, +1 SD
  # holding childhood norms at mean
  indirect_anx_child_low := (a1 + a3*(-1) + a5*0)*b
  indirect_anx_child_mean := (a1 + a3*0 + a5*0)*b
  indirect_anx_child_high := (a1 + a3*(1) + a5*0)*b

  # conditional indirect effects for childhood norms at -1, 0, +1 SD
  # holding child perception at mean
  indirect_anx_norms_low := (a1 + a3*0 + a5*(-1))*b
  indirect_anx_norms_mean := (a1 + a3*0 + a5*0)*b
  indirect_anx_norms_high := (a1 + a3*0 + a5*(1))*b

  # indices of moderated mediation
  index_anx_child := a3*b
  index_anx_norms := a5*b

  # total effect at mean moderators
  total_anx_mean := c_prime + indirect_anx_child_mean
'



# 4. Model 8: Post-trauma / PCL


model8_pcl_model <- '

  # mediator model: PP -> SE moderated by child perception and childhood norms
  SEgeneral ~ a1*pp_z +
               a2*child_perception_z +
               a3*pp_x_child +
               a4*norms_childhood_z +
               a5*pp_x_norms +
               age_se*current_age_z +
               t1_se*trauma_oneoff_nonsexual +
               t2_se*trauma_oneoff_sexual +
               t3_se*trauma_ongoing_nonsexual +
               t4_se*trauma_ongoing_sexual

  # outcome model
  post_trauma_score ~ b*SEgeneral +
                      c_prime*pp_z +
                      age_pcl*current_age_z +
                      t1_pcl*trauma_oneoff_nonsexual +
                      t2_pcl*trauma_oneoff_sexual +
                      t3_pcl*trauma_ongoing_nonsexual +
                      t4_pcl*trauma_ongoing_sexual

  # conditional indirect effects for child perception at -1, 0, +1 SD
  # holding childhood norms at mean
  indirect_pcl_child_low := (a1 + a3*(-1) + a5*0)*b
  indirect_pcl_child_mean := (a1 + a3*0 + a5*0)*b
  indirect_pcl_child_high := (a1 + a3*(1) + a5*0)*b

  # conditional indirect effects for childhood norms at -1, 0, +1 SD
  # holding child perception at mean
  indirect_pcl_norms_low := (a1 + a3*0 + a5*(-1))*b
  indirect_pcl_norms_mean := (a1 + a3*0 + a5*0)*b
  indirect_pcl_norms_high := (a1 + a3*0 + a5*(1))*b

  # indices of moderated mediation
  index_pcl_child := a3*b
  index_pcl_norms := a5*b

  # total effect at mean moderators
  total_pcl_mean := c_prime + indirect_pcl_child_mean
'



# 5. Fit the three Model 8 models


fit_model8_dep <- sem(
  model8_dep_model,
  data = data_model8,
  missing = "fiml",
  estimator = "MLR"
)

fit_model8_anx <- sem(
  model8_anx_model,
  data = data_model8,
  missing = "fiml",
  estimator = "MLR"
)

fit_model8_pcl <- sem(
  model8_pcl_model,
  data = data_model8,
  missing = "fiml",
  estimator = "MLR"
)



# 6. Full summaries


summary(
  fit_model8_dep,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

summary(
  fit_model8_anx,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

summary(
  fit_model8_pcl,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)



# 7. Fit measures only


fitMeasures(
  fit_model8_dep,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_model8_anx,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)

fitMeasures(
  fit_model8_pcl,
  c("chisq.scaled", "df.scaled", "pvalue.scaled",
    "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
)



# 8. Extract all paths and defined effects


# Depression
parameterEstimates(
  fit_model8_dep,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))

# Anxiety
parameterEstimates(
  fit_model8_anx,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))

# Post-trauma
parameterEstimates(
  fit_model8_pcl,
  standardized = TRUE
) %>%
  filter(op %in% c("~", ":="))



# 9. R-squared values


inspect(fit_model8_dep, "r2")
inspect(fit_model8_anx, "r2")
inspect(fit_model8_pcl, "r2")



# 10. Combined output tables


model8_fits <- list(
  depression = fit_model8_dep,
  anxiety = fit_model8_anx,
  post_trauma = fit_model8_pcl
)

# Fit indices table
model8_fit_measures <- map_dfr(
  model8_fits,
  ~ fitMeasures(
    .x,
    c("chisq.scaled", "df.scaled", "pvalue.scaled",
      "cfi.robust", "tli.robust", "rmsea.robust", "srmr")
  ) %>%
    as.data.frame() %>%
    t() %>%
    as.data.frame(),
  .id = "outcome"
)

model8_fit_measures

# Main paths, moderation effects, conditional indirect effects, and total effects
model8_paths <- map_dfr(
  model8_fits,
  ~ parameterEstimates(.x, standardized = TRUE) %>%
    filter(op %in% c("~", ":=")),
  .id = "outcome"
)

model8_paths

# R-squared table
model8_r2 <- map_dfr(
  model8_fits,
  ~ inspect(.x, "r2") %>%
    as.data.frame() %>%
    rownames_to_column("variable"),
  .id = "outcome"
)

model8_r2



####Testing whether the associations are any different?

library(dplyr)
library(lavaan)

# ============================================================
# PAIRWISE COMPARISON OF PP AND SELF-ESTEEM EFFECTS
# ACROSS DEPRESSION, ANXIETY, AND POST-TRAUMA
# ============================================================

# Standardize outcomes and self-esteem
data_model7 <- data_model7 %>%
  mutate(
    depression_z = as.numeric(scale(depression_score)),
    anxiety_z = as.numeric(scale(anxiety_score)),
    post_trauma_z = as.numeric(scale(post_trauma_score)),
    SE_z = as.numeric(scale(SEgeneral))
  )

# Specify joint SEM
comparison_model <- '

  # Depression
  depression_z ~ se_dep*SE_z +
                 pp_dep*pp_z +
                 age_dep*current_age_z +
                 t1_dep*trauma_oneoff_nonsexual +
                 t2_dep*trauma_oneoff_sexual +
                 t3_dep*trauma_ongoing_nonsexual +
                 t4_dep*trauma_ongoing_sexual

  # Anxiety
  anxiety_z ~ se_anx*SE_z +
              pp_anx*pp_z +
              age_anx*current_age_z +
              t1_anx*trauma_oneoff_nonsexual +
              t2_anx*trauma_oneoff_sexual +
              t3_anx*trauma_ongoing_nonsexual +
              t4_anx*trauma_ongoing_sexual

  # Post-trauma
  post_trauma_z ~ se_pcl*SE_z +
                  pp_pcl*pp_z +
                  age_pcl*current_age_z +
                  t1_pcl*trauma_oneoff_nonsexual +
                  t2_pcl*trauma_oneoff_sexual +
                  t3_pcl*trauma_ongoing_nonsexual +
                  t4_pcl*trauma_ongoing_sexual

  # Correlated residuals between psychopathology outcomes
  depression_z ~~ anxiety_z
  depression_z ~~ post_trauma_z
  anxiety_z ~~ post_trauma_z

  # ========================================================
  # PAIRWISE DIFFERENCES: PHYSICAL PUNISHMENT
  # ========================================================

  pp_dep_vs_anx := pp_dep - pp_anx
  pp_dep_vs_pcl := pp_dep - pp_pcl
  pp_anx_vs_pcl := pp_anx - pp_pcl

  # ========================================================
  # PAIRWISE DIFFERENCES: SELF-ESTEEM
  # ========================================================

  se_dep_vs_anx := se_dep - se_anx
  se_dep_vs_pcl := se_dep - se_pcl
  se_anx_vs_pcl := se_anx - se_pcl
'

# Fit model
fit_comparison <- sem(
  comparison_model,
  data = data_model7,
  estimator = "MLR",
  missing = "fiml"
)

# Full model output
summary(
  fit_comparison,
  standardized = TRUE,
  fit.measures = TRUE,
  rsquare = TRUE
)

# ============================================================
# PRINT ONLY THE SIX PAIRWISE TESTS
# ============================================================

pairwise_tests <- parameterEstimates(
  fit_comparison,
  standardized = TRUE,
  ci = TRUE
) %>%
  filter(op == ":=") %>%
  select(
    comparison = lhs,
    estimate = est,
    SE = se,
    z = z,
    p = pvalue,
    CI_lower = ci.lower,
    CI_upper = ci.upper
  )

print(pairwise_tests)

