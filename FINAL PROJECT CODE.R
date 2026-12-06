# import dataset
library(readxl)
loneliness_survey <- read_xlsx("ATP W154.xlsx")
View(loneliness_survey)
library(survey)


####------------------------preview dataset / cleaning ---------------------####

library(tidyverse)
dim(loneliness_survey) #6204 rows, 163 columns

glimpse(loneliness_survey)

names(loneliness_survey) # gives all column names

# make a clean copy to edit
loneliness_clean <- loneliness_survey

# making a smaller dataset with main variables of interest
loneliness_focused_dataset <- loneliness_clean |>
  select(
    QKEY, # unique respondent identification number
    
    FEELMOD_a_W154, # how often respondent feels lonely or isolated (options 1,2,3,4,5,99)
    
    CLOSEFRI_W154, # number of close friends outside of family (options 1,2,3,99)
    
    COMMFRI_a_W154, # frequency of phone or video chats with close friends (options 1,2,3,4,5,6,99)
    COMMFRI_b_W154, # frequency of text messaging with close friends (options 1,2,3,4,5,6,99)
    COMMFRI_c_W154, # frequency of seeing close friends in person (options 1,2,3,4,5,6,99)
    COMMFRI_d_W154, # frequency of interacting with close friends on social media (options 1,2,3,4,5,6,99)
    
    EMOSUPPFAM_a_W154, # likelihood of turning to spouse or partner for emotional support (options 1,2,3,4,5,6,99) ... 6 is does not apply to me
    EMOSUPPFAM_b_W154, # likelihood of turning to mother for emotional support (options 1,2,3,4,5,6,99)... 6 is does not apply to me
    EMOSUPPFAM_c_W154, # likelihood of turning to father for emotional support (options 1,2,3,4,5,6,99)... 6 is does not apply to me
    EMOSUPPFAM_d_W154, # likelihood of turning to other family members for emotional support (options 1,2,3,4,5,6,99)... 6 is does not apply to me
    
    EMOSUPPOTH_a_W154, # likelihood of turning to a friend for emotional support (options 1,2,3,4,5,99)
    EMOSUPPOTH_b_W154, # likelihood of turning to online platforms or communities for emotional support (options 1,2,3,4,5,99)
    EMOSUPPOTH_c_W154, # likelihood of turning to a mental-health professional for emotional support (options 1,2,3,4,5,99)
    
    F_AGECAT, # age category (options 1,2,3,4,99)
    F_RACETHNMOD, # race and ethnicity category (options 1,2,3,4,5,99)
    F_GENDER, # gender (options 1,2,3,99)
    F_CREGION, # Census region (options 1,2,3,4)
    F_MARITAL, # marital status (options 1,2,3,4,5,6,99)
    
    WEIGHT_W154 # survey weight with values ranging approximately from 0.0667 to 3.6803
  )

glimpse(loneliness_focused_dataset)

dim(loneliness_focused_dataset) # 20 variables for now


#missing values within each column
missing_summary <- data.frame(
  missing_count = colSums(is.na(loneliness_focused_dataset)),
  missing_percent = colMeans(is.na(loneliness_focused_dataset)) * 100
) |>
  arrange(desc(missing_percent))

missing_summary

# missingness explained for variables:
# different communication types w/ friends - people who did not have friends did not get asked these Q's
# region variable... maybe just didn't answer?


# replacing 99 code as missing values where appropriate
for(col in names(loneliness_focused_dataset)) {
  # Skip the ID and weight variables
  if(col %in% c("QKEY", "WEIGHT_W154")) {
    next
  }
  if(any(loneliness_focused_dataset[[col]] == 99, na.rm = TRUE)) {
    loneliness_focused_dataset[[col]][
      loneliness_focused_dataset[[col]] == 99
    ] <- NA
  }
}

# marking 6 as NA in family support variables - 6 means "This doesn't apply to me"
family_support_variables <- c(
  "EMOSUPPFAM_a_W154",
  "EMOSUPPFAM_b_W154",
  "EMOSUPPFAM_c_W154",
  "EMOSUPPFAM_d_W154"
)

for(col in family_support_variables) {
  if(any(loneliness_focused_dataset[[col]] == 6, na.rm = TRUE)) {
    loneliness_focused_dataset[[col]][
      loneliness_focused_dataset[[col]] == 6
    ] <- NA
  }
}

# checking making sure 99's are gone
sum(loneliness_focused_dataset == 99, na.rm = TRUE) #only one left which is for the QKEY as expected

# making sure 6's are gone in family support variables
sum(loneliness_focused_dataset[family_support_variables] == 6, na.rm = TRUE)

# re-run to check for all missing values again
missing_summary <- data.frame(
  missing_count = colSums(is.na(loneliness_focused_dataset)),
  missing_percent = colMeans(is.na(loneliness_focused_dataset)) * 100
) |>
  arrange(desc(missing_percent))

missing_summary

# checking for duplicates
sum(duplicated(loneliness_focused_dataset$QKEY))

# relabeling the coded variables into readable categories
loneliness_focused_dataset <- loneliness_focused_dataset |>
  mutate(
    # -------------------------outcome variable-------------------------
    # loneliness
    FEELMOD_a_W154 = factor(
      FEELMOD_a_W154,
      levels = c(1, 2, 3, 4, 5),
      labels = c(
        "All of the time",
        "Most of the time",
        "Sometimes",
        "Hardly ever",
        "Never"
      )
    ),
    
    #-------------------------social connection-------------------------
    
    # Number of close friends outside of family
    CLOSEFRI_W154 = factor(
      CLOSEFRI_W154,
      levels = c(1, 2, 3),
      labels = c(
        "One close friend",
        "More than one close friend",
        "No close friends"
      )
    ),
    
    
    # Frequency of talking on phone or video chat with close friends
    COMMFRI_a_W154 = factor(
      COMMFRI_a_W154,
      levels = c(1, 2, 3, 4, 5, 6),
      labels = c(
        "At least once a day",
        "A few times a week",
        "A few times a month",
        "Once a month",
        "Less than once a month",
        "Never"
      )
    ),
    
    
    # Frequency of sending text messages to close friends
    COMMFRI_b_W154 = factor(
      COMMFRI_b_W154,
      levels = c(1, 2, 3, 4, 5, 6),
      labels = c(
        "At least once a day",
        "A few times a week",
        "A few times a month",
        "Once a month",
        "Less than once a month",
        "Never"
      )
    ),
    
    
    # Frequency of seeing close friends in person
    COMMFRI_c_W154 = factor(
      COMMFRI_c_W154,
      levels = c(1, 2, 3, 4, 5, 6),
      labels = c(
        "At least once a day",
        "A few times a week",
        "A few times a month",
        "Once a month",
        "Less than once a month",
        "Never"
      )
    ),
    
    
    # Frequency of interacting with close friends on social media
    COMMFRI_d_W154 = factor(
      COMMFRI_d_W154,
      levels = c(1, 2, 3, 4, 5, 6),
      labels = c(
        "At least once a day",
        "A few times a week",
        "A few times a month",
        "Once a month",
        "Less than once a month",
        "Never"
      )
    ),
    
    
    #-------------------------family emotional support-------------------------
    
    # Likelihood of turning to spouse or partner for emotional support
    EMOSUPPFAM_a_W154 = factor(
      EMOSUPPFAM_a_W154,
      levels = c(1, 2, 3, 4, 5),
      labels = c(
        "Extremely likely",
        "Very likely",
        "Somewhat likely",
        "Not too likely",
        "Not at all likely"
      )
    ),
    
    
    # Likelihood of turning to mother for emotional support
    EMOSUPPFAM_b_W154 = factor(
      EMOSUPPFAM_b_W154,
      levels = c(1, 2, 3, 4, 5),
      labels = c(
        "Extremely likely",
        "Very likely",
        "Somewhat likely",
        "Not too likely",
        "Not at all likely"
      )
    ),
    
    
    # Likelihood of turning to father for emotional support
    EMOSUPPFAM_c_W154 = factor(
      EMOSUPPFAM_c_W154,
      levels = c(1, 2, 3, 4, 5),
      labels = c(
        "Extremely likely",
        "Very likely",
        "Somewhat likely",
        "Not too likely",
        "Not at all likely"
      )
    ),
    
    
    # Likelihood of turning to other family members for emotional support
    EMOSUPPFAM_d_W154 = factor(
      EMOSUPPFAM_d_W154,
      levels = c(1, 2, 3, 4, 5),
      labels = c(
        "Extremely likely",
        "Very likely",
        "Somewhat likely",
        "Not too likely",
        "Not at all likely"
      )
    ),
    
    
    #-------------------------other emotional support-------------------------
    
    # Likelihood of turning to a friend for emotional support
    EMOSUPPOTH_a_W154 = factor(
      EMOSUPPOTH_a_W154,
      levels = c(1, 2, 3, 4, 5),
      labels = c(
        "Extremely likely",
        "Very likely",
        "Somewhat likely",
        "Not too likely",
        "Not at all likely"
      )
    ),
    
    
    # Likelihood of turning to online platforms or communities
    EMOSUPPOTH_b_W154 = factor(
      EMOSUPPOTH_b_W154,
      levels = c(1, 2, 3, 4, 5),
      labels = c(
        "Extremely likely",
        "Very likely",
        "Somewhat likely",
        "Not too likely",
        "Not at all likely"
      )
    ),
    
    
    # Likelihood of turning to a mental-health professional
    EMOSUPPOTH_c_W154 = factor(
      EMOSUPPOTH_c_W154,
      levels = c(1, 2, 3, 4, 5),
      labels = c(
        "Extremely likely",
        "Very likely",
        "Somewhat likely",
        "Not too likely",
        "Not at all likely"
      )
    ),
    
    
    #-------------------------grouping variables-------------------------
    
    # Age category
    F_AGECAT = factor(
      F_AGECAT,
      levels = c(1, 2, 3, 4),
      labels = c(
        "18-29",
        "30-49",
        "50-64",
        "65+"
      )
    ),
    
    
    # Race and ethnicity
    F_RACETHNMOD = factor(
      F_RACETHNMOD,
      levels = c(1, 2, 3, 4, 5),
      labels = c(
        "White non-Hispanic",
        "Black non-Hispanic",
        "Hispanic",
        "Other",
        "Asian non-Hispanic"
      )
    ),
    
    
    # Gender
    F_GENDER = factor(
      F_GENDER,
      levels = c(1, 2, 3),
      labels = c(
        "Man",
        "Woman",
        "In some other way"
      )
    ),
    
    
    # Census region
    F_CREGION = factor(
      F_CREGION,
      levels = c(1, 2, 3, 4),
      labels = c(
        "Northeast",
        "Midwest",
        "South",
        "West"
      )
    ),
    
    
    # Marital status
    F_MARITAL = factor(
      F_MARITAL,
      levels = c(1, 2, 3, 4, 5, 6),
      labels = c(
        "Married",
        "Living with a partner",
        "Divorced",
        "Separated",
        "Widowed",
        "Never been married"
      )
    )
  )


summary(loneliness_focused_dataset) #double checking code changes

#WEIGHT_W154 showed up as character in summary so we double check before changing to numeric
head(loneliness_focused_dataset$WEIGHT_W154)

#changing to numeric
loneliness_focused_dataset$WEIGHT_W154 <-
  as.numeric(loneliness_focused_dataset$WEIGHT_W154)

#check weight variable summary
summary(loneliness_focused_dataset$WEIGHT_W154)

#double check no missing values in weight variable
sum(is.na(loneliness_focused_dataset$WEIGHT_W154))

#recheck missing values on all variables after relabeling variables
final_missing_summary <- data.frame(
  missing_count = colSums(is.na(loneliness_focused_dataset)),
  missing_percent =
    colMeans(is.na(loneliness_focused_dataset)) * 100
) |>
  arrange(desc(missing_percent))

final_missing_summary

# making binary loneliness variable
loneliness_focused_dataset <- loneliness_focused_dataset |>
  mutate(
    # Numeric version for analysis
    lonely_binary = case_when(
      FEELMOD_a_W154 %in% c(
        "All of the time",
        "Most of the time"
      ) ~ 1,
      
      FEELMOD_a_W154 %in% c(
        "Sometimes",
        "Hardly ever",
        "Never"
      ) ~ 0,
      
      TRUE ~ NA_real_
    ),
    
    # Labeled version for graphs
    lonely_binary_label = factor(
      lonely_binary,
      levels = c(0, 1),
      labels = c(
        "Not frequently lonely",
        "Frequently lonely"
      )
    )
  )

glimpse(loneliness_focused_dataset)

# Create survey design
survey_design <- svydesign(ids = ~1, weights = ~WEIGHT_W154,
                           data = loneliness_focused_dataset
)

####------------------- Exploratory Data Analysis -------------------####

# ----------- looking at lonely_binary_label distribution----------------#
# check number of missing loneliness responses
sum(
  is.na(loneliness_focused_dataset$lonely_binary_label)
)

# create distribution summary
loneliness_distribution <- loneliness_focused_dataset |>
  filter(!is.na(lonely_binary_label)) |>
  group_by(lonely_binary_label) |>
  summarise(
    sample_size = n(),
    weighted_count = sum(WEIGHT_W154),
    .groups = "drop"
  ) |>
  mutate(
    unweighted_percent = (
      sample_size / sum(sample_size)
    ) * 100,
    
    weighted_percent = (
      weighted_count / sum(weighted_count)
    ) * 100
  )

loneliness_distribution
# 84.3% weighted not frequently lonely, 15.7% weighted frequently lonely

# bar chart - unweighted counts
ggplot(
  loneliness_distribution,
  aes(
    x = lonely_binary_label,
    y = sample_size,
    fill = lonely_binary_label
  )
) +
  geom_col() +
  geom_text(
    aes(
      label = scales::comma(sample_size)
    ),
    vjust = -0.4
  ) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.1))
  ) +
  labs(
    title = "Number of Respondents by Loneliness Status",
    subtitle = "Unweighted survey counts",
    x = NULL,
    y = "Number of respondents"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none"
  )

# bar chart - weighted % 
ggplot(loneliness_distribution, aes(x = lonely_binary_label, 
                                    y = weighted_percent, 
                                    fill = lonely_binary_label)) + 
  geom_col(fill = "#A2CD5A") + 
  geom_text(
    aes(label = paste0(round(weighted_percent, 1), "%")), 
    vjust = -0.4
  ) + 
  scale_y_continuous(
    labels = scales::label_percent(scale = 1), 
    expand = expansion(mult = c(0, 0.1))
  ) + 
  labs(
    title = "Figure 1: Frequency of Loneliness Among U.S. Adults (%)", 
    subtitle = "Weighted to better represent U.S. adults", 
    x = NULL, 
    y = "Weighted percentage"
  ) + 
  theme_minimal() + 
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )


# -------------- loneliness across different demographic groups---------------#
# -------- gender

# Chi-square Test to Check Association
chi_gender <- svychisq(~lonely_binary + F_GENDER, design = survey_design)
chi_gender
round(chi_gender$p.value, 5)
# There is a statistically significant association between lonely and gender (p = 0.009)


loneliness_by_gender <- loneliness_focused_dataset |>
  filter(
    !is.na(F_GENDER),
    !is.na(lonely_binary)
  ) |>
  group_by(F_GENDER) |>
  summarise(
    sample_size = n(),
    weighted_percent_lonely = weighted.mean(
      lonely_binary,
      WEIGHT_W154
    ) * 100,
    .groups = "drop"
  )

loneliness_by_gender


# bar chart - weighted %
ggplot(
  loneliness_by_gender,
  aes(
    x = F_GENDER,
    y = weighted_percent_lonely,
    fill = F_GENDER
  )
) +
  geom_col() +
  geom_text(
    aes(label = paste0(round(weighted_percent_lonely, 1), "%")),
    vjust = -0.4
  ) +
  labs(
    title = "Frequent Loneliness by Gender",
    x = "Gender",
    y = "Weighted percent frequently lonely"
  ) +
  scale_fill_manual(values = c("#A2CD5A", "#6E8B3D", "#556B2F")) + 
  scale_y_continuous(
    labels = scales::label_percent(scale = 1),
    limits = c(
      0,
      max(loneliness_by_gender$weighted_percent_lonely) + 5
    )
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

loneliness_focused_dataset |>
  count(F_GENDER, lonely_binary_label) # in some other way has a small sample size

# women & men both somewhat equal, other genders are much higher, at 39% being frequently lonely


# ------- race/ethnicity 

# Chi-square Test to Check Association
chi_race <- svychisq(~lonely_binary + F_RACETHNMOD, design = survey_design)
chi_race
round(chi_race$p.value, 5)
# There is a statistically significant association between lonely and race (p = 0)

loneliness_by_race <- loneliness_focused_dataset |>
  filter(
    !is.na(F_RACETHNMOD),
    !is.na(lonely_binary)
  ) |>
  group_by(F_RACETHNMOD) |>
  summarise(
    sample_size = n(),
    weighted_percent_lonely = weighted.mean(
      lonely_binary,
      WEIGHT_W154
    ) * 100,
    .groups = "drop"
  )

loneliness_by_race

# bar chart ()
ggplot(
  loneliness_by_race,
  aes(
    x = reorder(F_RACETHNMOD, weighted_percent_lonely),
    y = weighted_percent_lonely,
    fill = F_RACETHNMOD
  )
) +
  geom_col(fill = "#6E8B3D") +
  geom_text(
    aes(label = paste0(round(weighted_percent_lonely, 1), "%")),
    vjust = -0.4
  ) +
  labs(
    title = "Figure 2: Frequent Loneliness by Race and Ethnicity (%)",
    x = "Race and ethnicity",
    y = "Weighted percent frequently lonely"
  ) +
  scale_y_continuous(
    labels = scales::label_percent(scale = 1),
    limits = c(
      0,
      max(loneliness_by_race$weighted_percent_lonely) + 5
    )
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", hjust = 0.5)
    
  )
# black non-hispanic and Other are the highest frequent loneliness


# ---------- region 

# Chi-square Test to Check Association
chi_region <- svychisq(~lonely_binary + F_CREGION, design = survey_design)
chi_region
# There is not a statistically significant association between lonely and region
# (p = 0.746)

loneliness_by_region <- loneliness_focused_dataset |>
  filter(
    !is.na(F_CREGION),
    !is.na(lonely_binary)
  ) |>
  group_by(F_CREGION) |>
  summarise(
    sample_size = n(),
    weighted_percent_lonely = weighted.mean(
      lonely_binary,
      WEIGHT_W154
    ) * 100,
    .groups = "drop"
  )

loneliness_by_region

# bar chart - weighted %
ggplot(
  loneliness_by_region,
  aes(
    x = F_CREGION,
    y = weighted_percent_lonely,
    fill = F_CREGION
  )
) +
  geom_col() +
  geom_text(
    aes(label = paste0(round(weighted_percent_lonely, 1), "%")),
    vjust = -0.4
  ) +
  labs(
    title = "Frequent Loneliness by U.S. Census Region",
    x = "Census region",
    y = "Weighted percent frequently lonely"
  ) +
  scale_fill_manual(values = c("#CAFF70", "#BCEE68", "#A2CD5A", "#6E8B3D", "#556B2F")) + 
  scale_y_continuous(
    labels = scales::label_percent(scale = 1),
    limits = c(
      0,
      max(loneliness_by_region$weighted_percent_lonely) + 5
    )
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", hjust = 0.5)
  )
# very similar loneliness by region, all within 1.6% in difference


# ---------- marital status 
# Chi-square Test to Check Association
chi_marital <- svychisq(~lonely_binary + F_MARITAL, design = survey_design)
chi_marital
# There is statistically significant association between lonely and marital
# status (p < 0.001)

loneliness_by_marital <- loneliness_focused_dataset |>
  filter(
    !is.na(F_MARITAL),
    !is.na(lonely_binary)
  ) |>
  group_by(F_MARITAL) |>
  summarise(
    sample_size = n(),
    weighted_percent_lonely = weighted.mean(
      lonely_binary,
      WEIGHT_W154
    ) * 100,
    .groups = "drop"
  )

loneliness_by_marital

# bar chart - weighted %
ggplot(
  loneliness_by_marital,
  aes(
    x = F_MARITAL,
    y = weighted_percent_lonely,
    fill = F_MARITAL
  )
) +
  geom_col() +
  geom_text(
    aes(label = paste0(round(weighted_percent_lonely, 1), "%")),
    vjust = -0.4
  ) +
  labs(
    title = "Frequent Loneliness by Marital Status",
    x = "Marital Status",
    y = "Weighted percent frequently lonely"
  ) +
  scale_fill_manual(values = c("#CAFF70", "#BCEE68", "#A2CD5A", "#6E8B3D", "#556B2F", "#556c5c")) +
  scale_y_continuous(
    labels = scales::label_percent(scale = 1),
    limits = c(
      0,
      max(loneliness_by_marital$weighted_percent_lonely) + 5
    )
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

#----------------- close-friend availability & loneliness ---------------------#

# Chi-square Test to Check Association
chi_friend <- svychisq(~lonely_binary + CLOSEFRI_W154, design = survey_design)
chi_friend
round(chi_friend$p.value, 5)

round(svytable(~CLOSEFRI_W154 + lonely_binary_label, design = survey_design) |> prop.table(margin = 1) * 100, digits = 1)

loneliness_focused_dataset |>
  filter(
    !is.na(CLOSEFRI_W154),
    !is.na(lonely_binary_label)
  ) |>
  ggplot(
    aes(
      x = factor(
        CLOSEFRI_W154,
        levels = c(
          "No close friends",
          "One close friend",
          "More than one close friend"
        )
      ),
      fill = lonely_binary_label,
      weight = WEIGHT_W154
    )
  ) +
  geom_bar(position = "fill") +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  scale_fill_manual(
    values = c(
      "Not frequently lonely" = "#A2CD5A",
      "Frequently lonely" = "#556B2F"
    )
  ) +
  labs(
    title = "Figure 4: Frequent Loneliness by Number of Close Friends (%)",
    x = "Number of close friends",
    y = "Weighted percentage",
    fill = "Loneliness status"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

#----------------- in-person communication & loneliness ---------------------#

# Chi-square Test to Check Association
chi_irl <- svychisq(~lonely_binary + COMMFRI_c_W154, design = survey_design)
chi_irl
round(chi_irl$p.value, 5)


loneliness_focused_dataset |>
  filter(
    !is.na(COMMFRI_c_W154),
    !is.na(lonely_binary_label)
  ) |>
  ggplot(
    aes(
      x = COMMFRI_c_W154,
      fill = lonely_binary_label,
      weight = WEIGHT_W154
    )
  ) +
  geom_bar(position = "fill") +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  scale_fill_manual(
    values = c(
      "Not frequently lonely" = "#A2CD5A",
      "Frequently lonely" = "#556B2F"
    )
  ) +
  labs(
    title = "Figure 5: Frequent Loneliness by In-Person Contact with Close Friends (%)",
    x = "Frequency of in-person contact",
    y = "Weighted percentage",
    fill = "Loneliness status"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

#----------------- friend emotional support & loneliness ---------------------#

# Chi-square Test to Check Association
chi_emo_friend <- svychisq(~lonely_binary + EMOSUPPOTH_a_W154, design = survey_design)
chi_emo_friend
round(chi_emo_friend$p.value, 5)

loneliness_focused_dataset |>
  filter(
    !is.na(EMOSUPPOTH_a_W154),
    !is.na(lonely_binary_label)
  ) |>
  ggplot(
    aes(
      x = EMOSUPPOTH_a_W154,
      fill = lonely_binary_label,
      weight = WEIGHT_W154
    )
  ) +
  geom_bar(position = "fill") +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  scale_fill_manual(
    values = c(
      "Not frequently lonely" = "#A2CD5A",
      "Frequently lonely" = "#556B2F"
    )
  ) +
  labs(
    title = "Figure 7: Frequent Loneliness by Likelihood of\nTurning to Friends for Emotional Support (%)",
    x = "Likeliness of turning to friends",
    y = "Weighted percentage",
    fill = "Loneliness status"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5)
  )


#----------------- other family emotional support & loneliness ---------------------#

# Chi-square Test to Check Association
chi_emo_othfam <- svychisq(~lonely_binary + EMOSUPPFAM_d_W154, design = survey_design)
chi_emo_othfam
round(chi_emo_othfam$p.value, 5)


loneliness_focused_dataset |>
  filter(
    !is.na(EMOSUPPFAM_d_W154),
    !is.na(lonely_binary_label)
  ) |>
  ggplot(
    aes(
      x = EMOSUPPFAM_d_W154,
      fill = lonely_binary_label,
      weight = WEIGHT_W154
    )
  ) +
  geom_bar(position = "fill") +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  scale_fill_manual(
    values = c(
      "Not frequently lonely" = "#A2CD5A",
      "Frequently lonely" = "#556B2F"
    )
  ) +
  labs(
    title = "Frequent Loneliness by Likelihood of Turning to Other Family Members for Emotional Support",
    x = "Likelihood of turning to other family",
    y = "Weighted percentage",
    fill = "Loneliness status"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

#----------------- professional emotional support & loneliness ----------------#

# Chi-square Test to Check Association
chi_emo_prof <- svychisq(~lonely_binary_label + EMOSUPPOTH_c_W154, design = survey_design)
chi_emo_prof

round(svytable(~EMOSUPPOTH_c_W154 + lonely_binary_label, design = survey_design) |> prop.table(margin = 1) * 100, digits = 1)


loneliness_focused_dataset |>
  filter(
    !is.na(EMOSUPPOTH_c_W154),
    !is.na(lonely_binary_label)
  ) |>
  ggplot(
    aes(
      x = EMOSUPPOTH_c_W154,
      fill = lonely_binary_label,
      weight = WEIGHT_W154
    )
  ) +
  geom_bar(position = "fill") +
  scale_y_continuous(
    labels = scales::label_percent()
  ) +
  scale_fill_manual(
    values = c(
      "Not frequently lonely" = "#A2CD5A",
      "Frequently lonely" = "#556B2F"
    )
  ) +
  labs(
    title = "Figure 6: Frequent Loneliness by Likelihood of\nTurning to a Mental Health Professional (%)",
    x = "Likelihood of turning to a Mental Health Professional",
    y = "Weighted percentage",
    fill = "Loneliness status"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

#------------------------ loneliness by age ------------------------#

# Chi-square Test to Check Association
chi_age <- svychisq(~lonely_binary + F_AGECAT, design = survey_design)
chi_age
round(chi_age$p.value, 2)

loneliness_by_age <- loneliness_focused_dataset |>
  filter(
    !is.na(F_AGECAT),
    !is.na(lonely_binary)
  ) |>
  group_by(F_AGECAT) |>
  summarise(
    sample_size = n(),
    weighted_percent_lonely = weighted.mean(
      lonely_binary,
      WEIGHT_W154
    ) * 100,
    .groups = "drop"
  )

loneliness_by_age

#bar chart
ggplot(
  loneliness_by_age,
  aes(
    x = F_AGECAT,
    y = weighted_percent_lonely,
    fill = F_AGECAT
  )
) +
  geom_col(fill = "#6E8B3D") +
  geom_text(
    aes(
      label = paste0(
        round(weighted_percent_lonely, 1),
        "%"
      )
    ),
    vjust = -0.4
  ) +
  scale_y_continuous(
    labels = scales::label_percent(scale = 1),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Figure 3: Frequent Loneliness by Age (%)",
    x = "Age category",
    y = "Weighted percent frequently lonely"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold", hjust = 0.5)
  )


# Loneliness by Mother
chi_mother <- svychisq(~lonely_binary + EMOSUPPFAM_b_W154, design = survey_design)
chi_mother
round(chi_mother$p.value, 5)


# Loneliness by Father
chi_father <- svychisq(~lonely_binary + EMOSUPPFAM_c_W154, design = survey_design)
chi_father
round(chi_father$p.value, 5)

# Loneliness by Social Media
chi_online <- svychisq(~lonely_binary + COMMFRI_d_W154, design = survey_design)
chi_online
round(chi_online$p.value, 5)


# Loneliness by Text
chi_text <- svychisq(~lonely_binary + COMMFRI_b_W154, design = survey_design)
chi_text
round(chi_text$p.value, 5)

# Loneliness by Phone/Call
chi_phone <- svychisq(~lonely_binary + COMMFRI_a_W154, design = survey_design)
chi_phone
round(chi_phone$p.value, 5)


### ------------------------- EDA: Chi-square Analyses --------------------###

# Combining EDA Chi Square Analyses to see significance together before going into model
chi_results <- data.frame(
  Variable = c("Lonely x Gender", "Lonely x Race/Ethnicity", "Lonely x Region", "Lonely x Age", 
               "Lonely x Marital Status", "Lonely x Close Friends", "Lonely x Friends Phone", 
               "Lonely x Friends Text", "Lonely x Friends In-person", "Lonely x Online Emo Support",
               "Lonely x Friend Emo Support", "Lonely x Mom Emo Support", "Lonely x Dad Emo Support", 
               "Lonely x Other Family Emo Support"),
  
  Test_Statistic = c(
    chi_gender$statistic,
    chi_race$statistic,
    chi_region$statistic,
    chi_age$statistic,
    chi_marital$statistic,
    chi_friend$statistic,
    chi_phone$statistic,
    chi_text$statistic,
    chi_irl$statistic,
    chi_online$statistic,
    chi_emo_friend$statistic,
    chi_mother$statistic,
    chi_father$statistic,
    chi_emo_othfam$statistic),
  
  P_Value = c(
    chi_gender$p.value,
    chi_race$p.value,
    chi_region$p.value,
    chi_age$p.value,
    chi_marital$p.value,
    chi_friend$p.value,
    chi_phone$p.value,
    chi_text$p.value,
    chi_irl$p.value,
    chi_online$p.value,
    chi_emo_friend$p.value,
    chi_mother$p.value,
    chi_father$p.value,
    chi_emo_othfam$p.value)
)

# Rounded results
chi_results$Test_Statistic <- round(chi_results$Test_Statistic, 3)
chi_results$P_Value <- round(chi_results$P_Value, 3)

# Statistical significance
chi_results$Significant <- ifelse(
  chi_results$P_Value < 0.05,
  "Yes",
  "No")

chi_results


####------------------- pre-regression preparation ---------------------####

library(dplyr)

# preserving option 6 - "Doesn't apply" for consideration during regression for 3
# variables:

loneliness_focused_dataset <- loneliness_focused_dataset |>
  mutate(
    EMOSUPPFAM_d_model = factor(
      loneliness_survey$EMOSUPPFAM_d_W154,
      levels = c(1, 2, 3, 4, 5, 6),
      labels = c(
        "Extremely likely",
        "Very likely",
        "Somewhat likely",
        "Not too likely",
        "Not at all likely",
        "Doesn't apply"
      )
    )
  )

# Preserve "Doesn't apply" as a separate category
# for emotional support from mother and father

loneliness_focused_dataset <- loneliness_focused_dataset |>
  mutate(
    EMOSUPPFAM_b_model = factor(
      loneliness_survey$EMOSUPPFAM_b_W154,
      levels = c(1, 2, 3, 4, 5, 6),
      labels = c(
        "Extremely likely",
        "Very likely",
        "Somewhat likely",
        "Not too likely",
        "Not at all likely",
        "Doesn't apply"
      )
    ),
    
    EMOSUPPFAM_c_model = factor(
      loneliness_survey$EMOSUPPFAM_c_W154,
      levels = c(1, 2, 3, 4, 5, 6),
      labels = c(
        "Extremely likely",
        "Very likely",
        "Somewhat likely",
        "Not too likely",
        "Not at all likely",
        "Doesn't apply"
      )
    ),
    EMOSUPPFAM_d_model = factor(
      loneliness_survey$EMOSUPPFAM_d_W154,
      levels = c(1, 2, 3, 4, 5, 6),
      labels = c(
        "Extremely likely",
        "Very likely",
        "Somewhat likely",
        "Not too likely",
        "Not at all likely",
        "Doesn't apply"
      )
    )
  )

####---------------------- Binary logistic regression----------------------####
#install.packages("survey")
library(survey)

# survey design (includes new variable we just created)
loneliness_design <- svydesign(
  ids = ~1,
  weights = ~WEIGHT_W154,
  data = loneliness_focused_dataset
)

####-------------------- Model 1: Demographics ---------------------------####
model1 <- svyglm(
  lonely_binary ~
    F_GENDER +
    F_RACETHNMOD +
    F_CREGION +
    F_AGECAT,
  design = loneliness_design,
  family = quasibinomial()
)

summary(model1)

# results table with odds ratios for easier interpretation
model1_results <- data.frame(
  Estimate = coef(model1),
  Odds_Ratio = exp(coef(model1)),
  Std_Error = summary(model1)$coefficients[, "Std. Error"],
  P_Value = summary(model1)$coefficients[, 4]
)

# View results
round(model1_results, 4)


# Results table with odds ratios and confidence intervals
model1_results <- data.frame(
  Estimate = coef(model1),
  Odds_Ratio = exp(coef(model1)),
  CI_Lower = exp(confint(model1)[, 1]),
  CI_Upper = exp(confint(model1)[, 2]),
  P_Value = summary(model1)$coefficients[, 4]
)

round(model1_results, 4)

# Conclusions:
# Gender:
# - Women had slightly lower odds of frequent loneliness compared to men
#   (OR = 0.94), but this difference was not statistically significant (p = 0.478).
# - Respondents identifying their gender in some other way had higher estimated
#   odds of loneliness (OR = 2.35), but the result was not statistically
#   significant (p = 0.074).The wide confidence interval for this group (0.92–6.02) suggests
#   considerable uncertainty, potentially due to the small sample size.

# Race/Ethnicity:
# - Black non-Hispanic respondents had approximately 49.3% higher odds of
#   frequent loneliness compared to White non-Hispanic respondents
#   (OR = 1.49, 95% CI: 1.17–1.91, p = 0.001).
# - Asian non-Hispanic respondents had approximately 36.9% lower odds of
#   frequent loneliness compared to White non-Hispanic respondents
#   (OR = 0.63, 95% CI: 0.43–0.93, p = 0.018).
# - Hispanic respondents and those in the Other race/ethnicity category
#   did not show statistically significant differences from White respondents.

# Geographic Region:
# - No statistically significant differences in frequent loneliness were
#   found between the Midwest, South, or West compared to the Northeast.
# - All regional confidence intervals included 1, indicating insufficient
#   evidence of regional differences after adjusting for other demographics.

# Age:
# - Adults ages 50–64 had approximately 58.6% lower odds of frequent
#   loneliness compared to adults ages 18–29
#   (OR = 0.41, 95% CI: 0.31–0.55, p < 0.001).
# - Adults ages 65+ had approximately 78.9% lower odds of frequent
#   loneliness compared to adults ages 18–29
#   (OR = 0.21, 95% CI: 0.15–0.30, p < 0.001).
# - Adults ages 30–49 did not differ significantly from adults ages 18–29.
# - Overall, older adults (particularly ages 50+) had substantially lower
#   odds of frequent loneliness than the youngest age group.

# Overall Conclusions:
# - Age and certain race/ethnicity categories showed statistically significant
#   associations with frequent loneliness after adjusting for other demographics.
# - Gender and geographic region did not show statistically significant
#   differences in the individual comparisons examined.
# - Age showed some of the strongest associations with frequent loneliness,
#   particularly among adults ages 65 and older.
# - These results establish a demographic baseline for examining whether
#   social connection and emotional support help account for differences
#   in loneliness across demographic groups.



####---------------------- Model 2: adding marital status -------------------####
model2 <- svyglm(
  lonely_binary ~
    F_GENDER +
    F_RACETHNMOD +
    F_CREGION +
    F_AGECAT +
    F_MARITAL,
  design = loneliness_design,
  family = quasibinomial()
)

summary(model2)

# results table with odds ratios for easier interpretation
model2_results <- data.frame(
  Estimate = coef(model2),
  Odds_Ratio = exp(coef(model2)),
  Std_Error = summary(model2)$coefficients[, "Std. Error"],
  P_Value = summary(model2)$coefficients[, 4]
)

# View results
round(model2_results, 4)


# Results table with odds ratios and confidence intervals
model2_results <- data.frame(
  Estimate = coef(model2),
  Odds_Ratio = exp(coef(model2)),
  CI_Lower = exp(confint(model2)[, 1]),
  CI_Upper = exp(confint(model2)[, 2]),
  P_Value = summary(model2)$coefficients[, 4]
)

round(model2_results, 4)

# conclusions:
# Gender:
# - Neither women nor respondents identifying in some other way showed
#   statistically significant differences in loneliness compared to men.
# - The estimated odds ratios for gender remained relatively similar
#   to Model 1.

# Race/Ethnicity:
# - Black non-Hispanic respondents had approximately 23% higher estimated
#   odds of frequent loneliness compared to White non-Hispanic respondents
#   (OR = 1.23, 95% CI: 0.95–1.59, p = 0.109).
# - This is a decrease from the 49.3% higher odds observed in Model 1.
# - The association is no longer statistically significant after adding
#   marital status.
# - Asian non-Hispanic respondents continued to have significantly lower
#   odds of frequent loneliness compared to White non-Hispanic respondents
#   (OR = 0.63, 95% CI: 0.43–0.91, p = 0.015).
# - Hispanic and Other racial/ethnic groups did not show statistically
#   significant differences compared to White non-Hispanic respondents.

# Geographic Region:
# - No statistically significant differences in frequent loneliness
#   were found between the Midwest, South, or West compared to
#   the Northeast.
# - This is consistent with the findings from Model 1.

# Age:
# - Adults ages 50–64 had approximately 43.9% lower odds of frequent
#   loneliness compared to adults ages 18–29 (OR = 0.56, p < 0.001).
# - Adults ages 65+ had approximately 76.6% lower odds of frequent
#   loneliness compared to adults ages 18–29 (OR = 0.23, p < 0.001).
# - Both associations remained statistically significant after
#   accounting for marital status.
# - Adults ages 30–49 did not differ significantly from ages 18–29.

# Marital Status:
# - All marital status categories had significantly higher odds of
#   frequent loneliness compared to married respondents (p < 0.001).
# - Living with a partner: OR = 2.13 (95% CI: 1.58–2.87).
# - Divorced: OR = 2.89 (95% CI: 2.05–4.06).
# - Separated: OR = 3.58 (95% CI: 2.02–6.33).
# - Widowed: OR = 4.46 (95% CI: 2.74–7.25).
# - Never married: OR = 2.98 (95% CI: 2.31–3.85).
# - Widowed respondents had the highest estimated odds ratio among
#   the marital status categories.
# - findings suggest that marital status is strongly associated
#   with frequent loneliness, even after accounting for demographics.

# Overall Conclusions:
# - Adding marital status changed some of the demographic associations
#   observed in Model 1.
# - Most notably, the estimated association between being Black
#   non-Hispanic and frequent loneliness became weaker and was no
#   longer statistically significant.
# - Age remained strongly associated with loneliness, particularly
#   among adults ages 50 and older.
# - Marital status showed strong associations with loneliness, with
#   all non-married categories having higher estimated odds compared
#   to married respondents.


####--------------------- Model 3: add social connections ---------------####
# particularly close friendships, to examine whether demographic associations change.
model3 <- svyglm(
  lonely_binary ~
    F_GENDER +
    F_RACETHNMOD +
    F_CREGION +
    F_AGECAT +
    F_MARITAL +
    CLOSEFRI_W154,
  design = loneliness_design,
  family = quasibinomial()
)

summary(model3)

# results table with odds ratios for easier interpretation
model3_results <- data.frame(
  Estimate = coef(model3),
  Odds_Ratio = exp(coef(model3)),
  Std_Error = summary(model3)$coefficients[, "Std. Error"],
  P_Value = summary(model3)$coefficients[, 4]
)

# View results
round(model3_results, 4)


# Results table with odds ratios and confidence intervals
model3_results <- data.frame(
  Estimate = coef(model3),
  Odds_Ratio = exp(coef(model3)),
  CI_Lower = exp(confint(model3)[, 1]),
  CI_Upper = exp(confint(model3)[, 2]),
  P_Value = summary(model3)$coefficients[, 4]
)

round(model3_results, 4)

# Conclusions:
# Close Friends:
# - Respondents with more than one close friend had approximately 61.7%
#   lower odds of frequent loneliness compared to those with one close
#   friend (OR = 0.383, 95% CI: 0.30–0.49, p < 0.001).
# - Respondents with no close friends had approximately 88.8% higher
#   odds of frequent loneliness compared to those with one close friend
#   (OR = 1.89, 95% CI: 1.46–2.45, p < 0.001).
# - Both associations were statistically significant, even after
#   adjusting for demographics and marital status.
# - These findings support our hypothesis that the number of close
#   friends is associated with loneliness.

# Gender:
# - Women did not differ significantly from men in their odds of
#   frequent loneliness (OR = 0.87, p = 0.158).
# - Respondents identifying their gender in some other way had
#   significantly higher odds compared to men
#   (OR = 3.22, 95% CI: 1.22–8.49, p = 0.018).
# - This association became statistically significant in Model 3,
#   but the wide confidence interval indicates bigger uncertainty, again
#   probably due to size of this group.

# Race/Ethnicity:
# - Asian non-Hispanic respondents had lower estimated odds of frequent
#   loneliness compared to White non-Hispanic respondents
#   (OR = 0.69, p = 0.071). This association was no longer statistically
#   significant after introducing the close-friends variable.
# - Black non-Hispanic respondents had approximately 25.3% higher
#   estimated odds compared to White non-Hispanic respondents,
#   but this difference was not statistically significant (p = 0.094).
# - No racial/ethnic comparisons were statistically significant
#   at the 0.05 level in Model 3.

# Geographic Region:
# - No statistically significant differences in frequent loneliness
#   were observed between the Midwest, South, or West compared
#   with the Northeast.
# - This finding remained consistent across Models 1, 2, and 3.

# Age:
# - Adults ages 50–64 had approximately 49.1% lower odds of frequent
#   loneliness compared to adults ages 18–29
#   (OR = 0.51, 95% CI: 0.36–0.71, p < 0.001).
# - Adults ages 65+ had approximately 78.3% lower odds compared
#   to adults ages 18–29
#   (OR = 0.22, 95% CI: 0.14–0.33, p < 0.001).
# - Adults ages 30–49 did not differ significantly from ages 18–29.
# - Age remained associated with loneliness after adjusting for
#   close friendships and other demographic characteristics.

# Marital Status:
# - All marital status categories continued to have significantly
#   higher odds of frequent loneliness compared to married respondents.
# - Widowed respondents had the highest estimated odds ratio
#   (OR = 5.04, 95% CI: 2.99–8.50, p < 0.001).
# - Marital status remained strongly associated with loneliness
#   even after accounting for the number of close friends.

# Overall Conclusions:
# - The number of close friends was significantly associated with
#   frequent loneliness after controlling for demographics and
#   marital status.
# - Having more than one close friend was associated with lower odds,
#   while having no close friends was associated with higher odds.
# - Adding close friendships changed some demographic associations,
#   particularly for Asian non-Hispanic respondents and respondents
#   identifying their gender in some other way.
# - Age and marital status remained strongly associated with loneliness.
# - These results suggest that close friendships provide additional
#   explanatory information beyond demographic characteristics.


####-------------------- Model 4: added emotional support variables ---------####
# includes friends, mother, father, and other family members
model4 <- svyglm(
  lonely_binary ~
    F_GENDER +
    F_RACETHNMOD +
    F_CREGION +
    F_AGECAT +
    F_MARITAL +
    CLOSEFRI_W154 +
    EMOSUPPOTH_a_W154 +
    EMOSUPPFAM_b_model +
    EMOSUPPFAM_c_model +
    EMOSUPPFAM_d_model,
  design = loneliness_design,
  family = quasibinomial()
)

summary(model4)

# results table with odds ratios for easier interpretation
model4_results <- data.frame(
  Estimate = coef(model4),
  Odds_Ratio = exp(coef(model4)),
  Std_Error = summary(model4)$coefficients[, "Std. Error"],
  P_Value = summary(model4)$coefficients[, 4]
)

# View results
round(model4_results, 4)


# Results table with odds ratios and confidence intervals
model4_results <- data.frame(
  Estimate = coef(model4),
  Odds_Ratio = exp(coef(model4)),
  CI_Lower = exp(confint(model4)[, 1]),
  CI_Upper = exp(confint(model4)[, 2]),
  P_Value = summary(model4)$coefficients[, 4]
)

round(model4_results, 4)

# conclusions:

# Emotional Support from Friends:
# - None of the individual support categories differed significantly
#   from respondents who were extremely likely to turn to friends.
# - Respondents who were not at all likely to seek support from friends
#   had 52.6% higher estimated odds of loneliness, but this comparison
#   was not statistically significant (OR = 1.53, p = 0.053).

# Emotional Support from Mothers:
# - No individual maternal-support categories were significantly
#   associated with loneliness relative to "Extremely likely."
# - This does not necessarily mean maternal support is unrelated
#   to loneliness.

# Emotional Support from Fathers:
# - Respondents who were not at all likely to turn to their fathers
#   for emotional support had approximately 103.2% higher odds
#   of frequent loneliness compared to those extremely likely
#   to seek paternal support (OR = 2.03, p = 0.0065).
# - Other paternal-support comparisons were not statistically significant.

# Emotional Support from Other Family Members:
# - Respondents who were somewhat likely to seek support had
#   approximately 49.9% higher odds of loneliness (OR = 1.50, p = 0.042).
# - Those not too likely had 107.1% higher odds (OR = 2.07, p < 0.001).
# - Those not at all likely had 164.3% higher odds (OR = 2.64, p < 0.001).
# - Those selecting "Doesn't apply" had 137.9% higher odds
#   (OR = 2.38, p = 0.0021).
# - All comparisons are relative to "Extremely likely."
# - Lower perceived access to support from other family members
#   generally corresponded with higher odds of frequent loneliness.

# Close Friends:
# - Having more than one close friend remained significantly associated
#   with lower odds of loneliness (OR = 0.42, p < 0.001).
# - Having no close friends remained significantly associated
#   with higher odds of loneliness (OR = 1.49, p = 0.007).
# - Friendship availability remained associated with loneliness
#   even after adjusting for perceived emotional support.

# Demographics:
# - Gender and geographic region showed no statistically significant
#   individual comparisons in Model 4.
# - Asian non-Hispanic respondents had significantly lower odds
#   compared with White non-Hispanic respondents (OR = 0.67, p = 0.049).
# - Adults ages 50–64 and 65+ continued to have significantly lower
#   odds of loneliness compared with adults ages 18–29.
# - All non-married marital-status categories had significantly
#   higher odds of loneliness compared with married respondents.

# Overall Conclusions:
# - Emotional support from other family members showed the clearest
#   pattern of associations with frequent loneliness.
# - Low perceived access to paternal support was also associated
#   with higher odds of loneliness in one comparison.
# - Close friendships remained significantly associated with loneliness
#   after adjusting for emotional support.
# - These findings support the importance of considering both
#   friendship availability and perceived emotional support.


####----------------------- Model 4 Joint Wald tests -------------------####
# Using Wald F-tests to determine whether each source of emotional support is 
# significantly associated with frequent loneliness as a whole, after
# adjusting for demographics, marital status, close friendships,
# and the other emotional-support variables, using separate 
# joint tests. (example: For example, maternal support might have no individually 
# significant category comparisons but still be associated with loneliness overall.)
regTermTest(model4, ~EMOSUPPOTH_a_W154)

regTermTest(model4, ~EMOSUPPFAM_b_model)

regTermTest(model4, ~EMOSUPPFAM_c_model)

regTermTest(model4, ~EMOSUPPFAM_d_model)

#conclusions:
# Emotional Support from Friends:
# - Statistically significant overall association with frequent loneliness.
# - F(4, 6007) = 2.510, p = 0.0399.
# - Although individual response categories were not significant,
#   the variable was significant when tested as a whole.
# - This suggests that perceived friend support provides additional
#   statistical information beyond the number of close friends.

# Emotional Support from Mothers:
# - No statistically significant overall association was found.
# - F(5, 6007) = 1.471, p = 0.1956.
# - Insufficient evidence that maternal support is independently
#   associated with frequent loneliness in this adjusted model.

# Emotional Support from Fathers:
# - Statistically significant overall association with frequent loneliness.
# - F(5, 6007) = 4.214, p < 0.001.
# - Respondents who were not at all likely to seek paternal support
#   had higher odds of loneliness than those extremely likely
#   to seek paternal support.

# Emotional Support from Other Family Members:
# - Statistically significant overall association with frequent loneliness.
# - F(5, 6007) = 8.024, p < 0.001.
# - Lower perceived likelihood of seeking support from other family
#   members was generally associated with higher odds of loneliness.
# - This source showed the largest F-statistic among the four tests.

# Overall Conclusion:
# - Emotional support from friends, fathers, and other family members
#   was significantly associated with frequent loneliness.
# - Emotional support from mothers was not statistically significant
#   after adjusting for the other predictors.
# - These findings suggest that different sources of emotional support
#   may have different associations with loneliness.
# - However, statistical significance does not establish causation
#   or demonstrate that one support source is more important than another.



####--------------------- Model 5: Friend Communication -------------------####

# Model 5 is a separate analysis restricted to respondents with at least
# one close friend, because the communication questions were only asked
# of respondents who reported having close friends.
# The regression will further exclude incomplete responses among this group.
communication_design <- subset(
  loneliness_design,
  CLOSEFRI_W154 %in% c("One close friend", "More than one close friend")
)

# Includes phone/video chat, text, in person, and social media,
# in addition to demographics, marital status, close friends, and emotional support.
model5 <- svyglm(
  lonely_binary ~
    F_GENDER +
    F_RACETHNMOD +
    F_CREGION +
    F_AGECAT +
    F_MARITAL +
    CLOSEFRI_W154 +
    EMOSUPPOTH_a_W154 +
    EMOSUPPFAM_b_model +
    EMOSUPPFAM_c_model +
    EMOSUPPFAM_d_model +
    COMMFRI_a_W154 +
    COMMFRI_b_W154 +
    COMMFRI_c_W154 +
    COMMFRI_d_W154,
  design = communication_design,
  family = quasibinomial()
)

# Number of complete cases used for this separate communication model
nobs(model5)
summary(model5)

# results table with odds ratios for easier interpretation
model5_results <- data.frame(
  Estimate = coef(model5),
  Odds_Ratio = exp(coef(model5)),
  Std_Error = summary(model5)$coefficients[, "Std. Error"],
  P_Value = summary(model5)$coefficients[, 4]
)

# View results
round(model5_results, 4)


# Results table with odds ratios and confidence intervals
model5_results <- data.frame(
  Estimate = coef(model5),
  Odds_Ratio = exp(coef(model5)),
  CI_Lower = exp(confint(model5)[, 1]),
  CI_Upper = exp(confint(model5)[, 2]),
  P_Value = summary(model5)$coefficients[, 4]
)

round(model5_results, 4)


# Model 5 Conclusions:
# Communication through phone or video chat:
# - None of the individual frequency categories were statistically
#   significant compared to communicating at least once a day.
# - However, individual comparisons do not determine whether phone/video
#   communication frequency is statistically significant overall.

# Communication through text:
# - None of the individual texting-frequency categories were statistically
#   significant compared to texting at least once a day.

# Communication through in-person contact:
# - Three frequency categories were statistically significant compared
#   to seeing close friends at least once a day.
# - Respondents who saw their close friends once a month had approximately
#   92.01% higher odds of frequent loneliness
#   (OR = 1.9201, p = 0.0391).
# - Respondents who saw their close friends less than once a month had
#   approximately 133.97% higher odds of frequent loneliness
#   (OR = 2.3397, p = 0.0045).
# - Respondents who never saw their close friends in person had
#   approximately 293.79% higher odds of frequent loneliness
#   (OR = 3.9379, p = 0.0003).
# - These comparisons are relative to respondents who saw their
#   close friends at least once a day.
# - Less frequent in-person contact was associated with higher odds
#   of frequent loneliness after adjusting for the other predictors.

# Communication through social media:
# - Only one frequency category was statistically significant.
# - Respondents who never interacted with close friends through
#   social media had approximately 41.68% lower odds of frequent
#   loneliness compared to those who interacted daily
#   (OR = 0.5832, p = 0.0106).
# - The other frequency categories were not statistically significant.
# - This finding does not establish that avoiding social media
#   reduces loneliness.

# Close Friends:
# - Respondents with more than one close friend had approximately
#   55% lower odds of frequent loneliness compared to respondents
#   with one close friend (OR = 0.4500, p < 0.0001).
# - This association remained significant after adjusting for
#   demographics, marital status, emotional support, and communication.
# - Respondents without close friends were not included in Model 5
#   because they were not asked the communication questions.

# Demographics:
# - Adults ages 50-64 had significantly lower odds of frequent loneliness
#   compared to adults ages 18-29 (OR = 0.5011, p = 0.0031).
# - Adults ages 65+ also had significantly lower odds of frequent
#   loneliness (OR = 0.1731, p < 0.0001).
# - All non-married marital-status categories had significantly higher
#   odds of loneliness compared to married respondents.
# - Asian non-Hispanic respondents had significantly lower odds of
#   loneliness compared to White non-Hispanic respondents
#   (OR = 0.4851, p = 0.0049).
# - No individual gender or geographic-region comparisons were
#   statistically significant.

# Emotional Support:
# - Respondents who were not too likely or not at all likely to turn
#   to their fathers for emotional support had significantly higher
#   odds of frequent loneliness compared to those extremely likely
#   to seek paternal support.
# - Lower perceived access to emotional support from other family
#   members was also associated with higher odds of frequent loneliness.
# - None of the individual friend-support or mother-support
#   comparisons were statistically significant.


####--------------- Model 5: Joint wald tests --------------------------####
# determining whether each communication method is statistically significantly
# associated with loneliness overall

regTermTest(model5, ~COMMFRI_a_W154) # Phone/video calls

regTermTest(model5, ~COMMFRI_b_W154) # Text messaging

regTermTest(model5, ~COMMFRI_c_W154) # In-person contact

regTermTest(model5, ~COMMFRI_d_W154) # Social media

# conclusions:
# Phone/Video Communication:
# - Statistically significant overall association with frequent loneliness.
# - F(5, 4921) = 3.0520, p = 0.0094.
# - Although none of the individual frequency categories were significant,
#   the communication variable was significant when tested as a whole.

# Text Messaging:
# - No statistically significant overall association was found.
# - F(5, 4921) = 0.4596, p = 0.8066.
# - There was insufficient evidence that texting frequency was associated
#   with frequent loneliness after adjusting for the other predictors.

# In-Person Communication:
# - Statistically significant overall association with frequent loneliness.
# - F(5, 4921) = 4.4060, p = 0.0005.
# - Respondents who saw their close friends once a month or less frequently
#   had significantly higher odds of frequent loneliness compared to
#   respondents who saw their friends at least once a day.
# - In-person communication showed a clear pattern of higher loneliness
#   odds among respondents who saw friends less frequently.

# Social Media Communication:
# - Statistically significant overall association with frequent loneliness.
# - F(5, 4921) = 3.3223, p = 0.0053.
# - Respondents who never interacted with close friends on social media
#   had significantly lower odds of frequent loneliness compared to
#   respondents who interacted daily.
# - Other individual frequency categories were not significant.
# - The results do not establish that avoiding social media reduces loneliness.

# Overall Conclusion:
# - Phone/video, in-person, and social media communication frequencies
#   were significantly associated with frequent loneliness overall.
# - Text messaging frequency was not statistically significant overall.
# - These associations remained after adjusting for demographics,
#   marital status, number of close friends, emotional support,
#   and the other communication methods.
# - The findings suggest that communication frequency is another
#   relevant aspect of social connection associated with loneliness.
# - These results are observational and do not establish causation.



# Forest Plot - for ppt
#------------------- Model 5: In-Person Communication Forest Plot -------------------#

library(ggplot2)
library(dplyr)

# Extract odds ratios, confidence intervals, and p-values from Model 5
inperson_plot_data <- data.frame(
  Variable = names(coef(model5)),
  OR = exp(coef(model5)),
  CI_Lower = exp(confint(model5)[, 1]),
  CI_Upper = exp(confint(model5)[, 2]),
  P_Value = summary(model5)$coefficients[, 4],
  row.names = NULL
) |>
  filter(grepl("^COMMFRI_c_W154", Variable)) |>
  mutate(
    Frequency = case_when(
      grepl("A few times a week", Variable) ~ "A few times a week",
      grepl("A few times a month", Variable) ~ "A few times a month",
      grepl("Once a month", Variable) ~ "Once a month",
      grepl("Less than once a month", Variable) ~ "Less than once a month",
      grepl("Never", Variable) ~ "Never"
    ),
    Frequency = factor(
      Frequency,
      levels = rev(c(
        "A few times a week",
        "A few times a month",
        "Once a month",
        "Less than once a month",
        "Never"
      ))
    ),
    Significant = ifelse(P_Value < 0.05, "Significant", "Not significant")
  )

# Create forest plot
inperson_forest_plot <- ggplot(
  inperson_plot_data,
  aes(x = OR, y = Frequency)
) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = "gray50",
    linewidth = 0.8
  ) +
  geom_segment(
    aes(x = CI_Lower, xend = CI_Upper, yend = Frequency),
    color = "#315B48",
    linewidth = 1
  ) +
  geom_point(
    aes(fill = Significant),
    shape = 21,
    color = "#315B48",
    size = 3.8,
    stroke = 1
  ) +
  scale_fill_manual(
    values = c(
      "Significant" = "#315B48",
      "Not significant" = "white"
    )
  ) +
  scale_x_log10(
    breaks = c(0.5, 1, 2, 3, 4, 5)
  ) +
  labs(
    title = "Figure 8: Adjusted odds ratios - In-Person Contact\nand Frequent Loneliness",
    subtitle = "95% confidence intervals",
    x = "Adjusted Odds Ratio (log scale)",
    y = NULL,
    fill = NULL,
    caption = paste(
      "Reference: Seeing close friends at least once a day -",
      "Model 5 (n = 4,979)",
      sep = "\n"
    )
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title.position = "plot",
    
    plot.title = element_text(
      face = "bold",
      color = "#315B48",
      size = 16,
      hjust = 0.5
    ),
    
    plot.subtitle = element_text(
      color = "gray35",
      size = 11,
      hjust = 0.5
    ),
    
    axis.text.y = element_text(
      size = 11,
      color = "black"
    ),
    
    axis.text.x = element_text(
      size = 10
    ),
    
    axis.title.x = element_text(
      size = 11
    ),
    
    legend.position = "bottom",
    
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    
    plot.caption = element_text(
      size = 9,
      color = "gray40",
      hjust = 0
    )
  )

# Display plot
inperson_forest_plot


# ------------------- Comparing Models 1-4 w/ Common sample  ------------------# 

# Model 5 is reported separately above. Its communication questions were not
# asked of respondents who have no close friends, so including communication
# variables in this common sample would exclude that important group.

# First, check number of observations in each original model
nobs(model1)
nobs(model2)
nobs(model3)
nobs(model4)


#### ---------- Creating a common sample for Models 1-4 ---------- ####

# Keep respondents with complete information for all Model 4 variables.
# This allows a fairer comparison of Models 1-4 while retaining those
# with no close friends. Expected n = 6046 if cleaning is unchanged.
common_design <- subset(
  loneliness_design,
  complete.cases(
    lonely_binary,
    F_GENDER,
    F_RACETHNMOD,
    F_CREGION,
    F_AGECAT,
    F_MARITAL,
    CLOSEFRI_W154,
    EMOSUPPOTH_a_W154,
    EMOSUPPFAM_b_model,
    EMOSUPPFAM_c_model,
    EMOSUPPFAM_d_model
  )
)

# Check number of respondents
nrow(common_design$variables)



#### ---------------- Re-run Models Using Common Sample ---------------- ####

# Model 1: Demographics
model1_common <- svyglm(
  lonely_binary ~
    F_GENDER +
    F_RACETHNMOD +
    F_CREGION +
    F_AGECAT,
  design = common_design,
  family = quasibinomial()
)


# Model 2: Marital Status
model2_common <- svyglm(
  lonely_binary ~
    F_GENDER +
    F_RACETHNMOD +
    F_CREGION +
    F_AGECAT +
    F_MARITAL,
  design = common_design,
  family = quasibinomial()
)


# Model 3: Social Connection
model3_common <- svyglm(
  lonely_binary ~
    F_GENDER +
    F_RACETHNMOD +
    F_CREGION +
    F_AGECAT +
    F_MARITAL +
    CLOSEFRI_W154,
  design = common_design,
  family = quasibinomial()
)


# Model 4: Emotional Support
model4_common <- svyglm(
  lonely_binary ~
    F_GENDER +
    F_RACETHNMOD +
    F_CREGION +
    F_AGECAT +
    F_MARITAL +
    CLOSEFRI_W154 +
    EMOSUPPOTH_a_W154 +
    EMOSUPPFAM_b_model +
    EMOSUPPFAM_c_model +
    EMOSUPPFAM_d_model,
  design = common_design,
  family = quasibinomial()
)



# ----------- Verify Sample Sizes of All 4 Common Models ----------- #

sapply(
  list(
    Model1 = model1_common,
    Model2 = model2_common,
    Model3 = model3_common,
    Model4 = model4_common
  ),
  nobs
)


#### ----------------  Results Tables for Common Sample Models 1-4 --------------------####

# Function to extract model results
get_model_results <- function(model) {
  data.frame(
    Estimate = coef(model),
    Odds_Ratio = exp(coef(model)),
    Std_Error = summary(model)$coefficients[, "Std. Error"],
    CI_Lower = exp(confint(model)[, 1]),
    CI_Upper = exp(confint(model)[, 2]),
    P_Value = summary(model)$coefficients[, 4]
  )
}

# Results for each model
model1_common_results <- get_model_results(model1_common)
model2_common_results <- get_model_results(model2_common)
model3_common_results <- get_model_results(model3_common)
model4_common_results <- get_model_results(model4_common)

# View results
round(model1_common_results, 4)
round(model2_common_results, 4)
round(model3_common_results, 4)
round(model4_common_results, 4)



#### ----------- Comparing Original vs. Common-Sample Models ----------- ####

# Function to extract odds ratios and p-values
get_results <- function(model) {
  data.frame(
    Variable = names(coef(model)),
    OR = exp(coef(model)),
    P = summary(model)$coefficients[, 4],
    row.names = NULL
  )
}

# Function to compare original and common-sample results
compare_samples <- function(original, common, model_name) {
  
  original_results <- get_results(original) |>
    rename(Original_OR = OR, Original_P = P)
  
  common_results <- get_results(common) |>
    rename(Common_OR = OR, Common_P = P)
  
  inner_join(original_results, common_results, by = "Variable") |>
    mutate(
      Model = model_name,
      OR_Change = Common_OR - Original_OR,
      Original_Significant = Original_P < 0.05,
      Common_Significant = Common_P < 0.05
    )
}

# Combine comparisons for Models 1-4
all_models_comparison <- bind_rows(
  compare_samples(model1, model1_common, "Model 1"),
  compare_samples(model2, model2_common, "Model 2"),
  compare_samples(model3, model3_common, "Model 3"),
  compare_samples(model4, model4_common, "Model 4")
) |>
  select(
    Model, Variable,
    Original_OR, Original_P,
    Common_OR, Common_P,
    OR_Change,
    Original_Significant, Common_Significant
  ) |>
  mutate(across(where(is.numeric), ~round(.x, 4)))

# View combined comparison table
View(all_models_comparison)


# Filter for variables where statistical significance changed
significance_changes <- all_models_comparison |>
  filter(Original_Significant != Common_Significant)

View(significance_changes)


####------------------- Common-Sample Models Conclusions -------------------####

# Model 1: Demographics
# - Black non-Hispanic respondents had significantly higher odds of
#   frequent loneliness compared to White non-Hispanic respondents
#   (OR = 1.5077, p = 0.0012).
# - Asian non-Hispanic respondents had significantly lower odds
#   compared to White non-Hispanic respondents
#   (OR = 0.6273, p = 0.0180).
# - Adults ages 50-64 and 65+ had significantly lower odds of
#   loneliness compared to adults ages 18-29
#   (OR = 0.4040 and 0.2037, respectively; both p < 0.0001).
# - No individual gender or regional comparisons were significant.

# Model 2: Adding Marital Status
# - The association for Black non-Hispanic respondents became
#   smaller and was no longer statistically significant
#   (OR = 1.2355, p = 0.1025).
# - Asian non-Hispanic respondents continued to have significantly
#   lower odds (OR = 0.6227, p = 0.0154).
# - Adults ages 50-64 and 65+ continued to have significantly lower
#   odds (OR = 0.5460, p = 0.0003; OR = 0.2333, p < 0.0001).
# - All non-married marital-status categories had significantly
#   higher odds compared to married respondents (p < 0.05).
# - Widowed respondents had the highest estimated odds among
#   marital-status categories (OR = 4.3480, p < 0.0001).

# Model 3: Adding Close Friendships
# - Having more than one close friend was associated with significantly
#   lower odds of frequent loneliness compared to having one close friend
#   (OR = 0.3754, p < 0.0001).
# - Having no close friends was associated with significantly higher odds
#   compared to having one close friend (OR = 1.8631, p < 0.0001).
# - Adults ages 50-64 and 65+ continued to have significantly lower
#   odds (OR = 0.5041 and 0.2192, respectively; both p < 0.001).
# - Respondents identifying their gender in some other way had
#   significantly higher odds compared to men
#   (OR = 3.2580, p = 0.0174).
# - Racial/ethnic and regional comparisons were not significant.

# Model 4: Adding Emotional Support
# - Having more than one close friend remained significantly associated
#   with lower odds of frequent loneliness (OR = 0.4215, p < 0.0001).
# - Having no close friends remained significantly associated with
#   higher odds (OR = 1.4919, p = 0.0072).
# - Respondents who were not at all likely to seek emotional support
#   from their fathers had significantly higher odds compared to
#   those extremely likely to seek paternal support
#   (OR = 2.0318, p = 0.0065).
# - Respondents who were not at all likely to seek support from
#   other family members had significantly higher odds
#   (OR = 2.6425, p < 0.0001).
# - Adults ages 50-64 and 65+ continued to have significantly lower
#   odds of frequent loneliness (OR = 0.5662, p = 0.0025;
#   OR = 0.2623, p < 0.0001).
# - Asian non-Hispanic respondents had significantly lower odds
#   compared to White non-Hispanic respondents
#   (OR = 0.6666, p = 0.0485).
# - No individual gender or regional comparisons were significant.

# Overall Interpretation:
# - Age remained consistently associated with frequent loneliness
#   across all four models.
# - The estimated association between Black non-Hispanic race/ethnicity
#   and loneliness became smaller after adding marital status.
# - Friendship availability remained significantly associated with
#   loneliness after adjusting for emotional support.
# - Lower perceived access to paternal and other-family emotional
#   support was associated with higher odds of frequent loneliness.
# - Differences in odds ratios across models do not establish
#   that these social factors causally explain demographic differences.


#----------- Original & Common-Sample Models Comparison Conclusions ------------#

# - Models 1-4 were rerun using the same 6,046 respondents to make
#   comparisons more consistent across models.
# - The original and common-sample models produced generally similar
#   odds ratios and p-values.
# - No individual regression coefficients changed statistical
#   significance after restricting the models to the common sample.
# - All previously significant comparisons remained significant,
#   and all nonsignificant comparisons remained nonsignificant.
# - Some odds ratios changed slightly, but the overall findings
#   remained consistent.
# - Model 4 produced identical results because its original sample
#   was already the same as the common sample.
# - These results suggest that differences in sample composition
#   between the original Models 1-4 did not substantially affect
#   the main conclusions.




####----------------- Final Study Conclusions and Limitations ---------------####

# Research Question:
# How do differences in social connection and emotional support help explain
# variation in loneliness across gender, racial/ethnic, and regional groups
# in the U.S.?


#--------------------------- Overall Conclusions ---------------------------#

# - The weighted analysis found that approximately 15.7% of U.S. adults
#   reported feeling lonely or isolated all or most of the time.

# - Age was one of the most consistent demographic factors associated
#   with frequent loneliness. Adults ages 50-64 and 65+ had significantly
#   lower odds of loneliness compared to adults ages 18-29 across Models 1-4.

# - Some racial/ethnic associations changed as additional predictors were
#   introduced. For example, Black non-Hispanic respondents had significantly
#   higher odds of loneliness than White non-Hispanic respondents in Model 1
#   (OR = 1.5077, p = 0.0012), but this association was no longer significant
#   after adding marital status in Model 2 (OR = 1.2355, p = 0.1025).

# - Gender and geographic region generally showed limited evidence of
#   statistically significant differences in frequent loneliness after
#   adjusting for the other predictors.

# - Marital status was consistently associated with frequent loneliness.
#   Respondents in non-married categories had significantly higher odds
#   of loneliness compared to married respondents.

# - Close-friend availability was significantly associated with loneliness.
#   In Model 4, respondents with more than one close friend had lower odds
#   of frequent loneliness (OR = 0.4215, p < 0.0001), while those with no
#   close friends had higher odds (OR = 1.4919, p = 0.0072), compared to
#   respondents with one close friend.

# - Perceived emotional support was also associated with frequent loneliness.
#   Model 4's joint Wald tests showed significant overall associations for
#   support from friends, fathers, and other family members, but not mothers.
#   Lower perceived access to support from fathers and other family members
#   was generally associated with higher odds of frequent loneliness.

# - Model 5 examined communication frequency among respondents with at least
#   one close friend. In-person contact showed a clear association with
#   frequent loneliness, even after adjusting for demographics, marital
#   status, friendship availability, and emotional support.

# - Respondents who never saw their close friends in person had nearly
#   four times the odds of frequent loneliness compared to those who saw
#   friends at least once a day (OR = 3.9379, p = 0.0003).

# - Joint Wald tests in Model 5 showed significant overall associations
#   for phone/video calls (p = 0.0094), in-person contact (p = 0.0005),
#   and social media (p = 0.0053). Text messaging was not statistically
#   significant overall (p = 0.8066).

# - Overall, the findings suggest that loneliness is associated with
#   multiple aspects of social connection, including the number of close
#   friends, perceived emotional support, and communication frequency.
#   These social factors provide additional information beyond demographic
#   characteristics, although they do not fully account for all observed
#   demographic differences.


#------------------------------- Limitations -------------------------------#

# - The study used cross-sectional survey data, so the findings cannot
#   establish cause-and-effect relationships. For example, infrequent
#   social interaction may contribute to loneliness, but loneliness
#   may also influence how frequently individuals interact with others.

# - Loneliness, friendship availability, emotional support, and communication
#   frequency were self-reported, which may introduce response bias or
#   differences in how respondents interpret the survey questions.

# - Missing responses reduced the number of observations included in the
#   regression models. Models 1-4 were compared using a common sample of
#   6,046 respondents to limit differences caused by sample composition.

# - Model 5 included 4,979 respondents with at least one close friend
#   and complete information on the included variables.
# - Because respondents without close friends were not asked the
#   communication questions, Model 5 cannot assess communication
#   frequency associations for that group.

# - Model 5 was analyzed separately from Models 1-4 because the communication
#   questions were not asked of respondents without close friends.
#   Its odds ratios should not be directly compared with those from Model 4
#   as though both models used the same respondents.

# - Although survey weights were applied to improve representativeness,
#   the analysis used a simplified survey design without additional
#   clustering or stratification information.

# - Changes in demographic odds ratios across Models 1-4 do not prove that
#   marital status, friendship availability, or emotional support explain
#   those differences. Logistic regression odds ratios can change when
#   predictors are added for reasons other than confounding or mediation.

# - Several categorical predictors involved multiple statistical comparisons,
#   which increases the possibility of finding significant associations
#   by chance. Individual findings should therefore be interpreted cautiously.


####------------------------- Future Research ---------------------------####

# - Future studies could use longitudinal data to examine whether changes
#   in social connections and emotional support precede changes in loneliness.

# - Further research could investigate why certain communication methods,
#   particularly in-person interactions, show stronger or more consistent
#   associations with loneliness than others.

# - Additional research could examine whether the relationships between
#   social connection and loneliness differ across demographic groups,
#   particularly age and racial/ethnic categories.


####-------------------- Additional Visualizations ---------------------####

# Loneliness by contact through phone
loneliness_by_phone <- loneliness_focused_dataset |>
  filter(
    !is.na(COMMFRI_a_W154),
    !is.na(lonely_binary)
  ) |>
  group_by(COMMFRI_a_W154) |>
  summarise(
    sample_size = n(),
    weighted_percent_lonely = weighted.mean(
      lonely_binary,
      WEIGHT_W154
    ) * 100,
    .groups = "drop"
  )

loneliness_by_phone

# Loneliness by contact through text
loneliness_by_text <- loneliness_focused_dataset |>
  filter(
    !is.na(COMMFRI_b_W154),
    !is.na(lonely_binary)
  ) |>
  group_by(COMMFRI_b_W154) |>
  summarise(
    sample_size = n(),
    weighted_percent_lonely = weighted.mean(
      lonely_binary,
      WEIGHT_W154
    ) * 100,
    .groups = "drop"
  )

loneliness_by_text

# Loneliness by contact through social media
loneliness_by_socials <- loneliness_focused_dataset |>
  filter(
    !is.na(COMMFRI_d_W154),
    !is.na(lonely_binary)
  ) |>
  group_by(COMMFRI_d_W154) |>
  summarise(
    sample_size = n(),
    weighted_percent_lonely = weighted.mean(
      lonely_binary,
      WEIGHT_W154
    ) * 100,
    .groups = "drop"
  )

loneliness_by_socials

round(svytable(~EMOSUPPFAM_a_W154 + lonely_binary_label, design = survey_design) |> prop.table(margin = 1) * 100, digits = 1)


loneliness_by_spouse <- loneliness_focused_dataset |>
  filter(
    !is.na(EMOSUPPFAM_a_W154),
    !is.na(lonely_binary)
  ) |>
  group_by(EMOSUPPFAM_a_W154) |>
  summarise(
    sample_size = n(),
    weighted_percent_lonely = weighted.mean(
      lonely_binary,
      WEIGHT_W154
    ) * 100,
    .groups = "drop"
  )

loneliness_by_spouse

loneliness_by_mom <- loneliness_focused_dataset |>
  filter(
    !is.na(EMOSUPPFAM_b_W154
    ),
    !is.na(lonely_binary)
  ) |>
  group_by(EMOSUPPFAM_b_W154
  ) |>
  summarise(
    sample_size = n(),
    weighted_percent_lonely = weighted.mean(
      lonely_binary,
      WEIGHT_W154
    ) * 100,
    .groups = "drop"
  )

loneliness_by_mom

loneliness_by_dad <- loneliness_focused_dataset |>
  filter(
    !is.na(EMOSUPPFAM_c_W154
           
    ),
    !is.na(lonely_binary)
  ) |>
  group_by(EMOSUPPFAM_c_W154
  ) |>
  summarise(
    sample_size = n(),
    weighted_percent_lonely = weighted.mean(
      lonely_binary,
      WEIGHT_W154
    ) * 100,
    .groups = "drop"
  )

loneliness_by_dad

loneliness_by_online <- loneliness_focused_dataset |>
  filter(
    !is.na(EMOSUPPOTH_b_W154
    ),
    !is.na(lonely_binary)
  ) |>
  group_by(EMOSUPPOTH_b_W154
  ) |>
  summarise(
    sample_size = n(),
    weighted_percent_lonely = weighted.mean(
      lonely_binary,
      WEIGHT_W154
    ) * 100,
    .groups = "drop"
  )

loneliness_by_online


####---------------- Multiple-series dot chart: Communication ----------------####

# Combining all four communication variables into one dataset

communication_data <- loneliness_focused_dataset |>
  select(
    lonely_binary,
    WEIGHT_W154,
    COMMFRI_a_W154,
    COMMFRI_b_W154,
    COMMFRI_c_W154,
    COMMFRI_d_W154
  ) |>
  pivot_longer(
    cols = starts_with("COMMFRI"),
    names_to = "communication_method",
    values_to = "frequency"
  ) |>
  mutate(
    communication_method = recode(
      communication_method,
      "COMMFRI_a_W154" = "Phone/video calls",
      "COMMFRI_b_W154" = "Texting",
      "COMMFRI_c_W154" = "In-person",
      "COMMFRI_d_W154" = "Social media"
    )
  )


# Calculate weighted percentage frequently lonely

communication_summary <- communication_data |>
  filter(
    !is.na(frequency),
    !is.na(lonely_binary)
  ) |>
  group_by(communication_method, frequency) |>
  summarise(
    sample_size = n(),
    weighted_percent_lonely = weighted.mean(
      lonely_binary,
      WEIGHT_W154
    ) * 100,
    .groups = "drop"
  )


# Create multiple-series dot chart

ggplot(
  communication_summary,
  aes(
    x = weighted_percent_lonely,
    y = frequency,
    color = communication_method
  )
) +
  geom_point(size = 6) +
  scale_x_continuous(
    labels = function(x) paste0(x, "%")
  ) +
  scale_color_manual(
    values = c(
      "In-person" = "#1B5E20",
      "Phone/video calls" = "#4CAF50",
      "Texting" = "#8BC34A",
      "Social media" = "#11887a"
    )
  ) +
  labs(
    title = "Figure X: Communication Frequency and Loneliness",
    x = "Weighted Percent Frequently Lonely",
    y = "Frequency of Communication",
    color = "Communication Method"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    legend.position = "right"
  )



####---------------- Multiple-series dot chart: Emotional Support ----------------####

# Combining emotional support variables into one dataset

emotional_support_data <- loneliness_focused_dataset |>
  select(
    lonely_binary,
    WEIGHT_W154,
    EMOSUPPFAM_a_W154,
    EMOSUPPFAM_b_W154,
    EMOSUPPFAM_c_W154,
    EMOSUPPFAM_d_W154,
    EMOSUPPOTH_a_W154,
    EMOSUPPOTH_b_W154,
    EMOSUPPOTH_c_W154
  ) |>
  pivot_longer(
    cols = starts_with("EMOSUPP"),
    names_to = "support_source",
    values_to = "likelihood"
  ) |>
  mutate(
    support_source = recode(
      support_source,
      "EMOSUPPFAM_a_W154" = "Spouse/partner",
      "EMOSUPPFAM_b_W154" = "Mother",
      "EMOSUPPFAM_c_W154" = "Father",
      "EMOSUPPFAM_d_W154" = "Other family",
      "EMOSUPPOTH_a_W154" = "Friend",
      "EMOSUPPOTH_b_W154" = "Online platforms",
      "EMOSUPPOTH_c_W154" = "Mental-health professional"
    )
  )


# Calculate weighted percentage frequently lonely

emotional_support_summary <- emotional_support_data |>
  filter(
    !is.na(likelihood),
    !is.na(lonely_binary)
  ) |>
  group_by(support_source, likelihood) |>
  summarise(
    sample_size = n(),
    weighted_percent_lonely = weighted.mean(
      lonely_binary,
      WEIGHT_W154
    ) * 100,
    .groups = "drop"
  )


# View results

emotional_support_summary


# Create multiple-series dot chart

ggplot(
  emotional_support_summary,
  aes(
    x = weighted_percent_lonely,
    y = likelihood,
    color = support_source
  )
) +
  geom_point(size = 5) +
  scale_x_continuous(
    labels = function(x) paste0(x, "%")
  ) +
  scale_color_manual(
    values = c(
      "Spouse/partner" = "#556B2F",
      "Mother" = "#8FBC8F",
      "Father" = "#8B5E3C",
      "Other family" = "#A47742",
      "Friend" = "#526B85",
      "Online platforms" = "#6E8B3D",
      "Mental-health professional" = "#856477"
    )
  ) +
  labs(
    title = "Figure X: Emotional Support and Loneliness",
    x = "Weighted Percent Frequently Lonely",
    y = "Likelihood of Seeking Emotional Support",
    color = "Support Source"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    legend.position = "right"
  )
