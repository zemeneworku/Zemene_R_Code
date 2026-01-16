
idsr_df2<- import(here::here("D:/Dashboard for Bulletin Webpage/PHEM_Oromia_Region_Weekly Data_Week 28-41,2025.xlsx"))

# Filter out hospitals 
library(stringr)

idsr_df1 <- idsr_df2 %>% 
  mutate(
    unit_clean = idsr_df2$Woreda %>% 
      str_to_lower() %>%      
      str_squish()             # remove extra spaces
  ) %>% 
  filter(
    !str_detect(
      unit_clean,
      regex(
        "hospital|hosp\\b|hosp\\.|general|primary|referral|adv\\b|g/hospital|p/hospital|pub\\.|university|st\\.|medical|\\bgh\\b|\\bph\\b|Hospita|bule\\/hora\\/hos",
        ignore_case = TRUE
      )
    )
  )


# Deselect some columns
idsr_df <- idsr_df1 %>% 
  select(-c(4,121:139))

# Convert wide → long (36 diseases)
idsr_long <- idsr_df %>%
  mutate(
    across(
      -c(Region, Zone, Woreda, Year, Month, Epi_Week),
      as.character
    )
  ) %>%
  mutate(
    across(
      -c(Region, Zone, Woreda, Year, Month, Epi_Week),
      ~ na_if(., "NR")
    )
  ) %>%
  mutate(
    across(
      -c(Region, Zone, Woreda, Year, Month, Epi_Week),
      ~ na_if(., "-")
    )
  ) %>%
  mutate(
    across(
      -c(Region, Zone, Woreda, Year, Month, Epi_Week),
      as.numeric
    )
  ) %>%
  pivot_longer(
    cols = -c(Region, Zone, Woreda, Year, Month, Epi_Week),
    names_to = "Disease",
    values_to = "Cases"
  )



library(naniar)

# Check before completeness calculation
idsr_long %>%
  filter(!is.na(Cases)) %>%
  count(Woreda)

# Disease-level completeness
disease_completeness <- idsr_long %>% 
  group_by(Disease) %>% 
  summarise(
    Total_Expected = n(),
    Missing = sum(is.na(Cases)),
    Completeness_pct = round(100 * (1 - Missing / Total_Expected), 1)
  ) %>% 
  arrange(Completeness_pct)

# Woreda-level completeness
woreda_completeness <- idsr_long %>% 
  group_by(Woreda) %>% 
  summarise(
    Total_Expected = n(),
    Missing = sum(is.na(Cases)),
    Completeness_pct = round(100 * (1 - Missing / Total_Expected), 1)
  ) %>% 
  arrange(Completeness_pct)

# Count woredas with ≥90% completeness (Very Good)
n_woredas_ge_90 <- woreda_completeness %>%
  filter(Completeness_pct >= 90) %>%
  nrow()

# Count woredas with <80% completeness (Good)
n_woredas_lt_80 <- woreda_completeness %>%
  filter(Completeness_pct <= 80) %>%
  nrow()

# Count woredas with 0% completeness (Poor)
woredas_with_zero_completeness<- woreda_completeness %>% 
filter(Completeness_pct==0) %>% 
  nrow()

# Overall completeness across all diseases
# Overall Completeness (%)=∑Expected disease values/∑Non-missing disease values​×100
overall_completeness <- idsr_long %>% 
  summarise(
    Expected = n(),
    Reported = sum(!is.na(Cases)),
    Overall_Completeness_pct = round(100 * Reported / Expected, 1)
  )

overall_by_zone <- idsr_long %>% 
  group_by(Region, Zone) %>% 
  summarise(
    Expected = n(),
    Reported = sum(!is.na(Cases)),
    Completeness_pct = round(100 * Reported / Expected, 1),
    .groups = "drop"
  ) %>% 
  arrange(Completeness_pct)


# Reporting rate (Woreda × Week) or 
# Expected reports =Number of Woredas × Number of weeks (14 weeks)
reporting_rate <- idsr_long %>% 
  group_by(Woreda, Epi_Week) %>% 
  summarise(
    Reported = any(!is.na(Cases)),
    .groups = "drop"
  ) %>% 
  summarise(
    Reporting_rate_pct = round(100 * mean(Reported), 1)
  )

# Validity checks Negative values
invalid_negative <- idsr_long %>% 
  filter(!is.na(Cases) & Cases < 0)

# Unusually high values (outliers)
outliers <- idsr_long %>% 
  group_by(Disease) %>% 
  filter(Cases > quantile(Cases, 0.99, na.rm = TRUE))

# Zero-reporting analysis (silent reporting)
zero_reporting <- idsr_long %>% 
  group_by(Woreda, Disease) %>% 
  summarise(
    Zero_weeks = sum(Cases == 0, na.rm = TRUE),
    Total_weeks = n(),
    Zero_pct = round(100 * Zero_weeks / Total_weeks, 1),
    .groups = "drop"
  ) %>% 
  filter(Zero_pct >= 80)

# Missingness by disease
idsr_long %>% 
  gg_miss_var(facet = "Disease")

# Completeness by woreda
woreda_completeness %>% 
  ggplot(aes(x = reorder(Woreda, Completeness_pct), y = Completeness_pct)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Data Completeness by Woreda (Weeks 28–41)",
    y = "Completeness (%)",
    x = "Woreda"
  )






# Output tables for Excel / reporting
write.csv(disease_completeness, "Disease_Completeness_W28_41.csv", row.names = FALSE)
write.csv(woreda_completeness, "Woreda_Completeness_W28_41.csv", row.names = FALSE)

overall_completeness <- idsr_long %>% 
  summarise(
    Expected = n(),
    Reported = sum(!is.na(Cases)),
    Overall_Completeness_pct = round(100 * Reported / Expected, 1)
  )

# How to check weeks per woreda
weeks_per_woreda<- idsr_long %>%
  group_by(Woreda) %>%
  summarise(Weeks_present = n_distinct(Epi_Week)) %>% 
  arrange(Weeks_present)


# Identify EXTREME OUTLIERS
outliers_extreme <- idsr_long %>%
  filter(!is.na(Cases), Cases >= 0) %>%   # exclude negatives already counted
  group_by(Disease) %>%
  mutate(
    Q1 = quantile(Cases, 0.25, na.rm = TRUE),
    Q3 = quantile(Cases, 0.75, na.rm = TRUE),
    IQR = Q3 - Q1,
    Upper_Extreme = Q3 + 3 * IQR
  ) %>%
  ungroup() %>%
  filter(Cases > Upper_Extreme) 

# Count of extreme outliers
n_outliers <- nrow(outliers_extreme)

# Count of negative records
n_negative <- nrow(negative_cases)

# see where they occur
negative_cases %>%
  select(Region, Zone, Woreda, Disease, Epi_Week, Cases)

# Combine results into a validity summary
validity_summary <- tibble(
  Validity_Issue = c("Negative values", "Extreme outliers"),
  Records_Identified = c(n_negative, n_outliers)
)

# flag validity issues in the dataset
flag_validity_issues <- idsr_long %>%
  mutate(
    Validity_Flag = case_when(
      Cases < 0 ~ "Negative value",
      TRUE ~ "Valid"
    )
  )






