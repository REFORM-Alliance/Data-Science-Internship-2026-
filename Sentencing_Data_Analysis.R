####Read in Libraries####
library(tidyverse)
library(data.table)
library(janitor)
library(here)
library(tictoc)
library(SAScii)
library(DBI)
library(dbplyr)
library(RPostgres)
library(glue)
library(tidygeocoder)


####Connect to Database####
##Database Connection
con <- dbConnect(
  RPostgres::Postgres(),
  host = "reform-cjis-rds-cluster.cluster-cl8mgigamxxo.us-east-1.rds.amazonaws.com",
  port = 5432,
  user = "postgres",
  password = "Reform12345!"
)

on.exit(dbDisconnect(con), add = TRUE)


####Read in Data####
##Aggregated Supervision Data (Aggregated Count Data)
supervision_df <-
  con %>%
  tbl(in_schema("ussc_federal_data", "sentencing_data_aggregated_dashboard")) %>%
  collect() %>%
  mutate(across(c(ends_with("_flag"), starts_with("total_sentenced")),
                ~.x %>%
                  as.numeric() %>% 
                  replace_na(0))) %>%
  rename("po_office" = "po_office_name") %>% 
  left_join(data.frame(state_name = state.name, 
                       state_abb = state.abb) %>% 
              bind_rows(data.frame(state_name = c("Puerto Rico", "District of Columbia", 
                                                  "Guam", "Virgin Islands", "North Mariana Islands"), 
                                   state_abb = c("PR", "DC", "GU", "VI", "MP"))), 
            by = "state_name") %>% 
  filter(is.na(state_abb) == FALSE) %>% 
  mutate(po_office = 
           paste0(po_office, ", ", state_abb) %>% 
           str_replace_all("Washington, D[.]C[.], DC", "Washington, DC")) %>% 
  dplyr::select(-state_abb)

##### Data Wrangling #####
#change relevant variables to factors
supervision_df <- supervision_df %>% 
  mutate(across(c(fiscal_year,
                  neweduc_description,
                  citizen_description,
                  newcit_description,
                  newrace_description,
                  monsex_description,
                  sentence_type_description,
                  offense_category,
                  state_name,
                  state_district,
                  po_office),
                as.factor))

# reorder levels of factor variables 
supervision_df <- supervision_df %>%
  mutate(
    # Set U.S. Citizen as reference (first level)
    newcit_description = relevel(newcit_description, ref = "U.S. Citizen"),
    
    # Set Males as reference (first level)
    monsex_description = relevel(monsex_description, ref = "Male"),
    
    # Set education order with Less Than H.S. Graduate as reference
    neweduc_description = factor(neweduc_description, 
                                 levels = c("Less Than H.S. Graduate",
                                            "H.S. Graduate",
                                            "Some College",
                                            "College Graduate")),
    # Set race/ethnicity order with White as reference
    newrace_description = factor(newrace_description, 
                                   levels = c("White",
                                              "Black",
                                              "Hispanic",
                                               "Other"))
  )
  
#create separate datasets for supervised release vs probation analyses
supervised_release_data <- supervision_df %>% 
  dplyr::filter(total_sentenced_fsr > 0) %>% #filtering data to only include individuals eligible for SR
  dplyr::select(-c(probation_sentence_flag)) %>% 
  mutate(
    sr_rate_filtered = supervised_release_flag / total_sentenced_fsr, # Filtered SR rate (preferred)
    sr_rate_unfiltered = supervised_release_flag / total_sentenced # Unfiltered SR rate (for reference)
  )

probation_data <- supervision_df %>%
  dplyr::select(-c(supervised_release_flag, total_sentenced_fsr)) %>% 
  mutate(prob_rate = probation_sentence_flag / total_sentenced) # probation rate

#### Data Charcterization ###
# Assess number of rows are filtered out
cat("Total rows:", nrow(supervision_df), "\n")
cat("SR eligible rows:", nrow(supervision_df %>% filter(total_sentenced_fsr > 0)), "\n")
cat("Probation eligible rows:", nrow(supervision_df %>% filter(total_sentenced > 0)), "\n")
cat("Rows lost for SR:", nrow(supervision_df) - nrow(supervised_release_data), "\n")
cat("Rows lost for probation:", nrow(supervision_df) - nrow(probation_data), "\n")

# Percentage of data retained for SR analysis
cat("SR data retention:", round(451522/513948 * 100, 1), "%\n")

# People not eligible for SR
excluded_sr <- supervision_df %>%
  filter(total_sentenced_fsr == 0)

# Offense types among excluded (counts and percentages)
excluded_sr %>%
  count(offense_category, sort = TRUE) %>%
  mutate(percentage = round(n / sum(n) * 100, 1)) %>%
  head(10)

# Sentence types among excluded (counts and percentages)
excluded_sr %>%
  count(sentence_type_description, sort = TRUE) %>%
  mutate(percentage = round(n / sum(n) * 100, 1)) %>%
  head(10)
#################################
#### Data visualization ####

# Overall SR rate (percentage) over time (trend)
supervised_release_data %>%
  group_by(fiscal_year) %>%
  summarize(
    sr_rate_percent = sum(supervised_release_flag) / sum(total_sentenced_fsr) *100) %>%
  ggplot(aes(x = fiscal_year, y = sr_rate_percent, group = 1)) +
  geom_line() +
  geom_point() +
  scale_y_continuous(limits = c(75, 95), breaks = c(75, 80, 85, 90, 95), 
                     labels = c(75, 80, 85, 90, 95)) +
  labs(
    title = "Federal Supervised Release Rate Over Time",
    x = "Fiscal Year",
    y = "Rate (%)") +
  theme_minimal(base_size = 15)

# Overall PB rate (percentage) over time (trend)
probation_data %>%
  group_by(fiscal_year) %>%
  summarize(
    pb_rate_percent = sum(probation_sentence_flag) / sum(total_sentenced) *100) %>%
  ggplot(aes(x = fiscal_year, y = pb_rate_percent, group = 1)) +
  geom_line() +
  geom_point() +
  scale_y_continuous(limits = c(0, 25), breaks = c(0, 5, 10, 15, 20, 25), 
                     labels = c(0, 5, 10, 15, 20, 25)) +
  labs(
    title = "Federal Probation Rate Over Time",
    x = "Fiscal Year",
    y = "Rate (%)") +
  theme_minimal(base_size = 15)

# SR rate by race/ethnicity
supervised_release_data %>%
  group_by(newrace_description) %>%
  summarize(
    sr_rate_percent = sum(supervised_release_flag) / sum(total_sentenced_fsr) *100) %>%
    filter(!is.na(newrace_description)) %>%
  ggplot(aes(x = reorder(newrace_description, sr_rate_percent), y = sr_rate_percent)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  scale_y_continuous(limits = c(0, 100), breaks = c(0, 25, 50, 75, 100), 
                     labels = c(0, 25, 50, 75, 100))+
labs(
    title = "Federal Supervised Release Rate by Race/Ethnicity",
    x = "Race/Ethnicity",
    y = "Supervised Release Rate (%)"
  ) +
  theme_minimal()

# SR rate by gender
supervised_release_data %>%
  group_by(monsex_description) %>%
  summarize(
    sr_rate_percent = sum(supervised_release_flag) / sum(total_sentenced_fsr) *100) %>%
  filter(!is.na(monsex_description)) %>%
  ggplot(aes(x = monsex_description, y = sr_rate_percent)) +
  geom_col(fill = "steelblue") +
  scale_y_continuous(limits = c(0, 100), breaks = c(0, 25, 50, 75, 100), 
                     labels = c(0, 25, 50, 75, 100))+
  labs(
    title = "Federal Supervised Release Rate by Gender",
    x = "Gender",
    y = "Supervised Release Rate (%)"
  ) +
  theme_minimal()

# SR rate by offense category
supervised_release_data %>%
  group_by(offense_category) %>%
  summarize(
    sr_rate_percent = sum(supervised_release_flag) / sum(total_sentenced_fsr) *100) %>%
  filter(!is.na(offense_category)) %>%
  ggplot(aes(x = reorder(offense_category, sr_rate_percent), y = sr_rate_percent)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  scale_y_continuous(limits = c(0, 100), breaks = c(0, 25, 50, 75, 100), 
                     labels = c(0, 25, 50, 75, 100))+
  labs(
    title = "Federal Supervised Release Rate by Offense Category",
    x = "Offense Category",
    y = "Supervised Release Rate (Filtered)"
  ) +
  theme_minimal()

# SR rate by citizenship status
supervised_release_data %>%
  group_by(newcit_description) %>%
  summarize(sr_rate_percent = sum(supervised_release_flag) / sum(total_sentenced_fsr) *100) %>%
  filter(!is.na(newcit_description)) %>%
  ggplot(aes(x = reorder(newcit_description, sr_rate_percent), y = sr_rate_percent)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  scale_y_continuous(limits = c(0, 100), breaks = c(0, 25, 50, 75, 100), 
                     labels = c(0, 25, 50, 75, 100))+
  labs(
    title = "Federal Supervised Release Rate by Citizenship Status",
    x = "Citizenship Status",
    y = "Supervised Release Rate (%)"
  ) +
  theme_minimal()

# SR rate by state (top 20 states)
supervised_release_data %>%
  group_by(state_name) %>%
  summarize(
    sr_rate_percent = sum(supervised_release_flag) / sum(total_sentenced_fsr) * 100,
    total = sum(total_sentenced_fsr)  # <- add this
  ) %>%  
  filter(!is.na(state_name)) %>%
  slice_max(total, n = 20) %>%
  ggplot(aes(x = reorder(state_name, sr_rate_percent), y = sr_rate_percent)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  scale_y_continuous(limits = c(0, 100), breaks = c(0, 25, 50, 75, 100), 
                     labels = c(0, 25, 50, 75, 100))+
  labs(
    title = "Federal Supervised Release Rate by State (Top 20 by Volume)",
    x = "State",
    y = "Supervised Release Rate (%)"
  ) +
  theme_minimal()
####################################
# Verify reference levels
levels(supervised_release_data$newrace_description)[1]
levels(supervised_release_data$monsex_description)[1]
levels(supervised_release_data$newcit_description)[1]
levels(supervised_release_data$neweduc_description)[1]

#check for missing demographic/covariate data 
supervised_release_data %>%
  summarize(across(c(newrace_description, 
                     monsex_description,
                     newcit_description,
                     neweduc_description,
                     offense_category,
                     fiscal_year,
                     state_district),
                   ~sum(is.na(.)))) %>%
  pivot_longer(everything(), 
               names_to = "variable", 
               values_to = "n_missing") %>%
  mutate(pct_missing = round(n_missing / nrow(supervised_release_data) * 100, 1)) %>%
  arrange(desc(n_missing))

probation_data %>%
  summarize(across(c(newrace_description, 
                     monsex_description,
                     newcit_description,
                     neweduc_description,
                     offense_category,
                     fiscal_year,
                     state_district),
                   ~sum(is.na(.)))) %>%
  pivot_longer(everything(), 
               names_to = "variable", 
               values_to = "n_missing") %>%
  mutate(pct_missing = round(n_missing / nrow(probation_data) * 100, 1)) %>%
  arrange(desc(n_missing))

####### Assessment of Missing Demographic Variables #######
library(finalfit) #to check for missingness at random
library(visdat) #visualize missing data

#visualize missing demographic data
#vis_miss(supervised_release_data[,c(1:3,7,8,10,11)], sort_miss=T, warn_large_data = F)

#vis_miss(probation_data[,c(1:3,7,8,10,11)], sort_miss=T, warn_large_data = F) #missing variables of interest (education, race, citizenship, sex)

## Examine percent missing data
supervised_release_missing_demographics <- supervised_release_data %>%
  ff_glimpse(c(7,8,10,11)) 

supervised_release_missing_demographics = as.data.frame(supervised_release_missing_demographics[["Categorical"]])

probation_missing_demographics <- probation_data %>%
  ff_glimpse(c(7,8,10,11)) 

probation_missing_demographics = as.data.frame(probation_missing_demographics[["Categorical"]])


### Check for associations between missing and observed data for each metal

supervised_release_data_missing_plotting <- supervised_release_data
probation_data_missing_plotting <- probation_data

#rename education categories for plotting (shorten labels)
levels(supervised_release_data_missing_plotting$neweduc_description) <- 
  (c("Less Than H.S. Graduate" = "< H.S Grad", 
     "H.S. Graduate" = "H.S. Grad", 
     "Some College" = "Some Coll.", 
      "College Graduate" = "Coll. Grad"))

levels(probation_data_missing_plotting$neweduc_description) <- 
  (c("Less Than H.S. Graduate" = "< H.S Grad", 
     "H.S. Graduate" = "H.S. Grad", 
     "Some College" = "Some Coll.", 
     "College Graduate" = "Coll. Grad"))

#rename variables for plotting
supervised_release_data_missing_plotting <- supervised_release_data_missing_plotting %>%
  rename(
    Education = neweduc_description,
    Race = newrace_description,
    Citizenship = newcit_description,
    Sex = monsex_description, 
    SR_Sentence = supervised_release_flag)

probation_data_missing_plotting <- probation_data_missing_plotting %>%
  rename(
    Education = neweduc_description,
    Race = newrace_description,
    Citizenship = newcit_description,
    Sex = monsex_description, 
    PB_Sentence = probation_sentence_flag)

explanatory = c("Education", "Race", "Citizenship", "Sex")

dependent_SR = c("SR_Sentence")

dependent_PB = c("PB_Sentence")

#check for asssociations between missing and observed data (missing_pairs, missing_compare)

SR_missing_pairs <- supervised_release_data_missing_plotting %>%
  missing_pairs(dependent_SR, explanatory)

SR_missing_pairs #missingness in education appears to differ by: race, sex, citizenship
                 #missingess in race appears to differ by: sex, citizenship, education

PB_missing_pairs <- probation_data_missing_plotting %>%
  missing_pairs(dependent_PB, explanatory)

PB_missing_pairs #missingness in education appears to differ by: race, sex, citizenship
                 #missingess in race appears to differ by: sex, citizenship, education


explanatory_education = c("Race", "Citizenship", "Sex")
dependent_education = "Education"

explanatory_race = c("Education", "Citizenship", "Sex")
dependent_race = "Race"
  
#Education comparison
SR_sentencing_education_missing_compare <- 
  supervised_release_data_missing_plotting %>%
  missing_compare(dependent_education, explanatory_education)

print(SR_sentencing_education_missing_compare) #significant relationship between education missingness and:
                                               #race, citizenship
                                               #(proportion of missingness greater in hispanic individuals and non-U.S. citizens)

PB_sentencing_education_missing_compare <-
  probation_data_missing_plotting %>% 
  missing_compare(dependent_education, explanatory_education)

print(PB_sentencing_education_missing_compare) #significant relationship between education missingness and:
                                                #race, citizenship and sex
                                                #(proportion of missingness greater in hispanic individuals, females, and non-U.S. citizens)


#Race comparison
SR_sentencing_race_missing_compare <- 
  supervised_release_data_missing_plotting %>%
  missing_compare(dependent_race, explanatory_race)

print(SR_sentencing_race_missing_compare) #significant relationship between race missingness and:
                                               #education, citizenship, and sex
                                               #(proportion of missingness greater in hispanic individuals and non-U.S. citizens)


PB_sentencing_race_missing_compare <- 
  probation_data_missing_plotting %>%
  missing_compare(dependent_race, explanatory_race)

print(PB_sentencing_race_missing_compare) #significant relationship between race missingness and:
                                          #education, citizenship, and sex
                                          #(proportion of missingness greater in hispanic individuals and non-U.S. citizens)

###################
#make new datasets that only has inviduals with complete demographic/covariate data
supervised_release_data_complete <- supervised_release_data %>%
  filter(!is.na(newrace_description),
         !is.na(monsex_description),
         !is.na(newcit_description),
         !is.na(neweduc_description))

probation_data_complete <- probation_data %>%
  filter(!is.na(newrace_description),
         !is.na(monsex_description),
         !is.na(newcit_description),
         !is.na(neweduc_description))

# Check how much data is retained
cat("Pct retained:", round(nrow(supervised_release_data_complete) / 
                             nrow(supervised_release_data) * 100, 1), "%\n") # (94.2% retained)

cat("Pct retained:", round(nrow(probation_data_complete) / 
                             nrow(probation_data) * 100, 1), "%\n") # (92.7% retained)

#Filter out North Mariana Islands from SR and PB datasets due to data sparsity
supervised_release_data_complete <- supervised_release_data_complete %>%
  filter(state_district != "North Mariana Islands") %>% 
  mutate(state_district = droplevels(state_district)) #dropping North Mariana Island as a level

probation_data_complete <- probation_data_complete %>%
  filter(state_district != "North Mariana Islands") %>% 
  mutate(state_district = droplevels(state_district)) #dropping North Mariana Island as a level
##########################################################################

# Statistical Modeling
library(glmmTMB)

# Supervised Release Complete Case Analysis (missing demographic data excluded)
    #nested random effects (judicial district nested within state)
model_sr_tmb_nested <- glmmTMB( 
  cbind(supervised_release_flag,
        total_sentenced_fsr - supervised_release_flag) ~
    age +
    newrace_description +
    monsex_description +
    newcit_description +
    neweduc_description +
    offense_category +
    fiscal_year +
    (1 | state_name/state_district),  # nested specification
  data = supervised_release_data_complete,
  family = binomial(link = "logit")
)

summary(model_sr_tmb_nested)
AIC(model_sr_tmb_nested)

# Calculate and print variance inflation factor (VIF) (to assess multicollinearity)
library(performance)
check_collinearity(model_sr_tmb_nested)

# Extract results
model_sr_tmb_nested_results <- data.frame(
  OR = exp(fixef(model_sr_tmb_nested)$cond),
  CI_lower = exp(confint(model_sr_tmb_nested,
                         parm = "beta_",
                         method = "Wald"))[,1],
  CI_upper = exp(confint(model_sr_tmb_nested,
                         parm = "beta_",
                         method = "Wald"))[,2],
  p_value = summary(model_sr_tmb_nested)$coefficients$cond[,4]
) %>%
  round(3)

print(model_sr_tmb_nested_results)

# Random effects variance components
VarCorr(model_sr_tmb_nested)

# Extract Random effects variance components
SR_nested_varcorr_list <- VarCorr(model_sr_tmb_nested)$cond

# Build ICC dataframe programmatically
SR_nested_icc_df <- data.frame(
  component = c("District (nested intercept)",
                "State (intercept)",
                "Residual (binomial)"),
  group = c("state_district:state_name",
            "state_name",
            "residual"),
  sd = c(
    attr(SR_nested_varcorr_list[["state_district:state_name"]], 
         "stddev")[[1]],
    attr(SR_nested_varcorr_list[["state_name"]], 
         "stddev")[[1]],
    NA
  )
) %>%
  mutate(
    variance = case_when(
      group == "residual" ~ pi^2/3,
      TRUE ~ sd^2
    ),
    total_var = sum(variance),
    icc = variance / total_var,
    sd = round(sd, 4),
    variance = round(variance, 4),
    icc = round(icc, 4)
  )

# Add combined ICC summary row
SR_nested_icc_summary <- data.frame(
  component = "Combined geographic",
  group = NA,
  sd = NA,
  variance = NA,
  total_var = NA,
  icc = sum(SR_nested_icc_df$icc[SR_nested_icc_df$group %in%
                                   c("state_district:state_name",
                                     "state_name")])
)

# Combine into final table
SR_nested_icc_final <- bind_rows(SR_nested_icc_df,
                                 SR_nested_icc_summary)

# Print results
print(SR_nested_icc_final %>%
        select(component, sd, variance, icc))

# Nested random effects (judicial district nested within state)
# with additional random effect for fiscal year
model_sr_tmb_nested_random_year <- glmmTMB(
  cbind(supervised_release_flag,
        total_sentenced_fsr - supervised_release_flag) ~
    age +
    newrace_description +
    monsex_description +
    newcit_description +
    neweduc_description +
    offense_category +
    (1 | state_name/state_district) +  # nested geographic random effects
    (1 | fiscal_year),                  # random effect for fiscal year
  data = supervised_release_data_complete,
  family = binomial(link = "logit")
)

summary(model_sr_tmb_nested_random_year)

# Compare AIC between models
AIC(model_sr_tmb_nested,              # nested, fiscal year as fixed effect
    model_sr_tmb_nested_random_year)  # nested, fiscal year as random effect

######################
# Probation Complete Case Analysis (missing demographic data excluded)
      #nested random effects (judicial district nested within state)
model_pb_tmb_nested <- glmmTMB(
  cbind(probation_sentence_flag,
        total_sentenced - probation_sentence_flag) ~
    age +
    newrace_description +
    monsex_description +
    newcit_description +
    neweduc_description +
    offense_category +
    fiscal_year +
    (1 | state_name/state_district),
  data = probation_data_complete,
  family = binomial(link = "logit")
)

summary(model_pb_tmb_nested)

# Calculate and print variance inflation factor (VIF) (to assess multicollinearity)
library(performance)
check_collinearity(model_pb_tmb_nested)

# Extract ORs
model_pb_tmb_nested_results <- data.frame(
  OR = exp(fixef(model_pb_tmb_nested)$cond),
  CI_lower = exp(confint(model_pb_tmb_nested,
                         parm = "beta_",
                         method = "Wald"))[,1],
  CI_upper = exp(confint(model_pb_tmb_nested,
                         parm = "beta_",
                         method = "Wald"))[,2],
  p_value = summary(model_pb_tmb_nested)$coefficients$cond[,4]
) %>%
  round(3)

print(model_pb_tmb_nested_results)

# Random effects variance components
VarCorr(model_pb_tmb_nested)

# Probation nested model ICC
PB_nested_varcorr_list <- VarCorr(model_pb_tmb_nested)$cond

PB_nested_icc_df <- data.frame(
  component = c("District (nested intercept)",
                "State (intercept)",
                "Residual (binomial)"),
  group = c("state_district:state_name",
            "state_name",
            "residual"),
  sd = c(
    attr(PB_nested_varcorr_list[["state_district:state_name"]], 
         "stddev")[[1]],
    attr(PB_nested_varcorr_list[["state_name"]], 
         "stddev")[[1]],
    NA
  )
) %>%
  mutate(
    variance = case_when(
      group == "residual" ~ pi^2/3,
      TRUE ~ sd^2
    ),
    total_var = sum(variance),
    icc = variance / total_var,
    sd = round(sd, 4),
    variance = round(variance, 4),
    icc = round(icc, 4)
  )

PB_nested_icc_summary <- data.frame(
  component = "Combined geographic",
  group = NA,
  sd = NA,
  variance = NA,
  total_var = NA,
  icc = sum(PB_nested_icc_df$icc[PB_nested_icc_df$group %in%
                                   c("state_district:state_name",
                                     "state_name")])
)

PB_nested_icc_final <- bind_rows(PB_nested_icc_df,
                                 PB_nested_icc_summary)

print(PB_nested_icc_final %>%
        select(component, sd, variance, icc))

##### Sensitivity Analyses ###### 

# Create datasets with missing as separate category
supervised_release_data_sensitivity <- supervised_release_data %>%
  mutate(
    newrace_description = fct_na_value_to_level(
      newrace_description, level = "Unknown/Missing"),
    monsex_description = fct_na_value_to_level(
      monsex_description, level = "Unknown/Missing"),
    newcit_description = fct_na_value_to_level(
      newcit_description, level = "Unknown/Missing"),
    neweduc_description = fct_na_value_to_level(
      neweduc_description, level = "Unknown/Missing")
  )

probation_data_sensitivity <- probation_data %>%
  mutate(
    newrace_description = fct_na_value_to_level(
      newrace_description, level = "Unknown/Missing"),
    monsex_description = fct_na_value_to_level(
      monsex_description, level = "Unknown/Missing"),
    newcit_description = fct_na_value_to_level(
      newcit_description, level = "Unknown/Missing"),
    neweduc_description = fct_na_value_to_level(
      neweduc_description, level = "Unknown/Missing")
  )

# Verify no missing values remain
supervised_release_data_sensitivity %>%
  summarize(across(c(newrace_description, monsex_description,
                     newcit_description, neweduc_description),
                   ~sum(is.na(.))))

probation_data_sensitivity %>%
  summarize(across(c(newrace_description, monsex_description,
                     newcit_description, neweduc_description),
                   ~sum(is.na(.))))


# Nested random effects (judicial district nested within state):
      #Missing demographics as separate category
model_sr_tmb_nested_sensitivity <- glmmTMB( #supervised release data
  cbind(supervised_release_flag,
        total_sentenced_fsr - supervised_release_flag) ~
    age +
    newrace_description +
    monsex_description +
    newcit_description +
    neweduc_description +
    offense_category +
    fiscal_year +
    (1 | state_name/state_district),  # nested specification
  data = supervised_release_data_sensitivity,
  family = binomial(link = "logit")
)

summary(model_sr_tmb_nested_sensitivity)

model_pb_tmb_nested_sensitivity <- glmmTMB( #probation data
  cbind(probation_sentence_flag,
        total_sentenced - probation_sentence_flag) ~
    age +
    newrace_description +
    monsex_description +
    newcit_description +
    neweduc_description +
    offense_category +
    fiscal_year +
    (1 | state_name/state_district),  # nested specification
  data = probation_data_sensitivity,
  family = binomial(link = "logit")
)

summary(model_pb_tmb_nested_sensitivity)

# Extract results
model_sr_tmb_nested_sensitivity_results <- data.frame( #supervised release data
  OR = exp(fixef(model_sr_tmb_nested_sensitivity)$cond),
  CI_lower = exp(confint(model_sr_tmb_nested_sensitivity,
                         parm = "beta_",
                         method = "Wald"))[,1],
  CI_upper = exp(confint(model_sr_tmb_nested_sensitivity,
                         parm = "beta_",
                         method = "Wald"))[,2],
  p_value = summary(model_sr_tmb_nested_sensitivity)$coefficients$cond[,4]
) %>%
  round(3)

print(model_sr_tmb_nested_sensitivity_results)

model_pb_tmb_nested_sensitivity_results <- data.frame( #probation data
  OR = exp(fixef(model_pb_tmb_nested_sensitivity)$cond),
  CI_lower = exp(confint(model_pb_tmb_nested_sensitivity,
                         parm = "beta_",
                         method = "Wald"))[,1],
  CI_upper = exp(confint(model_pb_tmb_nested_sensitivity,
                         parm = "beta_",
                         method = "Wald"))[,2],
  p_value = summary(model_pb_tmb_nested_sensitivity)$coefficients$cond[,4]
) %>%
  round(3)

print(model_pb_tmb_nested_sensitivity_results)


# Random effects variance components
VarCorr(model_sr_tmb_nested_sensitivity)
VarCorr(model_pb_tmb_nested_sensitivity)

#### Mulitple Imputation Using MICE Package #######
library(mice)
library(naniar)
library(future)
library(miceRanger)

#make separate dataset for imputation
supervised_release_data_mice <- supervised_release_data %>%
  filter(state_district != "North Mariana Islands") %>% #Remove North Mariana Islands due to data sparsity
  select(age, newrace_description,
         monsex_description, newcit_description,
         neweduc_description, offense_category,
         fiscal_year, state_name, state_district,
         supervised_release_flag, total_sentenced_fsr)

#make separate dataset for imputation
probation_data_mice <- probation_data %>%
  filter(state_district != "North Mariana Islands") %>% #Remove North Mariana Islands due to data sparsity
  select(age, newrace_description,
         monsex_description, newcit_description,
         neweduc_description, offense_category,
         fiscal_year, state_name, state_district,
         probation_sentence_flag, total_sentenced)

# Clear environment first
rm(list = setdiff(ls(), c("supervised_release_data_mice", #retains only these elements
                          "probation_data_mice")))
gc()

# Run miceRanger
set.seed(123) #set seed for reproducibility
SR_ranger_obj <- miceRanger(
  data = supervised_release_data_mice,
  m = 5,
  maxiter = 5,
  parallel = FALSE,
  verbose = TRUE,
  num.trees = 50,
  # Specify which variables to impute: only those with missing data
  vars = c("newrace_description",
           "monsex_description",
           "newcit_description",
           "neweduc_description")
)

set.seed(123) #set seed for reproducibility
PB_ranger_obj <- miceRanger(
  data = probation_data_mice,
  m = 5,
  maxiter = 5,
  parallel = FALSE,
  verbose = TRUE,
  num.trees = 50,
  # Specify which variables to impute: only those with missing data
  vars = c("newrace_description",
           "monsex_description",
           "newcit_description",
           "neweduc_description")
)

# Store Extract complete datasets
SR_imputed_data <- completeData(SR_ranger_obj) #supervised release
PB_imputed_data <- completeData(PB_ranger_obj) #probation

# Save the full miceRanger object first
saveRDS(SR_ranger_obj, 
        "SR_ranger_obj.rds")

saveRDS(PB_ranger_obj, 
        "PB_ranger_obj.rds")

# Save individual datasets if needed
saveRDS(SR_imputed_data,
        "SR_imputed_data.rds")

saveRDS(PB_imputed_data,
        "PB_imputed_data.rds")

# Fit GLMM to each of the 5 imputed datasets
models_sr_mice <- lapply(seq_along(SR_imputed_data), 
                         function(i) {
                           cat("Running model", i, "of 5 -",
                               format(Sys.time(), "%H:%M:%S"), "\n")
                           
                           result <- tryCatch(
                             glmmTMB(
                               cbind(supervised_release_flag,
                                     total_sentenced_fsr - supervised_release_flag) ~
                                 age + newrace_description + monsex_description +
                                 newcit_description + neweduc_description +
                                 offense_category + fiscal_year +
                                 (1 | state_name/state_district),
                               data = SR_imputed_data[[i]],
                               family = binomial(link = "logit"),
                               control = glmmTMBControl(
                                 optCtrl = list(iter.max = 1000,
                                                eval.max = 1000)
                               )
                             ),
                             error = function(e) {
                               cat("Error in model", i, ":",
                                   conditionMessage(e), "\n")
                               NULL
                             }
                           )
                           
                           cat("Completed model", i, "-",
                               format(Sys.time(), "%H:%M:%S"), "\n")
                           
                           saveRDS(result,
                                   paste0("SR_mice_nested_model_",
                                          i, ".rds"))
                           result
                         })
saveRDS(models_sr_mice,
        "models_sr_mice.rds")

models_pb_mice <- lapply(seq_along(PB_imputed_data), 
                         function(i) {
                           cat("Running model", i, "of 5 -",
                               format(Sys.time(), "%H:%M:%S"), "\n")
                           
                           result <- tryCatch(
                             glmmTMB(
                               cbind(probation_sentence_flag,
                                     total_sentenced - probation_sentence_flag) ~
                                 age + newrace_description + monsex_description +
                                 newcit_description + neweduc_description +
                                 offense_category + fiscal_year +
                                 (1 | state_name/state_district),
                               data = PB_imputed_data[[i]],
                               family = binomial(link = "logit"),
                               control = glmmTMBControl(
                                 optCtrl = list(iter.max = 1000,
                                                eval.max = 1000)
                               )
                             ),
                             error = function(e) {
                               cat("Error in model", i, ":",
                                   conditionMessage(e), "\n")
                               NULL
                             }
                           )
                           
                           cat("Completed model", i, "-",
                               format(Sys.time(), "%H:%M:%S"), "\n")
                           
                           saveRDS(result,
                                   paste0("PB_mice_nested_model_",
                                          i, ".rds"))
                           result
                         })

saveRDS(models_pb_mice,
        "models_pb_mice.rds")

# Calculate and print variance inflation factor (VIF) (to assess multicollinearity)
library(performance)
check_collinearity(models_SR_mice)
check_collinearity(models_pb_mice)

#Extract coefficients from each imputed model
library(broom.mixed) # provides tidy() for mixed models

coef_SR_list <- lapply(models_sr_mice, function(model) {
  tidy(model, effects = "fixed") %>%
    select(term, estimate, std.error)
})

coef_PB_list <- lapply(models_pb_mice, function(model) {
  tidy(model, effects = "fixed") %>%
    select(term, estimate, std.error)
})

# Pool the results
pooled_manually_SR <- coef_SR_list %>%
  bind_rows(.id = "imputation") %>%
  group_by(term) %>%
  summarize(
    pooled_estimate = mean(estimate),
    within_var = mean(std.error^2),
    between_var = var(estimate),
    total_var = within_var + (1 + 1/5) * between_var,
    pooled_se = sqrt(total_var),
    pooled_OR = exp(pooled_estimate),
    CI_lower = exp(pooled_estimate - 1.96 * pooled_se),
    CI_upper = exp(pooled_estimate + 1.96 * pooled_se),
    z_stat = pooled_estimate / pooled_se,
    p_value = 2 * pnorm(abs(z_stat), lower.tail = FALSE),
    .groups = "drop"
  ) %>%
  mutate(across(c(pooled_OR, CI_lower, CI_upper, p_value),
                ~round(., 3)))

pooled_manually_PB <- coef_PB_list %>%
  bind_rows(.id = "imputation") %>%
  group_by(term) %>%
  summarize(
    pooled_estimate = mean(estimate),
    within_var = mean(std.error^2),
    between_var = var(estimate),
    total_var = within_var + (1 + 1/5) * between_var,
    pooled_se = sqrt(total_var),
    pooled_OR = exp(pooled_estimate),
    CI_lower = exp(pooled_estimate - 1.96 * pooled_se),
    CI_upper = exp(pooled_estimate + 1.96 * pooled_se),
    z_stat = pooled_estimate / pooled_se,
    p_value = 2 * pnorm(abs(z_stat), lower.tail = FALSE),
    .groups = "drop"
  ) %>%
  mutate(across(c(pooled_OR, CI_lower, CI_upper, p_value),
                ~round(., 3)))

# Full results including fiscal year
pooled_manually_SR %>%
  select(term, pooled_OR, CI_lower, CI_upper, p_value) %>%
  print(n = Inf)

pooled_manually_PB %>%
  select(term, pooled_OR, CI_lower, CI_upper, p_value) %>%
  print(n = Inf)
############################################
#do for both complete case and imputation data (Start with this before looking for interactions)
#compare amount of variation explained by these models (compared to complete case and imputed models w. fixed effect for fiscal year and compared to each other)

### Nested Models with first-order autoregressive for fiscal year (AR1)

### Complete Case AR1 models

# Clear environment first
rm(list = setdiff(ls(), c("supervised_release_data_complete", 
                          "probation_data_complete")))
gc()

# Add required variables to each complete case dataset
supervised_release_data_complete <- supervised_release_data_complete %>%
  mutate(
    year_f = factor(fiscal_year,
                    levels = sort(unique(fiscal_year))),
    dummy = factor(1))

probation_data_complete <- probation_data_complete %>%
  mutate(
    year_f = factor(fiscal_year,
                    levels = sort(unique(fiscal_year))),
    dummy = factor(1))

model_sr_tmb_nested_AR_year <- glmmTMB( # AR1 model for complete case SR data
  cbind(supervised_release_flag,
        total_sentenced_fsr - supervised_release_flag) ~
    age +
    newrace_description +
    monsex_description +
    newcit_description +
    neweduc_description +
    offense_category +
    # Non-AR terms: nested state and judicial district
    (1 | state_name/state_district) +
    # AR terms: national and district temporal
    ar1(0 + year_f | dummy) +  
    ar1(0 + year_f | state_district),
  data = supervised_release_data_complete,
  family = binomial(link = "logit"),
  control = glmmTMBControl(
    optCtrl = list(iter.max = 1000,
                   eval.max = 1000)
  )
)

summary(model_sr_tmb_nested_AR_year)
AIC(model_sr_tmb_nested_AR_year)

# Compare AIC between nested and AR1 models
AIC(model_sr_tmb_nested, model_sr_tmb_nested_AR_year) #AR1 model has lower AIC

# Calculate and print variance inflation factor (VIF) (to assess multicollinearity)
library(performance)
check_collinearity(model_sr_tmb_nested_AR_year)

# Extract results
model_sr_tmb_nested_AR_year_results <- data.frame(
  OR = exp(fixef(model_sr_tmb_nested_AR_year)$cond),
  CI_lower = exp(confint(model_sr_tmb_nested_AR_year,
                         parm = "beta_",
                         method = "Wald"))[,1],
  CI_upper = exp(confint(model_sr_tmb_nested_AR_year,
                         parm = "beta_",
                         method = "Wald"))[,2],
  p_value = summary(model_sr_tmb_nested_AR_year)$coefficients$cond[,4]
) %>%
  round(3)

print(model_sr_tmb_nested_AR_year_results)

# Extract Random effects variance components
SR_AR_varcorr_list <- VarCorr(model_sr_tmb_nested_AR_year)$cond

# Build a single dataframe with all components
SR_AR_icc_df <- data.frame(
  component = c("District (nested intercept)", 
                "State (intercept)",
                "National temporal (AR1)",
                "District temporal (AR1)",
                "Residual (binomial)"),
  group = c("state_district:state_name",
            "state_name",
            "dummy",
            "state_district",
            "residual"),
  sd = c(
    attr(SR_AR_varcorr_list[["state_district:state_name"]], "stddev")[[1]],
    attr(SR_AR_varcorr_list[["state_name"]], "stddev")[[1]],
    attr(SR_AR_varcorr_list[["dummy"]], "stddev")[[1]],
    attr(SR_AR_varcorr_list[["state_district"]], "stddev")[[1]],
    NA
  ),
  ar1_cor = c(
    NA,  # non-AR term
    NA,  # non-AR term
    attr(SR_AR_varcorr_list[["dummy"]], "correlation")[1,2],
    attr(SR_AR_varcorr_list[["state_district"]], "correlation")[1,2],
    NA
  )
) %>%
  mutate(
    # Variance calculation
    # Non-AR terms: SD^2
    # AR terms: SD^2 / (1 - cor^2) 
    # Residual: pi^2/3
    variance = case_when(
      group == "residual" ~ pi^2/3,
      is.na(ar1_cor) ~ sd^2,
      !is.na(ar1_cor) ~ sd^2 / (1 - ar1_cor^2)
    ),
    # Total variance (sum of all components)
    total_var = sum(variance),
    # ICC = component variance / total variance
    icc = variance / total_var,
    # Round for display
    sd = round(sd, 4),
    ar1_cor = round(ar1_cor, 4),
    variance = round(variance, 4),
    icc = round(icc, 4)
  )

# Add combined ICCs as summary rows
SR_AR_icc_summary <- data.frame(
  component = c("Combined geographic (intercepts only)",
                "Combined all random effects"),
  group = NA,
  sd = NA,
  ar1_cor = NA,
  variance = NA,
  total_var = NA,
  icc = c(
    sum(SR_AR_icc_df$icc[SR_AR_icc_df$group %in% 
                           c("state_district:state_name", 
                             "state_name")]),
    sum(SR_AR_icc_df$icc[SR_AR_icc_df$group != "residual" & 
                           !is.na(SR_AR_icc_df$group)])
  )
)

# Combine into final table
SR_AR_icc_final <- bind_rows(SR_AR_icc_df, SR_AR_icc_summary)

# Print final table
print(SR_AR_icc_final %>% 
        select(component, sd, ar1_cor, variance, icc))

model_pb_tmb_nested_AR_year <- glmmTMB( # AR1 model for complete case PB data
  cbind(probation_sentence_flag,
        total_sentenced - probation_sentence_flag) ~
    age +
    newrace_description +
    monsex_description +
    newcit_description +
    neweduc_description +
    offense_category +
    # Non-AR terms: nested state and judicial district
    (1 | state_name/state_district) +
    # AR terms: national and district temporal
    ar1(0 + year_f | dummy) +  
    ar1(0 + year_f | state_district),
  data = probation_data_complete,
  family = binomial(link = "logit"),
  control = glmmTMBControl(
    optCtrl = list(iter.max = 1000,
                   eval.max = 1000)
  )
)

summary(model_pb_tmb_nested_AR_year)
AIC(model_pb_tmb_nested_AR_year)

# Compare AIC between nested and AR1 models
AIC(model_pb_tmb_nested, model_pb_tmb_nested_AR_year) #AR1 model has lower AIC

# Calculate and print variance inflation factor (VIF) (to assess multicollinearity)
library(performance)
check_collinearity(model_pb_tmb_nested_AR_year)

# Extract results
model_pb_tmb_nested_AR_year_results <- data.frame(
  OR = exp(fixef(model_pb_tmb_nested_AR_year)$cond),
  CI_lower = exp(confint(model_pb_tmb_nested_AR_year,
                         parm = "beta_",
                         method = "Wald"))[,1],
  CI_upper = exp(confint(model_pb_tmb_nested_AR_year,
                         parm = "beta_",
                         method = "Wald"))[,2],
  p_value = summary(model_pb_tmb_nested_AR_year)$coefficients$cond[,4]
) %>%
  round(3)

print(model_pb_tmb_nested_AR_year_results)

# Extract Random effects variance components
PB_AR_varcorr_list <- VarCorr(model_pb_tmb_nested_AR_year)$cond

# Build a single dataframe with all components
PB_AR_icc_df <- data.frame(
  component = c("District (nested intercept)", 
                "State (intercept)",
                "National temporal (AR1)",
                "District temporal (AR1)",
                "Residual (binomial)"),
  group = c("state_district:state_name",
            "state_name",
            "dummy",
            "state_district",
            "residual"),
  sd = c(
    attr(PB_AR_varcorr_list[["state_district:state_name"]], "stddev")[[1]],
    attr(PB_AR_varcorr_list[["state_name"]], "stddev")[[1]],
    attr(PB_AR_varcorr_list[["dummy"]], "stddev")[[1]],
    attr(PB_AR_varcorr_list[["state_district"]], "stddev")[[1]],
    NA
  ),
  ar1_cor = c(
    NA,  # non-AR term
    NA,  # non-AR term
    attr(PB_AR_varcorr_list[["dummy"]], "correlation")[1,2],
    attr(PB_AR_varcorr_list[["state_district"]], "correlation")[1,2],
    NA
  )
) %>%
  mutate(
    # Variance calculation
    # Non-AR terms: SD^2
    # AR terms: SD^2 / (1 - cor^2)
    # Residual: pi^2/3
    variance = case_when(
      group == "residual" ~ pi^2/3,
      is.na(ar1_cor) ~ sd^2,
      !is.na(ar1_cor) ~ sd^2 / (1 - ar1_cor^2)
    ),
    # Total variance (sum of all components)
    total_var = sum(variance),
    # ICC = component variance / total variance
    icc = variance / total_var,
    # Round for display
    sd = round(sd, 4),
    ar1_cor = round(ar1_cor, 4),
    variance = round(variance, 4),
    icc = round(icc, 4)
  )

# Add combined ICCs as summary rows
PB_AR_icc_summary <- data.frame(
  component = c("Combined geographic (intercepts only)",
                "Combined district (district AR1 + district intercept)",
                "Combined all random effects"),
  group = NA,
  sd = NA,
  ar1_cor = NA,
  variance = NA,
  total_var = NA,
  icc = c(
    sum(PB_AR_icc_df$icc[PB_AR_icc_df$group %in% 
                           c("state_district:state_name", 
                             "state_name")]),
    sum(PB_AR_icc_df$icc[PB_AR_icc_df$group %in%
                           c("state_district:state_name",
                             "state_district")]),
    sum(PB_AR_icc_df$icc[PB_AR_icc_df$group != "residual" & 
                           !is.na(PB_AR_icc_df$group)])
  )
)

# Combine into final table
PB_AR_icc_final <- bind_rows(PB_AR_icc_df, PB_AR_icc_summary)

# Print final table
print(PB_AR_icc_final %>% 
        select(component, sd, ar1_cor, variance, icc))

### Imputed AR1 models
# Add required variables to each imputed dataset
SR_imputed_data_AR_year <- lapply(SR_imputed_data, #supervised release
                              function(data) {
                                data %>%
                                  mutate(
                                    #year factor
                                    year_f = factor(fiscal_year,
                                                    levels = sort(unique(fiscal_year))),
                                    dummy = factor(1) #dummy factor for national AR1
                                  )
                              })

PB_imputed_data_AR_year <- lapply(PB_imputed_data, #probation
                                  function(data) {
                                    data %>%
                                      mutate(
                                        #year factor
                                        year_f = factor(fiscal_year,
                                                        levels = sort(unique(fiscal_year))),
                                        dummy = factor(1) #dummy factor for national AR1
                                      )
                                  })

# Run model on all 5 datasets (with AR1 terms)
models_sr_mice_AR_year <- lapply(seq_along(SR_imputed_data_AR_year),
                             function(i) {
                               cat("Running model", i, "of 5 -",
                                   format(Sys.time(), "%H:%M:%S"), "\n")
                               
                               result <- tryCatch(
                                 glmmTMB(
                                   cbind(supervised_release_flag,
                                         total_sentenced_fsr - supervised_release_flag) ~
                                     age +
                                     newrace_description +
                                     monsex_description +
                                     newcit_description +
                                     neweduc_description +
                                     offense_category +
                                     # Non-AR terms: nested state and judicial district
                                     (1 | state_name/state_district) +
                                     # AR terms: national and district temporal
                                     ar1(0 + year_f | dummy) +  
                                     ar1(0 + year_f | state_district),
                                   data = SR_imputed_data_AR_year[[i]],
                                   family = binomial(link = "logit"),
                                   control = glmmTMBControl(
                                     optCtrl = list(iter.max = 1000,
                                                    eval.max = 1000)
                                   )
                                 ),
                                 error = function(e) {
                                   cat("Error in model", i, ":",
                                       conditionMessage(e), "\n")
                                   NULL
                                 }
                               )
                               
                               cat("Completed model", i, "-",
                                   format(Sys.time(), "%H:%M:%S"), "\n")
                               
                               # Save after each model
                               if(!is.null(result)) {
                                 saveRDS(result,
                                         paste0("SR_mice_ar1_model_",
                                                i, "_2025.rds"))
                               }
                               
                               result
                             })

models_pb_mice_AR_year <- lapply(seq_along(PB_imputed_data_AR_year),
                                 function(i) {
                                   cat("Running model", i, "of 5 -",
                                       format(Sys.time(), "%H:%M:%S"), "\n")
                                   
                                   result <- tryCatch(
                                     glmmTMB(
                                       cbind(probation_sentence_flag,
                                             total_sentenced - probation_sentence_flag) ~
                                         age +
                                         newrace_description +
                                         monsex_description +
                                         newcit_description +
                                         neweduc_description +
                                         offense_category +
                                         # Non-AR terms: nested state and judicial district
                                         (1 | state_name/state_district) +
                                         # AR terms: national and district temporal
                                         ar1(0 + year_f | dummy) +  
                                         ar1(0 + year_f | state_district),
                                       data = PB_imputed_data_AR_year[[i]],
                                       family = binomial(link = "logit"),
                                       control = glmmTMBControl(
                                         optCtrl = list(iter.max = 1000,
                                                        eval.max = 1000)
                                       )
                                     ),
                                     error = function(e) {
                                       cat("Error in model", i, ":",
                                           conditionMessage(e), "\n")
                                       NULL
                                     }
                                   )
                                   
                                   cat("Completed model", i, "-",
                                       format(Sys.time(), "%H:%M:%S"), "\n")
                                   
                                   # Save after each model
                                   if(!is.null(result)) {
                                     saveRDS(result,
                                             paste0("PB_mice_ar1_model_",
                                                    i, ".rds"))
                                   }
                                   
                                   result
                                 })

# Check convergence
SR_converged_AR <- sapply(models_sr_mice_AR_year, 
                          function(m) {
                            !is.null(m) && m$fit$convergence == 0
                          })
cat("Models converged:", sum(SR_converged_AR), "out of 5\n")

PB_converged_AR <- sapply(models_pb_mice_AR_year, 
                          function(m) {
                            !is.null(m) && m$fit$convergence == 0
                          })
cat("Models converged:", sum(PB_converged_AR), "out of 5\n")

# Save
saveRDS(models_sr_mice_AR_year, "models_sr_mice_AR_year.rds")
saveRDS(models_pb_mice_AR_year, "models_pb_mice_AR_year.rds")

#Extract coefficients from each imputed model
library(broom.mixed) # provides tidy() for mixed models

coef_SR_AR_list <- lapply(models_sr_mice_AR_year, function(model) {
  tidy(model, effects = "fixed") %>%
    select(term, estimate, std.error)
})

coef_PB_AR_list <- lapply(models_pb_mice_AR_year, function(model) {
  tidy(model, effects = "fixed") %>%
    select(term, estimate, std.error)
})

# Pool the results
pooled_manually_SR_AR <- coef_SR_AR_list %>%
  bind_rows(.id = "imputation") %>%
  group_by(term) %>%
  summarize(
    pooled_estimate = mean(estimate),
    within_var = mean(std.error^2),
    between_var = var(estimate),
    total_var = within_var + (1 + 1/5) * between_var,
    pooled_se = sqrt(total_var),
    pooled_OR = exp(pooled_estimate),
    CI_lower = exp(pooled_estimate - 1.96 * pooled_se),
    CI_upper = exp(pooled_estimate + 1.96 * pooled_se),
    z_stat = pooled_estimate / pooled_se,
    p_value = 2 * pnorm(abs(z_stat), lower.tail = FALSE),
    .groups = "drop"
  ) %>%
  mutate(across(c(pooled_OR, CI_lower, CI_upper, p_value),
                ~round(., 3)))

pooled_manually_PB_AR <- coef_PB_AR_list %>%
  bind_rows(.id = "imputation") %>%
  group_by(term) %>%
  summarize(
    pooled_estimate = mean(estimate),
    within_var = mean(std.error^2),
    between_var = var(estimate),
    total_var = within_var + (1 + 1/5) * between_var,
    pooled_se = sqrt(total_var),
    pooled_OR = exp(pooled_estimate),
    CI_lower = exp(pooled_estimate - 1.96 * pooled_se),
    CI_upper = exp(pooled_estimate + 1.96 * pooled_se),
    z_stat = pooled_estimate / pooled_se,
    p_value = 2 * pnorm(abs(z_stat), lower.tail = FALSE),
    .groups = "drop"
  ) %>%
  mutate(across(c(pooled_OR, CI_lower, CI_upper, p_value),
                ~round(., 3)))

# Full results 
pooled_manually_SR_AR %>%
  select(term, pooled_OR, CI_lower, CI_upper, p_value) %>%
  print(n = Inf)

pooled_manually_PB_AR %>%
  select(term, pooled_OR, CI_lower, CI_upper, p_value) %>%
  print(n = Inf)

# Extract and average variance components across 5 imputed models
SR_mice_AR_icc_df <- lapply(models_sr_mice_AR_year, function(model) { #supervised release
  
  vc_list <- VarCorr(model)$cond
  
  # Extract SDs
  sd_district_nested <- attr(vc_list[["state_district:state_name"]], "stddev")[[1]]
  sd_state <- attr(vc_list[["state_name"]], "stddev")[[1]]
  sd_national <- attr(vc_list[["dummy"]], "stddev")[[1]]
  sd_district_ar1 <- attr(vc_list[["state_district"]], "stddev")[[1]]
  
  # Extract AR1 correlations
  cor_national <- attr(vc_list[["dummy"]], "correlation")[1,2]
  cor_district <- attr(vc_list[["state_district"]], "correlation")[1,2]
  
  # Return as dataframe
  data.frame(
    sd_district_nested = sd_district_nested,
    sd_state = sd_state,
    sd_national = sd_national,
    sd_district_ar1 = sd_district_ar1,
    cor_national = cor_national,
    cor_district = cor_district
  )
}) %>%
  bind_rows() %>%
  # Average across 5 imputed datasets (Rubin's rules for variance components)
  summarise(across(everything(), mean))

# Print averaged components
print(SR_mice_AR_icc_df)

# Calculate ICCs from averaged components
SR_mice_AR_icc_final <- data.frame(
  component = c("District (nested intercept)",
                "State (intercept)",
                "National temporal (AR1)",
                "District temporal (AR1)",
                "Residual (binomial)"),
  group = c("state_district:state_name",
            "state_name",
            "dummy",
            "state_district",
            "residual"),
  sd = c(
    SR_mice_AR_icc_df$sd_district_nested,
    SR_mice_AR_icc_df$sd_state,
    SR_mice_AR_icc_df$sd_national,
    SR_mice_AR_icc_df$sd_district_ar1,
    NA
  ),
  ar1_cor = c(
    NA,
    NA,
    SR_mice_AR_icc_df$cor_national,
    SR_mice_AR_icc_df$cor_district,
    NA
  )
) %>%
  mutate(
    # Variance calculation
    variance = case_when(
      group == "residual" ~ pi^2/3,
      is.na(ar1_cor) ~ sd^2,
      !is.na(ar1_cor) ~ sd^2 / (1 - ar1_cor^2)
    ),
    total_var = sum(variance),
    icc = variance / total_var,
    sd = round(sd, 4),
    ar1_cor = round(ar1_cor, 4),
    variance = round(variance, 4),
    icc = round(icc, 4)
  )

# Add combined summary rows
SR_mice_AR_icc_summary <- data.frame(
  component = c("Combined geographic (intercepts only)",
                "Combined district (district AR1 + district intercept)",
                "Combined all random effects"),
  group = NA,
  sd = NA,
  ar1_cor = NA,
  variance = NA,
  total_var = NA,
  icc = c(
    sum(SR_mice_AR_icc_final$icc[SR_mice_AR_icc_final$group %in%
                                   c("state_district:state_name",
                                     "state_name")]),
    sum(SR_mice_AR_icc_final$icc[SR_mice_AR_icc_final$group %in%
                                   c("state_district:state_name",
                                     "state_district")]),
    sum(SR_mice_AR_icc_final$icc[SR_mice_AR_icc_final$group != "residual" &
                                   !is.na(SR_mice_AR_icc_final$group)])
  )
)

# Combine and print
SR_mice_AR_icc_table <- bind_rows(SR_mice_AR_icc_final, 
                                  SR_mice_AR_icc_summary)

print(SR_mice_AR_icc_table %>%
        select(component, sd, ar1_cor, variance, icc))

# Extract and average variance components across 5 imputed models
PB_mice_AR_icc_df <- lapply(models_pb_mice_AR_year, function(model) { #probation
  
  vc_list <- VarCorr(model)$cond
  
  # Extract SDs
  sd_district_nested <- attr(vc_list[["state_district:state_name"]], "stddev")[[1]]
  sd_state <- attr(vc_list[["state_name"]], "stddev")[[1]]
  sd_national <- attr(vc_list[["dummy"]], "stddev")[[1]]
  sd_district_ar1 <- attr(vc_list[["state_district"]], "stddev")[[1]]
  
  # Extract AR1 correlations
  cor_national <- attr(vc_list[["dummy"]], "correlation")[1,2]
  cor_district <- attr(vc_list[["state_district"]], "correlation")[1,2]
  
  # Return as dataframe
  data.frame(
    sd_district_nested = sd_district_nested,
    sd_state = sd_state,
    sd_national = sd_national,
    sd_district_ar1 = sd_district_ar1,
    cor_national = cor_national,
    cor_district = cor_district
  )
}) %>%
  bind_rows() %>%
  # Average across 5 imputed datasets (Rubin's rules for variance components)
  summarise(across(everything(), mean))

# Print averaged components
print(PB_mice_AR_icc_df)

# Calculate ICCs from averaged components
PB_mice_AR_icc_final <- data.frame(
  component = c("District (nested intercept)",
                "State (intercept)",
                "National temporal (AR1)",
                "District temporal (AR1)",
                "Residual (binomial)"),
  group = c("state_district:state_name",
            "state_name",
            "dummy",
            "state_district",
            "residual"),
  sd = c(
    PB_mice_AR_icc_df$sd_district_nested,
    PB_mice_AR_icc_df$sd_state,
    PB_mice_AR_icc_df$sd_national,
    PB_mice_AR_icc_df$sd_district_ar1,
    NA
  ),
  ar1_cor = c(
    NA,
    NA,
    PB_mice_AR_icc_df$cor_national,
    PB_mice_AR_icc_df$cor_district,
    NA
  )
) %>%
  mutate(
    # Variance calculation
    variance = case_when(
      group == "residual" ~ pi^2/3,
      is.na(ar1_cor) ~ sd^2,
      !is.na(ar1_cor) ~ sd^2 / (1 - ar1_cor^2)
    ),
    total_var = sum(variance),
    icc = variance / total_var,
    sd = round(sd, 4),
    ar1_cor = round(ar1_cor, 4),
    variance = round(variance, 4),
    icc = round(icc, 4)
  )

# Add combined summary rows
PB_mice_AR_icc_summary <- data.frame(
  component = c("Combined geographic (intercepts only)",
                "Combined district (district AR1 + district intercept)",
                "Combined all random effects"),
  group = NA,
  sd = NA,
  ar1_cor = NA,
  variance = NA,
  total_var = NA,
  icc = c(
    sum(PB_mice_AR_icc_final$icc[PB_mice_AR_icc_final$group %in%
                                   c("state_district:state_name",
                                     "state_name")]),
    sum(PB_mice_AR_icc_final$icc[PB_mice_AR_icc_final$group %in%
                                   c("state_district:state_name",
                                     "state_district")]),
    sum(PB_mice_AR_icc_final$icc[PB_mice_AR_icc_final$group != "residual" &
                                   !is.na(PB_mice_AR_icc_final$group)])
  )
)

# Combine and print
PB_mice_AR_icc_table <- bind_rows(PB_mice_AR_icc_final,
                                  PB_mice_AR_icc_summary)

print(PB_mice_AR_icc_table %>%
        select(component, sd, ar1_cor, variance, icc))
############################################
#Interaction models

# Clear environment first
rm(list = setdiff(ls(), c("supervised_release_data_complete", 
                          "probation_data_complete")))
gc()

# Test each interaction separately first rather than all at once

# Model 1: Citizenship x Race interaction
model_sr_int_cit_race <- glmmTMB(
  cbind(supervised_release_flag,
        total_sentenced_fsr - supervised_release_flag) ~
    age +
    newrace_description * newcit_description + # interaction
    monsex_description +
    neweduc_description +
    offense_category +
    fiscal_year +
    (1 | state_name/state_district),
  data = supervised_release_data_complete,
  family = binomial(link = "logit"),
  control = glmmTMBControl(
    optCtrl = list(iter.max = 1000,
                   eval.max = 1000)
  )
)

summary(model_sr_int_cit_race)
AIC(model_sr_tmb_nested, model_sr_int_cit_race)

# Model 2: Citizenship x Education interaction
model_sr_int_cit_educ <- glmmTMB(
  cbind(supervised_release_flag,
        total_sentenced_fsr - supervised_release_flag) ~
    age +
    newrace_description +
    monsex_description +
    neweduc_description * newcit_description + # interaction
    offense_category +
    fiscal_year +
    (1 | state_name/state_district),
  data = supervised_release_data_complete,
  family = binomial(link = "logit"),
  control = glmmTMBControl(
    optCtrl = list(iter.max = 1000,
                   eval.max = 1000)
  )
)

summary(model_sr_int_cit_educ)
AIC(model_sr_tmb_nested, model_sr_int_cit_educ)

# Model 3: Education x Race interaction
model_sr_int_race_educ <- glmmTMB(
  cbind(supervised_release_flag,
        total_sentenced_fsr - supervised_release_flag) ~
    age +
    newrace_description * neweduc_description + # interaction
    monsex_description +
    newcit_description +
    offense_category +
    fiscal_year +
    (1 | state_name/state_district),
  data = supervised_release_data_complete,
  family = binomial(link = "logit"),
  control = glmmTMBControl(
    optCtrl = list(iter.max = 1000,
                   eval.max = 1000)
  )
)

summary(model_sr_int_race_educ)
AIC(model_sr_tmb_nested, model_sr_int_race_educ)

# Compare AIC across interaction models and primary model
AIC(model_sr_tmb_nested,
    model_sr_int_cit_race,
    model_sr_int_cit_educ,
    model_sr_int_race_educ)

# Model 4: Gender x Race interaction
model_sr_int_race_gender <- glmmTMB(
  cbind(supervised_release_flag,
        total_sentenced_fsr - supervised_release_flag) ~
    age +
    newrace_description * monsex_description + # interaction
    neweduc_description +
    newcit_description +
    offense_category +
    fiscal_year +
    (1 | state_name/state_district),
  data = supervised_release_data_complete,
  family = binomial(link = "logit"),
  control = glmmTMBControl(
    optCtrl = list(iter.max = 1000,
                   eval.max = 1000)
  )
)

summary(model_sr_int_race_gender)
AIC(model_sr_tmb_nested, model_sr_int_race_gender)

############################################
## Visualization/Plots of Model Results ###
library(tibble)
# =============================================
# PLOT 1: Race/Ethnicity — Supervised Release (from Imputed Data w. AR1 term for year)
# =============================================

sr_race_plot_data_mice <- pooled_manually_SR_AR %>%
  filter(grepl("newrace_description", term)) %>%
  mutate(
    variable = case_when(
      term == "newrace_descriptionBlack" ~
        "Black vs White",
      term == "newrace_descriptionHispanic" ~
        "Hispanic vs White",
      term == "newrace_descriptionOther" ~
        "Other vs White"
    ),
    direction = case_when(
      CI_lower > 1 ~ "Higher odds of SR",
      CI_upper < 1 ~ "Lower odds of SR",
      TRUE ~ "No significant difference"
    ),
    variable = factor(variable,
                      levels = rev(c(
                        "Hispanic vs White",
                        "Black vs White",
                        "Other vs White"
                      )))
  )

sr_race_plot_mice <- ggplot(sr_race_plot_data_mice,
                            aes(x = pooled_OR,
                                y = variable,
                                color = direction)) +
  geom_vline(xintercept = 1,
             linetype = "dashed",
             color = "gray50",
             linewidth = 0.8) +
  geom_errorbarh(aes(xmin = CI_lower,
                     xmax = CI_upper),
                 height = 0.2,
                 linewidth = 1) +
  geom_point(size = 4) +
  geom_text(aes(label = paste0("OR = ", pooled_OR)),
            nudge_y = 0.25,
            size = 4.5,
            color = "black") +
  scale_color_manual(
    values = c(
      "Higher odds of SR" = "#2166ac",
      "Lower odds of SR" = "#d6604d",
      "No significant difference" = "gray50"
    )
  ) +
  scale_x_continuous(
    limits = c(0.6, 1.8),
    breaks = c(0.6, 0.8, 1.0, 1.2, 1.4, 1.6, 1.8)
  ) +
  labs(
    title = "Supervised Release and Race/Ethnicity",
    x = "Odds Ratio (OR)",
    y = NULL,
    color = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    plot.title = element_text(face = "bold",
                              size = 15),
    axis.text.y = element_text(size = 12),
    axis.text.x = element_text(size = 12)
  )

sr_race_plot_mice
#print(sr_race_plot)
#ggsave("sr_race_plot.png",
       #sr_race_plot,
       #width = 8, height = 5, dpi = 300)

# =============================================
# PLOT 2: Race/Ethnicity — Probation
# =============================================

pb_race_plot_data_mice <- pooled_manually_PB_AR %>%
  filter(grepl("newrace_description", term)) %>%
  mutate(
    variable = case_when(
      term == "newrace_descriptionBlack" ~
        "Black vs White",
      term == "newrace_descriptionHispanic" ~
        "Hispanic vs White",
      term == "newrace_descriptionOther" ~
        "Other vs White"
    ),
    direction = case_when(
      CI_lower > 1 ~ "Higher odds of PB",
      CI_upper < 1 ~ "Lower odds of PB",
      TRUE ~ "No significant difference"
    ),
    variable = factor(variable,
                      levels = rev(c(
                        "Hispanic vs White",
                        "Black vs White",
                        "Other vs White"
                      )))
  )

pb_race_plot_mice <- ggplot(pb_race_plot_data_mice,
                       aes(x = pooled_OR,
                           y = variable,
                           color = direction)) +
  geom_vline(xintercept = 1,
             linetype = "dashed",
             color = "gray50",
             linewidth = 0.8) +
  geom_errorbarh(aes(xmin = CI_lower,
                     xmax = CI_upper),
                 height = 0.2,
                 linewidth = 1) +
  geom_point(size = 4) +
  geom_text(aes(label = paste0("OR = ", pooled_OR)),
            nudge_y = 0.25,
            size = 4.5,
            color = "black") +
  scale_color_manual(
    values = c(
      "Higher odds of PB" = "#2166ac",
      "Lower odds of PB" = "#d6604d",
      "No significant difference" = "gray50"
    )
  ) +
  scale_x_continuous(
    limits = c(0.6, 1.3),
    breaks = c(0.6, 0.7, 0.8, 0.9,
               1.0, 1.1, 1.2, 1.3)
  ) +
  labs(
    title = "Probation and Race/Ethnicity",
    x = "Odds Ratio (OR)",
    y = NULL,
    color = NULL) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    plot.title = element_text(face = "bold",
                              size = 15),
    axis.text.y = element_text(size = 12),
    axis.text.x = element_text(size = 12)
  )

pb_race_plot_mice

#ggsave("pb_race_plot.png",
       #pb_race_plot_mice,
       #width = 8, height = 5, dpi = 300)

# =============================================
# PLOT 3: Gender — SR and Probation Combined
# =============================================

gender_plot_data_mice <- bind_rows(
  pooled_manually_SR_AR %>%
    filter(grepl("monsex_descriptionFemale", term)) %>%
    mutate(
      variable = "Female vs Male\n(Supervised Release)",
      OR = pooled_OR,
      direction = case_when(
        CI_lower > 1 ~ "Higher odds of supervision",
        CI_upper < 1 ~ "Lower odds of supervision",
        TRUE ~ "No significant difference"
      )
    ),
  pooled_manually_PB_AR %>%
    filter(grepl("monsex_descriptionFemale", term)) %>%
    mutate(
      variable = "Female vs Male\n(Probation)",
      OR = pooled_OR,
      direction = case_when(
        CI_lower > 1 ~ "Higher odds of supervision",
        CI_upper < 1 ~ "Lower odds of supervision",
        TRUE ~ "No significant difference"
      )
    )
) %>%
  mutate(
    variable = factor(variable,
                      levels = c(
                        "Female vs Male\n(Probation)",
                        "Female vs Male\n(Supervised Release)"
                      ))
  )

gender_plot_mice <- ggplot(gender_plot_data_mice,
                           aes(x = OR,
                               y = variable,
                               color = direction)) +
  geom_vline(xintercept = 1,
             linetype = "dashed",
             color = "gray50",
             linewidth = 0.8) +
  geom_errorbarh(aes(xmin = CI_lower,
                     xmax = CI_upper),
                 height = 0.2,
                 linewidth = 1) +
  geom_point(size = 4) +
  geom_text(aes(label = paste0("OR = ", OR)),
            nudge_y = 0.2,
            size = 3.5,
            color = "black") +
  scale_color_manual(
    values = c(
      "Higher odds of supervision" = "#2166ac",
      "Lower odds of supervision" = "#d6604d",
      "No significant difference" = "gray50"
    )
  ) +
  scale_x_continuous(
    limits = c(0.6, 3.0),
    breaks = c(0.6, 1.0, 1.4, 1.8, 2.2, 2.6, 3.0)
  ) +
  labs(
    title = "Gender and Federal Supervision",
    x = "Odds Ratio (OR)",
    y = NULL,
    color = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    plot.title = element_text(face = "bold",
                              size = 15),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(size = 9,
                                color = "gray50"),
    axis.text.y = element_text(size = 12)
  )

gender_plot_mice

#ggsave("gender_plot.png",
       #gender_plot_mice,
       #width = 8, height = 5, dpi = 300)

# =============================================
# PLOT 4: Citizenship — SR and Probation Combined
# =============================================

citizenship_plot_data_mice <- bind_rows(
  pooled_manually_SR_AR %>%
    filter(grepl("newcit_descriptionNon", term)) %>%
    mutate(
      variable = "Non-U.S. Citizen vs U.S. Citizen\n(Supervised Release)",
      OR = pooled_OR,
      direction = case_when(
        CI_lower > 1 ~ "Higher odds of supervision",
        CI_upper < 1 ~ "Lower odds of supervision",
        TRUE ~ "No significant difference"
      )
    ),
  pooled_manually_PB_AR %>%
    filter(grepl("newcit_descriptionNon", term)) %>%
    mutate(
      variable = "Non-U.S. Citizen vs U.S. Citizen\n(Probation)",
      OR = pooled_OR,
      direction = case_when(
        CI_lower > 1 ~ "Higher odds of supervision",
        CI_upper < 1 ~ "Lower odds of supervision",
        TRUE ~ "No significant difference"
      )
    )
) %>%
  mutate(
    variable = factor(variable,
                      levels = c(
                        "Non-U.S. Citizen vs U.S. Citizen\n(Probation)",
                        "Non-U.S. Citizen vs U.S. Citizen\n(Supervised Release)"
                      ))
  )

citizenship_plot_mice <- ggplot(citizenship_plot_data_mice,
                                aes(x = OR,
                                    y = variable,
                                    color = direction)) +
  geom_vline(xintercept = 1,
             linetype = "dashed",
             color = "gray50",
             linewidth = 0.8) +
  geom_errorbarh(aes(xmin = CI_lower,
                     xmax = CI_upper),
                 height = 0.2,
                 linewidth = 1) +
  geom_point(size = 4) +
  geom_text(aes(label = paste0("OR = ", OR)),
            nudge_y = 0.2,
            size = 3.5,
            color = "black") +
  scale_color_manual(
    values = c(
      "Higher odds of supervision" = "#2166ac",
      "Lower odds of supervision" = "#d6604d",
      "No significant difference" = "gray50"
    )
  ) +
  scale_x_continuous(
    limits = c(0, 0.45),
    breaks = c(0, 0.15, 0.30, 0.45)
  ) +
  labs(
    title = "Citizenship Status and Federal Supervision",
    x = "Odds Ratio (OR)",
    y = NULL,
    color = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    plot.title = element_text(face = "bold",
                              size = 15),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(size = 9,
                                color = "gray50"),
    axis.text.y = element_text(size = 12)
  )

citizenship_plot_mice

#ggsave("citizenship_plot.png",
       #citizenship_plot,
       #width = 8, height = 5, dpi = 300)

# =============================================
# PLOT: Violent Offense vs Drug Trafficking
# SR and Probation Combined
# =============================================

offense_type_selected_data_mice <- bind_rows(
  pooled_manually_SR_AR %>%
    filter(term == "offense_categoryViolent Offense") %>%
    mutate(
      label = "Violent Offense vs Drug Trafficking\n(Supervised Release)",
      OR = pooled_OR,
      direction = case_when(
        CI_lower > 1 ~
          "Higher odds of supervision",
        CI_upper < 1 ~
          "Lower odds of supervision",
        TRUE ~ "No significant difference"
      )
    ),
  pooled_manually_PB_AR %>%
    filter(term == "offense_categoryViolent Offense") %>%
    mutate(
      label = "Violent Offense vs Drug Trafficking\n(Probation)",
      OR = pooled_OR,
      direction = case_when(
        CI_lower > 1 ~
          "Higher odds of supervision",
        CI_upper < 1 ~
          "Lower odds of supervision",
        TRUE ~ "No significant difference"
      )
    )
) %>%
  mutate(
    label = factor(label,
                   levels = c(
                     "Violent Offense vs Drug Trafficking\n(Probation)",
                     "Violent Offense vs Drug Trafficking\n(Supervised Release)"
                   ))
  )

offense_type_select_plot_mice <- ggplot(
  offense_type_selected_data_mice,
  aes(x = OR,
      y = label,
      color = direction)) +
  geom_vline(xintercept = 1,
             linetype = "dashed",
             color = "gray50",
             linewidth = 0.8) +
  geom_errorbarh(aes(xmin = CI_lower,
                     xmax = CI_upper),
                 height = 0.2,
                 linewidth = 1) +
  geom_point(size = 4) +
  geom_text(aes(label = paste0("OR = ", OR)),
            nudge_y = 0.15,
            size = 4,
            color = "black") +
  scale_color_manual(
    values = c(
      "Higher odds of supervision" = "#2166ac",
      "Lower odds of supervision" = "#d6604d",
      "No significant difference" = "gray50"
    )
  ) +
  scale_x_continuous(
    limits = c(0.3, 1.0),
    breaks = c(0.2, 0.4, 0.6, 0.8, 1.0)
  ) +
  labs(
    title = "Offense Type and Federal Sentencing",
    x = "Odds Ratio (OR)",
    y = NULL,
    color = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    plot.title = element_text(face = "bold",
                              size = 15),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(size = 9,
                                color = "gray50"),
    axis.text.y = element_text(size = 12)
  )

offense_type_select_plot_mice

#ggsave("offense_type_select_plot.png",
       #offense_type_select_plot,
       #width = 8, height = 5, dpi = 300)
# =============================================
# PLOT 7: Temporal Trends — SR (OR format): (from MICE nested model with fixed effect for fiscal year)
# =============================================

sr_temporal_plot_data_mice <- pooled_manually_SR %>%
  filter(grepl("fiscal_year", term)) %>%
  mutate(
    year = as.numeric(gsub("fiscal_year", "", term)),
    OR = pooled_OR,
    direction = case_when(
      CI_lower > 1 ~ "Higher odds of SR vs 2014",
      CI_upper < 1 ~ "Lower odds of SR vs 2014",
      TRUE ~ "No significant difference"
    )
  ) %>%
  bind_rows(
    data.frame(
      term = "fiscal_year2014",
      pooled_OR = 1,
      CI_lower = 1,
      CI_upper = 1,
      p_value = NA,
      year = 2014,
      OR = 1,
      direction = "Reference (2014)"
    )
  ) %>%
  arrange(year)

sr_temporal_plot_mice <- ggplot(sr_temporal_plot_data_mice,
                                aes(x = year,
                                    y = OR,
                                    color = direction)) +
  geom_hline(yintercept = 1,
             linetype = "dashed",
             color = "gray50",
             linewidth = 0.8) +
  geom_errorbar(aes(ymin = CI_lower,
                    ymax = CI_upper),
                width = 0.2,
                linewidth = 0.8) +
  geom_point(size = 3) +
  geom_line(aes(group = 1),
            color = "gray70",
            linewidth = 0.5) +
  geom_vline(xintercept = 2020,
             linetype = "dotted",
             color = "gray40",
             linewidth = 0.8) +
  geom_vline(xintercept = 2025,
             linetype = "dotted",
             color = "gray40",
             linewidth = 0.8) +
  annotate("text",
           x = 2020.1, y = 1.7,
           label = "COVID-19",
           hjust = 0, size = 3,
           color = "gray40") +
  annotate("text",
           x = 2025.1, y = 1.7,
           label = "New\nAdministration",
           hjust = 0, size = 3,
           color = "gray40") +
  scale_color_manual(
    values = c(
      "Higher odds of SR vs 2014" = "#2166ac",
      "Lower odds of SR vs 2014" = "#d6604d",
      "No significant difference" = "gray50",
      "Reference (2014)" = "black"
    )
  ) +
  scale_x_continuous(breaks = 2014:2025) +
  labs(
    title = "Supervised Release Trends Over Time",
    subtitle = "Odds of receiving SR compared to 2014",
    x = "Fiscal Year",
    y = "Odds Ratio vs 2014",
    color = NULL,
    caption = "OR > 1: higher odds of SR compared to 2014\nOR < 1: lower odds of SR compared to 2014\nOR = 1 (dashed line): same odds as 2014"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold",
                              size = 15),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(size = 9,
                                color = "gray50"),
    axis.text.x = element_text(angle = 45,
                               hjust = 1)
  )

print(sr_temporal_plot_mice)

#ggsave("sr_temporal_plot_mice.png",
       #sr_temporal_plot_mice,
       #width = 9, height = 6, dpi = 300)
# =============================================
# PLOT 8: Temporal Trends — Probation (OR format): (from MICE nested model with fixed effect for fiscal year)
# =============================================

pb_temporal_plot_data_mice <- pooled_manually_PB %>%
  filter(grepl("fiscal_year", term)) %>%
  mutate(
    year = as.numeric(gsub("fiscal_year", "", term)),
    OR = pooled_OR,
    direction = case_when(
      CI_lower > 1 ~ "Higher odds of Probation vs 2014",
      CI_upper < 1 ~ "Lower odds of Probation vs 2014",
      TRUE ~ "No significant difference"
    )
  ) %>%
  bind_rows(
    data.frame(
      term = "fiscal_year2014",
      pooled_OR = 1,
      CI_lower = 1,
      CI_upper = 1,
      p_value = NA,
      year = 2014,
      OR = 1,
      direction = "Reference (2014)"
    )
  ) %>%
  arrange(year)

pb_temporal_plot_mice <- ggplot(pb_temporal_plot_data_mice,
                                aes(x = year,
                                    y = OR,
                                    color = direction)) +
  geom_hline(yintercept = 1,
             linetype = "dashed",
             color = "gray50",
             linewidth = 0.8) +
  geom_errorbar(aes(ymin = CI_lower,
                    ymax = CI_upper),
                width = 0.2,
                linewidth = 0.8) +
  geom_point(size = 3) +
  geom_line(aes(group = 1),
            color = "gray70",
            linewidth = 0.5) +
  geom_vline(xintercept = 2020,
             linetype = "dotted",
             color = "gray40",
             linewidth = 0.8) +
  geom_vline(xintercept = 2025,
             linetype = "dotted",
             color = "gray40",
             linewidth = 0.8) +
  annotate("text",
           x = 2020.1, y = 1.1,
           label = "COVID-19",
           hjust = 0, size = 3,
           color = "gray40") +
  annotate("text",
           x = 2025.1, y = 1.1,
           label = "New\nAdministration",
           hjust = 0, size = 3,
           color = "gray40") +
  scale_color_manual(
    values = c(
      "Higher odds of Probation vs 2014" = "#2166ac",
      "Lower odds of Probation vs 2014" = "#d6604d",
      "No significant difference" = "gray50",
      "Reference (2014)" = "black"
    )
  ) +
  scale_x_continuous(breaks = 2014:2025) +
  labs(
    title = "Probation Trends Over Time",
    subtitle = "Odds of receiving Probation compared to 2014",
    x = "Fiscal Year",
    y = "Odds Ratio vs 2014",
    color = NULL,
    caption = "OR > 1: higher odds of Probation compared to 2014\nOR < 1: lower odds of Probation compared to 2014\nOR = 1 (dashed line): same odds as 2014"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold",
                              size = 15),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(size = 9,
                                color = "gray50"),
    axis.text.x = element_text(angle = 45,
                               hjust = 1)
  )

print(pb_temporal_plot_mice)

#ggsave("pb_temporal_plot_mice.png",
       #pb_temporal_plot_mice,
       #width = 9, height = 6, dpi = 300)

# =============================================
# PLOT 9: ICC Comparison — SR vs Probation (from AR1 model)
# =============================================
# AR1 ICC Comparison — SR vs Probation
# Pull values directly from stored MICE ICC dataframes
icc_ar1_data <- data.frame(
  outcome = rep(c("Supervised\nRelease",
                  "Probation"), each = 6),  # changed 5 to 6
  component = rep(c(
    "State\n(Baseline)",
    "District\n(Baseline)",
    "National\n(Year-to-Year)",
    "District\n(Year-to-Year)",
    "Combined\nGeographic",
    "District\nCombined"
  ), 2),
  icc = c(
    # SR values
    round(SR_mice_AR_icc_final$icc[SR_mice_AR_icc_final$component == "State (intercept)"] * 100, 1),
    round(SR_mice_AR_icc_final$icc[SR_mice_AR_icc_final$component == "District (nested intercept)"] * 100, 1),
    round(SR_mice_AR_icc_final$icc[SR_mice_AR_icc_final$component == "National temporal (AR1)"] * 100, 1),
    round(SR_mice_AR_icc_final$icc[SR_mice_AR_icc_final$component == "District temporal (AR1)"] * 100, 1),
    round((SR_mice_AR_icc_final$icc[SR_mice_AR_icc_final$component == "State (intercept)"] +
             SR_mice_AR_icc_final$icc[SR_mice_AR_icc_final$component == "District (nested intercept)"]) * 100, 1),
    round((SR_mice_AR_icc_final$icc[SR_mice_AR_icc_final$component == "District (nested intercept)"] +
             SR_mice_AR_icc_final$icc[SR_mice_AR_icc_final$component == "District temporal (AR1)"]) * 100, 1),
    # Probation values
    round(PB_mice_AR_icc_final$icc[PB_mice_AR_icc_final$component == "State (intercept)"] * 100, 1),
    round(PB_mice_AR_icc_final$icc[PB_mice_AR_icc_final$component == "District (nested intercept)"] * 100, 1),
    round(PB_mice_AR_icc_final$icc[PB_mice_AR_icc_final$component == "National temporal (AR1)"] * 100, 1),
    round(PB_mice_AR_icc_final$icc[PB_mice_AR_icc_final$component == "District temporal (AR1)"] * 100, 1),
    round((PB_mice_AR_icc_final$icc[PB_mice_AR_icc_final$component == "State (intercept)"] +
             PB_mice_AR_icc_final$icc[PB_mice_AR_icc_final$component == "District (nested intercept)"]) * 100, 1),
    round((PB_mice_AR_icc_final$icc[PB_mice_AR_icc_final$component == "District (nested intercept)"] +
             PB_mice_AR_icc_final$icc[PB_mice_AR_icc_final$component == "District temporal (AR1)"]) * 100, 1)
  ),
  is_total = rep(c(FALSE, FALSE,
                   FALSE, FALSE,
                   TRUE, TRUE), 2)
) %>%
  mutate(
    component = factor(component,
                       levels = c(
                         "State\n(Baseline)",
                         "District\n(Baseline)",
                         "National\n(Year-to-Year)",
                         "District\n(Year-to-Year)",
                         "Combined\nGeographic",
                         "District\nCombined"
                       )),
    outcome = factor(outcome,
                     levels = c(
                       "Supervised\nRelease",
                       "Probation"
                     ))
  )

# Verify values before plotting
print(icc_ar1_data)

# Update factor levels to new order
icc_ar1_data <- icc_ar1_data %>%
  filter(component != "State\nCombined") %>%
  mutate(
    component = factor(component,
                       levels = c(
                         "State\n(Baseline)",
                         "District\n(Baseline)",
                         "National\n(Year-to-Year)",
                         "District\n(Year-to-Year)",
                         "Combined\nGeographic",
                         "District\nCombined"
                       ))
  )

icc_ar1_plot <- ggplot(icc_ar1_data,
                       aes(x = component,
                           y = icc,
                           fill = outcome,
                           alpha = is_total)) +
  geom_bar(stat = "identity",
           position = position_dodge(width = 0.7),
           width = 0.6) +
  geom_text(aes(label = paste0(icc, "%")),
            position = position_dodge(width = 0.7),
            vjust = -0.5,
            size = 3.8,
            fontface = "bold") +
  scale_fill_manual(
    values = c(
      "Supervised\nRelease" = "#2166ac",
      "Probation" = "#d6604d"
    )
  ) +
  scale_alpha_manual(
    values = c(
      "TRUE" = 1.0,
      "FALSE" = 1.0
    ),
    guide = "none"
  ) +
  scale_y_continuous(
    limits = c(0, 60),
    labels = function(x) paste0(x, "%")
  ) +
  labs(
    title = "Geography Influence on Federal Supervision Sentencing",
    x = NULL,
    y = "% Contribution to Sentencing Rate Variation",
    fill = "Sentence Type",
    caption = "Combined = sum of baseline and year-to-year variance"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold",
                              size = 15),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(size = 9,
                                color = "gray50"),
    axis.text.x = element_text(size = 9)
  )

print(icc_ar1_plot)

#ggsave("icc_ar1_mice_plot.png",
       #icc_ar1_plot,
       #width = 8, height = 6, dpi = 300)
############################################
#### Interaction Model Plots/Visualization #####
library(emmeans)

#Race x Citizenship

# Calculate marginal means (for each race × citizenship combination)
sr_int_emm <- emmeans(model_sr_int_cit_race,
                      ~ newrace_description * 
                        newcit_description,
                      type = "response")

#Store in dataframe
sr_int_emm_df <- as.data.frame(sr_int_emm)

# Convert to dataframe - using correct column names
sr_int_plot_data <- sr_int_emm_df %>%
  rename(
    probability = prob,
    CI_lower = asymp.LCL,
    CI_upper = asymp.UCL
  ) %>%
  mutate(
    race = newrace_description,
    citizenship = newcit_description,
    # Convert to percentage for easier reading
    probability_pct = probability * 100,
    CI_lower_pct = CI_lower * 100,
    CI_upper_pct = CI_upper * 100
  )

print(sr_int_plot_data)

sr_int_line_plot <- ggplot(sr_int_plot_data,
                           aes(x = citizenship,
                               y = probability_pct,
                               color = race,
                               group = race)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 4) +
  geom_errorbar(aes(ymin = CI_lower_pct,
                    ymax = CI_upper_pct),
                width = 0.1,
                linewidth = 0.8) +
  scale_color_manual(
    values = c(
      "White" = "#1a1a1a",
      "Black" = "#2166ac",
      "Hispanic" = "#d6604d",
      "Other" = "#4dac26"
    )
  ) +
  # Zoom in to show differences clearly
  scale_y_continuous(
    limits = c(80, 100),
    labels = function(x) paste0(x, "%")
  ) +
  labs(
    title = "Supervised Release by Race/Ethnicity\nand Citizenship Status",
    x = "Citizenship Status",
    y = "Predicted Probability of SR (%)",
    color = "Race/Ethnicity",
    caption = "Non-parallel lines indicate interaction between race/ethnicity and citizenship"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold",
                              size = 15),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(size = 9,
                                color = "gray50"),
    axis.text.x = element_text(size = 12)
  )

print(sr_int_line_plot)

ggsave("sr_interaction_line_plot.png",
       sr_int_line_plot,
       width = 10, height = 6, dpi = 300)

# Education x Citizenship
# Calculate marginal means (for each education × citizenship combination)
sr_int_cit_edu_emm <- emmeans(model_sr_int_cit_educ,
                      ~ neweduc_description * 
                        newcit_description,
                      type = "response")

#Store in dataframe
sr_int_emm_cit_educ_df <- as.data.frame(sr_int_cit_edu_emm)

# Convert to dataframe - using correct column names
sr_int_plot_cit_edu_data <- sr_int_emm_cit_educ_df %>%
  rename(
    probability = prob,
    CI_lower = asymp.LCL,
    CI_upper = asymp.UCL
  ) %>%
  mutate(
    education = neweduc_description,
    citizenship = newcit_description,
    # Convert to percentage for easier reading
    probability_pct = probability * 100,
    CI_lower_pct = CI_lower * 100,
    CI_upper_pct = CI_upper * 100
  )

print(sr_int_plot_cit_edu_data)

sr_int_line_cit_educ_plot <- ggplot(sr_int_plot_cit_edu_data,
                           aes(x = citizenship,
                               y = probability_pct,
                               color = education,
                               group = education)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 4) +
  geom_errorbar(aes(ymin = CI_lower_pct,
                    ymax = CI_upper_pct),
                width = 0.1,
                linewidth = 0.8) +
  scale_color_manual(
    values = c(
      "Less Than H.S. Graduate" = "#1a1a1a",
      "H.S. Graduate" = "#2166ac",
      "Some College" = "#d6604d",
      "College Graduate" = "#4dac26"
    )
  ) +
  # Zoom in to show differences clearly
  scale_y_continuous(
    limits = c(80, 100),
    labels = function(x) paste0(x, "%")
  ) +
  labs(
    title = "Supervised Release by Education\nand Citizenship Status",
    x = "Citizenship Status",
    y = "Predicted Probability of SR (%)",
    color = "Education",
    caption = "Non-parallel lines indicate interaction between education level and citizenship"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold",
                              size = 15),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(size = 9,
                                color = "gray50"),
    axis.text.x = element_text(size = 12)
  )

print(sr_int_line_cit_educ_plot)

#Race x Gender 
# Calculate marginal means (for each race × gender combination)
sr_int_race_sex_emm <- emmeans(model_sr_int_race_gender,
                      ~ newrace_description * 
                        monsex_description,
                      type = "response")

#Store in dataframe
sr_int_emm_race_sex_df <- as.data.frame(sr_int_race_sex_emm)

# Convert to dataframe - using correct column names
sr_int_plot_race_sex_data <- sr_int_emm_race_sex_df %>%
  rename(
    probability = prob,
    CI_lower = asymp.LCL,
    CI_upper = asymp.UCL
  ) %>%
  mutate(
    race = newrace_description,
    gender = monsex_description,
    # Convert to percentage for easier reading
    probability_pct = probability * 100,
    CI_lower_pct = CI_lower * 100,
    CI_upper_pct = CI_upper * 100
  )

print(sr_int_plot_race_sex_data)

sr_int_line_race_sex_plot <- ggplot(sr_int_plot_race_sex_data,
                           aes(x = gender,
                               y = probability_pct,
                               color = race,
                               group = race)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 4) +
  geom_errorbar(aes(ymin = CI_lower_pct,
                    ymax = CI_upper_pct),
                width = 0.1,
                linewidth = 0.8) +
  scale_color_manual(
    values = c(
      "White" = "#1a1a1a",
      "Black" = "#2166ac",
      "Hispanic" = "#d6604d",
      "Other" = "#4dac26"
    )
  ) +
  # Zoom in to show differences clearly
  scale_y_continuous(
    limits = c(80, 100),
    labels = function(x) paste0(x, "%")
  ) +
  labs(
    title = "Supervised Release by Race/Ethnicity\nand Gender",
    x = "Gender",
    y = "Predicted Probability of SR (%)",
    color = "Race/Ethnicity",
    caption = "Non-parallel lines indicate interaction between race/ethnicity and gender"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold",
                              size = 15),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(size = 9,
                                color = "gray50"),
    axis.text.x = element_text(size = 12)
  )

print(sr_int_line_race_sex_plot)

############################################
# Additional Exploratory Data Characterization/Visualization
# Examine offense distribution of individuals with complete vs missing demographic data
# Create indicator for complete case vs excluded
supervised_release_data %>%
  mutate(
    excluded = case_when(
      is.na(newrace_description) | 
        is.na(monsex_description) | 
        is.na(newcit_description) | 
        is.na(neweduc_description) ~ "Excluded (Missing Data)",
      TRUE ~ "Retained (Complete Case)"
    )
  ) %>%
  group_by(excluded, offense_category) %>%
  summarize(
    total_eligible = sum(total_sentenced_fsr),
    total_sr = sum(supervised_release_flag),
    sr_rate = sum(supervised_release_flag) / 
      sum(total_sentenced_fsr) * 100,
    .groups = "drop"
  ) %>%
  group_by(excluded) %>%
  mutate(
    pct_of_group = round(total_eligible / 
                           sum(total_eligible) * 100, 1)
  ) %>%
  arrange(excluded, desc(pct_of_group))

# Check Alabama Middle SR rate for context for state judcial district comparisons (ORs and IRRs)
supervised_release_data_complete %>%
  filter(state_district == "Alabama Middle") %>%
  summarize(
    sr_rate = sum(supervised_release_flag) / sum(total_sentenced_fsr),
    total_eligible = sum(total_sentenced_fsr),
    total_sr = sum(supervised_release_flag)
  ) #SR rate Alabama Middle: 0.94

# Check offense composition by race/ethnicity
supervised_release_data_complete %>%
  group_by(newrace_description, offense_category) %>%
  summarize(
    total_eligible = sum(total_sentenced_fsr),
    .groups = "drop"
  ) %>%
  group_by(newrace_description) %>%
  mutate(pct = round(total_eligible / sum(total_eligible) * 100, 1)) %>%
  filter(newrace_description %in% c("White", "Hispanic")) %>%
  select(newrace_description, offense_category, pct) %>%
  pivot_wider(names_from = newrace_description, 
              values_from = pct)

# Check citizenship composition by race/ethnicity
supervised_release_data_complete %>%
  group_by(newrace_description, newcit_description) %>%
  summarize(
    total_eligible = sum(total_sentenced_fsr),
    .groups = "drop"
  ) %>%
  group_by(newrace_description) %>%
  mutate(pct = round(total_eligible / sum(total_eligible) * 100, 1)) %>%
  filter(newrace_description %in% c("White", "Hispanic")) %>%
  select(newrace_description, newcit_description, pct) %>%
  pivot_wider(names_from = newrace_description,
              values_from = pct)

# Also check SR rate by race
supervised_release_data_complete %>%
  filter(newrace_description %in% c("White", "Hispanic")) %>%
  group_by(newrace_description) %>%
  summarize(
    sr_rate = sum(supervised_release_flag) / sum(total_sentenced_fsr),
    total = sum(total_sentenced_fsr),
    .groups = "drop"
  )

# Check for perfect or near-perfect separation
supervised_release_data_complete %>%
  group_by(offense_category, newcit_description) %>%
  summarize(
    sr_rate = sum(supervised_release_flag) / sum(total_sentenced_fsr),
    n = sum(total_sentenced_fsr),
    .groups = "drop"
  ) %>%
  filter(sr_rate > 0.999 | sr_rate < 0.001) %>%
  arrange(desc(sr_rate))
##########################################################################
#Old imputation code (using traditional MICE package/algorithm)
# Set seed for reproducibility
#set.seed(123)

#Run mulitple imputation
#SR_imputed_data <- mice(
#supervised_release_data_mice %>%
#select(age, newrace_description,
#monsex_description, newcit_description,
#neweduc_description, offense_category,
#fiscal_year, state_name, state_district,
#supervised_release_flag, total_sentenced_fsr),
#m = 5,  # 5 imputed datasets
#print = TRUE
#)

#Check imputation
#SR_imputed_data

#Check which imputation methods were used for each variable in dataset
#SR_imputed_data$method

#Check number of iterations
#SR_imputed_data$iteration

#Visualized distribution of imputed vs observed variables (should look reasonably similar)
#densityplot(SR_imputed_data)

# Check missing data was actually filled in
# Should show 0 missing for imputed variables
#complete(SR_imputed_data, 1) %>%
#summarize(across(c(newrace_description, 
#monsex_description,
#newcit_description,
#neweduc_description),
#~sum(is.na(.))))
##########################################################################
##Snippet of Processed Individual-Level Data (First 100 Rows)
ind_data <-
  con %>% 
  tbl(in_schema("ussc_federal_data", "sentencing_data_full_parsed")) %>%
  group_by(usscidn, total_eventnum_crim_hist) %>% 
  slice_sample(n = 1) %>% 
  ungroup() %>% 
  mutate(offense_category = 
           case_when(offguide %in% c(9, 10) ~ "Drug Trafficking",
                     offguide == 17 ~ "Immigration",
                     offguide == 13 ~ "Firearms",
                     offguide == 16 ~ "Fraud",
                     offguide == 7 ~ "Sexual Offense",   
                     offguide == 27 ~ "Sexual Offense", 
                     offguide %in% c(4, 19, 20, 22, 26, 28) ~ "Violent Offense",
                     TRUE ~ "Other")) %>% 
  head(1000) %>% 
  collect() 