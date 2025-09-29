library(dplyr)
library(dbplyr)
library(arrow)
library(lubridate)

Sys.setenv(TZ = "UTC")

data_path = "/hpf/projects/Sedar/omop_data/parquet/"
output_path = "/home/Projects/R Intro/"

# goal of the demo: collect the demographic (birth day, race, gender, age at first exposure) information of patients who had pip-tazo intravenous administration
# inclusion criteria: cancer patients born after 2007 
# retrospective study with date range before 2022
# omop tables to be used: person, drug exposure, condition occurrence, concept ancestor

#defining function needed
pull_data <- function(data_path, table_name){
  # open directory as a dataset since there might be multiple parquets
  dataset <- open_dataset(paste0(data_path, table_name))
  # Collect the data into a single data frame
  return (dataset)
}

# collect the omop drug exposure table
df_drug <- pull_data(data_path, 'drug_exposure') %>%
  # if simply collect - could be too big/slow - so add some filters to collect useful columns and rows
  # collect()
  distinct(drug_exposure_id, person_id, drug_concept_id, drug_exposure_start_date, drug_exposure_start_datetime, drug_type_concept_id, route_concept_id)%>%
  filter(drug_exposure_start_date <= '2022-01-01')%>%
  collect()

# collect the omop person table
df_person <- pull_data(data_path, 'person') %>%
  select(person_id, birth_datetime, gender_concept_id, race_concept_id)%>%
  collect()%>%
  filter(as_date(birth_datetime)>= '2007-01-01')

# collect the omop condition table
df_condition <- pull_data(data_path, 'condition_occurrence') %>%
  select(condition_occurrence_id, person_id, condition_concept_id, condition_start_datetime)%>%
  collect()%>%
  filter(as_date(condition_start_datetime)<= '2022-01-01')

# collect all pip tazo descendant concept ids
piptazo_ids <- pull_data(data_path, 'concept_ancestor') %>%
  collect()%>%
  filter(ancestor_concept_id == '46275426') %>%
  distinct(descendant_concept_id)
  

# collect all cancer descendant concept ids
cancer_ids <- pull_data(data_path, 'concept_ancestor') %>%
  collect()%>%
  filter(ancestor_concept_id == '443392') %>%
  distinct(descendant_concept_id) 

# collect cancer patients
cancer_pt <- df_condition%>%
  filter(condition_concept_id %in% cancer_ids$descendant_concept_id)%>%
  distinct(person_id)

# collect all cancer patients'exposures to piptazo through intravenous administration(one row per exposure)
cancer_pt_pip_tazo_exposures <- df_drug %>%
  filter (person_id %in%cancer_pt$person_id)%>%
  filter (drug_concept_id%in% piptazo_ids$descendant_concept_id) %>%
  filter (drug_type_concept_id == '32818')%>%
  filter (route_concept_id == '4171047')%>%
  collect()

# collect every cancer patient's first exposure to pip tazo (one row per patient)
first_pip_tazo_per_patient <- cancer_pt_pip_tazo_exposures%>%
  group_by(person_id)%>%
  slice_min(drug_exposure_start_datetime, with_ties=FALSE) %>%
  ungroup()%>%
  mutate(first_piptazo_exposure_datetime = drug_exposure_start_datetime)%>%
  collect()

# collect the demographic information of patients with exposures to pip tazo (one row per patient)
pip_tazo_patients_demographics <- first_pip_tazo_per_patient%>%
  inner_join (df_person, by=c("person_id"))%>%
  mutate(age_first_pip_tazo_yr = floor(as.numeric((as_date(first_piptazo_exposure_datetime) - as_date(birth_datetime))) / 365.25)) %>%
  select(person_id, birth_datetime, gender_concept_id, race_concept_id, age_first_pip_tazo_yr)
