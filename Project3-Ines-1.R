############################################################
################          Step 1         ###################
################        Load Packages    ###################
############################################################

rm(list=ls())
set.seed(13)

library("data.table")
library("dplyr")
library("parallel")
library('stringr')
library('ggplot2')

############################################################
################          Step 2         ###################
##############       Look at our Paricipants    ############
############################################################


# Load the files for our cohort.

ehr_records = as.data.frame(fread("~/biol6150/Data2/EHR/ParticipantEHR.tsv"))
dim(ehr_records)
head(ehr_records)


############################################################
################          Step 3         ###################
##################       Phecodes      #####################
############################################################

# Let's have a look at the EHR records.
print("Number of rows in our EHR df: ")
dim(ehr_records)
head(ehr_records)

# See the number of people in the EHR data.
print("Number of participants that have EHR records: ")
length(unique(ehr_records$ParticipantID))

print("Number of unique EHR records: ")
length(unique(ehr_records$ICD10CM))

# Read the phecode map for ICD10CM codes.
# This map file is downloaded from the PheWAS Catalog: https://phewascatalog.org/
phecode_map = as.data.frame(fread("~/biol6150/Data2//EHR/PhecodeMap.csv"))
dim(phecode_map)
head(phecode_map)

# Extract the IDC10CM codes for our disease of interest: Type 2 Diabetes.
phecode_map_t2d = phecode_map %>% filter(phecode_str == "Type 2 diabetes")
dim(phecode_map_t2d)
head(phecode_map_t2d,25)

#Label if an EHR entry is for T2D or not.
ehr_records = ehr_records %>% mutate(T2D_Code = case_when(ICD10CM %in% phecode_map_t2d$icd10cm ~ 1, TRUE ~ 0))
dim(ehr_records)
head(ehr_records)


#Phecodes exclusion criteria 
#Find the ICD10CM codes that correspond to the phecode exclusion range
phecode_map_exclude = phecode_map %>%
  filter(as.numeric(phecode) >= 249 & as.numeric(phecode) <= 250.99,
         round(as.numeric(phecode), 2) != 250.2)
dim(phecode_map_exclude)
head(phecode_map_exclude,25)
#This should include all ICD10CM codes that correspond to the range 249-250.99, while excluding those with phecode 250.2
#since these are the type 2 diabetes cases we are looking for 

#Create a new column 'Exclude' in ehr_records, and add a 1 if the participant shows the exclusion criteria
ehr_records = ehr_records %>% mutate(Exclude = case_when(ICD10CM %in% phecode_map_exclude$icd10cm ~ 1, TRUE ~ 0))
dim(ehr_records)
head(ehr_records)

#Group data by participant. Sum the instances they have T2D status so that if a participant came to the clinic with T2D status on 2 days (2 1s), they would show up as 2.
#n_t2d_dates are different dates a patient came to the clinic. So if T2DStatus is higher than this value, the participant was recorded multiple times for the same date.
#Also sum exclude status in the sameaway. 
case_control_cohort <- ehr_records %>%
  group_by(ParticipantID) %>%
  summarize(
    T2DStatus     = sum(T2D_Code),
    ExcludeStatus = sum(Exclude),
    n_t2d_dates   = n_distinct(Date[T2D_Code == 1 & !is.na(Date)])
  ) %>%
  as.data.frame()

#Get the number of participants which has an exclude number >0, meaning in at least one instance they had an exclude code and had no T2D code.
print("Participants excluded because of exclusion phecodes: ")
sum(case_control_cohort$ExcludeStatus > 0 & case_control_cohort$T2DStatus == 0)

#Get the number of participants which have one T2D code so are excluded because of ambiguity
print("Participants excluded because of ambiguity: ")
sum(case_control_cohort$n_t2d_dates == 1)

#The exclusion number is a sum of the two previous numbers

#Get the number of cases, i.e. participant that has at least 2 entries of any T2D ICD10CM code, registered on 2 different dates.
print("Participants which are cases: ")
sum(case_control_cohort$n_t2d_dates > 1)

#Get the number of controls, i.e. participants with no T2D codes and no exclusion codes
print("Participants which are controls: ")
sum(case_control_cohort$ExcludeStatus == 0 & case_control_cohort$T2DStatus == 0)
