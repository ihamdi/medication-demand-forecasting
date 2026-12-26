# Builds the monthly feature table for medication demand forecasting.
# Input: hospital record tables (not included). Output: one row per month.
# Table and column names are generic; map them to your own system (see README).

rm(list = ls())
gc()

require(data.table)
require(lubridate)
require(tidyverse)
require(stringr)
require(fastDummies)
require(dplyr)
require(dataPreparation)
require(arrow)
require(foreach)
require(doParallel)
setDTthreads(0)

p_keep = .05
# ---- Settings: fill these in ----
data_dir = "data"                    # folder with the input tables (see README)
min_date = as_date("YYYY-MM-DD")     # first month to use
max_date = as_date("YYYY-MM-DD")     # last month to use

# Used later
min_year <- as.integer(format(min_date, "%Y"))
min_month <- as.integer(format(min_date, "%m"))
max_year <- as.integer(format(max_date, "%Y"))
max_month <- as.integer(format(max_date, "%m"))

today = Sys.Date()

############# LOADING DATA
setwd(data_dir)

visits_table = read_parquet("visits_table.parquet")
dispenses_table = read_parquet("dispenses_table.parquet")
medications_table = read_parquet("medications_table.parquet")
encounters_table = read_parquet("encounters_table.parquet")
patients_table = read_parquet("patients_table.parquet")
procedures_table = read_parquet("procedures_table.parquet")
diagnoses_table = read_parquet("diagnoses_table.parquet")
orders_table = read_parquet("orders_table.parquet")
labs_table = read_parquet("labs_table.parquet")
referrals_table = read_parquet("referrals_table.parquet")
icu_stays_table = read_parquet("icu_stays_table.parquet")
administrations_table = read_parquet("administrations_table.parquet")
medication_events_table = read_parquet("medication_events_table.parquet")

visits_table = visits_table[between(VisitDate,min_date,max_date)]
encounters_table = encounters_table[between(EncounterDate,min_date,max_date)]
procedures_table = procedures_table[between(ProcedureDate,min_date,max_date)]
diagnoses_table = diagnoses_table[between(DiagnosisDate,min_date,max_date)]
orders_table = orders_table[between(OrderDate,min_date,max_date)]
labs_table = labs_table[between(LabDate,min_date,max_date)]
dispenses_table = dispenses_table[between(DispenseDate,min_date,max_date)]
referrals_table = referrals_table[between(ReferralDate,min_date,max_date)]
icu_stays_table = icu_stays_table[between(IcuDate,min_date,max_date)]
administrations_table = administrations_table[between(AdministrationDate,min_date,max_date)]
medication_events_table = medication_events_table[between(MedicationEventDate,min_date,max_date)]

###################################################################################################################
############### Total Number of Patients/Month ###############

clean_up = function(data_table, date_column_name) {
  table = data_table[, .(PatientID, Date = get(date_column_name))]
  table[,Year := year(Date)]
  table[,Month := month(Date)]
  return(unique(table[,!c("Date")]))
}
Visit_Patients = clean_up(visits_table, "VisitDate")
Encounter_Patients = clean_up(encounters_table, "EncounterDate")
Procedure_Patients = clean_up(procedures_table, "ProcedureDate")
Diagnosis_Patients = clean_up(diagnoses_table, "DiagnosisDate")
MedOrder_Patients = clean_up(orders_table, "OrderDate")
Lab_Patients = clean_up(labs_table, "LabDate")
Dispense_Patients = clean_up(dispenses_table, "DispenseDate")
MedEvent_Patients = clean_up(medication_events_table, "MedicationEventDate")
Referral_Patients = clean_up(referrals_table, "ReferralDate")
Icu_Patients = clean_up(icu_stays_table, "IcuDate")
MedAdmin_Patients = clean_up(administrations_table,"AdministrationDate")

All_Patients = rbind(MedEvent_Patients,Diagnosis_Patients,Procedure_Patients,Lab_Patients
                     ,Dispense_Patients,Visit_Patients,MedOrder_Patients,Encounter_Patients
                     ,Referral_Patients, Icu_Patients, MedAdmin_Patients)
All_Patients = unique(All_Patients)

# Adding demographics
process_patient_data = function(patient_table_name) {
  stats_var = paste0(patient_table_name, "_Stats")
  sex_var = paste0(patient_table_name, "_Sex")
  cancer_var = paste0(patient_table_name, "_Cancer")
  smoking_var = paste0(patient_table_name, "_Smoking")
  country_var = paste0(patient_table_name, "_Country")
  age_var = paste0(patient_table_name, "_Age")
  total_counts_var = paste0(patient_table_name,"_Total_Counts")
  
  # Bring in "BirthYear", "Sex", "Country", "SmokingStatus", "IsCancerPatient"
  assign(stats_var, merge(get(patient_table_name),
                          patients_table[,c("PatientID","BirthYear","Sex","Country","SmokingStatus","IsCancerPatient")],
                          by = c("PatientID"),
                          all = FALSE))
  
  # Calculate total counts and unique PatientID per Year and Month combination
  unique_patients = get(stats_var)[, .(Unique_Patients = uniqueN(PatientID)), by = .(Year, Month)]
  setnames(unique_patients,c("Unique_Patients")
           ,c(paste0("Num_Patients_",patient_table_name)))
  assign(total_counts_var, unique_patients)
  
  # Sex
  get(stats_var)[, Sex := fifelse(Sex == "Male", 1, 0)]
  assign(sex_var, get(stats_var)[, .(Sex = sum(Sex, na.rm = TRUE)), by = .(Year, Month)])
  setnames(get(sex_var),"Sex",paste0("Sex_",patient_table_name))
  
  # Cancer
  assign(cancer_var, get(stats_var)[, .(Cancer = sum(IsCancerPatient, na.rm = TRUE)), by = .(Year, Month)])
  setnames(get(cancer_var),"Cancer",paste0("Num_Cancer_",patient_table_name))
  
  # Smoking (4 values)
  assign(smoking_var, get(stats_var)[, .N, by = .(SmokingStatus, Month, Year)])
  assign(smoking_var, dcast(get(smoking_var), Month + Year ~ SmokingStatus, value.var = "N", fun.aggregate = sum, fill = 0))
  setnames(get(smoking_var), names(get(smoking_var))[-c(1,2)], paste(names(get(smoking_var))[-c(1,2)],'Num_Smokers', patient_table_name,sep = '_'))
  setorder(get(smoking_var), Year, Month)
  
  # Country (many values)
  assign(stats_var, get(stats_var))
  assign(country_var, get(stats_var)[, .N, by = .(Country, Month, Year)])
  assign(country_var, dcast(get(country_var), Month + Year ~ Country, value.var = "N", fun.aggregate = sum, fill = 0))
  setnames(get(country_var), names(get(country_var))[-c(1,2)], paste(names(get(country_var))[-c(1,2)],"Num",patient_table_name,sep = '_'))
  setorder(get(country_var), Year, Month)
  
  # Age
  get(stats_var)[, Age := Year - BirthYear]
  assign(stats_var, get(stats_var)[!is.na(Age)])
  assign(age_var, get(stats_var)[, .(
    Mean_Age = mean(Age),
    Median_Age = median(Age, na.rm = TRUE),
    IQR_Age = IQR(Age, na.rm = TRUE),
    Min_Age = min(Age, na.rm = TRUE),
    Max_Age = max(Age, na.rm = TRUE),
    SD_Age = sd(Age, na.rm = TRUE)
  ), by = .(Year, Month)])
  get(age_var)[is.na(SD_Age),SD_Age:=0]
  setnames(get(age_var), names(get(age_var))[-c(1,2)]
           , paste(names(get(age_var))[-c(1,2)],patient_table_name,sep = '_'))
  
  # Combine all tables with the total counts and unique PatientID counts
  all_tables_list = list(get(total_counts_var), get(sex_var), get(cancer_var)
                         , get(smoking_var), get(country_var), get(age_var))
  assign(stats_var, Reduce(function(x, y) merge(x, y, by = c('Year', "Month"), all = TRUE), all_tables_list))
  
  gc()
  
  return(get(stats_var))
}
All_Patients = process_patient_data("All_Patients")
Diagnosis_Patients = process_patient_data("Diagnosis_Patients")
Procedure_Patients = process_patient_data("Procedure_Patients")
Lab_Patients = process_patient_data("Lab_Patients")
Visit_Patients = process_patient_data("Visit_Patients")
MedOrder_Patients = process_patient_data("MedOrder_Patients")
Encounter_Patients = process_patient_data("Encounter_Patients")
Dispense_Patients = process_patient_data("Dispense_Patients")
MedEvent_Patients  = process_patient_data("MedEvent_Patients")
Referral_Patients = process_patient_data("Referral_Patients")
Icu_Patients = process_patient_data("Icu_Patients")
MedAdmin_Patients = process_patient_data("MedAdmin_Patients")

gc()

###################################################################################################################
############### Medication Orders ###############

Order = orders_table[,c("PatientID","MedicationID","OrderDate","Quantity")]
setorder(Order,OrderDate)

Order[,Year := year(OrderDate)]
Order[,Month := month(OrderDate)]
Order = Order[,!c("OrderDate")]

############### All orders

# Total number of orders per month
Order_Nums = Order[,c("Year","Month")]
Order_Nums = unique(Order_Nums[, Total_Orders := .N, by = .(Year, Month)])

# Number of orders per MedicationID per Month
Order_Nums_Per_MedKey = Order[, .N, by = .(MedicationID, Year, Month)]
Order_Nums_Per_MedKey = dcast(Order_Nums_Per_MedKey, Month + Year ~ MedicationID, value.var = "N", fun.aggregate = sum, fill = 0)
setnames(Order_Nums_Per_MedKey
         , names(Order_Nums_Per_MedKey)[-c(1,2)]
         , paste0(names(Order_Nums_Per_MedKey)[-c(1,2)],'_Orders_Num'))
setorder(Order_Nums_Per_MedKey,Year,Month)
setDT(Order_Nums_Per_MedKey)

# Total number of patients per medicationkey per month 
Order_Patient_Nums_Per_MedKey = Order[, .(N = uniqueN(PatientID)), by = .(Year, Month, MedicationID)]
Order_Patient_Nums_Per_MedKey = dcast(Order_Patient_Nums_Per_MedKey, 
                                      Month + Year ~ MedicationID, value.var = "N", fun.aggregate = sum, fill = 0)
setnames(Order_Patient_Nums_Per_MedKey
         , names(Order_Patient_Nums_Per_MedKey)[-c(1,2)]
         , paste0(names(Order_Patient_Nums_Per_MedKey)[-c(1,2)],'_Order_Patients_Num'))
setorder(Order_Patient_Nums_Per_MedKey,Year,Month)
setDT(Order_Patient_Nums_Per_MedKey)

# Quantity per MedicationID per month
Order_Quantities_PerMedKey = Order[!is.na(Quantity)]
Order_Quantities_PerMedKey = Order_Quantities_PerMedKey[, .(Quantity = sum(Quantity)),
                                                        by = .(MedicationID, Year, Month)]
Order_Quantities_PerMedKey = dcast(Order_Quantities_PerMedKey
                                   , Year + Month ~ MedicationID, value.var = "Quantity", fill = 0)
colnames(Order_Quantities_PerMedKey)[-c(1, 2)] = paste0(colnames(Order_Quantities_PerMedKey)[-c(1, 2)], "_Order_Quantity")

Order_Quantities_PerMedKey = setDT(lapply(Order_Quantities_PerMedKey, function(x) replace(x, is.na(x), 0)))

tables_to_merge = list(Order_Patient_Nums_Per_MedKey,
                       Order_Quantities_PerMedKey,
                       # Order_Nums,
                       # Order_Nums_Per_MedKey,
                       MedOrder_Patients)

Order = Reduce(function(x, y) merge(x, y, by = c('Year', "Month"), all = TRUE)
               , tables_to_merge)

rm(Order_Patient_Nums_Per_MedKey,
   Order_Quantities_PerMedKey,
   Order_Nums,
   Order_Nums_Per_MedKey,
   MedOrder_Patients)

# Make sure no zeros in any cells
Order[, (names(Order)) := lapply(.SD, function(x) ifelse(is.na(x), 0, x))]
gc()

###################################################################################################################
############### Orders of Prograf Tacrolimus (OUTCOME) ###############
getKeys = function(med_name) {
  pattern = paste("(?i)",med_name, sep = "")
  matches = grepl(pattern, medications_table$Name)
  matches = unique(medications_table$Name[matches])
  NameKeys = unique(medications_table[medications_table$Name %in% matches]$MedicationID)
  
  matches = grepl(pattern, medications_table$GenericName)
  matches = unique(medications_table$GenericName[matches])
  GenericNameKeys = unique(medications_table[medications_table$GenericName %in% matches]$MedicationID)
  
  matches = grepl(pattern, medications_table$SimpleGenericName)
  matches = unique(medications_table$SimpleGenericName[matches])
  SimpleGenericNameKeys = unique(medications_table[medications_table$SimpleGenericName %in% matches]$MedicationID)
  return(sort(union(union(NameKeys,SimpleGenericNameKeys),GenericNameKeys)))
}

# Select Prograf tacrolimus capsules from Meds table
tacrolimus_keys = getKeys("tacrolimus")
prograf_keys = getKeys("prograf")
Meds_T = medications_table[MedicationID %in% tacrolimus_keys]
Meds_P = Meds_T[MedicationID %in% prograf_keys]
Meds_P = Meds_P[grepl("capsule", tolower(Form))]
prograf_capsule_keys = unique(Meds_P$MedicationID)

# Extract strength of each as number
Meds_P[, Strength := as.numeric(str_extract(Strength, "\\d+\\.?\\d*"))]

# Get MedicationID(s) for each dose
Med_P_0.5_Keys = unique(Meds_P[Strength==0.5]$MedicationID)
Med_P_1_Keys = unique(Meds_P[Strength==1]$MedicationID)
Med_P_5_Keys = unique(Meds_P[Strength==5]$MedicationID)

# Do each dose separately then combine
dates_columns = Order[,c("Year","Month")]

pattern_0.5 = paste0("^((", paste(Med_P_0.5_Keys, collapse = "|"), ")).*_Order_Quantity$")
columns_0.5_names = grep(pattern_0.5, names(Order), value = TRUE)
columns_0.5 = Order[, ..columns_0.5_names]
columns_0.5$sum = rowSums(columns_0.5)
columns_0.5 = columns_0.5[,c("sum")]
setnames(columns_0.5,"sum","sum0.5")

pattern_1 = paste0("^((", paste(Med_P_1_Keys, collapse = "|"), ")).*_Order_Quantity$")
columns_1_names = grep(pattern_1, names(Order), value = TRUE)
columns_1 = Order[, ..columns_1_names]
columns_1$sum = rowSums(columns_1)
columns_1 = columns_1[,c("sum")]
setnames(columns_1,"sum","sum1")

pattern_5 = paste0("^((", paste(Med_P_5_Keys, collapse = "|"), ")).*_Order_Quantity$")
columns_5_names = grep(pattern_5, names(Order), value = TRUE)
columns_5 = Order[, ..columns_5_names]
columns_5$sum = rowSums(columns_5)
columns_5 = columns_5[,c("sum")]
setnames(columns_5,"sum","sum5")

Outcome_Orders_cumulative = cbind(dates_columns,columns_0.5,columns_1,columns_5)
Outcome_Orders_cumulative[, Total_mg_Order := 0.5 * sum0.5 + 1 * sum1 + 5 * sum5]
Outcome_Orders_cumulative = Outcome_Orders_cumulative[,c("Year","Month","Total_mg_Order")]

Order_T = orders_table[MedicationID %in% prograf_keys]
setorder(Order_T,OrderDate)

Order_T[,Year := year(OrderDate)]
Order_T[,Month := month(OrderDate)]

# Prograf patient demographics
Order_T_Patients = Order_T[,c("PatientID","Year","Month")]
Order_T_Patients = process_patient_data("Order_T_Patients")

# Number of prograf orders per month
Order_T_Nums = Order_T[, .N, by = .(Year, Month)]
setnames(Order_T_Nums,"N","Total_Prograf_Orders")

tables_to_merge = list(Order,
                       Order_T_Patients)
Order = Reduce(function(x, y) merge(x, y, by = c('Year', "Month"), all = TRUE)
                  , tables_to_merge)

Order[, (names(Order)) := lapply(.SD, function(x) ifelse(is.na(x), 0, x))]

rm(orders_table,
   Order_T_Patients,
   dates_columns,columns_0.5,columns_1,columns_5,
   pattern_0.5,pattern_1,pattern_5,
   columns_0.5_names,columns_1_names,columns_5_names,
   Order_T,Order_T_Nums)
gc()

###################################################################################################################
############### Medication Dispense ###############

Dispense = dispenses_table[,c("DispenseDate","PatientID"
                                     ,"Component1ID","Component1Quantity"
                                     ,"Component2ID", "Component2Quantity"
                                     ,"Component3ID","Component3Quantity"
                                     ,"Component4ID","Component4Quantity"
                                     ,"Component5ID","Component5Quantity")]
Dispense[, Year := year(DispenseDate)]
Dispense[, Month := month(DispenseDate)]
Dispense[, DispenseDate := NULL]

# Number of dispenses per month
Dispense_Num = Dispense[,c("Year","Month")]
Dispense_Num = Dispense_Num[, Total_Dispense_Num := .N, by = .(Month, Year)]

Dispense_PrimaryComponent = Dispense[,c("Year","Month","PatientID","Component1ID","Component1Quantity")]
Dispense_SecondComponent = Dispense[,c("Year","Month","PatientID","Component2ID","Component2Quantity")]
Dispense_ThirdComponent = Dispense[,c("Year","Month","PatientID","Component3ID","Component3Quantity")]
Dispense_FourthComponent = Dispense[,c("Year","Month","PatientID","Component4ID","Component4Quantity")]
Dispense_FifthComponent = Dispense[,c("Year","Month","PatientID","Component5ID","Component5Quantity")]

Dispense_PrimaryComponent = Dispense_PrimaryComponent[!is.na(Component1Quantity)]
Dispense_SecondComponent = Dispense_SecondComponent[!is.na(Component2Quantity)]
Dispense_ThirdComponent = Dispense_ThirdComponent[!is.na(Component3Quantity)]
Dispense_FourthComponent = Dispense_FourthComponent[!is.na(Component4Quantity)]
Dispense_FifthComponent = Dispense_FifthComponent[!is.na(Component5Quantity)]

setnames(Dispense_PrimaryComponent,c("Component1ID","Component1Quantity"),c("ComponentID","Quantity"))
setnames(Dispense_SecondComponent,c("Component2ID","Component2Quantity"),c("ComponentID","Quantity"))
setnames(Dispense_ThirdComponent,c("Component3ID","Component3Quantity"),c("ComponentID","Quantity"))
setnames(Dispense_FourthComponent,c("Component4ID","Component4Quantity"),c("ComponentID","Quantity"))
setnames(Dispense_FifthComponent,c("Component5ID","Component5Quantity"),c("ComponentID","Quantity"))

Dispense = rbind(Dispense_PrimaryComponent,Dispense_SecondComponent,Dispense_ThirdComponent
                 ,Dispense_FourthComponent,Dispense_FifthComponent)
Dispense = Dispense[ComponentID>0]
rm(Dispense_PrimaryComponent,Dispense_SecondComponent,Dispense_ThirdComponent
   ,Dispense_FourthComponent,Dispense_FifthComponent)
gc()

# Number of dispenses per MedicationID
Dispense_Nums_Per_MedKey = Dispense[, .N, by = .(ComponentID, Year, Month)]
Dispense_Nums_Per_MedKey = dcast(Dispense_Nums_Per_MedKey, Month + Year ~ ComponentID, value.var = "N", fun.aggregate = sum, fill = 0)
setnames(Dispense_Nums_Per_MedKey
         , names(Dispense_Nums_Per_MedKey)[-c(1,2)]
         , paste0(names(Dispense_Nums_Per_MedKey)[-c(1,2)],'_Dispense_Num'))
setorder(Dispense_Nums_Per_MedKey,Year,Month)
setDT(Dispense_Nums_Per_MedKey)

# Number of patients per MedicationID
Dispense_Patient_Nums_Per_MedKey = Dispense[, .(N = uniqueN(PatientID)), by = .(Year, Month, ComponentID)]
Dispense_Patient_Nums_Per_MedKey = dcast(Dispense_Patient_Nums_Per_MedKey, Month + Year ~ ComponentID, value.var = "N", fun.aggregate = sum, fill = 0)
setnames(Dispense_Patient_Nums_Per_MedKey
         , names(Dispense_Patient_Nums_Per_MedKey)[-c(1,2)]
         , paste0(names(Dispense_Patient_Nums_Per_MedKey)[-c(1,2)],'_Dispense_Patients_Num'))
setorder(Dispense_Patient_Nums_Per_MedKey,Year,Month)
setDT(Dispense_Patient_Nums_Per_MedKey)

# Quantity per MedicationID
Dispense_Quantity_Per_MedKey = Dispense[, .(Quantity = sum(Quantity)),by = .(ComponentID, Year, Month)]
Dispense_Quantity_Per_MedKey = dcast(Dispense_Quantity_Per_MedKey
                                     , Year + Month ~ ComponentID, value.var = "Quantity", fill = 0)
setnames(Dispense_Quantity_Per_MedKey
         , names(Dispense_Quantity_Per_MedKey)[-c(1,2)]
         , paste0(names(Dispense_Quantity_Per_MedKey)[-c(1,2)],'_Dispense_Quantity'))
setorder(Dispense_Quantity_Per_MedKey,Year,Month)
setDT(Dispense_Quantity_Per_MedKey)

# OUTCOME

# Do each dose separately then combine
dates_columns = Dispense_Quantity_Per_MedKey[,c("Year","Month")]

pattern_0.5 = paste0("^((", paste(Med_P_0.5_Keys, collapse = "|"), ")).*_Dispense_Quantity$")
columns_0.5_names = grep(pattern_0.5, names(Dispense_Quantity_Per_MedKey), value = TRUE)
columns_0.5 = Dispense_Quantity_Per_MedKey[, ..columns_0.5_names]
columns_0.5$sum = rowSums(columns_0.5)
columns_0.5 = columns_0.5[,c("sum")]
setnames(columns_0.5,"sum","sum0.5")

pattern_1 = paste0("^((", paste(Med_P_1_Keys, collapse = "|"), ")).*_Dispense_Quantity$")
columns_1_names = grep(pattern_1, names(Dispense_Quantity_Per_MedKey), value = TRUE)
columns_1 = Dispense_Quantity_Per_MedKey[, ..columns_1_names]
columns_1$sum = rowSums(columns_1)
columns_1 = columns_1[,c("sum")]
setnames(columns_1,"sum","sum1")

pattern_5 = paste0("^((", paste(Med_P_5_Keys, collapse = "|"), ")).*_Dispense_Quantity$")
columns_5_names = grep(pattern_5, names(Dispense_Quantity_Per_MedKey), value = TRUE)
columns_5 = Dispense_Quantity_Per_MedKey[, ..columns_5_names]
columns_5$sum = rowSums(columns_5)
columns_5 = columns_5[,c("sum")]
setnames(columns_5,"sum","sum5")

Outcome_Dispense_cumulative = cbind(dates_columns,columns_0.5,columns_1,columns_5)
Outcome_Dispense_cumulative[, Total_mg_Dispense := 0.5 * sum0.5 + 1 * sum1 + 5 * sum5]
Outcome_Dispense_cumulative = Outcome_Dispense_cumulative[,c("Year","Month","Total_mg_Dispense")]

Dispense_P = Dispense[ComponentID %in% prograf_capsule_keys]

# Number of prograf dispenses
Dispense_P_Num = Dispense_P[,c("Year","Month")]
Dispense_P_Num = Dispense_P_Num[, Prograf_Dispense_Num := .N, by = .(Month, Year)]

# Number of prograf patients
Dispense_P_Patients = Dispense_P[,.(Year,Month,PatientID)]
Dispense_P_Patients = process_patient_data("Dispense_P_Patients")

tables_to_merge = list(Dispense_Patient_Nums_Per_MedKey,
                       Dispense_Quantity_Per_MedKey,
                       Dispense_Patients,
                       # Dispense_Num,
                       # Dispense_P_Num,
                       Dispense_P_Patients)

# Continue dispense tables
Dispense = Reduce(function(x, y) merge(x, y, by = c('Year', "Month"), all = TRUE)
                  , tables_to_merge)

rm(dispenses_table,tables_to_merge,
   Dispense_Num, Dispense_Nums_Per_MedKey, Dispense_Patient_Nums_Per_MedKey,
   Dispense_Patient_Nums_Per_MedKey,Dispense_Quantity_Per_MedKey,
   Dispense_Patients, Dispense_P, Dispense_P_Num, Dispense_P_Patients,
   dates_columns,columns_0.5,columns_1,columns_5,
   pattern_0.5,pattern_1,pattern_5,
   columns_0.5_names,columns_1_names,columns_5_names)
gc()

###################################################################################################################
############### Diagnosis Codes ###############

Diagnosis = diagnoses_table[is.na(DiagnosisDate)
                               , DiagnosisDate := DiagnosisEnteredDate]
Diagnosis = Diagnosis[!is.na(DiagnosisDate)]
Diagnosis = Diagnosis[,c("DiagnosisName","DiagnosisDate","PatientID")]
setorder(Diagnosis,DiagnosisDate)

Diagnosis[, Year := year(DiagnosisDate)]
Diagnosis[, Month := month(DiagnosisDate)]
Diagnosis = Diagnosis[,!c("DiagnosisDate")]

# Total number of diagnosis per month
Diagnosis_Num = Diagnosis[, .N, by = .(Month, Year)]
setnames(Diagnosis_Num,"N","Total_Diagnosis")

# Number of patients per diagnosis per months
Diagnosis_Patients_Num_Per_Diagnosis = Diagnosis[, .(N = uniqueN(PatientID)), 
                                                 by = .(Year, Month, DiagnosisName)]
Diagnosis_Patients_Num_Per_Diagnosis = dcast(Diagnosis_Patients_Num_Per_Diagnosis, 
                                             Month + Year ~ DiagnosisName, 
                                             value.var = "N", fun.aggregate = sum, fill = 0)
setnames(Diagnosis_Patients_Num_Per_Diagnosis, 
         names(Diagnosis_Patients_Num_Per_Diagnosis)[-c(1,2)], 
         paste0(names(Diagnosis_Patients_Num_Per_Diagnosis)[-c(1,2)],'_Diagnosis_Patients_Num'))
setorder(Diagnosis_Patients_Num_Per_Diagnosis,Year,Month)

# Number of each diagnosis per month
Diagnosis_Num_Per_Diagnosis = Diagnosis[, .N, by = .(DiagnosisName, Month, Year)]
Diagnosis_Num_Per_Diagnosis = dcast(Diagnosis_Num_Per_Diagnosis, Month + Year ~ DiagnosisName, value.var = "N", fun.aggregate = sum, fill = 0)
setnames(Diagnosis_Num_Per_Diagnosis, names(Diagnosis_Num_Per_Diagnosis)[-c(1,2)], paste0(names(Diagnosis_Num_Per_Diagnosis)[-c(1,2)],'_Diagnosis_Num'))
setorder(Diagnosis_Num_Per_Diagnosis,Year,Month)

tables_to_merge = list(Diagnosis_Patients_Num_Per_Diagnosis,
                       # Diagnosis_Num_Per_Diagnosis,
                       # Diagnosis_Num,
                       Diagnosis_Patients)

Diagnosis = Reduce(function(x, y) merge(x, y, by = c('Year', "Month"), all = TRUE), 
                   tables_to_merge)

# Make sure no zeros in any cells
Diagnosis[, (names(Diagnosis)) := lapply(.SD, function(x) ifelse(is.na(x), 0, x))]

rm(diagnoses_table, Diagnosis_Patients_Num_Per_Diagnosis,
   Diagnosis_Num, Diagnosis_Num_Per_Diagnosis,
   Diagnosis_Patients, tables_to_merge)
gc()

###################################################################################################################
############### Procedures ###############

Procedures = procedures_table[,c("PatientID","ProcedureDate","ProcedureCode")]

Procedures[, Year := year(ProcedureDate)]
Procedures[, Month := month(ProcedureDate)]
Procedures = Procedures[,!c("ProcedureDate")]

# Total number of procedures per month
Procedures_Num = Procedures[, .N, by = .(Month, Year)]
setnames(Procedures_Num,"N","Total_Procedures")

# Number of patients per procedure per months
Procedure_Patients_Num_Per_Procedure = Procedures[, .(N = uniqueN(PatientID)), by = .(Year, Month, ProcedureCode)]
Procedure_Patients_Num_Per_Procedure = dcast(Procedure_Patients_Num_Per_Procedure, Month + Year ~ ProcedureCode
                                             , value.var = "N", fun.aggregate = sum, fill = 0)
setnames(Procedure_Patients_Num_Per_Procedure, names(Procedure_Patients_Num_Per_Procedure)[-c(1,2)]
         , paste0(names(Procedure_Patients_Num_Per_Procedure)[-c(1,2)]
                  ,'_Procedure_Patients_Num'))
setorder(Procedure_Patients_Num_Per_Procedure,Year,Month)

# Number of each procedure per month
Procedure_Num_Per_Procedure = Procedures[, .N, by = .(ProcedureCode, Month, Year)]
Procedure_Num_Per_Procedure = dcast(Procedure_Num_Per_Procedure, Month + Year ~ ProcedureCode, value.var = "N", fun.aggregate = sum, fill = 0)
setnames(Procedure_Num_Per_Procedure, names(Procedure_Num_Per_Procedure)[-c(1,2)]
         , paste0(names(Procedure_Num_Per_Procedure)[-c(1,2)],'_Procedure_Num'))
setorder(Procedure_Num_Per_Procedure,Year,Month)

tables_to_merge = list(Procedure_Patients_Num_Per_Procedure,
                       # Procedures_Num,
                       # Procedure_Num_Per_Procedure,
                       Procedure_Patients)
Procedures = Reduce(function(x, y) merge(x, y, by = c('Year', "Month"), all = TRUE),
                    tables_to_merge)

# Make sure no zeros in any cells
Procedures[, (names(Procedures)) := lapply(.SD, function(x) ifelse(is.na(x), 0, x))]

rm(procedures_table,tables_to_merge,
   Procedures_Num, Procedure_Num_Per_Procedure, Procedure_Patients_Num_Per_Procedure,
   Procedure_Patients)
gc()

###################################################################################################################
############### Labs ###############

Labs = labs_table[,c("LabDate","ProcedureName"
                                 ,"IsAbnormal","PatientID")]
Labs[, Year := year(LabDate)]
Labs[, Month := month(LabDate)]
setorder(Labs,LabDate)
Labs = Labs[,!c("LabDate")]

# Total number of labs per month
Labs_Num = Labs[, .N, by = .(Month, Year)]
setnames(Labs_Num,"N","Total_Labs")

# Total of each lab procedure per month
Lab_Procedures = Labs[, .N, by = .(ProcedureName, Month, Year)]
Lab_Procedures = dcast(Lab_Procedures, Month + Year ~ ProcedureName, value.var = "N", fun.aggregate = sum, fill = 0)
setnames(Lab_Procedures, names(Lab_Procedures)[-c(1,2)], paste0(names(Lab_Procedures)[-c(1,2)],'_LabProcedure'))
setorder(Lab_Procedures,Year,Month)

# Number of patients per lab procedure per months
Lab_Patients_Num_Per_Procedure = Labs[, .(N = uniqueN(PatientID))
                                      , by = .(Year, Month, ProcedureName)]
Lab_Patients_Num_Per_Procedure = dcast(Lab_Patients_Num_Per_Procedure, Month + Year ~ ProcedureName
                                       , value.var = "N", fun.aggregate = sum, fill = 0)
setnames(Lab_Patients_Num_Per_Procedure, names(Lab_Patients_Num_Per_Procedure)[-c(1,2)]
         , paste0(names(Lab_Patients_Num_Per_Procedure)[-c(1,2)],'_Labs_Patients_Num'))
setorder(Lab_Patients_Num_Per_Procedure,Year,Month)

tables_to_merge = list(Lab_Patients_Num_Per_Procedure,
                       # Labs_Num,
                       Lab_Patients)
Lab_Procedures = Reduce(function(x, y) merge(x, y, by = c('Year', "Month"), all = TRUE),
                        tables_to_merge)

rm(Lab_Patients, tables_to_merge,
   Labs_Num, Lab_Patients_Num_Per_Procedure)
gc()

########### Abnormal lab results per month
Labs_Abnormal = Labs[IsAbnormal==1,!c("IsAbnormal")]

# Total number of abnormal results per month
Labs_Abnormal_Num = Labs_Abnormal[, .N, by = .(Month, Year)]
setnames(Labs_Abnormal_Num,"N","Total_Labs_Abnormal")

# Demographics of abnormal result patients
Lab_Abnormal_Patients = Labs_Abnormal[,c("Year","Month","PatientID")]
Lab_Abnormal_Patients = process_patient_data("Lab_Abnormal_Patients")

# Total of each lab procedure per month
Abnormal_Lab_Num_Per_Procedure = Labs_Abnormal[, .N, by = .(ProcedureName, Month, Year)]
Abnormal_Lab_Num_Per_Procedure = dcast(Abnormal_Lab_Num_Per_Procedure, Month + Year ~ ProcedureName
                                , value.var = "N", fun.aggregate = sum, fill = 0)
setnames(Abnormal_Lab_Num_Per_Procedure, names(Abnormal_Lab_Num_Per_Procedure)[-c(1,2)]
         , paste0(names(Abnormal_Lab_Num_Per_Procedure)[-c(1,2)],'_LabProcedure_Abnormal'))
setorder(Abnormal_Lab_Num_Per_Procedure,Year,Month)

# Number of patient per abnormal per months
Abnormal_Lab_Patients_Num_Per_Procedure = Labs_Abnormal[, .(N = uniqueN(PatientID))
                                                        , by = .(Year, Month, ProcedureName)]
Abnormal_Lab_Patients_Num_Per_Procedure = dcast(Abnormal_Lab_Patients_Num_Per_Procedure, Month + Year ~ ProcedureName
                                       , value.var = "N", fun.aggregate = sum, fill = 0)
setnames(Abnormal_Lab_Patients_Num_Per_Procedure, names(Abnormal_Lab_Patients_Num_Per_Procedure)[-c(1,2)]
         , paste0(names(Abnormal_Lab_Patients_Num_Per_Procedure)[-c(1,2)],'_Lab_Abnormal_Patients'))
setorder(Abnormal_Lab_Patients_Num_Per_Procedure,Year,Month)

tables_to_merge = list(Abnormal_Lab_Patients_Num_Per_Procedure,
                       # Abnormal_Lab_Num_Per_Procedure, 
                       # Labs_Abnormal_Num,
                       Lab_Abnormal_Patients)
Lab_Procedures_Abnormal = Reduce(function(x, y) merge(x, y, by = c('Year', "Month"), all = TRUE), 
                                 tables_to_merge)

rm(Lab_Abnormal_Patients,Abnormal_Lab_Patients_Num_Per_Procedure,tables_to_merge)
gc()

Labs = merge(Lab_Procedures
             ,Lab_Procedures_Abnormal
             ,by=c('Year', "Month"))

# Make sure no zeros in any cells
Labs[, (names(Labs)) := lapply(.SD, function(x) ifelse(is.na(x), 0, x))]

rm(labs_table,Lab_Procedures,Lab_Procedures_Abnormal,Labs_Abnormal)
gc()

###################################################################################################################
############### Visits ###############

Visits = visits_table[,c("PatientID","VisitDate","DepartmentID","VisitType")]

Visits[, Year := year(VisitDate)]
Visits[, Month := month(VisitDate)]
setorder(Visits,VisitDate)
Visits = Visits[,!c("VisitDate")]

# Number of patients per visit type per month
Visit_Patients_Num_Per_VisitType = Visits[, .(N = uniqueN(PatientID))
                                      , by = .(Year, Month, VisitType)]
Visit_Patients_Num_Per_VisitType = dcast(Visit_Patients_Num_Per_VisitType, Month + Year ~ VisitType
                                       , value.var = "N", fun.aggregate = sum, fill = 0)
setnames(Visit_Patients_Num_Per_VisitType, names(Visit_Patients_Num_Per_VisitType)[-c(1,2)]
         , paste0(names(Visit_Patients_Num_Per_VisitType)[-c(1,2)],'_VisitType_Patients_Num'))
setorder(Visit_Patients_Num_Per_VisitType,Year,Month)

# Number of patients per visit department per month
Visit_Patients_Num_Per_Department = Visits[, .(N = uniqueN(PatientID))
                                          , by = .(Year, Month, DepartmentID)]
Visit_Patients_Num_Per_Department = dcast(Visit_Patients_Num_Per_Department, Month + Year ~ DepartmentID
                                         , value.var = "N", fun.aggregate = sum, fill = 0)
setnames(Visit_Patients_Num_Per_Department, names(Visit_Patients_Num_Per_Department)[-c(1,2)]
         , paste0(names(Visit_Patients_Num_Per_Department)[-c(1,2)],'_VisitDepartment_Patients_Num'))
setorder(Visit_Patients_Num_Per_Department,Year,Month)

tables_to_merge = list(Visit_Patients_Num_Per_VisitType,
                       Visit_Patients_Num_Per_Department,
                       Visit_Patients)
Visits = Reduce(function(x, y) merge(x, y, by = c('Year', "Month"), all = TRUE), tables_to_merge)
rm(tables_to_merge,Visit_Patients_Num_Per_VisitType,Visit_Patients_Num_Per_Department)
gc()

Visits = merge(Visits
               ,Visit_Patients
               ,by=c("Year","Month"))

# Make sure no zeros in any cells
Visits[, (names(Visits)) := lapply(.SD, function(x) ifelse(is.na(x), 0, x))]

rm(visits_table,Visit_Patients)
gc()

###################################################################################################################
############### Encounters ###############

Encounters = encounters_table[,c("PatientID","EncounterDate","EncounterType"
                              ,"IsHospitalAdmission","IsEmergencyVisit","IsOutpatientVisit")]

Encounters[, Year := year(EncounterDate)]
Encounters[, Month := month(EncounterDate)]
Encounters = Encounters[,!c("EncounterDate")]

# Summarize the encounter data
encounter_summary = Encounters %>%
  group_by(Year, Month, EncounterType) %>%
  summarise(
    HospitalAdmissions = sum(IsHospitalAdmission == 1, na.rm = TRUE),
    EdVisits = sum(IsEmergencyVisit == 1, na.rm = TRUE),
    OutpatientVisits = sum(IsOutpatientVisit == 1, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  ungroup()

# Now, we will create separate columns for each EncounterType and each admission type
encounter_wide = encounter_summary %>%
  pivot_wider(
    names_from = EncounterType,
    values_from = c(HospitalAdmissions, EdVisits, OutpatientVisits),
    names_sep = "_"
  )

# Add the total EncounterType counts per unique combination of Year and Month
encounter_type_counts = Encounters %>%
  group_by(Year, Month, EncounterType) %>%
  summarise(EncounterTypeCount = n(), .groups = 'drop') %>%
  pivot_wider(
    names_from = EncounterType,
    values_from = EncounterTypeCount,
    names_prefix = "Total_",
    values_fill = list(EncounterTypeCount = 0)
  )

Encounters = left_join(encounter_wide, encounter_type_counts, by = c("Year", "Month"))
Encounters = setDT(lapply(Encounters, function(x) replace(x, is.na(x), 0)))
rm(encounters_table,encounter_summary,encounter_wide,encounter_type_counts)
gc()

tables_to_merge = list(Encounters,
                       Encounter_Patients)
Encounters = Reduce(function(x, y) merge(x, y, by = c('Year', "Month"), all = TRUE), tables_to_merge)

# Make sure no zeros in any cells
Encounters[, (names(Encounters)) := lapply(.SD, function(x) ifelse(is.na(x), 0, x))]

rm(tables_to_merge,Encounter_Patients)
gc()

###################################################################################################################
############### medication_events_table ###############
MedEvent = medication_events_table[,c("PatientID","MedicationEventDate","MedicationID")]
MedEvent[, Year := year(MedicationEventDate)]
MedEvent[, Month := month(MedicationEventDate)]
setorder(MedEvent,MedicationEventDate)
MedEvent[, MedicationEventDate := NULL]

MedEvent_Patients_Num_Per_MedKey = MedEvent[, .(N = uniqueN(PatientID))
                                           , by = .(Year, Month, MedicationID)]
MedEvent_Patients_Num_Per_MedKey = dcast(MedEvent_Patients_Num_Per_MedKey, Month + Year ~ MedicationID
                                          , value.var = "N", fun.aggregate = sum, fill = 0)
setnames(MedEvent_Patients_Num_Per_MedKey, names(MedEvent_Patients_Num_Per_MedKey)[-c(1,2)]
         , paste0(names(MedEvent_Patients_Num_Per_MedKey)[-c(1,2)],'_MedEvent_MedKey_Patients_Num'))
setorder(MedEvent_Patients_Num_Per_MedKey,Year,Month)

tables_to_merge = list(MedEvent_Patients_Num_Per_MedKey,
                       MedEvent_Patients)
MedEvent = Reduce(function(x, y) merge(x, y, by = c('Year', "Month"), all = TRUE), tables_to_merge)

# Make sure no zeros in any cells
MedEvent[, (names(MedEvent)) := lapply(.SD, function(x) ifelse(is.na(x), 0, x))]

rm(medication_events_table,MedEvent_Patients_Num_Per_MedKey,MedEvent_Patients)
gc()

###################################################################################################################
############### administrations_table ###############

MedAdmin = administrations_table[,c("AdministrationDate","PatientID"
                                           ,"Component1ID","Component2ID"
                                           ,"Component3ID","Component4ID"
                                           ,"Component5ID")]
MedAdmin[, Year := year(AdministrationDate)]
MedAdmin[, Month := month(AdministrationDate)]
MedAdmin[, AdministrationDate := NULL]

MedAdmin_PrimaryComponent = MedAdmin[Component1ID>0,c("Year","Month","Component1ID","PatientID")]
MedAdmin_SecondComponent = MedAdmin[Component2ID>0,c("Year","Month","Component2ID","PatientID")]
MedAdmin_ThirdComponent = MedAdmin[Component3ID>0,c("Year","Month","Component3ID","PatientID")]
MedAdmin_FourthComponent = MedAdmin[Component4ID>0,c("Year","Month","Component4ID","PatientID")]
MedAdmin_FifthComponent = MedAdmin[Component5ID>0,c("Year","Month","Component5ID","PatientID")]

MedAdmin_PrimaryComponent = unique(MedAdmin_PrimaryComponent)
MedAdmin_SecondComponent = unique(MedAdmin_SecondComponent)
MedAdmin_ThirdComponent = unique(MedAdmin_ThirdComponent)
MedAdmin_FourthComponent = unique(MedAdmin_FourthComponent)
MedAdmin_FifthComponent = unique(MedAdmin_FifthComponent)

setnames(MedAdmin_PrimaryComponent,c("Component1ID"),c("MedicationID"))
setnames(MedAdmin_SecondComponent,c("Component2ID"),c("MedicationID"))
setnames(MedAdmin_ThirdComponent,c("Component3ID"),c("MedicationID"))
setnames(MedAdmin_FourthComponent,c("Component4ID"),c("MedicationID"))
setnames(MedAdmin_FifthComponent,c("Component5ID"),c("MedicationID"))

MedAdmin = rbind(MedAdmin_PrimaryComponent,MedAdmin_SecondComponent,MedAdmin_ThirdComponent
                 ,MedAdmin_FourthComponent,MedAdmin_FifthComponent)
rm(MedAdmin_PrimaryComponent,MedAdmin_SecondComponent,MedAdmin_ThirdComponent,MedAdmin_FourthComponent,MedAdmin_FifthComponent)

MedAdmin_Patient_Nums_Per_MedKey = MedAdmin[, .(N = uniqueN(PatientID)), by = .(Year, Month, MedicationID)]
MedAdmin_Patient_Nums_Per_MedKey = dcast(MedAdmin_Patient_Nums_Per_MedKey, Month + Year ~ MedicationID
                                         , value.var = "N", fun.aggregate = sum, fill = 0)
setnames(MedAdmin_Patient_Nums_Per_MedKey
         , names(MedAdmin_Patient_Nums_Per_MedKey)[-c(1,2)]
         , paste0(names(MedAdmin_Patient_Nums_Per_MedKey)[-c(1,2)],'_MedAdmin_Patients_Num'))
setorder(MedAdmin_Patient_Nums_Per_MedKey,Year,Month)
setDT(MedAdmin_Patient_Nums_Per_MedKey)

tables_to_merge = list(MedAdmin_Patient_Nums_Per_MedKey,
                       MedAdmin_Patients)
MedAdmin = Reduce(function(x, y) merge(x, y, by = c('Year', "Month"), all = TRUE), tables_to_merge)

# Make sure no zeros in any cells
MedAdmin[, (names(MedAdmin)) := lapply(.SD, function(x) ifelse(is.na(x), 0, x))]

rm(administrations_table,MedAdmin_Patient_Nums_Per_MedKey,MedAdmin_Patients)
gc()

###################################################################################################################
############### ICU ###############

ICU = icu_stays_table[,c("PatientID","IcuDate","AdmissionDiagnosisName")]
ICU[, Year := year(IcuDate)]
ICU[, Month := month(IcuDate)]
setorder(ICU,IcuDate)
ICU[, IcuDate := NULL]
gc()

ICU_Patient_Nums_Per_Diagnosis = ICU[, .(N = uniqueN(PatientID)), 
                                     by = .(Year, Month, AdmissionDiagnosisName)]
ICU_Patient_Nums_Per_Diagnosis = dcast(ICU_Patient_Nums_Per_Diagnosis, 
                                       Month + Year ~ AdmissionDiagnosisName, 
                                       value.var = "N", fun.aggregate = sum, fill = 0)
setnames(ICU_Patient_Nums_Per_Diagnosis
         , names(ICU_Patient_Nums_Per_Diagnosis)[-c(1,2)]
         , paste0(names(ICU_Patient_Nums_Per_Diagnosis)[-c(1,2)],'_ICU_Diag_Patients_Num'))
setorder(ICU_Patient_Nums_Per_Diagnosis,Year,Month)
setDT(ICU_Patient_Nums_Per_Diagnosis)

tables_to_merge = list(ICU_Patient_Nums_Per_Diagnosis,
                       Icu_Patients)
ICU = Reduce(function(x, y) merge(x, y, by = c('Year', "Month"), all = TRUE), tables_to_merge)

# Make sure no zeros in any cells
ICU[, (names(ICU)) := lapply(.SD, function(x) ifelse(is.na(x), 0, x))]

rm(icu_stays_table,ICU_Patient_Nums_Per_Diagnosis,Icu_Patients)
gc()

###################################################################################################################
############### Referral ###############

Referral = referrals_table[,c("PatientID","ReferralDate","ReferralDiagnosisName")]
Referral[, Year := year(ReferralDate)]
Referral[, Month := month(ReferralDate)]
setorder(Referral,ReferralDate)
Referral[, ReferralDate := NULL]
gc()

Referral_Patient_Nums_Per_Diagnosis = Referral[, .(N = uniqueN(PatientID)), 
                                     by = .(Year, Month, ReferralDiagnosisName)]
Referral_Patient_Nums_Per_Diagnosis = dcast(Referral_Patient_Nums_Per_Diagnosis, 
                                       Month + Year ~ ReferralDiagnosisName, 
                                       value.var = "N", fun.aggregate = sum, fill = 0)
setnames(Referral_Patient_Nums_Per_Diagnosis
         , names(Referral_Patient_Nums_Per_Diagnosis)[-c(1,2)]
         , paste0(names(Referral_Patient_Nums_Per_Diagnosis)[-c(1,2)],'_Referral_Diag_Patients_Num'))
setorder(Referral_Patient_Nums_Per_Diagnosis,Year,Month)
setDT(Referral_Patient_Nums_Per_Diagnosis)

tables_to_merge = list(Referral_Patient_Nums_Per_Diagnosis,
                       Referral_Patients)
Referral = Reduce(function(x, y) merge(x, y, by = c('Year', "Month"), all = TRUE), tables_to_merge)

# Make sure no zeros in any cells
Referral[, (names(Referral)) := lapply(.SD, function(x) ifelse(is.na(x), 0, x))]

rm(referrals_table,Referral_Patient_Nums_Per_Diagnosis,Referral_Patients)
gc()

#############################################################################

Features = Reduce(function(x, y) merge(x, y, by = c('Year', "Month"), all = TRUE)
                  , list(All_Patients,Diagnosis,Encounters,Labs,Order,Procedures,Visits,Dispense
                         ,MedEvent,MedAdmin,ICU,Referral))

# Remove columns that have only one unique value in them
ncol(Features)
cols_to_remove <- sapply(Features, function(x) length(unique(x)) == 1)
Features <- Features[, !cols_to_remove, with = FALSE]
ncol(Features)

############# SHIFT OUTCOME ##############

FH = 3
Outcome_Dispense_cumulative[,Shifted_Total_mg_Dispense := shift(Total_mg_Dispense,-FH)]
Outcome_Orders_cumulative[,Shifted_Total_mg_Order := shift(Total_mg_Order,-FH)]

Outcome_Dispense_cumulative[,Total_mg_Dispense := NULL]
Outcome_Orders_cumulative[,Total_mg_Order := NULL]

Outcome_Dispense_cumulative = Outcome_Dispense_cumulative[!is.na(Shifted_Total_mg_Dispense)]
Outcome_Orders_cumulative = Outcome_Orders_cumulative[!is.na(Shifted_Total_mg_Order)]

#########################################

Dispense_Features = Reduce(function(x, y) merge(x, y, by = c('Year', "Month"), all = TRUE)
                   , list(Features,Outcome_Dispense_cumulative))

# Fill empty cells with zeros
sum(is.na(Dispense_Features))
Dispense_Features[, (names(Dispense_Features)) := lapply(.SD, function(x) ifelse(is.na(x), 0, x))]
sum(is.na(Dispense_Features))

write_parquet(Dispense_Features,"Full_Dispense_Per_MedKey_NonScaled.parquet")

Dispense_Features[, Num_Patients_Dispense_Patients := Num_Patients_Dispense_Patients/Num_Patients_All_Patients]
Dispense_Features[, Num_Patients_Diagnosis_Patients := Num_Patients_Diagnosis_Patients/Num_Patients_All_Patients]
Dispense_Features[, Num_Patients_Order_T_Patients := Num_Patients_Order_T_Patients/Num_Patients_All_Patients]
Dispense_Features[, Num_Patients_Visit_Patients := Num_Patients_Visit_Patients/Num_Patients_All_Patients]
Dispense_Features[, Num_Patients_Encounter_Patients := Num_Patients_Encounter_Patients/Num_Patients_All_Patients]
Dispense_Features[, Num_Patients_MedOrder_Patients := Num_Patients_MedOrder_Patients/Num_Patients_All_Patients]
Dispense_Features[, Num_Patients_Procedure_Patients := Num_Patients_Procedure_Patients/Num_Patients_All_Patients]
Dispense_Features[, Num_Patients_Lab_Abnormal_Patients := Num_Patients_Lab_Abnormal_Patients/Num_Patients_All_Patients]
Dispense_Features[, Num_Patients_MedEvent_Patients := Num_Patients_MedEvent_Patients/Num_Patients_All_Patients]
Dispense_Features[, Num_Patients_MedAdmin_Patients := Num_Patients_MedAdmin_Patients/Num_Patients_All_Patients]
Dispense_Features[, Num_Patients_Icu_Patients := Num_Patients_Icu_Patients/Num_Patients_All_Patients]
Dispense_Features[, Num_Patients_Referral_Patients := Num_Patients_Referral_Patients/Num_Patients_All_Patients]

write_parquet(Dispense_Features,"Full_Dispense_Per_MedKey_Scaled.parquet")
gc()

temp = copy(Dispense_Features)
names(temp) <- gsub(" ", "_", names(temp))
temp[, Time_idx := .I]
temp[, Time_idx2 := Time_idx*Time_idx]
temp[, Time_idx3 := Time_idx*Time_idx*Time_idx]
names(temp) <- gsub("\\*", "", names(temp))

p_keep = 0.05
no_cores <- max(1, parallel::detectCores() - 1)
registerDoParallel(cores=no_cores)
system.time({
  results <- foreach(column = names(temp[,!c("Year","Month","Num_Patients_All_Patients","Shifted_Total_mg_Dispense","Time_idx","Time_idx2","Time_idx3")]), .combine = cbind) %dopar% {
    tryCatch({
      selected_columns = c("Year","Month","Num_Patients_All_Patients","Shifted_Total_mg_Dispense","Time_idx","Time_idx2","Time_idx3",column)
      sub_data = subset(temp,select=selected_columns)
      formula_str <- paste0("Shifted_Total_mg_Dispense ~ 1 + Num_Patients_All_Patients +", column, "+ Time_idx + Time_idx2 + Time_idx3")
      model_formula <- as.formula(formula_str)
      model <- lm(model_formula, data = sub_data)
      if (summary(model)$coefficients[column, "Pr(>|t|)"]<=p_keep){
        return(cbind(subset(temp,select=column)))
      } else {
        return(NA)
      }
    }, error = function(e) {
      return(column)  # Return NA or some indicator of error
    })
  }
})
stopImplicitCluster()
setDT(results)
df <- results %>% select(where(~ !anyNA(.)))
cols_to_keep <- sapply(df, function(x) length(unique(x)) > 1)
df <- df[, ..cols_to_keep]
df = cbind(temp[,c("Year","Month","Num_Patients_All_Patients","Shifted_Total_mg_Dispense","Time_idx","Time_idx2","Time_idx3")],df)
write_parquet(df,paste0("Dispense_Per_MedKey_Scaled_",p_keep,".parquet"))
write_csv(df,paste0("Dispense_Per_MedKey_Scaled_",p_keep,".csv"))
