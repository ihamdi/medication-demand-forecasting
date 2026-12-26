# Medication demand forecasting from electronic health records

Forecasts how much tacrolimus, a transplant immunosuppressant, a hospital will dispense three months ahead, using monthly features built from its health records. This was my Master's thesis work at MBZUAI, with Cleveland Clinic Abu Dhabi.

**The data is not included.** It belongs to the hospital. The code shows the method; it will not run without your own tables.

## Files

1. `01_build_features.R` turns hospital record tables into one row per month: patient counts, demographics, orders, dispenses, diagnoses, procedures, labs, visits, encounters, ICU stays and referrals. It then keeps the features that pass a p-value test (0.05), one linear regression per feature.
2. `02_compare_models.ipynb` compares PyCaret time-series models on that table, with 5-fold time-series cross-validation and a 3-month horizon.

## Input tables

Parquet files in `data/`, saved from R as `data.table`, with date columns already stored as dates. Table and column names are generic, so rename yours to match.

| Table | One row per | Used for |
|---|---|---|
| `patients_table` | patient | birth year, sex, country, smoking status, cancer flag |
| `medications_table` | medication | name, generic name, form, strength |
| `orders_table` | medication order | patient, medication, date, quantity |
| `dispenses_table` | medication dispense | patient, date, up to five components with quantities; the forecast target comes from here |
| `administrations_table` | dose given to a patient | patient, date, up to five components |
| `medication_events_table` | other medication event | patient, medication, date |
| `diagnoses_table` | diagnosis | patient, diagnosis name, date |
| `procedures_table` | procedure | patient, procedure code, date |
| `labs_table` | lab result | patient, lab procedure, abnormal flag, date |
| `visits_table` | appointment | patient, department, visit type, date |
| `encounters_table` | encounter | patient, type, date, flags for admission, emergency and outpatient |
| `icu_stays_table` | ICU stay | patient, admission diagnosis, date |
| `referrals_table` | referral | patient, referral diagnosis, date |

## Known bugs

- **Feature selection order (found recently).** The selection step runs once, before the train/test split. It should run inside each training fold. The measured errors may be too optimistic because of it.
- **Some features are dropped silently.** Column names that start with a digit or contain symbols break the regression formula, and the error handler skips them. No per-medication or per-department feature reached the models.
- **Visit demographics are merged twice,** which leaves duplicate columns.

These are left as they were, so the code matches the original work.

## Changed for this public copy

Hospital table and column names were replaced with descriptive ones. File paths, dates, saved outputs and unused code were removed. Two stray commas that stopped the R script were fixed. Hundreds of repeated notebook cells became two loops. An experiment that added recent usage as extra columns is not included. The public copy has not been run from start to finish.
