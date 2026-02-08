
#Question 1: SDTM DS Domain Creation using {sdtm.oak} 

install.packages("random.cdisc.data")
install.packages("rtables")      # only if not yet installed
install.packages("magrittr")     # for %>%
install.packages("sdtm.oak")

install.packages("pharmaverseraw")

install.packages("remotes")

library(rtables)
library(tibble)
library(dplyr)
library(magrittr)   # simplest for the pipe
library(sdtm.oak)
dm <- pharmaversesdtm::dm

raw_ds <- pharmaverseraw::ds_raw

study_ct <-  
  data.frame( 
    stringsAsFactors = FALSE,
    codelist_code = c("C66727","C66727", 
                      "C66727","C66727","C66727","C66727","C66727","C66727", 
                      "C66727","C66727"), 
    term_code = c("C41331","C25250", 
                  "C28554","C48226","C48227","C48250","C142185","C49628", 
                  "C49632","C49634"), 
    term_value = c("ADVERSE EVENT", 
                   "COMPLETED","DEATH","LACK OF EFFICACY","LOST TO FOLLOW-UP", 
                   "PHYSICIAN DECISION","PROTOCOL VIOLATION", 
                   "SCREEN FAILURE","STUDY TERMINATED BY SPONSOR", 
                   "WITHDRAWAL BY SUBJECT"), 
    collected_value = c("Adverse Event", 
                        "Complete","Dead","Lack of Efficacy","Lost To Follow-Up", 
                        "Physician Decision","Protocol Violation", 
                        "Trial Screen Failure","Study Terminated By Sponsor", 
                        "Withdrawal by Subject"), 
    term_preferred_term = c("AE","Completed","Died", 
                            NA,NA,NA,"Violation", 
                            "Failure to Meet Inclusion/Exclusion Criteria",NA,"Dropout"), 
    term_synonyms = c("ADVERSE EVENT", 
                      "COMPLETE","Death",NA,NA,NA,NA,NA,NA, 
                      "Discontinued Participation") 
  ) 

# Create oak_id_vars
ds_data <- raw_ds %>%
  generate_oak_id_vars(
    pat_var = "PATNUM",
    raw_src = "raw_ds"
  )

ds <-
  # Map topic variable
  assign_no_ct(
    raw_dat = ds_data,
    raw_var = "IT.DSTERM",
    tgt_var = "DSTERM"
  )

# Map rest of variables 
ds <- ds %>%
  # Map DSDECOD
  assign_no_ct(
    raw_dat = ds_data,
    raw_var = "IT.DSDECOD",
    tgt_var = "DSDECOD",
    id_vars = oak_id_vars()
  )

ds <- ds %>%
  mutate(
    DSCAT = case_when(
      DSDECOD == "Randomized" ~ "PROTOCOL MILESTONE",  # Map to PROTOCOL MILESTONE
      TRUE ~ "DISPOSITION EVENT"                       # Otherwise map to DISPOSITION EVENT
    )
  )


raw_ds %>%
  count(INSTANCE)


# Map VISIT from INSTANCE using assign_ct
ds <- ds %>%
  # Map VISIT
  assign_no_ct(
    raw_dat = ds_data,
    raw_var = "INSTANCE",
    tgt_var = "VISIT",
    id_vars = oak_id_vars()
  )

library(dplyr)

# Create a mapping data frame
visit_mapping <- data.frame(
  VISIT = c("Baseline", "Screening 1", "Unscheduled 1.1", "Unscheduled 4.1", 
               "Unscheduled 5.1", "Unscheduled 6.1", "Unscheduled 8.2", 
               "Ambul Ecg Removal", "Week 2", "Week 4", "Week 6", 
               "Week 8", "Week 12", "Week 16", "Week 20", "Week 24", 
               "Week 26", "Unscheduled 13.1"),
  VISITNUM = c(1, 2, 8, 5, 6, 7, 9, 0, 3, 4, 10, 
               11, 12, 13, 14, 15, 16, 17)
)

ds <- ds %>%
  left_join(visit_mapping, by = "VISIT")

# View the updated data frame
#print(ds)


#assign datetime
ds <- ds %>%
  # Map DSDTC. This function calls create_iso8601
  assign_datetime(
    raw_dat = ds_data,
    raw_var = c("DSDTCOL", "DSTMCOL"),
    tgt_var = "DSDTC",
    raw_fmt = c(list(c("d-m-y", "dd mmm yyyy")), "H:M"),
    raw_unk = c("UN", "UNK"),
    id_vars = oak_id_vars()
  )

#assign datetime
ds <- ds %>%
  # Map DSDTC. This function calls create_iso8601
  assign_datetime(
    raw_dat = ds_data,
    raw_var = c("IT.DSSTDAT"),
    tgt_var = "DSSTDTC",
    raw_fmt = c(list(c("d-m-y", "dd mmm yyyy"))),
    raw_unk = c("UN", "UNK"),
    id_vars = oak_id_vars()
  )


ds <- ds %>%
  dplyr::mutate(
    STUDYID = 'CDISCPILOT01',
    DOMAIN = "DS",
    USUBJID = paste0('CDISCPILOT01', "-", .data$patient_number)
  
) %>%
  derive_seq(
    tgt_var = "DSSEQ",
    rec_vars = c("USUBJID", "DSTERM")

  ) %>%
  derive_study_day(
    sdtm_in = .,
    dm_domain = dm,
    tgdt = "DSSTDTC",
    refdt = "RFXSTDTC",
    study_day_var = "DSSTDY"
  ) %>%

select(
  "STUDYID", "DOMAIN", "USUBJID", "DSSEQ", "DSTERM", "DSDECOD", "DSCAT", "VISITNUM", "VISIT", "DSDTC", 
  "DSSTDTC", "DSSTDY"
)

save(ds, file = "C:\\Users\\ja-mo\\OneDrive\\Desktop\\R programming\\Data\\sdtm_ds.RData")

install.packages("writexl") 

# Load the package
library(writexl)

# Save as Excel
write_xlsx(ds, path = "C:\\Users\\ja-mo\\OneDrive\\Desktop\\R programming\\Data\\sdtm.ds.xlsx")

# Set path for the log file
log_file <- "C:\\Users\\ja-mo\\OneDrive\\Desktop\\R programming\\Data\\sdtm.ds.xlsx" 

# Start capturing console output
sink(log_file, split = TRUE)   # split=TRUE also keeps showing in console

## Run the commands you want logged
summary(mtcars)
sessionInfo()

# Stop capturing
sink()

