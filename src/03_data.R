

# get data dictionary
project_bundle <- exportBundle(
  Connect,
  date = TRUE,
  label = TRUE,
  meta_data = TRUE,
  users = F,
  instruments = TRUE,
  events = TRUE,
  arms = TRUE,
  mappings = TRUE,
  version = TRUE
)

data_dict <- project_bundle[["meta_data"]]
# write_csv(data_dict, file.path(data.dir, "data dictionary.csv"))


# Maia's data loading -----------------------------------------------------

if (read_live) {
  
  atsb_data = redcap_read(
    redcap_uri = Connect$url,
    token = Connect$token,
    # raw_or_label = "label",
    raw_or_label = "raw",
    export_survey_fields = TRUE,
    export_data_access_groups = TRUE,
    export_checkbox_label = TRUE
  )
  # write the temp file out first time
  # write_rds(atsb_data, file.path(data.dir,  "temp_atsb.rds"))
  
} else {
  # For development we use a temp file
  # atsb_data = readRDS(file.path(data.dir,"temp_atsb.rds"))
}
# Maia read data set
atsb <- atsb_data$data
atsb <- atsb |>
  group_by(enrl_pid) |>
  fill(enrl_region) |> ungroup()
atsb <- atsb |>
  group_by(enrl_pid) |> 
  fill(enrl_co_name) |> ungroup()
atsb <- atsb |>
  group_by(enrl_pid) |> 
  fill(enrl_hf_name) |> ungroup()
# label co/facility name
atsb <- label_co_hf(atsb)


# recode temp
# data <- temp_recode(atsb)
data <- atsb |> mutate(
  enrl_otherstudies = ifelse(
    grepl("94", enrl_otherstudies), "Mal-094", enrl_otherstudies
  )
)

# enrollment status
screening = data |>
  filter(redcap_event_name == "enrolment_arm_1", !is.na(enrl_parent_present)) 
not_enrolled <- data |>
  filter(redcap_event_name == "enrolment_arm_1", is.na(enrl_parent_present)) 
# Add the requested ineligible variable as it is calculated in the REDCap database
# This doesn't work yet, there is some problem with NA propogation that I will have to deal with
screening <- screening %>%
  mutate(ineligible = case_when(
    enrl_live6mo == 0 |
      enrl_ctx == 1 |
      enrl_sicklecell == 1 |
      enrl_otherstudy == 1 |
      enrl_pregresult == 1 |
      enrl_pregresult == 3 |
      enrl_allergy_al == 1 |
      enrl_cohort_prior == 1 ~ "ineligible",
    TRUE  ~ "eligible")
  ) 



# Get list of enrolled pids
enrolled = screening |> filter(
  consenting_and_enrollment_complete == 2
  & redcap_event_name == "enrolment_arm_1"
  & enrl_written_consent == 1
  &
    close_closure_reason_2 != 4 &
    close_closure_reason_2 != 5
)
# leave out records where consent is withdrawn
data_to_check <- atsb |>
  filter(close_closure_reason_2 != 3)

dfs <- split(data_to_check, data_to_check$redcap_event_name)
# merge with cols from enrolment
for(i in seq_along(dfs)){
    df <- dfs[[i]]
    cols <- cols_not_in_df(df1 = dfs$enrolment_arm_1, df2 = df)
    df1 <- merge_atsb(df1 = df, df2 = dfs$enrolment_arm_1, cols_to_add = cols)
    dfs[[i]] <- df1

    }


# remove text after second underscore inclusive
names(dfs) <- gsub("(^[^_]*_[^_]*).*", "\\1", names(dfs))

for(i in seq_along(dfs)){
  assign(names(dfs)[[i]], dfs[[i]], envir = .GlobalEnv)
}

enrolment_arm <- enrolment_arm |>
  filter(
    consenting_and_enrollment_complete == 2
    & enrl_written_consent == 1
    &
      close_closure_reason_2 != 4 &
      close_closure_reason_2 != 5
  )




