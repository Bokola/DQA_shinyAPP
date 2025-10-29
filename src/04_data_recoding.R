
# creating validation rules
# meta data
# remove square brackets
data_dict_validate <- data_dict |>
  filter(
    field_name != "enrl_cluster_type_v2"
  )
data_dict_validate <- data_dict_validate |>
  dplyr::mutate(
    branching_logic = gsub("\\[", "\\[ ", branching_logic) 
  ) 
  data_dict_validate <- data_dict_validate |>
    dplyr::mutate(
      branching_logic = gsub("\\]", "\\ ]", branching_logic) 
    ) 
data_dict_validate <- data_dict_validate |>
  dplyr::mutate(
    branching_logic = gsub("\\[|\\]", "", branching_logic) 
  ) |> 
  dplyr::mutate(
    branching_logic = gsub(
      "\\band\\b", "&", branching_logic
    )
  ) |>
  dplyr::mutate(
    branching_logic = gsub(
      "\\bor\\b", "|", branching_logic
    )
  ) |>
  dplyr::mutate(
    branching_logic = gsub(">=", " ge ", branching_logic)
  ) |>
  dplyr::mutate(
    branching_logic = gsub("<=", " le ", branching_logic)
  ) |>
  dplyr::mutate(
    branching_logic = gsub("!=", " neq ", branching_logic)
  ) |>
  dplyr::mutate(
    branching_logic = gsub("=", "==", branching_logic)
  ) |>
  dplyr::mutate(
    branching_logic = gsub("\\bge\\b", ">=", branching_logic)
  ) |>
  
  dplyr::mutate(
    branching_logic = gsub("\\ble\\b", "<=", branching_logic)
  ) |>
  dplyr::mutate(
    branching_logic = gsub("\\bneq\\b", "!=", branching_logic)
  )
data_dict_validate <- data_dict_validate |>
  filter(
    # drop descriptive fields
    !is.na(branching_logic) & 
      # !grepl("^<", field_label) &
      !field_type == "descriptive"
  ) 



# rename check boxes
check_box <- data_dict_validate |>
  filter(
    grepl("\\(\\d+\\)", branching_logic)
  ) |>
  rbind(
    data_dict_validate |>
      dplyr::filter(
        grepl("enrl_tvl_other", field_name)
      )
  )
check_box <- check_box |>
  mutate(branching_logic = gsub("\\(",
                                "___", branching_logic)) |>
  dplyr::mutate(
    branching_logic = gsub("\\)",
                           "", branching_logic)
  )
data_dict_validate <- data_dict_validate |>
  filter(
    !field_name %in% check_box$field_name
  )
data_dict_validate <- data_dict_validate |>
  rbind(check_box) 


# remove enrolment_arm_1
data_dict_validate <- data_dict_validate |>
  dplyr::mutate(
    branching_logic = gsub("enrolment_arm_1", "", branching_logic)
  )
data_dict_validate <- data_dict_validate |>
  mutate(
    branching_logic = gsub("\\'", "", branching_logic)
  )
# remove vars not in data
data_dict_validate <- data_dict_validate |>
  filter(
    !grepl(
      "^enrl_type_wind|enrl_where_to|enrl_sae_cs|
           fup_reason_seek_care_cl_cs|enrl_seek_care_where_cl_cs",
      field_name
    )
  )

data_dict_validate <- data_dict_validate |>
  filter(
    !grepl("fup_reason_seek_care_cl_cs|fup_obtain_med_cl_cs|enrl_medicine_taken_cl_cs", field_name)
  )
data_dict_validate <- data_dict_validate |>
  filter(
    !grepl("enrl_malvax_doses_cl_cs|enrl_rdt_result_cl|enrl_rdt_result2_cl", field_name)
  )
data_dict_validate <- data_dict_validate |>
  filter(
    !grepl("lab_mal_species|enrl_participant_id", field_name)
  )
data_dict_validate <- data_dict_validate |>
  mutate(
    condition = paste0("is.na(", field_name, ")", " & (", branching_logic, ")")
  )

min_max_validate <- data_dict_validate |>
  filter(!is.na(text_validation_min) | !is.na(text_validation_max)) %>%
  dplyr::select(field_name,
                field_label,
                form_name,
                branching_logic,
                text_validation_min,
                text_validation_max,
                condition)
min_max_validate <- min_max_validate |>
  dplyr::mutate(
    condition = paste0("(!is.na(",
      field_name, "))", " & (", field_name, "<", text_validation_min,
      "|", field_name, ">", text_validation_max, ")"
    )
  )



# run
check_completeness <- function(data, meta){
  # save object names to temp reference
  frame <- deparse(substitute(meta))
  event <- deparse(substitute(data))
  out <- data.frame()
  for(i in seq_len(dim(meta)[1])){
    tab <- data |> filter(
      eval(
        parse(
          text = meta[meta$field_name == meta$field_name[i],"condition"]
        )
      )
    )
    if(dim(tab)[1] > 0){
      tab_out <- tab |>
        dplyr::select(
          enrl_pid, enrl_region, enrl_co_name, enrl_hf_name, enrl_visit_date
        )
      tab_out <- tab_out |>
        mutate(variable = meta$field_name[i],
               value = tab |>
                 select(
                   all_of(variable)
                 ) |> pull() |> as.character(),
               label = meta$field_label[i],
               branching_logic = meta$branching_logic[i],
               form = meta$form_name[i],
               message = ifelse(frame == 'data_dict_validate',
                                glue::glue("{variable} variable is missing, please record!"),
                                glue::glue("{variable} out of range!, please verify!")
                                
               )#,
               # event = event   
               
               
        )
      # for(i in seq_along(data)){
      #   events <- names(data)[[i]]
      # }
      # out$event <- events
      out <- rbind(out, tab_out)
      tab_out <- NULL
      # get distinct combination of pid and variable
      out <- out |>
        distinct(enrl_pid, variable, .keep_all = T)
    }
    
  }
  return(out)
}


# Do by redcap events -----------------------------------------------------


# out_1 <- check_completeness(data = enrolled, meta = data_dict_validate)
# out_2 <- check_completeness(data = enrolment_arm, meta = data_dict_validate)
# out_3 <- check_completeness(data = clearance_visit, meta = data_dict_validate)
# out_ranges <- check_completeness(data = enrolled, meta = min_max_validate)

dfs_complete <- lapply(dfs, check_completeness, meta = data_dict_validate)
createEvent <- function(list){
  dfs_events <- list()
  for(i in seq_along(list)){
    dfs1 <- list[[i]]
    if(dim(dfs1)[1] > 0){
      dfs1$event <- names(list)[[i]]
      dfs_events[[i]] <- dfs1
    }
  }
  return(dfs_events)
}

dfs_complete1 <- createEvent(dfs_complete)
dfs_complete <- dfs_complete1
# a <- bind_rows(dfs_complete)

form_list <- list(
  clearance_visit = c(
    "covid19_participant_questionnaire",
    "follow_up",
    "kap_knowledge_attitude_and_practices_atsb_clusters",
    "care_seeking",
    "clinical",
    "visit_closure"
  ),
  enrolment_arm = c(
    "covid19_participant_questionnaire",
    "consenting_and_enrollment",
    "fup_bednet",
    "kap_knowledge_attitude_and_practices_atsb_clusters",
    "care_seeking",
    "clinical",
    "visit_closure"
  ),
  household_visit = c(
    "covid19_participant_questionnaire",
    "follow_up",
    "household_information",
    "bednets",
    "visit_closure"
  ),
  
  laboratory_test = c(
    "lab_requisitionresults_form"
  ),
  relocations_arm = c(
    "covid19_participant_questionnaire",
    "follow_up",
    "household_information",
    "bednets"
  ),
  sick_visit = c(
    "covid19_participant_questionnaire",
    "follow_up",
    "kap_knowledge_attitude_and_practices_atsb_clusters",
    "care_seeking",
    "clinical"
  ),
  visit_1 = c(
    "covid19_participant_questionnaire",
    "follow_up",
    "fup_bednet",
    "travel",
    "kap_knowledge_attitude_and_practices_atsb_clusters",
    "care_seeking",
    "clinical",
    "visit_closure"
  ),
  visit_2 = c(
    "covid19_participant_questionnaire",
    "follow_up",
    "fup_bednet",
    "travel",
    "kap_knowledge_attitude_and_practices_atsb_clusters",
    "care_seeking",
    "clinical",
    "visit_closure"
  ),
  visit_3 = c(
    "covid19_participant_questionnaire",
    "follow_up",
    "fup_bednet",
    "travel",
    "kap_knowledge_attitude_and_practices_atsb_clusters",
    "care_seeking",
    "clinical",
    "visit_closure"
  ),
  visit_4 = c(
    "covid19_participant_questionnaire",
    "follow_up",
    "fup_bednet",
    "travel",
    "kap_knowledge_attitude_and_practices_atsb_clusters",
    "care_seeking",
    "clinical",
    "visit_closure"
  )
  
)


# dfs_complete_subset <- list()
# for (i in seq_along(dfs_complete)) {
#   event <- names(form_list)[[i]]
#   forms <- names(dfs_complete)[[i]]
#   df <- dfs_complete[[i]]
#   if(dim(df)[1] > 0){
#     if(forms == event){
#       df1 <- df |>
#         filter(form %in% form_list[[i]])
#       df1$event = event
#       
#     }
#     dfs_complete_subset[[i]] <- df1
# 
#   }
# 
# }

# not running -------------------------------------------------------------



dfs_complete_r <- bind_rows(dfs_complete)
dfs_complete <- split(dfs_complete_r, dfs_complete_r$event)
names(dfs_complete)
invalidRecords <- function(df_list, forms_list){
  dfs_complete_subset <- list()
  for (i in seq_along(df_list)) {
    event <- names(forms_list)[[i]]
    forms <- names(df_list)[[i]]
    df <- df_list[[i]]
    if(dim(df)[1] > 0){
      if(isTRUE(!is.null(forms)  & forms == event)){
        df1 <- df |>
          filter(form %in% forms_list[[i]])
        # df1$event = event
        
      }
      dfs_complete_subset[[i]] <- df1
    }
    
  }
  return(dfs_complete_subset)
}
# incomplete entries
dt <- invalidRecords(df_list = dfs_complete, forms_list = form_list)
data_check_out <- bind_rows(dt)
# out of range values
df_ranged <- lapply(dfs, check_completeness, meta = min_max_validate)
df_ranged1 <- createEvent(df_ranged)
df_ranged <- bind_rows(df_ranged1)

# get locked records
locked_records <- data_check_out |>
  filter(
    variable == "kap_is_atsb_hang" & !is.na(enrl_co_name)
  )
check_out <- data_check_out |>
  filter(
    !enrl_pid %in% locked_records$enrl_pid
  )
household_visit_out <- check_out |>
  filter(
    grepl("household", event)
  )
check_out <- bind_rows(check_out, df_ranged)
