# set key requirements

options(java.parameters = "-Xmx4g")
`%nin%` = Negate(`%in%`)

read_live <- TRUE
# packages
ipk <- function(pkg) {
  new.pkg <- list.pkg[!(list.pkg %in% .packages(all.available = T))]
  if (length(new.pkg))
    install.packages(new.pkg,
                     dependencies = T,
                     repos = "https://cran.us.r-project.org",
                     lib = .libPaths()[[1]]
                     )
  sapply(pkg, require, character.only = T)
  
}
list.pkg <-
  c('usethis',
    "janitor",
    "tidyverse",
    "magrittr",
    "REDCapR",
    "readxl",
    "xlsx",
    "devtools",
    "RCurl",
    "redcapAPI",
    "flextable",
    "officer",
    "taskscheduleR",
    "miniUI",
    "shiny",
    "here",
    # "gtsummary",
    "kableExtra")
ipk(list.pkg)
# flextable defaults
set_flextable_defaults(
  font.family = "Cambria",
  hansi.family = "Cambria",
  eastasia.family = "Cambria",
  cs.family = "Cambria",
  font.size = 11,
  font.color = "black",
  border.color = "black",
  theme_fun = "theme_booktabs")

forms <- c(
  "covid19_participant_questionnaire",
  "follow_up","consenting_and_enrollment",
  "household_information",
  "bednets",
  "fup_bednet",
  "travel",
  "kap_knowledge_attitude_and_practices_atsb_clusters",
  "care_seeking",
  "clinical",
  "lab_requisitionresults_form",
  "visit_closure",
  "safety_monitoring"
)

Connect <- redcapConnection(
  url = Sys.getenv('url'),
  token = Sys.getenv('token'),
  
)
# delete columns missing all entries
remove_nas <- function(x){
  x[,!colSums(is.na(x)) >=nrow(x)]
}

# get columns in enrolment not in visit 
cols_not_in_df <- function(df1=enrolment, df2){
  cols_not_in_df <-df1[, !names(df1) %in% names(df2)] %>%
    names()
    cols_not_in_df <- c("enrl_pid", cols_not_in_df)
  return(cols_not_in_df)
}
# merge all cols not in events
merge_atsb <- function(df1, df2 = enrolment_arm_1, cols_to_add){
  df1 <- df1 %>% left_join(
    select(df2, all_of(cols_to_add)), by = 'enrl_pid'
  )
  return(df1)
}
# recode temperature
temp_recode <- function(x){
  x <- x %>%
    mutate(
      across(grep("temperature", names(x)), ~ifelse(
        .x >= 37.5, "T >= 35.5C", "T < 37.5C"
      ))
    )
  return(x)
}

# insert TOC header at bookmark location
body_par_at_bkm <- function(x, bookmark, value, style){
  x <- cursor_bookmark(x, bookmark)
  x <- body_add_par(x = x, value = value, pos = "on", style = style)
  x
}

# insert TOC at bookmark location
body_toc_at_bkm <- function(x, bookmark){
  x <- cursor_bookmark(x, bookmark)
  x <- body_add_toc(x = x, level = 3, pos = "on")
  x
}
label_co_hf <- function(df){
  df <- df |> mutate(
    enrl_co_name = case_when(
      enrl_co_name == 1 ~ "Alfred Omondi Malit",
      enrl_co_name == 2 ~ "Chrispine Odiwuor Oloo",
      enrl_co_name == 3 ~ "Erick Mang'ong'o Achesa",
      enrl_co_name == 4 ~ "Barnabas Odhiambo Ogere",
      enrl_co_name == 5 ~ "Robinson Mukabwa Malenya",
      enrl_co_name == 6 ~ "Collins Onyango Alum",
      enrl_co_name == 7 ~ "Meresa Anyango Oyier",
      enrl_co_name == 8 ~ "Lauryn Ogere Owanga",
      enrl_co_name == 9 ~ "Solomon Otieno Ali",
      enrl_co_name == 10 ~ "Danstan Kenneth Ochieng'",
      enrl_co_name == 11 ~ "Wyclife Nicholus Okumu",
      enrl_co_name == 12 ~ "kizito Omondi Obiet",
      enrl_co_name == 13 ~ "Peter Odhiambo Maroche",
      enrl_co_name == 14 ~ "James Otieno Onyango",
      enrl_co_name == 15 ~ "Fredrick Otieno Adhola",
      enrl_co_name == 16 ~ "Fredrick Otieno",
      enrl_co_name == 17 ~ "Marceline Ajwala",
      enrl_co_name == 18 ~ "Job Odhiambo Orwa",
      enrl_co_name == 19 ~ "Victor Omondi Otieno",
      enrl_co_name == 20 ~ "Lawrence Omollo Opondo",
      enrl_co_name == 21 ~ "Victor Onyango Ouma",
      enrl_co_name == 22 ~ "Stephen Ochieng Juma ",
      enrl_co_name == 23 ~ "Martin Ochieng Ochieng",
      enrl_co_name == 24 ~ "Calvin Ouko Oliech",
      enrl_co_name == 25 ~ "Brian Owino Ogallo",
      enrl_co_name == 26 ~ "Jemma Achieng Okumbe",
      enrl_co_name == 27 ~ "Martin Okello Apunda",
      enrl_co_name == 28 ~ "Philister Atieno Odawa",
      enrl_co_name == 29 ~ "Victor Opiyo Nyothach",
      enrl_co_name == 30 ~ "Fredrick Omondi Ongwen",
      enrl_co_name == 31 ~ "Robert Ouko Moth",
      enrl_co_name == 32 ~ "Risper Atieno Achieng",
      enrl_co_name == 33 ~ "Lilian Achieng Ssewe",
      enrl_co_name == 34 ~ "James Odhiambo Ochieng",
      enrl_co_name == 35 ~ "Christine Awino Wendo",
      enrl_co_name == 36 ~ "Stephen Okoth Achola",
      enrl_co_name == 37 ~ "George Otieno Yala",
      enrl_co_name == 38 ~ "Fredrick Omondi Omondi",
      enrl_co_name == 39 ~ "James Ouma Okeyo",
      enrl_co_name == 40 ~ "Stephen Onyango Awuor",
      enrl_co_name == 41 ~ "Arnold Jack Okoth",
      enrl_co_name == 42 ~ "Vincent Odhiambo Onoka",
      enrl_co_name == 43 ~ "Millicent Auma Ojuka",
      enrl_co_name == 44 ~ "Judith Akinyi Oduol",
      enrl_co_name == 45 ~ "Evans Ochieng Okoth",
      enrl_co_name == 46 ~ "Agnes Nyanjage",
      enrl_co_name == 47 ~ "Janet Achieng Waringa",
      enrl_co_name == 48 ~ "Pauline Achieng Juma",
      enrl_co_name == 49 ~ "Moses Onyango Ogilo",
      enrl_co_name == 50 ~ "Willis Babu Owino",
      enrl_co_name == 51 ~ "Edith Achieng Otieno",
      enrl_co_name == 52 ~ "Brian Seda",
      enrl_co_name == 53 ~ "Stephen Owino Okello",
      TRUE ~ "NA"
      
    ),
    enrl_hf_name = case_when(
      enrl_hf_name == 1 ~ "Naya Health Centre",
      enrl_hf_name == 2 ~ "Rambugu Dispensary (Rarieda)",
      enrl_hf_name == 3 ~ "Rageng'ni Dispensary",
      enrl_hf_name == 4 ~ "Manyuanda Health Centre (Rarieda)",
      enrl_hf_name == 5 ~ "Ong'ielo Model Health Centre",
      enrl_hf_name == 6 ~ "Boro Dispensary",
      enrl_hf_name == 7 ~ "Nyadhi Dispensary",
      enrl_hf_name == 8 ~ "Benga Dispensary",
      enrl_hf_name == 9 ~ "Rabar Dispensary",
      TRUE ~ "NA"
    )
  )
  return(df)
}

locked_pids <- c(
  "1143-0176-A-06",
  "0003-0171-1-12",
  "0003-0299-1-07",
  "0003-0429-1-16",
  "0004-0255-3-04",
  "0004-0625-K-08",
  "0008-0313-1-01",
  "0008-0842-1-16",
  "0009-0198-1-04",
  "0012-0063-15-02",
  "0012-0327-6-04",
  "0017-0039-7-02",
  "0017-0043-1-27",
  "0017-0169-1-24",
  "0017-0217-1-23",
  "0017-0247-1-16",
  "0021-0066-2-08",
  "0033-0049-15-06",
  "0038-0068-3-06",
  "0038-0284-1-09",
  "0041-0089-7-16",
  "0041-0159-1-02",
  "0044-0121-6-12",
  "0044-0207-1-35",
  "0044-0310-2-01",
  "0049-0156-1-03",
  "0049-0191-2-21",
  "0049-0398-1-27",
  "0052-0348-1-13",
  "0053-0038-8-10",
  "0055-0337-3-07",
  "0055-0337-3-21",
  "0056-0177-1-14",
  "0056-0186-1-02",
  "0061-0290-1-23",
  "0061-0290-1-24",
  "0066-0262-1-21",
  "0066-0361-1-25",
  "0069-0017-1-24",
  "0069-0227-1-10",
  "0069-0227-1-23",
  "0076-0144-2-24",
  "0076-0165-2-07",
  "0076-0181-1-28",
  "0076-0181-1-29",
  "0076-0191-1-26",
  "0076-0198-3-25",
  "0076-0225-1-27",
  "0076-0232-2-22",
  "0876-0028-A-16",
  "0885-0102-A-37",
  "0885-0105-A-21",
  "0885-0124-A-30",
  "0887-0013-A-15",
  "0887-0025-A-29",
  "0892-0022-A-10",
  "0894-0014-A-06",
  "0909-0034-C-34",
  "0910-0060-A-24",
  "0919-0030-C-01",
  "0919-0038-A-23",
  "0922-0005-A-26",
  "0922-0022-D-22",
  "0926-0014-A-29",
  "0932-0024-D-08",
  "0932-0064-A-26",
  "0933-0046-A-15",
  "0938-0086-A-07",
  "0939-0032-A-22",
  "0939-0034-K-12",
  "0939-0035-K-02",
  "0939-0056-K-16",
  "0939-0058-A-36",
  "1082-0060-A-02",
  "1143-0176-A-06",
  "1143-0176-A-06"
  
) |> as.data.frame() |>
  `colnames<-`("pid")
