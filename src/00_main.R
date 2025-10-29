

# Clear memory

rm(list = ls(all = T))
library(magrittr)

# Display message:

# cat("----------------------------------------\n\n")
# cat("Welcome ", Sys.getenv("USERNAME"), "!\n\n", sep = "")
# cat("The date today is", format(Sys.Date(), "%d %B %Y."), "\n")-
#   cat("Reporting session started at ", format(Sys.time(), "%I:%M %p"), "\n\n", sep = "")

# Set project path

home <- ifelse(Sys.info()["sysname"] == "Windows", Sys.getenv("USERPROFILE"), Sys.getenv("HOME"))
home <- gsub("\\\\","/",home)
project.path <- path.expand(file.path(home
                                        ,"ATSB DM"
                                        ,"shinyApp-data-quality"
                                        ))


if(!file.exists(project.path)) {
  if(dir.create(project.path, recursive = TRUE))
    stop("The project directory \""
         ,project.path
         ,"\"  has been created!\nPlease fill it with the relevant files and folders!")
  else
    stop("The project directory \""
         ,project.path
         ,"\"  could not be created!")
}
data.dir <- file.path(project.path, "data")
# sampling lists in 2 folders
sample.dir <- file.path(home, "Dropbox", "ATSB Cohort 1 Main Trial", "Sampling List")
sample.dir2 <- file.path(sample.dir, "pids_round1_second_Sample_list_2022-04-05")

# Set relevant Directories

# Reporting directory 
report.location = file.path(project.path, "output")
if(!dir.exists(report.location))dir.create(report.location, recursive = T)

# Run scripts

run.app <- function(files) {
  run.app.internal <- function(file) {
    if(!file.exists(file)) {
      stop("The file \"", file, "\" does not exist!\n")
    }
    source(file, max.deparse.length =Inf, echo=FALSE)
  }
  invisible(sapply(files, run.app.internal))
}
allfiles <- sort(list.files(file.path(project.path, "src"), pattern = "*.R") %>%
                   subset(!grepl("06|sche",.)))
files <- allfiles[!allfiles %in% c("00_main.R","04_data_recoding.R", "05_reports.R")]
files <- files[order(files)]
files <- file.path(project.path, "src", files)
invisible(run.app(files))

files <- allfiles[allfiles %in% c("04_data_recoding.R", "05_reports.R")] %>%
  sort() %>%
  file.path(project.path, "src", .)

invisible(run.app(files))



# Clean up

#rm(files)
#rm(run.app)

# Display message

# cat("\n\n", "Report generation ended at ", format(Sys.time(), "%I:%M %p"), sep = "")
# cat("\n\nGoodbye ", Sys.getenv("USERNAME"), "!\n\n", sep = "")
# cat("----------------------------------------\n\n")
Sys.sleep(5)
