#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    http://shiny.rstudio.com/
#
library(shiny)
library(shinyjs)
library(reactlog)
library(here)
library(tidyverse)
library(magrittr)
library(gt)
library(cowplot)
library(sysfonts)
library(janitor)
library(bslib)
library(flextable)

# draw reative graph
reactlog::reactlog_enable()
# apply themes to rendered plots
thematic::thematic_shiny()
# temp location for data - used in report.Rmd
# tempdata <- file.path(tempdir(), "checked.csv")
# file.copy("checked.csv", tempdata, overwrite = T)
# source(file.path(here(),"src",  "00_main.R"))
temps <- list.files(file.path(here(), "output"), pattern = "*.csv$")
list2env(lapply(setNames(
  file.path(here(), "output", temps), make.names(gsub("*.csv", "", temps))
),
readr::read_csv), .GlobalEnv)
check_out_1 <- checked
check_out_1 <- check_out_1 |>
  mutate(event = gsub("_", " ", event)) |>
  mutate(enrl_region = ifelse(enrl_region == "RARIEDA", "A", "B")) |>
  select(-c(enrl_co_name, enrl_hf_name,enrl_visit_date))
  # select(-c(enrl_region, enrl_co_name, enrl_hf_name, enrl_visit_date))
# readr::write_csv(check_out_1, file.path(here(), "output", "checked.csv"))
# get event and set names
events <- unique(check_out_1$event)
name_events <- gsub("_", " ", events)
events_coded <- setNames(events, name_events) 
events_coded <- c(events_coded, setNames("Total", "Total"))
# data access groups
dags <- c("Total", unique(progress$data_access_group))

enrolled_n <- enrolled |> group_by(redcap_data_access_group) |>
  summarize(n = n()) |>
  adorn_totals()


# plotting function
ggbar <- function(df){
  ggplot(df, aes(x = visit, y = n/tot())) +
    geom_bar(stat = "identity", fill = "steelblue") +
    geom_text(aes(label = paste0(round(n/tot * 100, 1), "%")), vjust = -0.5) +
    scale_y_continuous(
      limits = c(0, 1),
      labels = function(x) paste0(x*100, "%")
    ) +
    ylab("% incomplete") + xlab("event") +
    ggtitle(paste0(events_all[[i]])) +
    # coord_flip() +
    theme_minimal() +
    theme(
      axis.text = element_text(size = 12),
      axis.title = element_text(size = 14)
    )
}

# theme with {bslib}  -----------------------------------------------------

theme <- bslib::bs_theme(
  bg = "#0b3d91",
  fg = "white",
  base_font = "Source Sans Pro"
)
theme_1 <- bs_theme(
  # bg = "#0b3d91", fg = "white", primary = "#FCC780",
  bg = "#9B89B3", fg = "#FEF6FF", primary = "#362B48",
  base_font = font_google("Space Mono"),
  code_font = font_google("Space Mono")
)

light <- bs_theme(version = 5)
dark <- bs_theme(
  bg = "black", fg = "white", primary = "purple"
)

# Define UI for application that draws a histogram
# ui <- fluidPage(
# 
#     # Application title
#     titlePanel("Cohort Data Quality Checks"),
#     fluidRow(
#       column(
#         6,
#         selectInput("event", "Choose event", choices = events_coded)
#       )
#     ),
#     fluidRow(
#       # a summary narration action tub
#       column(2, actionButton("narrate", "Summary of output")),
#       column(10, textOutput("summ"))
#     ),
#     
#     fluidRow(
#       column(6, plotOutput("bar"))
#     ),
#     fluidRow(
#       column(9, tableOutput("table"))
#     )
# 
# )
ui <- fluidPage(
  
  # Application title
  titlePanel("Cohort Data Quality Checks"),
  sidebarLayout(
    sidebarPanel(
      selectInput("app",
                  "indicator to report",
                  choices = c("completeness", "study progress")),
      selectInput("event", "Choose event", choices = events_coded,
                  selected = "all"),
      actionButton("narrate", "Summary of output"),
      textOutput("summ")
    ),
    mainPanel(
      
      plotOutput("bar"),
      tableOutput("table")
    )
  )
  
)
# tabs with tabsetpanel ---------------------------------------------------
ui_tabs <- fluidPage(
  tabsetPanel(
    tabPanel("set parameters",
             selectInput("event", "Choose event", choices = events_coded,
                         selected = "all"),
             actionButton("narrate", "summary"),
             textOutput("summ")
    ),
    tabPanel("view plot",
             plotOutput("bar")
    ),
    tabPanel("view table",
             tableOutput("table")
    )
  )
)

# tabs with navlistPanel() ------------------------------------------------
# enable bookmarking with defining ui as a function
ui_nv <- function(request) {
  fluidPage(
    # allow dynamic showing/hiding panels
    useShinyjs(),
  # theme = theme,
  # theme = bslib::bs_theme(bootswatch = "darkly"),
  theme = bs_theme(version = 5
    # bg = "#0b3d91", fg = "white", primary = "#FCC780",
    # bg = "#9B89B3", fg = "#FEF6FF", primary = "#362B48",
    # base_font = font_google("Space Mono"),
    # code_font = font_google("Space Mono")
  ),
  navlistPanel(
    id = "tabset",
    "set parameters",
    tabPanel("parameters",
             selectInput("app",
                         "indicator to report",
                         choices = c("completeness", "study progress")),
             selectInput(
               "dag", "data access group", choices = dags, selected = "Total"
             ),
             selectInput("event", "Choose event", choices = events_coded,
                         selected = "Total"),
             actionButton("narrate", "summary"),
             # textOutput("summ"),
             verbatimTextOutput("summ"),
             # add bookmark buttons for bookmarking - necessary for multiple bookmarks
             # browseURL("https://shiny.rstudio.com/articles/bookmarking-state.html")
             bookmarkButton(id = "bookmark1", label = "bookmark")
    ),
    "Results",
    tabPanel("plots",
             # enable click capabilities
             plotOutput("bar", click = "plot_click"),
             # displays y value when a bar is clicked
             verbatimTextOutput("info"),
             # table for nearPoints()
             tableOutput("data")
    ),
    tabPanel("tables",
             tableOutput("table")
    ),
    "Downloads",
    tabPanel("graphics",
             # download buttons for downloading files
             downloadButton("download_plot", "Download plot")
    ),
    tabPanel("data",
             downloadButton("download_summ", "Download data")
      
    ),
    tabPanel("report",
      downloadButton("report", "Generate report")
    ),
    # "Theme",
    # br(),
    # br(),
    checkboxInput("dark_mode", "Dark mode", value = FALSE)
  )
)}
# Define server logic required to draw a histogram
server <- function(input, output, session) {
  # match theme for plots with thematic_shiny()
  thematic::thematic_shiny()
  
  observe({
    session$setCurrentTheme(
      if (input$dark_mode){
        dark
      }else{
        light
      }
    )
  })

# check this shinyjs block ------------------------------------------------
# it dynamically show or hide a selectInput()
# it works
  # dynamically show/hide selectInput tabs
  
  # used as indicator() to return logical value
  indicator <- reactive(
    input$app == "completeness"
  )
  observe({
    shinyjs::hide("dag")
    shinyjs::hide("event")
    shinyjs::hide("summ")
    shinyjs::hide("narrate")
    shinyjs::hide("info")
    if(indicator()){
      shinyjs::show("event")
      shinyjs::show("summ")
      shinyjs::show("narrate")
      shinyjs::show("info")
    } else{
      shinyjs::show("dag")
    }
      
  })
  # notifications with showNotification()
  notify <- function(msg, id = NULL){
    showNotification(msg, id = id, duration = NULL, closeButton = FALSE)
  }
  # two reactives for the 2 data sets
  selected <- reactive(
    if(indicator()){
      if(input$event == "Total"){
        check_out_1
      }
      else{
        check_out_1 |> filter(event == input$event)
      }
      # check_out_1 |> filter(event == input$event)
    }

  )

  progress_reactive <- reactive(
    if(!indicator()) {
      if(input$dag == "Total"){
        progress
      }else{
        progress |> filter(data_access_group == input$dag)
      }
    }

  )
  
  tot <- reactive(
    if(!indicator()){
      enrolled_n |> filter(redcap_data_access_group == input$dag) |> pull(n)
    }
  )
  # dynamic UI - update actionButton labels
  observeEvent(input$event, {
    label <- paste0("Summary for ",
                    gsub("_", " ", input$event))
    updateActionButton(inputId = "narrate", label = label)
  })
  observeEvent(input$dag, {
    label <- paste0("Summary for ",
                    gsub("_", " ", input$dag))
    updateActionButton(inputId = "narrate", label = label)
  })
  # exclude the buttons from themselves being bookmarked
  setBookmarkExclude(c(paste0("bookmark", 1)))
  # trigger bookmarking with either button
  observeEvent(input$bookmark1, {
    session$doBookmark()
  })
  observeEvent(input$bookmark2, {
    session$doBookmark()
  })
output$table <- render_gt(
  # fore tables to take the maximum width
  if(indicator()) {
    selected() |> arrange(id)
  } else{
    progress_reactive() |> group_by(visit) |>
      summarize(n = n()) |>
      mutate(percent = paste0(round(n / tot() * 100, 1), "%"))
  } , width = "100%"
)
summarized <- reactive(
  selected() |> group_by(variable) |>
    summarize(n = n()) |>
    arrange(desc(n)) |>
    slice(1:10)

 )

p <-  reactive(summarized() |>
                 ggplot(aes(x = reorder(variable, -n), y = n)) +
                 geom_bar(stat = "identity", fill = "steelblue") +
                 xlab("variable") + ylab("count of NAs/out of range") + 
                 ggtitle("Top 10 variables") +
                 # theme(plot.title = element_text(hjust = 0.5)) + # center title
                 coord_flip() +
                 # theme_minimal_hgrid(rel_small = 1)
                 theme_minimal() + 
                 theme(
                   axis.text = element_text(size = 12),
                   axis.title = element_text(size = 14)
                 )
               
               )
# browser()
p1 <- reactive(
  progress_reactive() |> group_by(visit) |>
    summarize(n = n()) |>
    ggplot(aes(x = visit, y = n/tot())) +
    geom_bar(
      stat = "identity"
      # , fill = "steelblue"
    ) +
    geom_text(aes(label = paste0(round(n/tot() * 100, 1), "%")), vjust = -0.5) +
    scale_y_continuous(
      limits = c(0, 1),
      labels = function(x) paste0(x*100, "%")
    ) +
    ylab("% incomplete") + xlab("event") +
    ggtitle(paste0(input$dag)) +
    # coord_flip() +
    theme_minimal() +
    theme(
      axis.text = element_text(size = 12),
      axis.title = element_text(size = 14)
    )
)
output$bar <- renderPlot({
  if(indicator()){
    p()
  }else{
    p1()
  }

})
# we display mouse click value
output$info <- renderPrint({
  # req ensures that nothing happens befor first click
  req(input$plot_click)
  x <- round(input$plot_click$x)
  # x coz coordinates are flipped
  cat(paste(x, "observation(s)"))
})

summary_note <- eventReactive(
  list(input$narrate, selected()),
  paste0(
  nrow(selected()), " observation(s) with missing(out of range) entries\n at ",
  gsub("_", " ", input$event), " event(s)"
))
output$summ <- renderText(summary_note())
# nearPoints() in action
# output$data <- renderTable({
#   req(input$plot_click)
#   nearPoints(summarized(), input$plot_click, allRows = T)
# })


# add download capabilities -----------------------------------------------

output$download_plot <- downloadHandler(
  filename = function(){
    if(indicator()){
      paste0(input$event, ".png")
    }else{
      paste0(input$dag, ".png")
    }
  },
  content = function(file){
    png(file)
    if(indicator()) {
      print(p())
    } else{
      print(p1())
    }
    dev.off()
  }
)
output$download_summ <- downloadHandler(
  filename = function(){
    if(indicator()){
      paste0(input$event, ".csv")
    }else{
      paste0(input$dag, ".csv")
    }
  },
  content = function(file){
    if(indicator()){
      readr::write_csv(selected(), file)
    }else{
      readr::write_csv(progress_reactive(), file)
    }
  }
)
# create notifications as a reactive
messages <- reactive({
  # id <- notify("Reading data...")
  # on.exit(removeNotification(id), add = TRUE)
  # Sys.sleep(1)
  texts <- function(msgs){
    id <- notify(msg = msgs)
    on.exit(removeNotification(id), add = TRUE)
    Sys.sleep(2)
  }
  
  msg_v <- c(
    "Reading data...",
    "Calculating summaries...",
    "Genarating plots...",
    "Done!"
  )
  for(i in seq_along(msg_v)){
    texts(msg_v[[i]])
  }
 
})
output$report <- downloadHandler(
  # change to match your report format
  # browser(),

  filename = "report.doc",
  content = function(file){
    # copy the report to a temporary directory before processing it, in
    # case we don't have writr permissions to the current working dir 
    # (which can happen when deployed)
    tempReport <- file.path(tempdir(), "report.Rmd")
    file.copy("report.Rmd", tempReport, overwrite = TRUE)
    # tempdata <- file.path(tempdir(), "checked.csv")
    # file.copy("checked.csv", tempdata, overwrite = T)
    
    
    # set up parameters to pass to Rmd document
    if(indicator()){
      params <- list(event = input$event)
    }else{
      params <- list(dag = input$dag)
    }
    # Knit the document, passing in the `params` list, and eval it in a
    # child of the global environment (this isolates the code in the document
    # from the code in this app).
    
    
    # it is possible for the Rmd document to directly access variables that are
    # available to the Shiny app, including input values like input$slider.
    # This can be done by using the default value for envir
    # (instead of passing in a new environment). However, we recommend passing in
    # params and using a new envir, because it provides better code isolation
    # and makes things easier to debug.
    rmarkdown::render(tempReport,
                      output_file = file,
                      # output_file = input$event,
                      params = params,
                      envir = parent.frame())
    # print notifications
    messages()
    }
  )

}

# Run the application 
# shiny snippets
# browseURL("https://github.com/ThinkR-open/shinysnippets")
# running shiny on the background
# browseURL("https://github.com/sol-eng/background-jobs/tree/main/shiny-job")
# shiny UI guide
# browseURL("https://shiny.rstudio.com/articles/layout-guide.html")
# generating downloadable reports
# browseURL("https://shiny.rstudio.com/articles/generating-reports.html")
# using ggplot2 in packages
# browseURL("https://ggplot2.tidyverse.org/dev/articles/ggplot2-in-packages.html")
# programming with dplyr
# browseURL("https://dplyr.tidyverse.org/articles/programming.html")

# run application ---------------------------------------------------------


# shinyApp(ui = ui, server = server)
# shinyApp(ui = ui_tabs, server = server)
# shinyApp(ui = ui_nv, server = server)

# call shinyapp with enable bookmarking option
thematic::thematic_shiny()

shinyApp(ui = ui_nv, server = server, enableBookmarking = "url")
# shinyApp(ui = ui_nv, server = server, enableBookmarking = "server")
