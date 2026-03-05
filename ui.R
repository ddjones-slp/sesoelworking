
library(shiny)
library(leaflet)
library(sf)
library(dplyr)
library(rnaturalearth)
library(readr)
library(janitor)
library(readxl)
library(here)
library(tibble)
library(bslib)


page_navbar(
  title = "SES and Early Childhood Language Scoping Review",
  id = "tabs",
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    base_font = font_google("Inter"),
    heading_font = font_google("Poppins")
  ),
  
  # --------------------
  # Welcome
  # --------------------
  nav_panel(
    "Welcome",
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Welcome"),
        card_body(
          h2("Explore the evidence base"),
          p("Filter scoping review articles by SES indicators and different participant and study characteristics"),
          p("Use the Article Search tab to begin."),
          tags$hr(),
          h4("What this tool is for"),
          tags$ul(
            tags$li("Quickly locate studies with specific populations or measures"),
            tags$li("Support teaching, supervision, and research translation"),
            tags$li("Make patterns in the literature easy to see")
          )
          # Optional: actionButton("go_explore", "Start exploring")
        )
      ),
      card(
        card_header("About the Author"),
        card_body(
          p("Danielle Jones, MS, CCC-SLP is a pediatric speech-language pathologist and 
            doctoral student at the University of Oregon.")
        )
      )
    )
  ),
  
  # --------------------
  # Article Search
  # --------------------
  nav_panel(
    "Article Search",
    layout_sidebar(
      sidebar = sidebar(
        sliderInput(
          "year_range",
          "Publication Year",
          min = min(final_wide$year, na.rm = TRUE),
          max = max(final_wide$year, na.rm = TRUE),
          value = c(min(final_wide$year, na.rm = TRUE),
                    max(final_wide$year, na.rm = TRUE)),
          step = 1,
          sep = ""   
        ),
        accordion(
          accordion_panel("SES indicators", checkboxGroupInput("ses", NULL, choices = NULL)),
          accordion_panel("Race/Ethnicity", checkboxGroupInput("race", NULL, choices = NULL)),
          accordion_panel("Language background", checkboxGroupInput("langback", NULL, choices = NULL)),
          accordion_panel("Language domain", checkboxGroupInput("langdomain", NULL, choices = NULL)),
          open = TRUE
        )
      ),
      card(
        card_header(textOutput("n_results")),
        card_body(
          tableOutput("results")
        )
      )
    )
  ),
  
  # --------------------
  # Visualizations
  # --------------------
  tabPanel(
    "Visualizations",
    tags$div(
      style = "margin-top: 10px;",
      h4("Race/Ethnicity (Donut)"),
      tags$p("This chart shows relative proportions among the selected studies only."),
      
      checkboxGroupInput(
        "race_donut_select",
        "Groups to display in the donut",
        choices = NULL
      ),
      
      plotOutput("race_donut", height = "450px"),
      tags$hr(),
      
      h4("Publications Over Time"),
      plotOutput("pubs_over_time", height = "400px")
    )
  ),
  h4("Language Domain Coverage (Donut)"),
  tags$p("Selected = articles that include at least one selected language domain."),
  checkboxGroupInput(
    "langdomain_donut_select",
    "Domains to include",
    choices = NULL
  ),
  plotOutput("langdomain_donut", height = "450px")
  
    )