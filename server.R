library(shiny)
library(leaflet)
library(sf)
library(dplyr)
library(rnaturalearth)
library(readr)
library(janitor)
library(readxl)
library(rsconnect)
library(tidyr)
library(stringr)
library(tibble)
library(ggplot2)


article_data <- read_excel("~/Desktop/EDS Capstone/shiny app/sesoelworking/640Project-example/data/scoping_review_master_data.xlsx") %>%
  mutate(across(
    c(race_ethnicity, language_background, language_domain),
    str_to_lower))

## CITATIONS
citation_data <- article_data %>%
  select(article_id, year, authors, citation)

## NUMBER DATA
number_data <- article_data %>%
  select(article_id, year, authors, ses_indicator, sample_size, age_range) %>%
  mutate(
    ses_indicator = str_squish(ses_indicator),
    age_range     = str_squish(age_range)
  ) %>%
  separate_rows(ses_indicator, sep = "\\s*;\\s*") %>%
  separate_rows(age_range,     sep = "\\s*;\\s*") %>%
  mutate(
    ses_indicator = str_extract(ses_indicator, "\\d+"),  
    age_range     = str_trim(age_range)
  )

  
ses_wide <- number_data %>%
  transmute(article_id, year, authors, sample_size, ses_indicator, flag = 1) %>%
  pivot_wider(
    id_cols = c(article_id, year, authors, sample_size),
    names_from = ses_indicator,
    values_from = flag,
    names_prefix = "ses_",
    values_fill = 0,
    values_fn = max
  )

age_wide <- number_data %>%
  transmute(article_id, year, authors, sample_size, age_range, flag = 1) %>%
  pivot_wider(
    id_cols = c(article_id, year, authors, sample_size),
    names_from = age_range,
    values_from = flag,
    names_prefix = "age_range_",
    values_fill = 0,
    values_fn = max
  )


number_data_wide <- left_join(ses_wide, age_wide, by = c("article_id", "year", "authors", "sample_size"))


##CHOICE DATA
choice_data <- article_data %>%
  select(article_id, authors, race_ethnicity, language_background, language_domain, year) %>%
  separate_rows(race_ethnicity, sep = ";") %>%
  separate_rows(language_background, sep = ";") %>%
  separate_rows(language_domain, sep = ";") %>%
  mutate(across(
    c(race_ethnicity, language_background, language_domain),
    str_trim
  ))  

race_wide <- choice_data %>%
  transmute(article_id, authors, race_ethnicity, flag = 1) %>%
  pivot_wider(
    id_cols = c(article_id, authors),
    names_from = race_ethnicity,
    values_from = flag,
    names_prefix = "race_",
    values_fill = 0,
    values_fn = max
  )

langback_wide <- choice_data %>%
  transmute(article_id, authors, language_background, flag = 1) %>%
  pivot_wider(
    id_cols = c(article_id, authors),
    names_from = language_background,
    values_from = flag,
    names_prefix = "langback_",
    values_fill = 0,
    values_fn = max
  )

langdom_wide <- choice_data %>%
  transmute(article_id, authors, language_domain, flag = 1) %>%
  pivot_wider(
    id_cols = c(article_id, authors),
    names_from = language_domain,
    values_from = flag,
    names_prefix = "langdomain_",
    values_fill = 0,
    values_fn = max
  )

choice_data_wide <- race_wide %>%
  left_join(langback_wide, by = c("article_id", "authors")) %>%
  left_join(langdom_wide,  by = c("article_id", "authors"))


final_wide1 <- choice_data_wide %>%
  left_join(number_data_wide, by = c("article_id", "authors")) 

final_wide <- choice_data_wide %>%
  left_join(select(number_data_wide, -year), by = c("article_id", "authors")) %>%
  left_join(citation_data, by = c("article_id", "authors"))


## Codebooks

race_codebook <- tribble(
  ~code,            ~label,
  "race_black",     "Black",
  "race_white",     "White",
  "race_latine",    "Hispanic/Latine",
  "race_asian",     "Asian",
  "race_other",     "Other",
  "race_nhpi",      "Native Hawaiian/Pacific Islander",
  "race_native",    "Indigenous American",
  "race_nr",        "Not Reported"
)

langback_codebook <- tribble(
  ~code,                 ~label,
  "langback_english",    "English",
  "langback_spanish",    "Spanish",
  "langback_mandarin",   "Mandarin",
  "langback_cantonese",  "Cantonese",
  "langback_chinese",    "Chinese (unspecified)",
  "langback_french",     "French",
  "langback_aae",        "African-American English",
  "langback_other",      "Other",
  "langback_nr",         "Not Reported"
)


langdomain_codebook <- tribble(
  ~code,                      ~label,
  "langdomain_ss_semantics",  "Semantics (Standard Score)",
  "langdomain_sem",           "Semantics",
  "langdomain_morph",         "Morphology",
  "langdomain_syn",           "Syntax",
  "langdomain_prag",          "Pragmatics",
  "langdomain_phono",         "Phonology",
  "langdomain_cs",            "Composite Score",
  "langdomain_ar",            "Academic Readiness",
  "langdomain_unclear",       "Unclear"
)

ses_codebook <- tribble(
  ~code, ~label,
  "ses_1",  "Family Income",
  "ses_2",  "Parental Education",
  "ses_3",  "Parental Occupation",
  "ses_4",  "Medicaid Eligibility or Enrollment",
  "ses_5",  "Head Start Eligibility",
  "ses_6",  "Free/Reduced Price Lunch Eligibility",
  "ses_7",  "Neighborhood Characteristics",
  "ses_8",  "Census Classification",
  "ses_9",  "WIC/SNAP Eligibility",
  "ses_10", "Social Security Benefits",
  "ses_11", "Subsidized Housing",
  "ses_12", "Housing tenure (rent/own)",
  "ses_13", "SES Index",
  "ses_14", "Other",
  "ses_15", "Unclear"
)

age_range_codebook <- tribble(
  ~code,            ~label,
  "age_range_1",    "Birth to 2;11",
  "age_range_2",    "3;0 to 4;11",
  "age_range_3",    "5+ years",
  "age_range_4",    "Not Reported"
)

make_choices_from_codebook <- function(data, codebook) {
  codes <- codebook$code
  codes <- codes[codes %in% names(data)]           
  stats::setNames(codes, codebook$label[match(codes, codebook$code)])
}

function(input, output, session) {

##Choices

# Year slider
yr_min <- min(final_wide$year, na.rm = TRUE)
yr_max <- max(final_wide$year, na.rm = TRUE)

updateSliderInput(
  session,
  inputId = "year_range",
  min = yr_min,
  max = yr_max,
  value = c(yr_min, yr_max),
  step = 1
)

# Checkboxes 
updateCheckboxGroupInput(
  session, "ses",
  choices = make_choices_from_codebook(final_wide, ses_codebook)
)

updateCheckboxGroupInput(
  session, "race",
  choices = make_choices_from_codebook(final_wide, race_codebook)
)

updateCheckboxGroupInput(
  session, "langback",
  choices = make_choices_from_codebook(final_wide, langback_codebook)
)

updateCheckboxGroupInput(
  session, "langdomain",
  choices = make_choices_from_codebook(final_wide, langdomain_codebook)
)
updateCheckboxGroupInput(
  session, "race_donut_select",
  choices = make_choices_from_codebook(final_wide, race_codebook),
  selected = c("race_black", "race_white")
)

updateCheckboxGroupInput(
  session, "langdomain_donut_select",
  choices  = make_choices_from_codebook(final_wide, langdomain_codebook),
  selected = c("langdomain_sem", "langdomain_phono")  # change defaults if you want
)
# ---------- 7) Filter logic ----------
filtered_data <- reactive({
  dat <- final_wide
  
  # Year filter
  if (!is.null(input$year_range) && length(input$year_range) == 2) {
    dat <- dat %>%
      filter(year >= input$year_range[1],
             year <= input$year_range[2])
  }
  
  # SES 
  if (!is.null(input$ses) && length(input$ses) > 0) {
    dat <- dat %>% filter(if_any(all_of(input$ses), ~ .x == 1))
  }
  
  # Race 
  if (!is.null(input$race) && length(input$race) > 0) {
    dat <- dat %>% filter(if_any(all_of(input$race), ~ .x == 1))
  }
  
  # Language background 
  if (!is.null(input$langback) && length(input$langback) > 0) {
    dat <- dat %>% filter(if_any(all_of(input$langback), ~ .x == 1))
  }
  
  # Language domain (OR within group)
  if (!is.null(input$langdomain) && length(input$langdomain) > 0) {
    dat <- dat %>% filter(if_any(all_of(input$langdomain), ~ .x == 1))
  }
  
  dat
})

# ---------- 8) Outputs ----------
output$n_results <- renderText({
  paste0("Matching articles: ", nrow(filtered_data()))
})

output$results <- renderTable({
  filtered_data() %>%
    select(citation)
})

## 4) Outputs: donut (race labels from codebook)
## -----------------------------
output$race_donut <- renderPlot({
  
  req(input$race_donut_select)
  
  total_n <- nrow(final_wide)
  
  # % of articles that include ANY selected demographics (OR)
  selected_flag <- final_wide %>%
    transmute(selected_any = if_any(all_of(input$race_donut_select), ~ .x == 1)) %>%
    pull(selected_any)
  
  prop_selected <- mean(selected_flag, na.rm = TRUE)
  prop_other <- 1 - prop_selected
  
  # Build 2-slice donut data
  donut_df <- tibble::tibble(
    slice = c("Selected demographics (any)", "All other articles"),
    value = c(prop_selected, prop_other)
  )
  
  # A readable label listing selected groups (using codebook)
  selected_labels <- race_codebook %>%
    filter(code %in% input$race_donut_select) %>%
    pull(label)
  
  subtitle_text <- paste0(
    "Selected = articles including at least one chosen group. Denominator = ", total_n, " articles.\n",
    "Selected groups: ", paste(selected_labels, collapse = ", ")
  )
  
  ggplot(donut_df, aes(x = 2, y = value, fill = slice)) +
    geom_col(color = "white", width = 1) +
    coord_polar(theta = "y") +
    xlim(0.5, 2.5) +
    geom_text(
      aes(label = scales::percent(value)),
      position = position_stack(vjust = 0.5),
      size = 5
    ) +
    labs(
      title = "Coverage of Selected Demographics in the Evidence Base",
      subtitle = subtitle_text,
      fill = ""
    ) +
    theme_void() +
    theme(
      plot.title = element_text(size = 16, face = "bold"),
      plot.subtitle = element_text(size = 10),
      legend.position = "bottom"
    )
  
})
##Line Graph
output$pubs_over_time <- renderPlot({
  
  pubs_by_year <- final_wide %>%
    filter(!is.na(year)) %>%
    count(year) %>%
    arrange(year)
  
  ggplot(pubs_by_year, aes(x = year, y = n)) +
    geom_line(size = 1.2) +
    geom_point(size = 2) +
    scale_x_continuous(breaks = scales::pretty_breaks()) +
    labs(
      title = "Publications Over Time",
      x = "Publication Year",
      y = "Number of Articles"
    ) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(face = "bold", size = 16)
    )
  
})

##Lang Domain
output$langdom_donut <- renderPlot({
  
  req(input$langdom_donut_select)
  
  total_n <- nrow(final_wide)
  
  # % of articles that include ANY selected demographics (OR)
  selected_flag <- final_wide %>%
    transmute(selected_any = if_any(all_of(input$langdom_donut_select), ~ .x == 1)) %>%
    pull(selected_any)
  
  prop_selected <- mean(selected_flag, na.rm = TRUE)
  prop_other <- 1 - prop_selected
  
  # Build 2-slice donut data
  donut_df2 <- tibble::tibble(
    slice = c("Selected domains of language (any)", "All other articles"),
    value = c(prop_selected, prop_other)
  )
  
  # A readable label listing selected groups (using codebook)
  selected_labels <- langdom_codebook %>%
    filter(code %in% input$langdom_donut_select) %>%
    pull(label)
  
  subtitle_text <- paste0(
    "Selected = articles including at least one chosen group. Denominator = ", total_n, " articles.\n",
    "Selected groups: ", paste(selected_labels, collapse = ", ")
  )
  
  ggplot(donut_df2, aes(x = 2, y = value, fill = slice)) +
    geom_col(color = "white", width = 1) +
    coord_polar(theta = "y") +
    xlim(0.5, 2.5) +
    geom_text(
      aes(label = scales::percent(value)),
      position = position_stack(vjust = 0.5),
      size = 5
    ) +
    labs(
      title = "Coverage of Selected Language Domain in the Evidence Base",
      subtitle = subtitle_text,
      fill = ""
    ) +
    theme_void() +
    theme(
      plot.title = element_text(size = 16, face = "bold"),
      plot.subtitle = element_text(size = 10),
      legend.position = "bottom"
    )
  
})
}
