library(shiny)
library(tidyverse)
library(scales)
library(janitor)
library(forcats)
library(tigris)
library(sf)

options(tigris_use_cache = TRUE)

# -----------------------------------------------------
# LOAD DATA
# -----------------------------------------------------

econ <- read_csv("nantucket_econ_2014_2023.csv") |> clean_names()
age_long <- read_csv("nantucket_age_2014_2023.csv") |> clean_names()
race_long <- read_csv("nantucket_race_2014_2023.csv") |> clean_names()
housing <- read_csv("nantucket_housing_2014_2023.csv") |> clean_names()
education <- read_csv("nantucket_education_2014_2023.csv") |> clean_names()
health <- read_csv("nantucket_health_2014_2023.csv") |> clean_names()

econ <- econ |>
  mutate(
    affordability_ratio = home_value / income,
    rent_burden = (rent * 12) / income
  )

housing <- housing |>
  mutate(
    seasonal_ratio = seasonal_units / total_units,
    owner_ratio = owner_units / total_units,
    renter_ratio = renter_units / total_units
  )

eh <- education |> full_join(health, by = "year")

# -----------------------------------------------------
# UI
# -----------------------------------------------------

ui <- fluidPage(
  
  titlePanel("Nantucket County Dashboard (2014–2023)"),
  
  tabsetPanel(
    
    # ======================= ECONOMY =======================
    tabPanel("Economy",
             
             sidebarLayout(
               sidebarPanel(
                 checkboxGroupInput(
                   "econ_vars",
                   "Select Economic Indicators:",
                   choices = c(
                     "Population" = "population",
                     "Median Income" = "income",
                     "Median Home Value" = "home_value",
                     "Median Rent" = "rent",
                     "Affordability Ratio" = "affordability_ratio",
                     "Rent Burden" = "rent_burden"
                   ),
                   selected = c("income", "home_value")
                 )
               ),
               
               mainPanel(
                 plotOutput("econ_plot", height = "450px"),
                 tableOutput("econ_table")
               )
             )
    ),
    
    # ======================= DEMOGRAPHICS =======================
    tabPanel("Demographics",
             
             tabsetPanel(
               
               # ------- AGE -------
               tabPanel("Age",
                        
                        sidebarLayout(
                          sidebarPanel(
                            checkboxGroupInput(
                              "age_vars",
                              "Select Age Groups:",
                              choices = unique(age_long$age_group),
                              selected = unique(age_long$age_group)[1:5]
                            )
                          ),
                          mainPanel(
                            plotOutput("age_plot", height = "450px")
                          )
                        )
               ),
               
               # ------- RACE -------
               tabPanel("Race",
                        
                        sidebarLayout(
                          sidebarPanel(
                            checkboxGroupInput(
                              "race_vars",
                              "Select Race Categories:",
                              choices = unique(race_long$race_group),
                              selected = unique(race_long$race_group)
                            )
                          ),
                          mainPanel(
                            plotOutput("race_plot", height = "450px")
                          )
                        )
               )
             )
    ),
    
    # ======================= HOUSING =======================
    tabPanel("Housing",
             
             sidebarLayout(
               sidebarPanel(
                 checkboxGroupInput(
                   "housing_vars",
                   "Select Housing Metrics:",
                   choices = c(
                     "Total Units" = "total_units",
                     "Vacant Units" = "vacant_units",
                     "Seasonal Units" = "seasonal_units",
                     "Seasonal Share (%)" = "seasonal_ratio",
                     "Owner Units" = "owner_units",
                     "Renter Units" = "renter_units",
                     "Owner Share (%)" = "owner_ratio",
                     "Renter Share (%)" = "renter_ratio"
                   ),
                   selected = c("seasonal_ratio", "owner_ratio", "renter_ratio")
                 )
               ),
               mainPanel(
                 plotOutput("housing_plot", height = "450px"),
                 tableOutput("housing_table")
               )
             )
    ),
    
    # ======================= EDUCATION & HEALTH =======================
    tabPanel("Education & Health",
             
             sidebarLayout(
               sidebarPanel(
                 checkboxGroupInput(
                   "eh_vars",
                   "Select Indicators:",
                   choices = c(
                     "HS or Higher" = "hs_plus",
                     "Bachelor's or Higher" = "bachelors_plus",
                     "Disability Rate" = "disability_rate",
                     "Insurance Rate" = "insurance_rate"
                   ),
                   selected = c("bachelors_plus", "insurance_rate")
                 )
               ),
               
               mainPanel(
                 plotOutput("eh_plot", height = "450px"),
                 tableOutput("eh_table")
               )
             )
    )
  )
)



# -----------------------------------------------------
# SERVER
# -----------------------------------------------------

server <- function(input, output, session) {
  
  # ================= ECONOMY =================
  output$econ_plot <- renderPlot({
    
    req(input$econ_vars)
    
    df <- econ |> 
      select(year, all_of(input$econ_vars)) |> 
      pivot_longer(cols = -year, names_to = "variable", values_to = "value")
    
    df$variable <- df$variable |> str_replace_all("_", " ") |> str_to_title()
    
    ggplot(df, aes(year, value, color = variable)) +
      geom_line(linewidth = 1.3) +
      geom_point(size = 3) +
      scale_color_brewer(palette = "Dark2") +
      theme_minimal(base_size = 15) +
      labs(title = "Economic Indicators (Multi-Select)", x = "Year", y = "Value")
  })
  
  output$econ_table <- renderTable({ econ })
  
  
  # ================= AGE =================
  output$age_plot <- renderPlot({
    
    req(input$age_vars)
    
    df <- age_long |> filter(age_group %in% input$age_vars)
    
    ggplot(df, aes(year, estimate, color = age_group)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2.2) +
      labs(title = "Age Distribution Over Time", y = "Population") +
      theme_minimal(base_size = 15) +
      scale_color_brewer(palette = "Set2")
  })
  
  
  # ================= RACE =================
  output$race_plot <- renderPlot({
    
    req(input$race_vars)
    
    df <- race_long |> filter(race_group %in% input$race_vars)
    
    ggplot(df, aes(year, estimate, color = race_group)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 2.2) +
      labs(title = "Race Distribution Over Time", y = "Population") +
      theme_minimal(base_size = 15) +
      scale_color_brewer(palette = "Paired")
  })
  
  
  # ================= HOUSING =================
  output$housing_plot <- renderPlot({
    
    req(input$housing_vars)
    
    df <- housing |> 
      select(year, all_of(input$housing_vars)) |> 
      pivot_longer(cols = -year, names_to = "variable", values_to = "value")
    
    df$variable <- df$variable |> str_replace_all("_", " ") |> str_to_title()
    
    ggplot(df, aes(year, value, color = variable)) +
      geom_line(linewidth = 1.3) +
      geom_point(size = 3) +
      scale_color_brewer(palette = "Dark2") +
      labs(title = "Housing Metrics", y = "Value") +
      theme_minimal(base_size = 15)
  })
  
  output$housing_table <- renderTable({ housing })
  
  
  # ================= EDUCATION & HEALTH =================
  output$eh_plot <- renderPlot({
    
    req(input$eh_vars)
    
    df <- eh |> 
      select(year, all_of(input$eh_vars)) |> 
      pivot_longer(cols = -year, names_to = "variable", values_to = "value")
    
    df$variable <- df$variable |> str_replace_all("_", " ") |> str_to_title()
    
    ggplot(df, aes(year, value, color = variable)) +
      geom_line(linewidth = 1.3) +
      geom_point(size = 3) +
      scale_color_brewer(palette = "Dark2") +
      labs(title = "Education & Health Metrics", y = "Value") +
      theme_minimal(base_size = 15)
  })
  
  output$eh_table <- renderTable({ eh })
  
}

shinyApp(ui, server)
