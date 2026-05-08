#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(shinyWidgets)
library(bslib)
library(tidyverse)
library(palmerpenguins)

# Define UI for application that draws a histogram
ui <- page_sidebar(
  #bs_theme(preset = "yeti"),
  title=tags$h3("Données de manchots"),
  sidebar= sidebar(
    title = tags$h6("Choisir l'espèce et l'année"),
    selectInput(
      "espece",
      tags$strong("Espèce"),
      choices = c("Adelie", "Gentoo", "Chinstrap")),
      checkboxGroupInput(
        "annee",
        tags$strong("Année"),
        choices = c("2007", "2008", "2009")
      )
    ),
  card(
    card_header(tags$strong("Tableau de bord")),
                "Présentation de données de manchots en Antarctique",
    layout_columns(
      card(plotOutput("plot_penguin")),
      card(plotOutput("plot_sex"))
    ),
    card(DT::DTOutput("table"))
  )
)

# Define server logic required to draw a histogram
server <- function(input, output) {
  
  #bs_themer()
  # output$espece_select <- renderText({
  #   input$espece
  # })
  
  donnees_choisies <- reactive({
    penguins %>%
      filter(species == input$espece) %>%
      filter(year %in% input$annee)
  })
  
  output$plot_penguin <-renderPlot({
    donnees_choisies() %>%
      #filter(species == input$espece & year %in% input$annee) %>%
      filter(!is.na(flipper_length_mm),!is.na(body_mass_g)) %>%
      ggplot(aes(x = body_mass_g, y = flipper_length_mm)) +
      geom_point(color = "#74ADD1", alpha = 0.7) + 
      geom_smooth(method = "lm", se = FALSE, color = "#2B83BA", linewidth = 1) +
      labs(title = "Longueur de l'aile selon la masse corporelle",
           x = "Masse corporelle (g)",
           y = "Longueur de l'aile (mm)" ) +
      theme_minimal() 
  })
  # output$annee_select <- renderText({
  #   validate(
  #     need(length(input$annee) > 0,
  #          "Veuillez sélectionner au moins une année"))
  #   input$annee
  # })
  output$plot_sex <-renderPlot({
      validate(
        need(length(input$annee) > 0,
             "Veuillez sélectionner au moins une année"))
    donnees_choisies() %>%
      mutate(sex = recode(sex, "female" = "femelle", "male"   = "mâle")) %>%
      #filter(species == input$espece & year %in% input$annee) %>%
      filter(!is.na(body_mass_g), !is.na(sex)) %>%
      ggplot(aes(x = sex, y = body_mass_g, color = sex)) +
      stat_summary(fun = mean, geom = "point", size = 3) +
      stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.2) +
      facet_wrap(~ year) +
      scale_color_manual(values = c("femelle" = "#74ADD1", "mâle"   = "#2B83BA")) +
      labs(title = "Masse corporelle selon le sexe",
           x = NULL,
           y = "Masse corporelle (g)",
           color = "Sexe") +
      theme_minimal() +
      theme(axis.text.x = element_blank())
  })
  
  output$table <- DT::renderDT({
    donnees_choisies() %>%
      #filter(species == input$espece & year %in% input$annee) %>%
      DT::datatable()
  })
  
}


# Run the application 
shinyApp(ui = ui, server = server)
