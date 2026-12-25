# load libraries
library(shiny)
library(tidyverse)
library(modeldata)
library(bslib)

# Keep a consistent color per species even when filtered to one
species_levels <- sort(unique(as.character(crickets$species)))
palette_colors <- RColorBrewer::brewer.pal(max(3, length(species_levels)), "Dark2")
species_colors <- palette_colors[seq_along(species_levels)]
names(species_colors) <- species_levels

# Define UI
ui <- fluidPage(
  theme = bs_theme(version = 5, bootswatch = "minty"),
  titlePanel("Cricket Chirps Explorer"),
  sidebarLayout(
    sidebarPanel(
      selectInput(
        "species_choice",
        "Species:",
        choices = c("All", unique(as.character(crickets$species))),
        selected = "All"
      ),
      selectInput(
        "graph_type",
        "Graph Type:",
        choices = c("Scatter", "Histogram", "Boxplot"),
        selected = "Scatter"
      ),
      conditionalPanel(
        condition = "input.graph_type == 'Scatter'",
        checkboxInput("show_se", "Show confidence band (se)", value = FALSE)
      )
    ),
    mainPanel(
      plotOutput("chirp_plot")
    )
  )
)

# Define server logic
server <- function(input, output) {
  output$chirp_plot <- renderPlot({
    df <- crickets
    if (input$species_choice != "All") {
      df <- df |> filter(species == input$species_choice)
    }
    
    base_plot <- ggplot(df) +
      labs(
        title = "Cricket Chirps",
        subtitle = "Cricket Chirps Based on Temperature and Species",
        caption = "Source: McDonald (2009)"
      ) +
      scale_color_manual(values = species_colors, limits = species_levels, drop = FALSE) +
      scale_fill_manual(values = species_colors, limits = species_levels, drop = FALSE) +
      theme_minimal() +
      theme(
        plot.title = element_text(face = "bold", size = 18, margin = margin(b = 4)),
        plot.subtitle = element_text(color = "grey35", size = 12, margin = margin(b = 12)),
        plot.title.position = "plot",
        plot.caption.position = "plot",
        plot.caption = element_text(color = "grey45", hjust = 1)
      )
    
    graph <- switch(
      input$graph_type,
      "Scatter" = base_plot +
        geom_point(aes(x = temp, y = rate, color = species), alpha = 0.8) +
        geom_smooth(aes(x = temp, y = rate, color = species), method = "lm", se = input$show_se, formula = y~x) +
        labs(x = "Temperature", y = "Chirp Rate", color = "Species"),
      "Histogram" = base_plot +
        geom_histogram(aes(x = rate, fill = species), bins = 15) +
        facet_wrap(~species, ncol = 1) +
        labs(x = "Chirp Rate", y = "Count", fill = "Species"),
      "Boxplot" = base_plot +
        geom_boxplot(aes(x = species, y = rate, color = species), show.legend = FALSE) +
        labs(x = "Species", y = "Chirp Rate")
    )
    
    graph
  }) 
}

shinyApp(ui = ui, server = server)
