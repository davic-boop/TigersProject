# Load packages ----
library(shiny)
library(ggplot2)
library(dplyr)
library(plotly)
library(bslib)
library(patchwork)


theme_custom <- function() {
  theme_bw() + 
    theme(
      #background
      plot.background = element_rect(fill = "midnightblue", color = NA),
      panel.background = element_rect(fill = "midnightblue", color = NA),
      
      #grid lines
      panel.grid.major = element_line(color = "white"),
      panel.grid.minor = element_line(color = "white"),
      panel.border = element_rect(color = "white", fill = NA),
      
      #text
      plot.title = element_text(color = "white", face = "bold", size = 14),
      axis.title = element_text(color = "white"),
      axis.text = element_text(color = "white"),
      legend.text = element_text(color = "white"),
      legend.title = element_text(color = "white"),
      legend.background = element_rect(fill = "midnightblue"),
      
      #facet strip
      strip.background = element_rect(fill = "midnightblue"),
      strip.text = element_text(color = "white")
    )
}

tigers_palette <- c("Everyday" = "darkorange", "Bench" = "white",
                    "Starter"  = "darkorange", "Reliever" = "white")


# User interface ----
ui <- page_sidebar(
  sidebar = sidebar(
    div(
      style = "display: flex; align-items: center; gap: 10px; margin-bottom: 16px;",
      img(src = "tigers_logo.png", height = "50px"),
      h4("2025 Detroit Tigers Analysis", style = "color: midnightblue; margin: 0;")
    ),
    selectInput("graph_choice", "Select View:",
                choices = c("Hitters", "Pitchers", "Hitters HR's and Walks vs. OPS"),
                selected = "Hitters"
    )
  ),
  card(uiOutput("dynamic_plot"))
)


# Server logic
server <- function(input, output) {
  output$p <- renderPlotly({
    p <- ggplot(combined_batting_df, mapping = aes(x = ks, y = ops, text = paste(full_name))) +
      geom_point(aes(color = status)) +
      labs(title = "2025 Tigers Batters-Strikeouts vs. OPS", x = "Strikeouts", y = "OPS") +
      facet_wrap( ~ status) +
      scale_color_manual(values = tigers_palette) +
      theme_custom()
    ggplotly(p, tooltip = "text")
  })
  
  output$p1 <- renderPlotly({
    p1 <- ggplot(combined_pitching_df, mapping = aes(x = whip, y = era, text = paste(full_name))) +
      geom_point(aes(color = status)) +
      labs(title = "2025 Tigers Pitchers-WHIP vs. ERA", x = "WHIP", y = "ERA") +
      facet_wrap(~ status) +
      scale_y_continuous(trans = "reverse") +
      scale_x_continuous(trans = "reverse") +
      scale_color_manual(values = tigers_palette) +
      theme_custom()
    ggplotly(p1, tooltip = "text")
  })
  
  output$p2 <- renderPlot({
    p_batting_hrs <- ggplot(combined_batting_df, aes(x = hrs, y = ops)) +
      geom_point(aes(color = status)) +
      geom_smooth(method = "lm") +
      labs(title = "Batters: Homeruns vs OPS", x = "Homeruns", y = "OPS") +
      scale_color_manual(values = tigers_palette) +
      theme_custom()
    
    p_batting_bbs <- ggplot(combined_batting_df, aes(x = bbs, y = ops)) +
      geom_point(aes(color = status)) +
      geom_smooth(method = "lm") +
      labs(title = "Batters: Walks vs OPS", x = "Walks", y = "OPS") +
      scale_color_manual(values = tigers_palette) +
      theme_custom()
    
    p_batting_hrs + p_batting_bbs
  })
  
  output$dynamic_plot <- renderUI({
    if (input$graph_choice == "Hitters") {
      plotlyOutput("p")
    } else if (input$graph_choice == "Pitchers") {
      plotlyOutput("p1")
    } else {
      plotOutput("p2")
    }
  })
}

# Run app ----
shinyApp(ui = ui, server = server)