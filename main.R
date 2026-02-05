library(shiny)
library(plotly)
library(dplyr)

# UI
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { background: linear-gradient(135deg, #667eea 0%, #764ba2 100%); }
      .main-panel { background: white; border-radius: 15px; padding: 20px; box-shadow: 0 8px 32px rgba(0,0,0,0.1); }
      h2 { color: #667eea; font-weight: bold; }
    "))
  ),
  
  titlePanel("🌟 Interactive 3D Data Explorer", windowTitle = "3D Explorer"),
  
  sidebarLayout(
    sidebarPanel(
      style = "background: white; border-radius: 10px; padding: 15px;",
      
      h4("📊 Dataset Controls"),
      
      selectInput("dataset", "Choose Dataset:",
                  choices = c("Iris" = "iris", 
                              "mtcars" = "mtcars",
                              "Random Points" = "random"),
                  selected = "iris"),
      
      sliderInput("n_points", "Number of Points (Random):",
                  min = 50, max = 500, value = 200, step = 50),
      
      hr(),
      
      h4("🎨 Visualization"),
      
      selectInput("color_scheme", "Color Scheme:",
                  choices = c("Viridis", "Plasma", "Rainbow", "Blues", "Reds"),
                  selected = "Viridis"),
      
      sliderInput("point_size", "Point Size:",
                  min = 2, max = 15, value = 5, step = 1),
      
      checkboxInput("show_grid", "Show Grid", value = TRUE),
      
      hr(),
      
      actionButton("regenerate", "🔄 Regenerate Random Data",
                   class = "btn-primary btn-block")
    ),
    
    mainPanel(
      class = "main-panel",
      
      plotlyOutput("plot3d", height = "600px"),
      
      hr(),
      
      fluidRow(
        column(4, 
               div(style = "text-align: center; padding: 15px; background: #f8f9fa; border-radius: 8px;",
                   h4(textOutput("n_obs"), style = "color: #667eea; margin: 0;"),
                   p("Total Points", style = "margin: 5px 0 0 0;")
               )
        ),
        column(4,
               div(style = "text-align: center; padding: 15px; background: #f8f9fa; border-radius: 8px;",
                   h4(textOutput("n_vars"), style = "color: #764ba2; margin: 0;"),
                   p("Variables", style = "margin: 5px 0 0 0;")
               )
        ),
        column(4,
               div(style = "text-align: center; padding: 15px; background: #f8f9fa; border-radius: 8px;",
                   h4(textOutput("dataset_name"), style = "color: #667eea; margin: 0;"),
                   p("Active Dataset", style = "margin: 5px 0 0 0;")
               )
        )
      )
    )
  )
)

# Server
server <- function(input, output, session) {
  
  # Reactive data
  data_reactive <- reactive({
    input$regenerate  # Dependency for regeneration
    
    if (input$dataset == "iris") {
      data.frame(
        x = iris$Sepal.Length,
        y = iris$Sepal.Width,
        z = iris$Petal.Length,
        color = iris$Species
      )
    } else if (input$dataset == "mtcars") {
      data.frame(
        x = mtcars$mpg,
        y = mtcars$hp,
        z = mtcars$wt,
        color = factor(mtcars$cyl)
      )
    } else {
      data.frame(
        x = rnorm(input$n_points, mean = 50, sd = 15),
        y = rnorm(input$n_points, mean = 50, sd = 15),
        z = rnorm(input$n_points, mean = 50, sd = 15),
        color = sample(c("A", "B", "C"), input$n_points, replace = TRUE)
      )
    }
  })
  
  # 3D Plot
  output$plot3d <- renderPlotly({
    df <- data_reactive()
    
    plot_ly(df, 
            x = ~x, y = ~y, z = ~z,
            color = ~color,
            colors = tolower(input$color_scheme),
            type = "scatter3d",
            mode = "markers",
            marker = list(size = input$point_size,
                          opacity = 0.8,
                          line = list(color = 'white', width = 0.5))) %>%
      layout(
        scene = list(
          xaxis = list(title = "X", showgrid = input$show_grid),
          yaxis = list(title = "Y", showgrid = input$show_grid),
          zaxis = list(title = "Z", showgrid = input$show_grid),
          bgcolor = "#f8f9fa"
        ),
        paper_bgcolor = "white",
        plot_bgcolor = "white"
      )
  })
  
  # Stats outputs
  output$n_obs <- renderText({
    nrow(data_reactive())
  })
  
  output$n_vars <- renderText({
    ncol(data_reactive())
  })
  
  output$dataset_name <- renderText({
    switch(input$dataset,
           "iris" = "Iris",
           "mtcars" = "mtcars",
           "random" = "Random")
  })
}

# Run the app
shinyApp(ui = ui, server = server)