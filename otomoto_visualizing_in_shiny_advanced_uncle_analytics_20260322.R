library(shiny)
library(ggplot2)
library(bslib)

options(scipen = 999)

data <- read.csv("data.csv")
data$fuel <- as.factor(data$fuel)
data$gear <- as.factor(data$gear)
data$age <- 2026 - data$year
data$year <- NULL

numeric_vars <- c("price", "age", "mileage")

ui <- fluidPage(
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  
  titlePanel("Lexus NX - analiza ogłoszeń"),
  
  tabsetPanel(
    
    # ===================== TAB 1 =====================
    tabPanel("Histogramy",
             sidebarLayout(
               sidebarPanel(
                 width = 3,
                 
                 selectInput("variable", "Wybierz zmienną:",
                             c("Cena" = "price",
                               "Wiek" = "age",
                               "Przebieg" = "mileage")),
                 
                 sliderInput("bins",
                             "Liczba przedziałów:",
                             min = 5,
                             max = 60,
                             value = 30),
                 
                 br(),
                 strong("Liczba obserwacji:"),
                 textOutput("count")
               ),
               
               mainPanel(
                 plotOutput("distPlot", height = "500px")
               )
             )
    ),
    
    # ===================== TAB 2 =====================
    tabPanel("Relacje i regresja",
             sidebarLayout(
               sidebarPanel(
                 width = 3,
                 
                 selectInput("xvar", "Zmienna X:",
                             choices = numeric_vars,
                             selected = "mileage"),
                 
                 selectInput("yvar", "Zmienna Y:",
                             choices = numeric_vars,
                             selected = "price"),
                 
                 checkboxInput("smooth", "Pokaż regresję", TRUE),
                 checkboxInput("points", "Pokaż punkty", TRUE),
                 
                 sliderInput("degree",
                             "Stopień wielomianu:",
                             min = 1,
                             max = 6,
                             value = 1,
                             step = 1)
               ),
               
               mainPanel(
                 plotOutput("scatterPlot", height = "500px"),
                 br(),
                 h4("Statystyki"),
                 verbatimTextOutput("stats")
               )
             )
    ),
    
    # ===================== TAB 3 =====================
    tabPanel("Co wpływa na cenę",
             sidebarLayout(
               sidebarPanel(
                 width = 3,
                 
                 checkboxInput("log_price", "Logarytmuj cenę", TRUE),
                 checkboxInput("show_outliers", "Usuń skrajne wartości", TRUE),
                 
                 br(),
                 strong("Model: cena ~ wiek + przebieg + paliwo + skrzynia")
               ),
               
               mainPanel(
                 plotOutput("impactPlot", height = "400px"),
                 br(),
                 h4("Najważniejsze wnioski"),
                 verbatimTextOutput("impact_text"),
                 br(),
                 h4("Szczegóły modelu"),
                 verbatimTextOutput("impact_stats")
               )
             )
    )
  )
)

server <- function(input, output) {
  
  # ===================== HISTOGRAM =====================
  
  selected_data <- reactive({
    data[[input$variable]]
  })
  
  output$count <- renderText({
    length(selected_data())
  })
  
  output$distPlot <- renderPlot({
    
    df <- data.frame(value = selected_data())
    
    ggplot(df, aes(x = value)) +
      geom_histogram(
        bins = input$bins,
        fill = "#2C7FB8",
        color = "white",
        alpha = 0.9
      ) +
      labs(
        title = paste("Rozkład zmiennej:", input$variable),
        x = input$variable,
        y = "Liczba ogłoszeń"
      ) +
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(face = "bold", size = 18)
      )
  })
  
  # ===================== SCATTER + REGRESJA =====================
  
  model_data <- reactive({
    data[, c(input$xvar, input$yvar)]
  })
  
  output$scatterPlot <- renderPlot({
    
    df <- model_data()
    colnames(df) <- c("x", "y")
    
    p <- ggplot(df, aes(x = x, y = y))
    
    if (input$points) {
      p <- p + geom_point(color = "#2C7FB8", alpha = 0.7)
    }
    
    if (input$smooth) {
      p <- p + geom_smooth(
        method = "lm",
        formula = y ~ poly(x, input$degree),
        color = "#D95F0E",
        se = TRUE
      )
    }
    
    p +
      scale_x_continuous(labels = scales::comma) +
      scale_y_continuous(labels = scales::comma) +
      labs(
        title = paste("Relacja:", input$xvar, "vs", input$yvar),
        x = input$xvar,
        y = input$yvar
      ) +
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(face = "bold", size = 18)
      )
  })
  
  output$stats <- renderPrint({
    
    df <- model_data()
    colnames(df) <- c("x", "y")
    
    model <- lm(y ~ poly(x, input$degree, raw = TRUE), data = df)
    s <- summary(model)
    
    cat("R²:", round(s$r.squared, 4), "\n")
    cat("Korelacja:", round(cor(df$x, df$y), 4), "\n")
    cat("p-value:", format(coef(s)[2,4], scientific = TRUE), "\n\n")
    
    cat("Równanie:\n")
    cat("y =", round(coef(model)[1], 2), "+", round(coef(model)[2], 2), "* x\n")
  })
  
  # ===================== MODEL GLOBALNY =====================
  
  model_full <- reactive({
    
    df <- data
    
    if (input$show_outliers) {
      q <- quantile(df$price, c(0.01, 0.99), na.rm = TRUE)
      df <- df[df$price >= q[1] & df$price <= q[2], ]
    }
    
    if (input$log_price) {
      df$price <- log(df$price)
    }
    
    # tylko zmienne, które mają więcej niż 1 poziom
    vars <- c("age", "mileage", "fuel", "gear")
    valid_vars <- vars[sapply(df[vars], function(x) length(unique(x)) > 1)]
    
    formula <- as.formula(
      paste("price ~", paste(valid_vars, collapse = " + "))
    )
    
    lm(formula, data = df)
  })
  
  # ===================== WYKRES WPŁYWU =====================
  
  output$impactPlot <- renderPlot({
    
    model <- model_full()
    coefs <- summary(model)$coefficients
    
    df <- data.frame(
      term = rownames(coefs),
      estimate = coefs[,1]
    )
    
    df <- df[df$term != "(Intercept)", ]
    
    ggplot(df, aes(x = reorder(term, estimate), y = estimate)) +
      geom_col(fill = "#2C7FB8") +
      coord_flip() +
      labs(
        title = "Wpływ zmiennych na cenę",
        x = "",
        y = "Wpływ (model regresji)"
      ) +
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(face = "bold", size = 16)
      )
  })
  
  # ===================== INTERPRETACJA =====================
  
  output$impact_text <- renderPrint({
    
    s <- summary(model_full())
    coefs <- s$coefficients
    
    cat("Wiek:\n")
    cat("- wpływ:", round(coefs["age",1], 4), "\n\n")
    
    cat("Przebieg:\n")
    cat("- wpływ:", round(coefs["mileage",1], 6), "\n\n")
    
    cat("Istotność:\n")
    cat("- p-value < 0.05 oznacza realny wpływ\n\n")
    
    cat("R²:\n")
    cat("- model wyjaśnia", round(s$r.squared * 100, 1), "% ceny\n\n")
    
    cat("Wniosek:\n")
    cat("- cena zależy głównie od wieku i przebiegu\n")
  })
  
  # ===================== SZCZEGÓŁY =====================
  
  output$impact_stats <- renderPrint({
    summary(model_full())
  })
}

shinyApp(ui = ui, server = server)