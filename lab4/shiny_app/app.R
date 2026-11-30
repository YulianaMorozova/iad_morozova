library(shiny)
library(rio)
library(dplyr)
library(ggplot2)

apts <- import("apartments_tidy.csv") %>%
  mutate(
    price_per_sqm = round(price_k * 1000 / area_sqm, 0)
  )

district_coef <- c(
  "Центр" = 1.25,
  "Печерськ" = 1.30,
  "Поділ" = 1.15,
  "Оболонь" = 1.00,
  "Троєщина" = 0.82
)

ui <- fluidPage(
  titlePanel("Аналітичний застосунок: Прогнозування цін на квартири"),
  sidebarLayout(
    sidebarPanel(
      selectInput(
        "district",
        "Оберіть район:",
        choices = c("Усі райони", sort(unique(apts$district))),
        selected = "Усі райони"
      ),
      selectInput(
        "quarter",
        "Оберіть квартал:",
        choices = sort(unique(apts$quarter)),
        selected = "Q4"
      ),
      sliderInput(
        "area_range",
        "Діапазон площі (м²):",
        min = floor(min(apts$area_sqm)),
        max = ceiling(max(apts$area_sqm)),
        value = c(40, 100),
        step = 5
      ),
      hr(),
      h4("Калькулятор прогнозу ціни"),
      numericInput(
        "calc_area",
        "Площа квартири для прогнозу (м²):",
        value = 65,
        min = 20,
        max = 200
      ),
      selectInput(
        "calc_district",
        "Район для прогнозу:",
        choices = names(district_coef),
        selected = "Оболонь"
      ),
      strong(textOutput("forecast_text"))
    ),
    mainPanel(
      plotOutput("price_plot", height = "380px"),
      h4("Таблиця відібраних квартир"),
      tableOutput("apts_table")
    )
  )
)

server <- function(input, output, session) {
  filtered_apts <- reactive({
    df <- apts %>%
      filter(
        quarter == input$quarter,
        area_sqm >= input$area_range[1],
        area_sqm <= input$area_range[2]
      )
    if (input$district != "Усі райони") {
      df <- df %>% filter(district == input$district)
    }
    df
  })

  output$forecast_text <- renderText({
    x <- input$calc_area
    base_price <- 12.5 + 1.15 * x + 0.0025 * x^2
    adj_price <- round(base_price * district_coef[input$calc_district], 2)
    paste0("Прогнозована вартість: ", adj_price, " тис. $")
  })

  output$price_plot <- renderPlot({
    df <- filtered_apts()
    ggplot(df, aes(x = area_sqm, y = price_k, color = district)) +
      geom_point(size = 3, alpha = 0.85) +
      geom_smooth(method = "lm", se = FALSE, linewidth = 0.9) +
      labs(
        title = paste("Залежність ціни від площі (", input$quarter, ")"),
        x = "Загальна площа, м²",
        y = "Вартість, тис. $",
        color = "Район"
      ) +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom")
  })

  output$apts_table <- renderTable({
    filtered_apts() %>%
      arrange(desc(price_k)) %>%
      select(district, area_sqm, rooms, floor, renovation, price_k, price_per_sqm) %>%
      head(10)
  })
}

shinyApp(ui, server)
